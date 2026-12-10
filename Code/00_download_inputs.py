"""Download the inputs that are not stored in the repository, and check them.

- From the archive cited in the paper, Zenodo record 10.5281/zenodo.14915596
  (replication_nzcdebt_pnas.zip, 271 MB): only the three needed files are read out of
  the zip with HTTP range requests, so the whole zip is not downloaded.
    Data/raw/equity_data/GMST_response_1851-2022.csv          (28.7 MB)
    Data/raw/impacts/nc_lifetime_exposure_new_heatwavedarea.nc4 (67.4 MB)
    Data/raw/impacts/nc_cohort_sizes.nc4                       (22.0 MB)
- Not in that record, so from release v1.0.0 of the GitHub repository:
    Data/raw/pathways/nz_targets/EMISSIONS_ANNUAL_1830-2022.csv (26.3 MB)
- For SI section 7, from github.com/chrisroadmap/empirical-zec at commit ab10c88 (1.2 MB):
    Data/raw/removal_efficacy/ (five files, listed in FROM_EZEC below)

Each file is checked against Data/MANIFEST.md5. Files already present with the right
checksum are skipped, so a re-run resumes where a failed run stopped. Each request is tried
up to five times, waiting 5, 10, 20 and 40 s after a server error or dropped connection.
Python 3 standard library only.

Run from the repository root:  python3 Code/00_download_inputs.py
"""
import hashlib
import http.client
import struct
import sys
import time
import urllib.error
import urllib.request
import zlib
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
ZENODO_ZIP = "https://zenodo.org/records/14915596/files/replication_nzcdebt_pnas.zip?download=1"
GITHUB_RELEASE = "https://github.com/setupelz/repl_2023_carbondebt/releases/download/v1.0.0/"
# Local path -> member path in the Zenodo zip (the zip has no raw/ level)
FROM_ZENODO = {
    "Data/raw/equity_data/GMST_response_1851-2022.csv": "Data/equity_data/GMST_response_1851-2022.csv",
    "Data/raw/impacts/nc_lifetime_exposure_new_heatwavedarea.nc4": "Data/impacts/nc_lifetime_exposure_new_heatwavedarea.nc4",
    "Data/raw/impacts/nc_cohort_sizes.nc4": "Data/impacts/nc_cohort_sizes.nc4",
}
FROM_GITHUB = ["Data/raw/pathways/nz_targets/EMISSIONS_ANNUAL_1830-2022.csv"]
# SI section 7 (Code/07_run_removal_efficacy_si7.py): inputs of C. Smith's empirical-zec analysis
# (MIT licence), pinned to the commit that made the SI figures. co2_emissions_c1.npy is
# derived from the AR6 database, so it is fetched rather than redistributed.
EZEC_COMMIT = "ab10c88be60994144d90b164b9e8f165e90a7dd2"
EZEC_RAW = f"https://raw.githubusercontent.com/chrisroadmap/empirical-zec/{EZEC_COMMIT}/data/"
FROM_EZEC = [
    "Data/raw/removal_efficacy/co2_emissions_c1.npy",
    "Data/raw/removal_efficacy/historical_emissions.csv",
    "Data/raw/removal_efficacy/calibrated_constrained_parameters_1.4.1.csv",
    "Data/raw/removal_efficacy/species_configs_properties_1.4.1.csv",
    "Data/raw/removal_efficacy/flat10_key-metrics_fair2.1.3_cal1.4.1.csv",
]
HEADERS = {"User-Agent": "replication-archive-download"}
TRIES = 5


def fetch(req):
    """Return (body, headers) of a request, retrying server errors and dropped connections."""
    for attempt in range(1, TRIES + 1):
        try:
            with urllib.request.urlopen(req, timeout=120) as r:
                return r.read(), r.headers
        except urllib.error.HTTPError as e:
            if e.code < 500 and e.code != 429 or attempt == TRIES:
                raise
            err = f"HTTP {e.code}"
        except (urllib.error.URLError, http.client.HTTPException, TimeoutError, ConnectionError) as e:
            if attempt == TRIES:
                raise
            err = type(e).__name__
        wait = 5 * 2 ** (attempt - 1)
        print(f"  {err} from {req.full_url[:60]}..., retry {attempt}/{TRIES - 1} in {wait} s")
        time.sleep(wait)


def manifest():
    out = {}
    for line in (ROOT / "Data" / "MANIFEST.md5").read_text().splitlines():
        md5, path = line.split(maxsplit=1)
        out[path.strip()] = md5
    return out


def md5_of(path):
    h = hashlib.md5()
    with open(path, "rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def byte_range(url, start, end):
    req = urllib.request.Request(url, headers={**HEADERS, "Range": f"bytes={start}-{end}"})
    body, headers = fetch(req)
    return body, headers.get("Content-Range")


def zip_members(url, wanted):
    """Yield (name, bytes) for the wanted members of a remote zip."""
    _, content_range = byte_range(url, 0, 0)
    total = int(content_range.split("/")[1])
    tail, _ = byte_range(url, max(0, total - 70000), total - 1)
    i = tail.rfind(b"PK\x05\x06")
    cd_size, cd_offset = struct.unpack("<II", tail[i + 12:i + 20])
    cd, _ = byte_range(url, cd_offset, cd_offset + cd_size - 1)
    p = 0
    while p < len(cd) and cd[p:p + 4] == b"PK\x01\x02":
        method, = struct.unpack("<H", cd[p + 10:p + 12])
        crc, csize, _, nlen, elen, clen = struct.unpack("<IIIHHH", cd[p + 16:p + 34])
        local_offset, = struct.unpack("<I", cd[p + 42:p + 46])
        name = cd[p + 46:p + 46 + nlen].decode()
        p += 46 + nlen + elen + clen
        if name not in wanted:
            continue
        head, _ = byte_range(url, local_offset, local_offset + 29)
        lnlen, lelen = struct.unpack("<HH", head[26:30])
        start = local_offset + 30 + lnlen + lelen
        data, _ = byte_range(url, start, start + csize - 1)
        if method == 8:
            data = zlib.decompress(data, -15)
        if zlib.crc32(data) & 0xFFFFFFFF != crc:
            raise SystemExit(f"CRC mismatch for {name}")
        yield name, data


def main():
    sums = manifest()
    missing = [f for f in list(FROM_ZENODO) + FROM_GITHUB + FROM_EZEC
               if not (ROOT / f).exists() or md5_of(ROOT / f) != sums[f]]
    local_of = {member: local for local, member in FROM_ZENODO.items()}
    for name, data in zip_members(ZENODO_ZIP, {FROM_ZENODO[f] for f in FROM_ZENODO if f in missing}):
        local = local_of[name]
        (ROOT / local).parent.mkdir(parents=True, exist_ok=True)
        (ROOT / local).write_bytes(data)
        print("downloaded", local)
    for f in FROM_GITHUB:
        if f in missing:
            req = urllib.request.Request(GITHUB_RELEASE + Path(f).name, headers=HEADERS)
            (ROOT / f).parent.mkdir(parents=True, exist_ok=True)
            (ROOT / f).write_bytes(fetch(req)[0])
            print("downloaded", f)
    for f in FROM_EZEC:
        if f in missing:
            req = urllib.request.Request(EZEC_RAW + Path(f).name, headers=HEADERS)
            (ROOT / f).parent.mkdir(parents=True, exist_ok=True)
            (ROOT / f).write_bytes(fetch(req)[0])
            print("downloaded", f)
    bad = [f for f in list(FROM_ZENODO) + FROM_GITHUB + FROM_EZEC if md5_of(ROOT / f) != sums[f]]
    if bad:
        sys.exit(f"checksum mismatch: {bad}")
    print("all nine inputs present, checksums match Data/MANIFEST.md5")


if __name__ == "__main__":
    main()
