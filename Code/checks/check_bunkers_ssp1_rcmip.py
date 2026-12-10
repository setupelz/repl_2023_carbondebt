"""Check of the 46 GtCO2 bunker deduction against SSP1-1.9 and SSP1-2.6 (check script).

The code subtracts 46 GtCO2 for international bunker emissions 2020-2050 and attributes
it to SSP1-1.9 and SSP1-2.6. This script recomputes that quantity from the public CMIP6
emissions of the two marker scenarios (IMAGE), as distributed in RCMIP v5.1.0
(Nicholls and Lewis, doi:10.5281/zenodo.4589756, CC BY-SA 4.0): World
"Emissions|CO2|MAGICC Fossil and Industrial|Aircraft" (all aviation) plus
"...|International Shipping", annual values linearly interpolated between reported
years and summed over 2020-2050 (both ends included), and over a few other windows.

Neither scenario, nor their mean, gives 46 (see the printed table). The 46 was provided by
Zebedee Nicholls (personal communication); see Data/README.md.

Run from the repository root (Python 3 standard library; downloads 48 MB once into
Data/raw/rcmip/, which is not shipped):
python3 Code/checks/check_bunkers_ssp1_rcmip.py
Writes Data/processed/checks/bunkers_ssp1_rcmip.csv (cumulative sums only).
"""
import csv
import hashlib
import urllib.request
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
URL = "https://zenodo.org/api/records/4589756/files/rcmip-emissions-annual-means-v5-1-0.csv/content"
MD5 = "4044106f55ca65b094670e7577eaf9b3"
CACHE = ROOT / "Data" / "raw" / "rcmip" / "rcmip-emissions-annual-means-v5-1-0.csv"
OUT = ROOT / "Data" / "processed" / "checks" / "bunkers_ssp1_rcmip.csv"
VARS = {
    "Emissions|CO2|MAGICC Fossil and Industrial|Aircraft": "aviation",
    "Emissions|CO2|MAGICC Fossil and Industrial|International Shipping": "shipping",
}
WINDOWS = [(2020, 2050), (2021, 2050), (2023, 2050), (2020, 2100)]

if not CACHE.exists():
    CACHE.parent.mkdir(parents=True, exist_ok=True)
    with urllib.request.urlopen(urllib.request.Request(URL, headers={"User-Agent": "replication-audit"})) as r:
        CACHE.write_bytes(r.read())
if hashlib.md5(CACHE.read_bytes()).hexdigest() != MD5:
    raise SystemExit("RCMIP file checksum mismatch")


def interp(years, values, y):
    for (y0, v0), (y1, v1) in zip(zip(years, values), zip(years[1:], values[1:])):
        if y0 <= y <= y1:
            return v0 + (v1 - v0) * (y - y0) / (y1 - y0)
    raise ValueError(y)


series = {}
with open(CACHE, newline="") as fh:
    rows = csv.reader(fh)
    header = next(rows)
    ycols = {int(h): i for i, h in enumerate(header) if h.isdigit()}
    for r in rows:
        if r[2] == "World" and r[1] in ("ssp119", "ssp126") and r[3] in VARS:
            ys = [y for y in sorted(ycols) if y >= 2015 and r[ycols[y]] != ""]
            series[(r[1], VARS[r[3]])] = (ys, [float(r[ycols[y]]) for y in ys])

out = []
for scen in ("ssp119", "ssp126"):
    for a, b in WINDOWS:
        rec = {"scenario": scen, "window": f"{a}-{b}"}
        for sector in ("aviation", "shipping"):
            ys, vs = series[(scen, sector)]
            rec[sector] = sum(interp(ys, vs, y) for y in range(a, b + 1)) / 1000  # Mt -> Gt
        rec["total"] = rec["aviation"] + rec["shipping"]
        out.append(rec)
for a, b in WINDOWS:
    pair = [r["total"] for r in out if r["window"] == f"{a}-{b}"]
    out.append({"scenario": "mean of ssp119, ssp126", "window": f"{a}-{b}",
                "aviation": None, "shipping": None, "total": sum(pair) / 2})

OUT.parent.mkdir(parents=True, exist_ok=True)
with open(OUT, "w", newline="") as fh:
    w = csv.DictWriter(fh, fieldnames=["scenario", "window", "aviation", "shipping", "total"])
    w.writeheader()
    for r in out:
        w.writerow({k: (round(v, 2) if isinstance(v, float) else v) for k, v in r.items()})
for r in out:
    print(f"{r['scenario']:24s} {r['window']}  total {r['total']:.1f} GtCO2")
