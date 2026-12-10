"""Compare the FaIR notebook re-run with the archived temperature files (check script).

Reads Data/processed/fair_rerun/{curpol_curpledge,impren}/*_temps.csv, written by
`bash run_all.sh --fair`, and the archived Data/raw/pathways/.../*_temps.csv that the R scripts use.
Prints the largest absolute temperature difference (degC) per file, over all scenarios,
quantiles and years. Exits 1 if a file is missing or the rows do not match.
Run from the repository root: python Code/checks/check_fair_rerun.py (standard library only).
"""
import csv
import sys
from pathlib import Path

PAIRS = [
    ("Data/raw/pathways/scenarios/emiss_curpol_curpledge_temps.csv",
     "Data/processed/fair_rerun/curpol_curpledge/emiss_curpol_curpledge_temps.csv"),
    ("Data/raw/pathways/ar6_impren/emiss_ar6_impren_temps.csv",
     "Data/processed/fair_rerun/impren/emiss_ar6_impren_temps.csv"),
]


def read(path):
    with open(path, newline="") as fh:
        rows = list(csv.reader(fh))
    header, body = rows[0], rows[1:]
    return header, {(r[0], r[1]): [float(v) for v in r[2:]] for r in body}


def main():
    ok = True
    for archived, rerun in PAIRS:
        if not Path(rerun).exists():
            print(f"missing {rerun}: run `bash run_all.sh --fair` first")
            ok = False
            continue
        h_a, a = read(archived)
        h_r, r = read(rerun)
        if h_a != h_r or a.keys() != r.keys():
            print(f"{rerun}: years or scenario/quantile rows differ from {archived}")
            ok = False
            continue
        diffs = [abs(x - y) for k in a for x, y in zip(a[k], r[k])]
        print(f"{Path(rerun).name}: max |difference| {max(diffs):.3f} degC "
              f"({len(a)} scenario-quantile rows)")
    sys.exit(0 if ok else 1)


if __name__ == "__main__":
    main()
