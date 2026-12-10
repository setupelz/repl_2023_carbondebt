#!/usr/bin/env bash
# Regenerate every processed file, figure and table, as published and updated.
# Run from the repository root after restoring the R library (renv::restore()),
# fetching the large inputs (python3 Code/00_download_inputs.py) and preparing the AR6
# extract (Code/00_prepare_ar6_extract.R, see README.md). For the optional FaIR steps,
# create the Python environment from Code/requirements-fair.txt first.
#
#   bash run_all.sh            R scripts only (uses the archived FaIR temperature files)
#   bash run_all.sh --si7      also runs the SI section 7 FaIR experiment
#                              (Code/07_run_removal_efficacy_si7.py, about 1 minute; FaIR environment)
#   bash run_all.sh --fair     also re-runs the two FaIR notebooks first, into Data/processed/fair_rerun/,
#                              and prints their largest difference from the archived temperature
#                              files (Code/checks/check_fair_rerun.py, see REPLICATION.md)
#   The two flags can be combined.
#
# Outputs: Data/processed/ (CSV), Manuscript/Figures/ and Manuscript/Tables/.
# Files ending _as_published, and unsuffixed files, are the versions in the published paper;
# files ending _updated apply the changes listed in REPLICATION.md.
set -euo pipefail
cd "$(dirname "$0")"
mkdir -p Data/processed/ar6_regional Data/processed/unused/ar6_regional Manuscript/Figures Manuscript/Tables
run() { echo ">> $1"; Rscript -e "source('renv/activate.R'); source('$1')"; }

FAIR=0; SI7=0
for arg in "$@"; do
  case "$arg" in
    --fair) FAIR=1 ;;
    --si7) SI7=1 ;;
    *) echo "unknown option: $arg" >&2; exit 2 ;;
  esac
done

if [[ $FAIR == 1 ]]; then
  # The notebooks change to the repository root (the folder holding .here) before reading inputs
  # and write to Data/processed/fair_rerun/; the archived temperature files in Data/raw/ stay as
  # they are and are the ones the R scripts use. The executed copies are not kept.
  for nb in Code/00_run_fair_curpol_curpledge.ipynb Code/00_run_fair_impren.ipynb; do
    echo ">> $nb"
    jupyter nbconvert --to notebook --execute --stdout "$nb" > /dev/null
  done
  echo ">> Code/checks/check_fair_rerun.py"
  python Code/checks/check_fair_rerun.py
fi
if [[ $SI7 == 1 ]]; then
  echo ">> Code/07_run_removal_efficacy_si7.py"
  python Code/07_run_removal_efficacy_si7.py
fi

# As published
run Code/01_compute_regional_budgets.R
run Code/01a_make_figS1_gmt_response.R
run Code/02_compute_ar6_carbon_debt.R
run Code/03_assess_net_zero_targets.R
run Code/04_process_curpol_curpledge_paths.R
run Code/05_compute_heatwave_exposure.R
run Code/06_assess_curpol_curpledge_debt.R

# Updated: total budget with CO2-FFI 2020-2022 (01), debts counted from 2020 (02),
# heatwave exposure for REMIND-MAgPIE only (05); 03 and 06 read the updated inputs.
run Code/01_compute_regional_budgets_updated.R
run Code/02_compute_ar6_carbon_debt_updated.R
run Code/03_assess_net_zero_targets_updated.R
run Code/05_compute_heatwave_exposure_updated.R
run Code/06_assess_curpol_curpledge_debt_updated.R
echo "done"
