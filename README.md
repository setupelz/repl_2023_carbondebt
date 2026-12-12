# Using net-zero carbon debt to track climate overshoot responsibility

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.22686501.svg)](https://doi.org/10.5281/zenodo.22686501)

This audited version, archived on Zenodo: https://doi.org/10.5281/zenodo.22686501 (all versions).

Replication archive for:

> Pelz, S., Ganti, G., Lamboll, R., Grant, L., Smith, C., Pachauri, S., Rogelj, J.,
> Riahi, K., Thiery, W. and Gidden, M.J. (2025). Using net-zero carbon debt to
> track climate overshoot responsibility. *Proceedings of the National Academy of
> Sciences* 122(13), e2409316122. https://doi.org/10.1073/pnas.2409316122

- Archive of record: https://doi.org/10.5281/zenodo.14915595 (all versions; version 1.0.0, https://doi.org/10.5281/zenodo.14915596, is the one cited in the paper)
- Code: https://github.com/setupelz/repl_2023_carbondebt
- Replication notes: [REPLICATION.md](REPLICATION.md)
- Interactive explorer: https://setupelz.com/carbondebt/

## Data access

- **In the repository:** the code, all inputs under 20 MB, the extracts of third-party data (`Data/README.md`), and the figures and tables in `Manuscript/`. The intermediate CSV files in `Data/processed/` are not stored: `run_all.sh` writes them, and `Data/MANIFEST.md5` holds their checksums. The regional drawdown figures in `Data/processed/ar6_regional/` are stored.
- **Downloaded:**
  - `Data/raw/pathways/ar6_all/ar6_all_co2ffi.csv`: the AR6 licence restricts redistribution. Download `AR6_Scenarios_Database_R10_regions_v1.1.csv` and `AR6_Scenarios_Database_metadata_indicators_v1.1.xlsx` (IPCC AR6 Scenarios Database v1.1, https://doi.org/10.5281/zenodo.5886911, registration required) into `Data/raw/pathways/ar6_all/` and run `Rscript Code/00_prepare_ar6_extract.R`.
  - Four inputs over 20 MB: `python3 Code/00_download_inputs.py` fetches `GMST_response_1851-2022.csv`, `nc_lifetime_exposure_new_heatwavedarea.nc4` and `nc_cohort_sizes.nc4` from the cited Zenodo record (https://doi.org/10.5281/zenodo.14915596) and `EMISSIONS_ANNUAL_1830-2022.csv`, which that record lacks, from release v1.0.0 (https://github.com/setupelz/repl_2023_carbondebt/releases/tag/v1.0.0), and checks each against `Data/MANIFEST.md5` (about 2 minutes, Python standard library). The same script fetches the five inputs of the SI Appendix section 7 experiment into `Data/raw/removal_efficacy/` from C. Smith's `empirical-zec` repository at commit `ab10c88` (https://github.com/chrisroadmap/empirical-zec/tree/ab10c88be60994144d90b164b9e8f165e90a7dd2).
- **Not available:** the steps that built the current-policies and pledges scenarios and the heatwave exposure netCDFs (they enter as finished inputs). SI Figure S13, cited in SI section 7, does not exist in the SI.

## Requirements

- R 4.2.3. Restore the packages with `Rscript -e 'renv::restore()'` (`renv.lock`; `.Rprofile` activates the project library).
- Optional, to re-run the FaIR temperature notebooks and the SI section 7 experiment: Python 3.12 and the packages in `Code/requirements-fair.txt` (`uv venv --python 3.12 && uv pip install -r Code/requirements-fair.txt`), plus Jupyter. Without this step the scripts use the archived temperature files, and SI Figures S12 and S14 to S16 and Table S1 are not written.

## Run

From the repository root, after the AR6 download step:

```bash
python3 Code/00_download_inputs.py   # four large inputs and the SI section 7 inputs, checksum-checked
bash run_all.sh          # R scripts, as published and updated (about 25 minutes)
bash run_all.sh --si7    # also runs the SI section 7 FaIR experiment (FaIR environment)
bash run_all.sh --fair   # also re-runs the two FaIR notebooks and compares them with the archived temperatures (flags combine)
```

Files ending `_as_published` reproduce the published paper; files ending `_updated` apply the changes in `REPLICATION.md`. A figure or file with no suffix has one version only.

## Scripts and outputs

Figures are in `Manuscript/Figures/`, tables in `Manuscript/Tables/`, intermediate files in `Data/processed/`.

| Script | Outputs | Paper |
| --- | --- | --- |
| `Code/00_download_inputs.py` | Inputs over 20 MB and the SI section 7 inputs (`Data/raw/`) | Inputs |
| `Code/00_prepare_ar6_extract.R` | `Data/raw/pathways/ar6_all/ar6_all_co2ffi.csv`, `Data/raw/pathways/ar6_impren/emiss_ar6_impren.csv` | Input to 02, notebooks |
| `Code/00_run_fair_curpol_curpledge.ipynb`, `Code/00_run_fair_impren.ipynb` (with `--fair`) | `Data/processed/fair_rerun/curpol_curpledge/`, `Data/processed/fair_rerun/impren/` (temperatures and the notebooks' run files). The archived `Data/raw/pathways/scenarios/emiss_curpol_curpledge_temps.csv` and `Data/raw/pathways/ar6_impren/emiss_ar6_impren_temps.csv` stay unchanged and are the input to 04 | Re-run of the input to 04 |
| `Code/checks/check_fair_rerun.py` (with `--fair`) | Prints the largest temperature difference between each re-run file and its archived file | `REPLICATION.md`, FaIR temperatures |
| `Code/01_compute_regional_budgets.R` | `01_` to `05_*.csv`; `figS2a_regional_budgets_as_published.png`, `figS2b_regional_budgets_per_capita_as_published.png` | SI Figs. S2a, S2b |
| `Code/01a_make_figS1_gmt_response.R` | `figS1_gmt_response_by_gas.png` | SI Fig. S1 |
| `Code/02_compute_ar6_carbon_debt.R` | `06_` to `08_*.csv`; `fig2_net_zero_carbon_debt_as_published.svg`; `figS3_ar6_harmonisation.png`; `figS4a_carbon_debt_by_budget_as_published.png`, `figS4b_drawdown_vs_responsibility_as_published.png`, `figS4c_drawdown_by_timeframe_as_published.png`; `Data/processed/ar6_regional/ar6_drawdown_obligations_*_as_published.png` | Fig. 2; SI Figs. S3, S4a to S4c; the regional drawdown figures are not in the paper |
| `Code/03_assess_net_zero_targets.R` | `09_nztargetyears.csv`; `figS5_net_zero_target_coverage_as_published.png` | SI Fig. S5 |
| `Code/04_process_curpol_curpledge_paths.R` | `10_`, `11_*.csv`; `figS6_curpol_curpledge_harmonisation.png`, `figS7a_curpol_curpledge_regional_paths.png` | SI Figs. S6, S7a |
| `Code/05_compute_heatwave_exposure.R` | `12_r10_exp_heatwave_emf.csv`; `figS10a_heatwave_exposure_by_quantile_as_published.png`, `figS10b_heatwave_exposure_increase_as_published.png`, `figS11_heatwave_exposure_vs_impren_as_published.png` | SI Figs. S10a, S10b, S11 |
| `Code/06_assess_curpol_curpledge_debt.R` | `13_`, `14_*.csv`; `fig3_overshoot_responsibility_as_published.svg`, `fig4_heatwave_exposure_drawdown_as_published.svg`; `figS7b_remaining_budgets_curpol_curpledge_as_published.png`, `figS8a_overshoot_responsibility_over_time_as_published.png`, `figS8b_responsibility_curpol_vs_curpledge_as_published.png`, `figS9a_drawdown_obligations_total_as_published.png`, `figS9b_drawdown_obligations_per_capita_as_published.png` | Figs. 3, 4; SI Figs. S7b, S8a, S8b, S9a, S9b |
| `Code/01_compute_regional_budgets_updated.R` | `03_`, `04_`, `05_*_updated.csv`; `figS2a_*_updated.png`, `figS2b_*_updated.png` | Updated SI Figs. S2a, S2b |
| `Code/02_compute_ar6_carbon_debt_updated.R` | `08_*_updated.csv`; `fig2_*_updated.svg`; `figS4a_*`, `figS4b_*`, `figS4c_*_updated.png`; `Data/processed/ar6_regional/ar6_drawdown_obligations_*_updated.png` | Updated Fig. 2, SI Figs. S4a to S4c |
| `Code/03_assess_net_zero_targets_updated.R` | `09_nztargetyears_updated.csv`; `figS5_*_updated.png` | Updated SI Fig. S5 |
| `Code/05_compute_heatwave_exposure_updated.R` | `12_*_updated.csv`; `figS10a_*`, `figS10b_*`, `figS11_*_updated.png` | Updated SI Figs. S10, S11 |
| `Code/06_assess_curpol_curpledge_debt_updated.R` | `13_`, `14_*_updated.csv`; `fig3_*_updated.svg`, `fig4_*_updated.svg`; `figS7b_` to `figS9b_*_updated.png` | Updated Figs. 3, 4; SI Figs. S7b, S8a, S8b, S9a, S9b |
| `Code/07_run_removal_efficacy_si7.py` (with `--si7`) | `figS12_warming_at_net_zero.png`, `figS14_cooling_after_net_zero.png`, `figS15_tcre_up_tcre_down.png`, `figS16_zec_comparison.png`; `Manuscript/Tables/tableS1_removal_efficacy.csv` (Table S1 and every other number quoted in SI section 7, with the published value and a match flag) | SI section 7: Figs. S12, S14 to S16, Table S1. Adapted from `notebooks/gregory-tcre-zec.ipynb` in github.com/chrisroadmap/empirical-zec (C. Smith, MIT), commit `ab10c88` |

Figure 1 is a schematic and has no script.

`Code/checks/` holds the scripts that recompute the quoted numbers from `Data/processed/` (`check_quoted_numbers.R`, `check_harmonisation_share.R`, `check_pas_lac_debt.R`), a check of the 46 GtCO2 bunker deduction against SSP1-1.9 and SSP1-2.6 (`check_bunkers_ssp1_rcmip.py`, writes `Data/processed/checks/bunkers_ssp1_rcmip.csv`; downloads RCMIP v5.1.0, CC BY-SA 4.0), a comparison of the FaIR re-run with the archived temperature files (`check_fair_rerun.py`, run by `--fair`), a runner for one pipeline script (`run_one_script.R`), and diffs of each updated script against its published version (`diffs/`).

## Layout

| Path | Content |
| --- | --- |
| `run_all.sh` | Entry point: runs the scripts in order, as published and updated. |
| `Code/` | Pipeline scripts and notebooks (above); `checks/` (above); `explorer/` builds the explorer data. |
| `Data/raw/` | Inputs by source (`countrygroups/`, `equity_data/`, `fairparams/`, `impacts/`, `pathways/`, `removal_efficacy/`) and the explorer inputs (`explorer/`, with `allindicators.csv.gz` stored compressed; `build.py` reads it directly). |
| `Data/processed/` | Intermediate files written by the scripts (CSV not stored), described in `README.Rmd`; `ar6_regional/` holds the regional drawdown figures (stored); `unused/` holds outputs the paper does not use (not stored). |
| `Data/MANIFEST.md5`, `Data/README.md` | Checksums; sources and extracts. |
| `Manuscript/Figures/` | Main and SI figures (`fig2_` to `fig4_`, `figS1_` to `figS16_`). |
| `Manuscript/Tables/` | SI Table S1 and the SI section 7 numbers. |
| `site/` | The net-zero carbon debt explorer, a static page (`cd Code/explorer && uv run python build.py` writes `site/assets/data.json`). |

## Inputs

| File (under `Data/raw/`) | Source | Version or DOI | Licence | Ships |
| --- | --- | --- | --- | --- |
| `pathways/ar6_all/ar6_all_co2ffi.csv` | IPCC AR6 Scenarios Database, R10 CO2-FFI and population | v1.1, doi:10.5281/zenodo.5886911 | AR6 database licence; redistribution of substantial parts restricted | No (download) |
| `pathways/ar6_impren/*` | AR6 database, IMP-REN scenario (REMIND-MAgPIE 2.1-4.3, DeepElec_SSP2_ HighRE_Budg900); Luderer et al. (2022), doi:10.1038/s41560-021-00937-z | v1.1 | AR6 database licence | Yes (one scenario) |
| `pathways/scenarios/*` | Current-policies and pledges scenarios built by the authors (R. Lamboll) from UNEP Emissions Gap Report 2023 inputs, with the Emissions_Gap pipeline (github.com/rlamboll/Emissions_Gap) | 2024 | CC-BY-4.0 (agreed by the co-authors); credit Lamboll | Yes |
| `pathways/nz_targets/nztrackerdata_202403.xlsx` | Net Zero Tracker | March 2024 | Not stated | Yes |
| `pathways/nz_targets/cat_netzero_targets_egr2023_extract.csv` | Climate Action Tracker net-zero targets as used in the UNEP Emissions Gap Report 2023; four columns | 2023 | Not stated | Yes (extract) |
| `pathways/nz_targets/EMISSIONS_ANNUAL_1830-2022.csv`, `equity_data/GMST_response_*.csv` | Jones et al. (2023), national contributions to climate change | 2023 release | CC-BY-4.0 [unverified] | 1992-2022 file yes; the other two by download (size) |
| `equity_data/National_*_Carbon_Emissions_2023v1.0.xlsx` | Global Carbon Budget 2023 | v1.0 | CC-BY-4.0 [unverified] | Yes |
| `equity_data/API_NY.GDP.MKTP.*.csv` | World Bank World Development Indicators | 2023 download | CC-BY-4.0 [unverified] | Yes |
| `equity_data/population.csv` | Our World in Data, population (historical estimates) | 2023 download | CC-BY-4.0 [unverified] | Yes |
| `equity_data/SspDb_country_data_2013-06-12_IIASA-WiC-POP_SSP2_population.csv` | SSP Database, IIASA-WiC POP SSP2 population; KC and Lutz (2017), doi:10.1016/j.gloenvcha.2014.06.004 | v0.9 (2013-06-12) | SSP Database terms | Yes (extract) |
| `fairparams/*` | FaIR calibration (Smith et al.) | calibration 1.4.1 | CC-BY-4.0 [unverified] | Yes |
| `removal_efficacy/co2_emissions_c1.npy` | CO2 emissions 1995-2100 of the 97 AR6 C1 scenarios (infilled, AFOLU plus fossil), built by `notebooks/run-fair.ipynb` in github.com/chrisroadmap/empirical-zec | commit `ab10c88` (October 2024); AR6 Scenarios Database v1.1, doi:10.5281/zenodo.5886911 | Repository MIT; the data are AR6-derived (AR6 database licence) | No (download) |
| `removal_efficacy/historical_emissions.csv`, `removal_efficacy/calibrated_constrained_parameters_1.4.1.csv`, `removal_efficacy/species_configs_properties_1.4.1.csv`, `removal_efficacy/flat10_key-metrics_fair2.1.3_cal1.4.1.csv` | Same repository: 1750-1994 CO2 history, FaIR calibration 1.4.1 (841 members), flat10-MIP metrics for that ensemble | commit `ab10c88` | MIT (repository) [unverified for the calibration data] | No (download) |
| `impacts/nc_lifetime_exposure_new_heatwavedarea.nc4`, `impacts/nc_cohort_sizes.nc4` | Lifetime heatwave exposure and cohort sizes from ISIMIP2b, computed by the authors (L. Grant, W. Thiery) | 2024 | CC-BY-4.0 (agreed by the co-authors); credit Grant and Thiery | No (download, size) |
| `countrygroups/*`, `explorer/*` | Authors | | MIT (this archive) | Yes |

Licences marked [unverified] were not checked against the source's terms for this version.

## Licence

Code: MIT (`LICENSE`). Outputs and figures written by the code: CC-BY-4.0. Third-party inputs and extracts keep the licences of their sources (table above). Cite the paper for the method and results, and the Zenodo record for the archive (`CITATION.cff`).
