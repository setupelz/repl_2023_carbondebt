# Data

`raw/` holds the inputs by source, including the explorer inputs; `processed/` holds the
intermediate files the scripts write. `MANIFEST.md5` lists checksums of the large inputs
that `../Code/00_download_inputs.py` fetches, the extracts, the AR6 file produced by the
download step, and every file that `../run_all.sh` writes to `processed/` (these are not
stored); check with `md5sum -c Data/MANIFEST.md5` from the repository root. Figures and
tables are in `../Manuscript/`.

| Folder | Content | Source |
| --- | --- | --- |
| `raw/countrygroups/` | ISO3 to region mapping (IAMC R10 and analysis groups). | Own compilation. |
| `raw/equity_data/` | Population (`population.csv`), GDP at market and PPP rates (World Bank WDI, `API_NY.GDP.MKTP.*`), national fossil and land-use CO2 (Global Carbon Budget 2023, `National_*_Carbon_Emissions_2023v1.0.xlsx`), SSP2 population by country (extract of the SSP Database v0.9, see below), and the GMST response fields (`GMST_response_*.csv`). | World Bank, Global Carbon Project, IIASA SSP database, own FaIR runs. |
| `raw/fairparams/` | FaIR v2.2 calibrated constrained parameter sets (calibration 1.4.1), species configurations, solar and volcanic forcing, and the 1750-2022 scaled emissions. | FaIR calibration data (Smith et al.), as used by the `00_run_fair_*` notebooks. |
| `raw/impacts/` | Lifetime heatwave exposure and cohort-size netCDFs (both downloaded by `../Code/00_download_inputs.py`). | Grant, Thiery et al., lifetime exposure framework. |
| `raw/pathways/` | AR6 scenario database extracts (`ar6_all/`, `ar6_impren/`), NDC and LTS pathway inputs and net-zero target data (`nz_targets/`), and the assessed scenario set (`scenarios/`). | IPCC AR6 WGIII scenario database (IIASA), Net Zero Tracker, own processing. |
| `raw/explorer/` | The three inputs of the net-zero carbon debt explorer (R10 population, GDP and CO2 panel; R10 historical fossil CO2; REMIND-MAgPIE R10 pathways for current policies and pledges) and `rcbs.yaml`, a pinned copy of the remaining carbon budgets in the `fair-shares` library (Lamboll et al. 2023). | Explorer build, `../Code/explorer/build.py`. |
| `raw/removal_efficacy/` | Inputs of the SI section 7 FaIR experiment (C1 CO2 emissions, 1750-1994 CO2 history, FaIR calibration 1.4.1, flat10-MIP metrics). Not stored; `../Code/00_download_inputs.py` fetches them from github.com/chrisroadmap/empirical-zec at commit `ab10c88`. | C. Smith, `empirical-zec` (MIT); the emissions are derived from the AR6 Scenarios Database. |
| `processed/` | Intermediate files of the numbered scripts in `../Code/`, described in `README.Rmd`. Not stored; `../run_all.sh` writes them. `processed/checks/` holds the output of `../Code/checks/check_bunkers_ssp1_rcmip.py`. | This archive. |

## Third-party extracts and download steps

Data whose licence restricts redistribution are not shipped in full. The archive holds
the extract the scripts read, with its source, or a download step.

| File the scripts read | Shipped | Source and how to obtain it |
| --- | --- | --- |
| `raw/pathways/ar6_all/ar6_all_co2ffi.csv` (R10 `Emissions|CO2|Energy and Industrial Processes` and `Population`, all AR6 scenarios, with `Category`) | No | IPCC AR6 Scenarios Database v1.1, Byers et al. (2022), doi:10.5281/zenodo.5886911, hosted by IIASA. Download `AR6_Scenarios_Database_R10_regions_v1.1.csv` and `AR6_Scenarios_Database_metadata_indicators_v1.1.xlsx` (registration required) into `raw/pathways/ar6_all/` and run `../Code/00_prepare_ar6_extract.R`. Expected md5 of the result is in `MANIFEST.md5`. The public Scenario Explorer API (`pyam.read_iiasa("ar6-public")`) returned 675 fewer categorised R10 series than the v1.1 file on 2026-12-09 and does not reproduce it. |
| `raw/pathways/ar6_impren/ar6_snapshot_1701264588.csv`, `emiss_ar6_impren.csv` | Yes (one scenario, IMP-REN) | Same database; R10 and World series for `REMIND-MAgPIE 2.1-4.3 / DeepElec_SSP2_ HighRE_Budg900`. Cite Byers et al. (2022) and Luderer et al. (2022), doi:10.1038/s41560-021-00937-z. |
| `processed/06_r10_ar6_gtco2ffi_processed_scaled.csv` (118 MB) | No | Written by `../Code/02_compute_ar6_carbon_debt.R` from the AR6 extract above. |
| `raw/equity_data/SspDb_country_data_2013-06-12_IIASA-WiC-POP_SSP2_population.csv` | Yes (extract) | SSP Database v0.9 (2013-06-12), IIASA: the 193 rows with `MODEL == "IIASA-WiC POP"`, `SCENARIO == "SSP2_v9_130115"`, `VARIABLE == "Population"`, copied unchanged from `SspDb_country_data_2013-06-12.csv`. KC and Lutz (2017), doi:10.1016/j.gloenvcha.2014.06.004. |
| `raw/pathways/nz_targets/cat_netzero_targets_egr2023_extract.csv` | Yes (extract) | Net-zero target scope, legal status and year for 35 countries, as used in the UNEP Emissions Gap Report 2023 (Climate Action Tracker assessment). The four columns read by `../Code/03_assess_net_zero_targets.R`; the source workbook is not shipped. |
| `raw/equity_data/population.csv` | Yes | Our World in Data, population (historical estimates). |

The total carbon budget in `../Code/01_compute_regional_budgets.R` subtracts 46 GtCO2 of
international bunker emissions for 2020-2050 under SSP1-1.9 and SSP1-2.6. The value is
entered in the script. It was provided by Zebedee Nicholls (personal communication) from
SSP1-1.9 and SSP1-2.6; no public table gives 46. The nearest public values for the same
quantity:

- SSP1-1.9 and SSP1-2.6 marker scenarios (IMAGE; CMIP6 aviation plus international
  shipping CO2 in RCMIP v5.1.0, doi:10.5281/zenodo.4589756), 2020-2050: 29.2 and
  49.9 GtCO2, mean 39.5 (`../Code/checks/check_bunkers_ssp1_rcmip.py`, `processed/checks/bunkers_ssp1_rcmip.csv`).
- The IPCC AR6 C1 median, which the companion paper (Pelz et al. 2025, ERL 20, 024012)
  names as the source: only 7 of the 97 C1 scenarios report world aviation and
  maritime CO2; their 2020-2050 median is 42.9 GtCO2 (all aviation) or 31.9 (60% of
  aviation counted as international), in both the public database and the full v1.1
  World file (script `Code/checks/ar6_c1_bunkers.py` in the companion archive,
  https://github.com/setupelz/repl_2024_entrypoints).

Third-party inputs keep the licence of their source. Code is under the MIT
licence; outputs and figures written by the code are under CC-BY-4.0.
