# Replication notes

Pelz, S., Ganti, G., Lamboll, R., Grant, L., Smith, C., Pachauri, S., Rogelj, J., Riahi, K., Thiery, W. and Gidden, M.J. (2025). Using net-zero carbon debt to track climate overshoot responsibility. *Proceedings of the National Academy of Sciences* 122(13), e2409316122. https://doi.org/10.1073/pnas.2409316122

The repository has been audited and updated since publication. The following minor changes were identified.

The replication archive cited in the paper (Zenodo, doi:10.5281/zenodo.14915596) and its later GitHub copy (github.com/setupelz/repl_2023_carbondebt, Zenodo doi:10.5281/zenodo.22686501) were re-run, and every figure and quoted number in the main text and SI Appendix was checked against the output. The published Figures 2, 3 and 4 and the quoted main-text numbers come from the cited archive.

Figure 2 and its SI companions leave out 2020 and 2021 emissions when they compute net-zero carbon debt. The total carbon budget adds all CO2 emissions for 2020 to 2022 (117 GtCO2) where the Methods describe CO2-FFI emissions (109 GtCO2). The heatwave exposure in Figure 4 averages two models' versions of the current-policies and pledges scenarios, while every other quantity in Figures 3 and 4 uses REMIND-MAgPIE only. Together they increase North America's and Eastern Asia's net-zero carbon debts (2050 group) by 11 and 25 GtCO2 and change one sentence on heatwave exposure in the Results.

`run_all.sh` produces both versions of each affected output: files without a suffix and files ending `_as_published` match the paper; files ending `_updated` apply all three changes (items 1 to 3).

## Changes to results

**1. Net-zero carbon debts in Figure 2, the Results text and SI Figures S4a to S4c leave out 2020 and 2021 emissions.** Each region's remaining budget is taken at the start of 2020 (its allocation minus its CO2-FFI emissions 1990 to 2019), but the emissions subtracted from it start in 2022. Every published debt is therefore smaller by the region's 2020 to 2021 emissions: North America 10.8, Europe 6.9, Asia-Pacific Developed 3.0, Eastern Europe and West-Central Asia 4.9, Eastern Asia 23.2, Middle East 4.1, South-East Asia and developing Pacific 4.0, Latin America and Caribbean 3.1, Sub-Saharan Africa 2.8, Southern Asia 5.8 GtCO2. Figures 3 and 4 subtract every year and are not affected.

**2. The total carbon budget uses all CO2 emissions for 2020 to 2022 instead of CO2-FFI.** The Methods build the budget from CO2-FFI emissions 1990 to 2022 plus the remaining carbon budget from 2023 (247 GtCO2, Lamboll et al. 2023). The code adds 117 GtCO2 for 2020 to 2022, the figure for all CO2 emissions; CO2-FFI emissions for those years in the Global Carbon Budget 2023 file used are 109.1 GtCO2. With CO2-FFI, the budget is 1,189.5 GtCO2 from 1990 (published 1,197.4) and 310.1 GtCO2 from 2020 (published 318.0). Every regional allocation shrinks by its share of the 7.9 GtCO2 difference, which moves Figure 2 debts by up to 1.6 GtCO2 and Figure 3 and 4 values by less than 1%.

Values with items 1 and 2 applied, median scenario of each net-zero timing group, equal cumulative per capita allocation from 1990:

| Location | Published | Items 1 and 2 applied |
| --- | --- | --- |
| Results, "net-zero carbon debt in the NAM and EAS regions reaches", 2050 net-zero group | NAM −201.4 GtCO2, EAS −101.2 GtCO2 | NAM −212.6 GtCO2, EAS −126.0 GtCO2 |
| SI section 4, drawdown completed by 2050, median scenario of the 2050 group, starting annual drawdown | NAM −7.4 GtCO2/yr, EAS −4.1 GtCO2/yr | NAM −7.8 GtCO2/yr, EAS −5.2 GtCO2/yr |
| Figure 2, 2050 group, other regions | EUR −79.5, APD −43.8, EEA −68.0, MEA −48.0, PAS 5.7, LAC 21.9, AFR 143.4, SAS 189.7 | EUR −87.0, APD −47.0, EEA −73.2, MEA −52.3, PAS 1.2, LAC 18.2, AFR 139.2, SAS 182.0 |
| Results and Figure 4, APD drawdown 2025 to 2100 | CurPledge −5.1, CurPol −7.3 tCO2 per person per year | CurPledge −5.1, CurPol −7.4 tCO2 per person per year |

No region's median changes sign in any net-zero timing group, so the three groups described in the Results (always in debt; in debt with later net-zero; in credit) are unchanged. The later-debtor shares of overshoot responsibility (3% under CurPledge in 2050, 40% under CurPol in 2100) are unchanged at the precision quoted.

**3. Heatwave exposure in Figure 4 and SI Figures S10 and S11 averages two models.** The archived script `05_heatwaveexposure.R` (here `Code/05_compute_heatwave_exposure.R`) keeps both the MESSAGEix-GLOBIOM and the REMIND-MAgPIE temperature paths of the current-policies and pledges scenarios and averages their exposure, then compares it with IMP-REN, a REMIND-MAgPIE scenario. The emissions, temperatures, debts and drawdown obligations in Figures 3 and 4 use REMIND-MAgPIE only (`Code/04_process_curpol_curpledge_paths.R`, "as this is the same as IMP-REN"), and the intended method is REMIND-MAgPIE throughout. Increase in lifetime extreme heatwave exposure relative to IMP-REN, median across GCM, run and temperature-response combinations:

| Location | Published | REMIND-MAgPIE only |
| --- | --- | --- |
| Results, APD, 2020 cohort, CurPledge | about 50% (49.9%), double that of the 1980 cohort (25.2%) | 35.4%, about 1.1 times that of the 1980 cohort (31.4%) |
| Results, APD, 2020 cohort, CurPol | about 220% (219%), over four times the 1980 cohort (52%) | 219%, about four times the 1980 cohort (53%) |
| Figure 4, 2020 cohort, CurPledge, other regions | NAM 39%, EUR 46%, EAS 53%, EEA 41%, SAS 32% | NAM 33%, EUR 35%, EAS 56%, EEA 32%, SAS 25% |
| Figure 4, all regions, 2020 cohort increase divided by 1980 cohort increase | CurPol 3.6 to 7.5; CurPledge 2.0 to 3.9 | CurPol 3.3 to 7.3; CurPledge 1.1 to 3.6 |

The CurPledge sentence about Asia-Pacific Developed ("double that of the 1980 cohort") does not hold for the REMIND-MAgPIE-only values. In every region the 2020 cohort still faces a larger increase than the 1980 cohort under both scenarios.

Files: `Data/processed/` files 03, 04, 05, 08, 09, 12, 13 and 14 ending `_updated.csv`; `Manuscript/Figures/fig2_net_zero_carbon_debt_updated.svg`, `fig3_overshoot_responsibility_updated.svg`, `fig4_heatwave_exposure_drawdown_updated.svg`; the SI figures ending `_updated.png` and `Data/processed/ar6_regional/ar6_drawdown_obligations_*_updated.png`. Scripts ending `_updated.R` differ from the published scripts only in the changes above and their file names (`Code/checks/diffs/`).

## Text and labels

- **Results, Figure 2 grouping:** "PAS and LAC ... only accrue net-zero carbon debt for net-zero CO2-FFI targets from 2050 onward". In the 2050 group, 15% of PAS scenarios (42% with items 1 and 2 applied) and no LAC scenario are in debt; the median scenario is in debt from the 2060 group for PAS and from the 2070 group for LAC, in both versions.
- **Results, Figure 3:** "GMT is expected to peak at approximately 1.8 °C ... by 2050". The CurPledge median is 1.81 °C in 2050 and keeps rising slowly to 1.85 °C in 2096; it plateaus rather than peaks in 2050.
- **Results:** the AR6 analysis is described as "focusing on scenarios where all regions achieve net-zero CO2-FFI by the end of the century". The code keeps every scenario with data for all ten regions (753 model-scenario pairs) and assigns each region to its own net-zero group; only 48 pairs have all ten regions at net zero by the 2090 group.
- **SI Figure S3 caption:** "432 scenarios were considered". No count in the archive gives 432 (428 distinct scenario names, 753 model-scenario pairs, 603 pairs with at least one region at net zero by 2090). The published Figure S3 also shows the 2100 and 2110 (no net zero) groups, which the archived code no longer plots; the counts in the other seven panels match.
- **Figure 3 and 4 captions and SI Figure S9a caption:** the total budget is described as CO2-FFI "between the years 1990 and 2023" plus the remaining carbon budget "from the year 2023". The Methods and the code use 1990 to 2022.
- **SI figure numbering:** the figure after "Figure S7a plots" is captioned "Figure S3a"; the S10 figure is captioned "Figure S4"; the S11 figure is captioned "SI Figure 5"; the text cites "SI Figure 13" and "SI Figure 14" for the same regression figure (captioned S14; there is no S13); "Figure 7b" refers to S7b; "CuPledge" in the S8b caption; the S12 caption names the y-axis quantity C_nz where the plotted quantity is T_nz; the S14 caption cites "eq. 1" for TCRE_up (equation 3); the flat10 text cites "eq. (2)" for equation 4.
- **SI section 4:** "(Figure 2b, main text)": the main-text Figure 2 has no panel b.

## Notes on method

- **Bunker emissions in the budget.** The code subtracts 46 GtCO2 of projected international bunker emissions for 2020 to 2050 (SSP1-1.9 and SSP1-2.6) from the total budget before allocation. The Methods state that bunker emissions are excluded from the national data (3% of CO2-FFI 1990 to 2022, confirmed from the Global Carbon Budget 2023 file) but do not describe this deduction. The 46 GtCO2 was provided by Zebedee Nicholls (personal communication); no public table gives it. The nearest public values are 29.2 GtCO2 (SSP1-1.9) and 49.9 GtCO2 (SSP1-2.6), mean 39.5, from the CMIP6 marker emissions in RCMIP v5.1.0 (`Code/checks/check_bunkers_ssp1_rcmip.py`).
- **FaIR temperatures.** Re-running the two FaIR notebooks (fair 2.2.0, calibration 1.4.1) gives temperatures up to 0.029 °C (median 0.003 °C) away from the archived files; `bash run_all.sh --fair` writes the re-run to `Data/processed/fair_rerun/` and `Code/checks/check_fair_rerun.py` prints the largest difference per file. The run is deterministic and gives the same result under package versions from February 2025 and current versions, so the difference comes from an earlier state of the notebook inputs, not from package versions. The headline values do not change: CurPol 2.97 °C (archived) and 2.98 °C (re-run) in 2100, CurPledge 1.85 °C peak in both. The archived temperature files are used for all outputs.
- **SI section 7** (FaIR experiments on removals versus emissions, Figures S12 and S14 to S16, Table S1) is regenerated by `Code/07_run_removal_efficacy_si7.py` (`bash run_all.sh --si7`), adapted from C. Smith's analysis (github.com/chrisroadmap/empirical-zec, commit ab10c88, MIT licence); `Code/00_download_inputs.py` downloads its inputs. All quoted numbers match: 94 scenarios, 841 members, ratio 1.05 [0.76 to 1.25]. Two Table S1 entries are truncated rather than rounded: the flat10-MIP 95th percentiles of TCRE (1.949, printed 1.94) and TCREdown (2.169, printed 2.16). The text cites a Figure S13 that the SI does not contain.
- **Upstream inputs.** The CurPol and CurPledge emissions and the lifetime heatwave exposure netCDFs enter the archive already built; the steps that made them (Methods, "We begin with estimates of GHG emissions to 2030 ..." and the exposure mapping) are not in the archive.

## Changes made to run the archive

- `geomtextpath` 0.1.3 does not draw SI Figure S4b ("Column `x_midpoint` doesn't exist"); 0.1.4 (June 2024) runs it.
- `stars::as.tbl_cube.stars()` needs the `cubelyr` package, which the scripts do not load.
- The cited deposit's `03_nztargetassessment.R` reads `2_iso3c_indicators.csv` and `4_iso3c_rcb19902020gtco2ffi.csv`; the files are named `02_` and `04_`.
- The cited deposit lacks two inputs the scripts read (`ar6_snapshot_1701264588.csv` and `EMISSIONS_ANNUAL_1830-2022.csv`); they are taken from the GitHub copy.
- File paths written `data/` are changed to `Data/`, which a case-sensitive file system needs.
- Third-party data are read from extracts (SSP2 population, the four net-zero target columns from the Emissions Gap Report 2023 table) or downloaded (AR6), as listed in `Data/README.md`; every output is identical to the run on the full files.
- R packages are pinned in `renv.lock` (R 4.2.3) and the FaIR environment in `Code/requirements-fair.txt` (Python 3.12, fair 2.2.0).
