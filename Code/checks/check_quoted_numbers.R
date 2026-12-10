# Check: recompute the paper's quoted numbers from
# the regenerated processed outputs, using the same formulas as Code/02_compute_ar6_carbon_debt.R and Code/06_assess_curpol_curpledge_debt.R.
suppressPackageStartupMessages({library(dplyr); library(tidyr); library(readr); library(here)})
options(readr.show_col_types = FALSE, pillar.width = 200, width = 200)
rank_middle <- function(x) { x <- sort(x); if (!length(x)) return(NA); x[if (length(x) %% 2 == 1) (length(x) + 1) / 2 else length(x) / 2] }
r10lab <- c(R10NORTH_AM="NAM", R10EUROPE="EUR", R10PAC_OECD="APD", R10REF_ECON="EEA", `R10CHINA+`="EAS", R10MIDDLE_EAST="MEA", R10REST_ASIA="PAS", R10LATIN_AM="LAC", R10AFRICA="AFR", `R10INDIA+`="SAS")
ana <- read_csv(here("Data","processed","02_iso3c_indicators.csv")) %>% filter(iso3c != "ROW", year >= 1990) %>%
  select(-iso3c) %>% group_by(r10, year) %>% summarise(across(everything(), ~sum(.)), .groups = "drop_last") %>% arrange(year)

for (v08 in c("", "_updated")) {
cat("\n######## Fig 2 family, version:", ifelse(v08 == "", "as_published", "updated"), "\n")
cat("\n== Fig 2 / text: median (rank_middle) net-zero carbon debt by region and net-zero bin, PP1990\n")
cd <- read_csv(here("Data","processed",paste0("08_r10_ar6_carbondebt_2100_gtco2ffi", v08, ".csv")))
dd <- cd %>% group_by(r10, nzyearbin, allocation, ppp_pf) %>% mutate(n = n()) %>% ungroup() %>% filter(allocation == "PP1990", n > 1)
med <- dd %>% filter(nzyearbin > 2030, nzyearbin < 2100) %>% group_by(r10, nzyearbin) %>%
  summarise(rank_middle = rank_middle(rcb2100_terr_GtCO2FFI_cmltv), median = median(rcb2100_terr_GtCO2FFI_cmltv), n = n(), .groups = "drop") %>%
  mutate(r10 = r10lab[r10])
print(med %>% select(r10, nzyearbin, rank_middle) %>% mutate(rank_middle = round(rank_middle, 1)) %>% pivot_wider(names_from = nzyearbin, values_from = rank_middle))
print(med %>% filter(nzyearbin == 2050))
cat("\nScenarios in Fig 2 set (complete 10 regions, nz bin <= 2090):\n")
cm <- read_csv(here("Data","processed","07_r10_ar6_gtco2ffi_processed_scaled_cmltv.csv"))
ok <- cm %>% group_by(model, scen) %>% summarise(maxbin = max(nzyearbin), .groups = "drop")
cat("all model-scenarios:", nrow(ok), " with all regions nz bin <= 2090:", sum(ok$maxbin <= 2090), "\n")
cat("model-scenarios in Fig S3 data (any region outside 2100/2110 bins kept per region):",
    nrow(cm %>% filter(nzyearbin < 2100) %>% distinct(model, scen)), "\n")

cat("\n== SI S4c: annual drawdown 2025-2050 (GtCO2/yr) at the median 2050 and 2070 pathways, NAM and EAS\n")
pop <- ana %>% mutate(pc = cumsum(pop), rem2100 = pc[year == 2100] - pc[year == 2025], rem2050 = pc[year == 2050] - pc[year == 2025]) %>%
  filter(year == 2100) %>% select(r10, rem2100, rem2050)
s4c <- dd %>% filter(r10 %in% c("R10NORTH_AM","R10CHINA+"), nzyearbin %in% c(2050, 2070)) %>% group_by(r10, nzyearbin) %>%
  filter(rcb2100_terr_GtCO2FFI_cmltv == rank_middle(rcb2100_terr_GtCO2FFI_cmltv)) %>% left_join(pop, by = "r10") %>%
  left_join(ana %>% filter(year == 2025) %>% select(r10, pop2025 = pop), by = "r10") %>%
  mutate(dd2050_cap = rcb2100_terr_GtCO2FFI_cmltv * 1e9 / rem2050, dd2100_cap = rcb2100_terr_GtCO2FFI_cmltv * 1e9 / rem2100,
         dd2050_Gt_2025 = dd2050_cap * pop2025 / 1e9, dd2100_Gt_2025 = dd2100_cap * pop2025 / 1e9)
print(s4c %>% select(model, scen, r10, nzyearbin, rcb2100_terr_GtCO2FFI_cmltv, dd2050_Gt_2025, dd2100_Gt_2025))
cat("\nSign of region-bin medians (credit > 0):\n")
print(med %>% mutate(sign = ifelse(rank_middle > 0, "credit", "debt")) %>% select(r10, nzyearbin, sign) %>% pivot_wider(names_from = nzyearbin, values_from = sign))
}

cat("\n== Fig 3: population shares 2022, earlier vs later debtors\n")
early <- c("R10NORTH_AM","R10EUROPE","R10PAC_OECD","R10REF_ECON","R10CHINA+","R10MIDDLE_EAST")
p22 <- ana %>% filter(year == 2022) %>% ungroup() %>% mutate(g = ifelse(r10 %in% early, "earlier", "later")) %>% group_by(g) %>% summarise(pop = sum(pop)) %>% mutate(share = pop / sum(pop))
print(p22)

cat("\n== Fig 3a: GMT (FaIR) median peak and 2100\n")
tt <- read_csv(here("Data","processed","11_curpol_curpledge_impren_temp.csv"))
print(tt %>% filter(quantile == 0.5) %>% group_by(case) %>% summarise(peak = max(gmt), peakyear = year[which.max(gmt)], gmt2050 = gmt[year == 2050], gmt2100 = gmt[year == 2100], slope2090_2100 = gmt[year == 2100] - gmt[year == 2090]))

for (v06 in c("", "_updated")) {
cat("\n######## Figs 3b and 4 drawdowns, version:", ifelse(v06 == "", "as_published", "updated"), "\n")
cat("\n== Fig 3b: later-debtor share of overshoot responsibility (PP1990)\n")
ry <- read_csv(here("Data","processed",paste0("13_r10_curpol_curpledge_impren_rcbyear", v06, ".csv")))
sh <- ry %>% filter(allocation == "PP1990", case != "IMP-REN") %>% mutate(g = ifelse(r10 %in% early, "earlier", "later")) %>%
  group_by(case, year, g) %>% summarise(share = sum(scenexceedanceshareyear), .groups = "drop") %>% filter(g == "later", year %in% c(2030, 2040, 2050, 2060, 2080, 2100))
print(sh %>% pivot_wider(names_from = year, values_from = share))
cat("Global exceedance year (first year scenexceedanceyear > 0):\n")
print(ry %>% filter(allocation == "PP1990") %>% group_by(case) %>% summarise(first_exceed = min(year[scenexceedanceyear > 0])))

cat("\n== Fig 4 / text: per capita drawdown 2025-2100 (tCO2/cap/yr) and APD 2022 per capita CO2-FFI\n")
debt <- read_csv(here("Data","processed",paste0("14_r10_curpol_curpledge_impren_debt", v06, ".csv")))
print(debt %>% filter(allocation == "PP1990", case != "IMP-REN") %>% mutate(dd = ifelse(rcb2100 < 0, rcb2100 * 1e9 / pop_cmltv_rem_2025, 0), r10 = r10lab[r10]) %>%
  select(r10, case, rcb2100, dd) %>% pivot_wider(names_from = case, values_from = c(rcb2100, dd)))
cat("Debt accrual 2100 summed over regions in debt (GtCO2):\n")
print(debt %>% filter(allocation == "PP1990", case != "IMP-REN", rcb2100 < 0) %>% group_by(case) %>% summarise(total = sum(rcb2100)))
}
print(ana %>% filter(year == 2022) %>% transmute(r10 = r10lab[r10], tco2cap_2022 = terr_GtCO2FFI * 1e9 / pop))

for (v in c("", "_updated")) {
  f <- here("Data","processed", paste0("12_r10_exp_heatwave_emf", v, ".csv"))
  if (!file.exists(f)) next
  cat("\n== Fig 4 heatwave EMF - 1 (", ifelse(v == "", "as_published", "updated"), "): cohorts 1980 and 2020, median [33-66]\n")
  e <- read_csv(f) %>% filter(birth_year %in% c(1960, 1980, 2020)) %>% mutate(r10 = r10lab[r10],
       val = sprintf("%.0f%% [%.0f-%.0f]", 100 * (emf_impren_0.5 - 1), 100 * (emf_impren_0.33 - 1), 100 * (emf_impren_0.66 - 1)))
  print(e %>% select(r10, case, birth_year, val) %>% pivot_wider(names_from = birth_year, values_from = val) %>% arrange(case, r10), n = 30)
  print(e %>% select(r10, case, birth_year, emf_impren_0.5) %>% pivot_wider(names_from = birth_year, values_from = emf_impren_0.5) %>%
          mutate(ratio_2020_1980 = (`2020` - 1) / (`1980` - 1)) %>% select(r10, case, ratio_2020_1980) %>% pivot_wider(names_from = case, values_from = ratio_2020_1980))
}
