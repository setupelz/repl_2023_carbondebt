# Check: Methods claim "difference in projected cumulative emissions is less than 2.5% in most regions"
# (CurPol/CurPledge harmonisation to 2022, converging 2030). Sources script 04, then compares 2023-2100 sums.
suppressMessages(source(here::here("Code", "04_process_curpol_curpledge_paths.R"), echo = FALSE))
x <- curpol_curpledge_r10_interp_scaled %>% filter(year >= 2023) %>% group_by(case, r10) %>%
  summarise(pct = 100 * (sum(path_scaled) / sum(path) - 1), .groups = "drop")
print(x %>% tidyr::pivot_wider(names_from = case, values_from = pct), width = 200)
cat("share of region-scenarios with |change| < 2.5%:", mean(abs(x$pct) < 2.5), "\n")
