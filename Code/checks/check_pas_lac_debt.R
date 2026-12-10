# Check: share of scenarios in debt and median debt for PAS and LAC by net-zero bin, both 08 versions (PP1990)
suppressMessages(library(dplyr))
for (v in c("", "_updated")) {
  d <- readr::read_csv(here::here("Data", "processed", paste0("08_r10_ar6_carbondebt_2100_gtco2ffi", v, ".csv")), show_col_types = FALSE)
  cat("==", ifelse(v == "", "as_published", "updated"), "\n")
  print(as.data.frame(d %>% filter(allocation == "PP1990", r10 %in% c("R10REST_ASIA", "R10LATIN_AM"), nzyearbin <= 2090) %>%
    group_by(r10, nzyearbin) %>% summarise(n = n(), share_debt = round(mean(rcb2100_terr_GtCO2FFI_cmltv < 0), 2),
                                           median = round(median(rcb2100_terr_GtCO2FFI_cmltv), 1), .groups = "drop")))
}
