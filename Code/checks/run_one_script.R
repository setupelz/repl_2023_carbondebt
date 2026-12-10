# Runs one pipeline script inside the project renv (not part of either deposit).
# Usage: Rscript Code/checks/run_one_script.R Code/02_compute_ar6_carbon_debt.R
# Sources one pipeline script from the project root inside the project renv,
# prints timing and package versions.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(grepl("renv", .libPaths()[1]))  # project library active
cat("R:", R.version.string, "\n")
cat("script:", args[1], "\n")
t0 <- Sys.time()
source(args[1], echo = FALSE)
cat("elapsed:", format(Sys.time() - t0), "\n")
pk <- c("dplyr", "tidyr", "readr", "ggplot2", "ggridges", "geomtextpath", "patchwork",
        "stars", "sf", "ncmeta", "Hmisc", "countrycode", "zoo", "here")
print(sapply(pk, function(p) as.character(packageVersion(p))))
