# Replication archive for: "Using net-zero carbon debt to track climate overshoot responsibility"

# Contact for clarifications: Setu Pelz (pelz@iiasa.ac.at)    

# Script contents: Pre-process AR6 scenarios database

# Reads: the AR6 Scenarios Database v1.1 files downloaded into Data/raw/pathways/ar6_all/ (README.md).
# Writes: Data/raw/pathways/ar6_all/ar6_all_co2ffi.csv, Data/raw/pathways/ar6_impren/emiss_ar6_impren.csv.
# Paper: inputs to 02 and the FaIR notebooks; no figure or table.

# LOAD PACKAGES ----------------------------------------------------------------

#install.packages("pacman")
library(pacman)

# processing
p_load(dplyr, tidyr, readr, readxl, writexl, purrr, ggplot2, forcats, stringr, 
       patchwork, ggrepel)

# misc
p_load(here, countrycode, zoo)

# options
options(scipen = 999)

# READ IN FULL AR6 R10 DATABASE ------------------------------------------------

# These files can be downloaded via https://zenodo.org/records/7197970
ar6_full <- read_csv(here("Data", "raw", "pathways", "ar6_all", "AR6_Scenarios_Database_R10_regions_v1.1.csv"))
ar6_indicators <- read_xlsx(here("Data", "raw", "pathways", "ar6_all", "AR6_Scenarios_Database_metadata_indicators_v1.1.xlsx"),
                            sheet = 2)

ar6_full <- ar6_full %>% 
  filter(Variable %in% c("Emissions|CO2|Energy and Industrial Processes",
                         "Population"))

ar6_indicators <- ar6_indicators %>% 
  select(Model, Scenario, Category)

# Write to file
ar6_full <- left_join(ar6_full, ar6_indicators) %>% 
  write_csv(here("Data", "raw", "pathways", "ar6_all", "ar6_all_co2ffi.csv"))

# READ IN FULL AR6 WORLD DATABASE ----------------------------------------------

# This can be downloaded via https://zenodo.org/records/7197970
ar6_world <- read_csv(here("Data", "raw", "pathways", "ar6_all", "AR6_Scenarios_Database_World_ALL_CLIMATE_v1.1.csv"))

ar6_impren <- ar6_world %>% 
  filter(Scenario == "DeepElec_SSP2_ HighRE_Budg900",
         grepl("Infilled", Variable))

# Write to file
ar6_impren %>% 
  write_csv(here("Data", "raw", "pathways", "ar6_impren", "emiss_ar6_impren.csv"))


