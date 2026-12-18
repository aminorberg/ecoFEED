rm(list = ls(all = TRUE)) ; gc()

# set the working directory (unless it already is set to the repository root)
# setwd("path/to/ecoFEED")

library(dplyr)
library(purrr)
library(tidyr)
library(stringr)
library(forcats)
library(readxl)

filePath1 <- "ecoFEED_data/data_current"
filePath2 <- "ecoFEED_mod_data/data_current"

filePath3 <- "ecoFEED_data/data_indicators"
filePath4 <- "ecoFEED_mod_data/data_indicators"

# path to the master data file
master_file_path <- file.path(filePath1, "Dataset_Livestock_Performance_Finland.xlsx")
