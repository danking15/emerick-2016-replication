# Master execution script for the Emerick et al. (2016, AER) R pipeline
# Runs data cleaning/merging (01_clean_merge.R) followed by regression estimation,
# table export, and descriptive plotting (02_analysis.R) from the project root.

set.seed(20261125)

library(here)

project_root <- here()
message("Running pipeline from project root: ", project_root)

script_clean    <- here("scripts", "01_clean_merge.R")
script_analysis <- here("scripts", "02_analysis.R")

stopifnot(
  file.exists(script_clean),
  file.exists(script_analysis)
)

source(script_clean, local = new.env(parent = globalenv()))
source(script_analysis, local = new.env(parent = globalenv()))

message("Pipeline complete: 01_clean_merge.R and 02_analysis.R finished cleanly.")