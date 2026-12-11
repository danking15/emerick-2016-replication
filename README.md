# Emerick et al. (2016, *AER*) — R Pipeline Sample

This repository is an R data-cleaning and econometric analysis sample built around the Year 1 and Year 2 farm and plot data from Emerick, de Janvry, Sadoulet, and Dar (2016), "Technological Innovations, Downside Risk, and the Modernization of Agriculture" (*American Economic Review*).

> **Scope note:** This is a reproducible R pipeline for selected Year 1 and Year 2 outcomes, not a full line-by-line verification of every published table, specification, or figure in the paper. Specifications are selected examples rather than necessarily identical to every published model, and raw `.dta` data files are not included in this repository.

## Folder Structure

- `00_master.R` — Master script that checks paths and runs the cleaning and analysis scripts in order inside isolated execution environments (`local = new.env(parent = globalenv())`).
- `scripts/01_clean_merge.R` — Loads the raw `.dta` files, cleans column names, aggregates Year 1 plots to the farm level, handles potential division-by-zero, non-positive log inputs, and missing fertilizer components, and saves `data/processed/emerick_analysis_data.rds`.
- `scripts/02_analysis.R` — Runs selected `fixest::feols()` treatment models with block fixed effects and village-clustered standard errors, calculates control-group means using each model's estimation sample, writes regression tables to `outputs/`, and makes a descriptive Year 2 Kharif fertilizer plot.
- `data/raw/` — Where the four raw `.dta` files go (`r_farmlevel_year1.dta`, `r_plotlevel_year1.dta`, `r_farmlevel_year2.dta`, `r_plotlevel_year2.dta`).
- `data/processed/` — Where `emerick_analysis_data.rds` is saved.
- `outputs/` — Where the exported regression tables (`.md`, `.html`) and descriptive figure (`.png`) are saved.

## How to Run

1. Put the four raw `.dta` files inside `data/raw/`.
2. Open the project in RStudio at the repository root.
3. Restart R and run `source("00_master.R")` from the Console.

## Packages Used

`here`, `haven`, `tidyverse`, `janitor`, `fixest`, `modelsummary`.