# Data cleaning and merge script for Emerick et al. (2016, AER)
# Prepares the Year 1 and Year 2 farm/plot datasets used in Tables 2, 3, and 6
# and Figure 2, and saves them as a named list for downstream analysis scripts.

library(here)
library(haven)
library(tidyverse)

# 1. Load pre-processed replication .dta files and lowercase column names
# here() anchors paths to the RStudio project root; clean_names() avoids case typos.
farm_y1_raw <- read_dta(here("data", "raw", "r_farmlevel_year1.dta")) %>% janitor::clean_names()
plot_y1_raw <- read_dta(here("data", "raw", "r_plotlevel_year1.dta")) %>% janitor::clean_names()
farm_y2_raw <- read_dta(here("data", "raw", "r_farmlevel_year2.dta")) %>% janitor::clean_names()
plot_y2_raw <- read_dta(here("data", "raw", "r_plotlevel_year2.dta")) %>% janitor::clean_names()

# Check that raw row counts match the replication archive before transforming anything
stopifnot(
  nrow(farm_y1_raw) == 1248,
  nrow(plot_y1_raw) == 4227,
  nrow(farm_y2_raw) == 1248,
  nrow(plot_y2_raw) == 5080
)

# 2. Aggregate Year 1 plots to the farm level for Table 2 balance and Table 3A
# Verify farmer_id uniquely identifies each farm before joining
stopifnot(anyDuplicated(farm_y1_raw$farmer_id) == 0)

# In Table 2, low/med/high are unweighted plot shares across a farmer's plots,
# while wtflood_11 weights flood duration by each plot's share of total farm area.
plot_y1_collapsed <- plot_y1_raw %>%
  mutate(
    areaw_num    = as.numeric(areaw),
    durflood_num = as.numeric(durflood),
    typel_num    = as.numeric(typel)
  ) %>%
  group_by(farmer_id) %>%
  mutate(
    total_area = sum(areaw_num, na.rm = TRUE),
    # Avoid division by zero / Inf when total_area is 0 or missing
    weight     = if_else(!is.na(total_area) & total_area > 0, areaw_num / total_area, NA_real_),
    wtflood_11 = weight * durflood_num
  ) %>%
  summarise(
    # coalesce(..., 0) keeps NA == 1 from turning into NA in R; check against Stata if needed
    low        = mean(coalesce(as.numeric(typel_num == 1), 0)),
    med        = mean(coalesce(as.numeric(typel_num == 2), 0)),
    high       = mean(coalesce(as.numeric(typel_num == 3), 0)),
    # Keep NA if all plot flood durations for a farmer are missing
    wtflood_11 = if_else(all(is.na(wtflood_11)), NA_real_, sum(wtflood_11, na.rm = TRUE)),
    nplot      = n(),
    .groups    = "drop"
  )

stopifnot(anyDuplicated(plot_y1_collapsed$farmer_id) == 0)

# Check whether any Year 1 farms lack a match in the collapsed plot table
unmatched_y1 <- anti_join(farm_y1_raw, plot_y1_collapsed, by = "farmer_id")
if (nrow(unmatched_y1) > 0) {
  message("Note: ", nrow(unmatched_y1), " Year 1 farms have no matching rows in plot_y1_collapsed.")
}

# Strip Stata haven_labelled wrappers on numeric columns; convert Year 1 acres to hectares
farm_y1_clean <- farm_y1_raw %>%
  left_join(plot_y1_collapsed, by = "farmer_id") %>%
  mutate(
    across(where(haven::is.labelled), as.numeric),
    paddyarea_ha = paddyarea * 0.404686,
    logarea      = if_else(!is.na(paddyarea_ha) & paddyarea_ha > 0, log(paddyarea_ha), NA_real_),
    block_fe     = as.factor(block),
    village_id   = as.factor(village_id)
  )

bad_area_y1 <- sum(!is.na(farm_y1_clean$paddyarea_ha) & farm_y1_clean$paddyarea_ha <= 0)
if (bad_area_y1 > 0) {
  message("Note: ", bad_area_y1, " Year 1 farm rows have non-positive paddyarea_ha; logarea set to NA.")
}

# 3. Clean Year 1 plot-level data (Table 3A, Table 6 Col 1, Figure 2A)
plot_y1_clean <- plot_y1_raw %>%
  mutate(
    across(where(haven::is.labelled), as.numeric),
    # Preserve missing/blank rice variety as NA rather than coding non-Swarna as 0
    swarna     = if_else(is.na(ricevar) | ricevar == "", NA_real_, as.numeric(ricevar == "swarna")),
    block_fe   = as.factor(block),
    village_id = as.factor(village_id)
  )

# 4. Clean Year 2 farm-level data (Table 3B)
stopifnot(anyDuplicated(farm_y2_raw$farmer_id) == 0)

farm_y2_clean <- farm_y2_raw %>%
  mutate(
    across(where(haven::is.labelled), as.numeric),
    # paddyarea is already in hectares in r_farmlevel_year2.dta
    logpaddy   = if_else(!is.na(paddyarea) & paddyarea > 0, log(paddyarea), NA_real_),
    block_fe   = as.factor(block),
    village_id = as.factor(village_id)
  )

bad_area_y2_farm <- sum(!is.na(farm_y2_clean$paddyarea) & farm_y2_clean$paddyarea <= 0)
if (bad_area_y2_farm > 0) {
  message("Note: ", bad_area_y2_farm, " Year 2 farm rows have non-positive paddyarea; logpaddy set to NA.")
}

# 5. Clean Year 2 plot-level data (Table 3B, Table 6 Cols 2-5, Figure 2B)
plot_y2_clean <- plot_y2_raw %>%
  mutate(
    across(where(haven::is.labelled), as.numeric),
    # Keep all plots in the table and flag Kharif rice plots for downstream subsetting
    is_kharif_rice = !is.na(kharifcrop) & kharifcrop == 1,
    broadcast      = if_else(is.na(methodw), NA_real_, as.numeric(methodw %in% c(2, 3))),
    tv             = if_else(is.na(tvormv), NA_real_, as.numeric(tvormv == 1)),
    swarna         = if_else(is.na(ricevar) | ricevar == "", NA_real_, as.numeric(ricevar == "swarna")),
    fert_pa        = if_else(
      !is.na(paddyarea) & paddyarea > 0,
      (kg_dap + kg_potash + kg_urea + kg_gromor) / (1000 * paddyarea),
      NA_real_
    ),
    fpa2           = fert_pa^2,
    credituse      = as.numeric(!is.na(srceln_1)),
    block_fe       = as.factor(block),
    village_id     = as.factor(village_id)
  )

bad_area_y2_plot <- sum(!is.na(plot_y2_clean$paddyarea) & plot_y2_clean$paddyarea <= 0)
if (bad_area_y2_plot > 0) {
  message("Note: ", bad_area_y2_plot, " Year 2 plot rows have non-positive paddyarea; fert_pa set to NA.")
}

fert_cols <- c("kg_dap", "kg_potash", "kg_urea", "kg_gromor")
missing_fert_comp <- sum(!complete.cases(plot_y2_clean[fert_cols]))
if (missing_fert_comp > 0) {
  message(
    "Note: ", missing_fert_comp,
    " Year 2 plot rows have at least one missing fertilizer component (propagates to NA in fert_pa)."
  )
}

# 6. Final row-count check and save output bundle (expected by 02_analysis.R)
stopifnot(
  nrow(farm_y1_clean) == 1248,
  nrow(plot_y1_clean) == 4227,
  nrow(farm_y2_clean) == 1248,
  nrow(plot_y2_clean) == 5080
)

# Output contract: list with elements farm_y1, plot_y1, farm_y2, plot_y2
analysis_data <- list(
  farm_y1 = farm_y1_clean,
  plot_y1 = plot_y1_clean,
  farm_y2 = farm_y2_clean,
  plot_y2 = plot_y2_clean
)

saveRDS(analysis_data, here("data", "processed", "emerick_analysis_data.rds"))
message("Saved processed datasets to data/processed/emerick_analysis_data.rds")