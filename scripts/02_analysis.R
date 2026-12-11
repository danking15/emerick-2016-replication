# Regression, table, and figure script for Emerick et al. (2016, AER)
# Loads processed Year 1 and Year 2 farm/plot datasets from 01_clean_merge.R,
# estimates treatment specifications with block FE and village-clustered SEs,
# and exports regression tables and a descriptive figure to outputs/.

library(here)
library(tidyverse)
library(fixest)
library(modelsummary)

# 1. Load cleaned analysis datasets produced by 01_clean_merge.R
analysis_path <- here("data", "processed", "emerick_analysis_data.rds")
stopifnot(file.exists(analysis_path))

analysis_data <- readRDS(analysis_path)
stopifnot(all(c("farm_y1", "plot_y1", "farm_y2", "plot_y2") %in% names(analysis_data)))

farm_y1 <- analysis_data$farm_y1
plot_y1 <- analysis_data$plot_y1
farm_y2 <- analysis_data$farm_y2
plot_y2 <- analysis_data$plot_y2

# Confirm treatment indicator is strictly binary (0/1) across all four datasets
for (df_name in names(analysis_data)) {
  trt_vals <- na.omit(analysis_data[[df_name]]$gotminikit)
  stopifnot(all(trt_vals %in% c(0, 1)))
}

# Keep all rows in plot_y2; filter to Kharif rice plots for Year 2 Kharif outcomes
plot_y2_kharif <- plot_y2 %>%
  filter(is_kharif_rice)

outputs_dir <- here("outputs")
dir.create(outputs_dir, recursive = TRUE, showWarnings = FALSE)

# 2. Estimate selected treatment regressions (block FE, clustered by village_id)
# Verify exact controls, sample filters, and clustering against the replication .do file.
m_y1_area <- feols(
  paddyarea_ha ~ gotminikit | block_fe,
  data = farm_y1,
  cluster = ~village_id
)

m_y1_swarna <- feols(
  swarna ~ gotminikit | block_fe,
  data = plot_y1,
  cluster = ~village_id
)

m_y2_logpaddy <- feols(
  logpaddy ~ gotminikit | block_fe,
  data = farm_y2,
  cluster = ~village_id
)

m_y2_swarna <- feols(
  swarna ~ gotminikit | block_fe,
  data = plot_y2_kharif,
  cluster = ~village_id
)

m_y2_fert <- feols(
  fert_pa ~ gotminikit | block_fe,
  data = plot_y2_kharif,
  cluster = ~village_id
)

# 3. Export regression table with control group means via modelsummary
models_y1_y2 <- list(
  "Y1 Paddy Area (ha)" = m_y1_area,
  "Y1 Swarna Plot"     = m_y1_swarna,
  "Y2 Log Paddy Area"  = m_y2_logpaddy,
  "Y2 Swarna Plot"     = m_y2_swarna,
  "Y2 Fert / ha"       = m_y2_fert
)

# Helper: extract the exact rows used in estimation by fixest (including singleton FE drops)
# and compute the control-group (gotminikit == 0) mean of the outcome variable.
get_ctrl_mean <- function(model, source_df) {
  est_idx <- fixest::obs(model)
  y_name <- as.character(formula(model))[2]
  est_df <- source_df[est_idx, , drop = FALSE]
  mean(est_df[[y_name]][est_df$gotminikit == 0], na.rm = TRUE)
}

ctrl_means <- c(
  get_ctrl_mean(m_y1_area, farm_y1),
  get_ctrl_mean(m_y1_swarna, plot_y1),
  get_ctrl_mean(m_y2_logpaddy, farm_y2),
  get_ctrl_mean(m_y2_swarna, plot_y2_kharif),
  get_ctrl_mean(m_y2_fert, plot_y2_kharif)
)

extra_rows <- tibble::tribble(
  ~term,          ~m1,                            ~m2,                            ~m3,                            ~m4,                            ~m5,
  "Control Mean", sprintf("%.3f", ctrl_means[1]), sprintf("%.3f", ctrl_means[2]), sprintf("%.3f", ctrl_means[3]), sprintf("%.3f", ctrl_means[4]), sprintf("%.3f", ctrl_means[5]),
  "Block FE",     "Yes",                          "Yes",                          "Yes",                          "Yes",                          "Yes",
  "Cluster SE",   "Village",                      "Village",                      "Village",                      "Village",                      "Village"
)

table_notes <- paste(
  "Selected OLS specifications with block fixed effects; standard errors clustered by village_id.",
  "Control Mean is computed on each model's exact fixest estimation sample (gotminikit == 0)."
)

for (ext in c("md", "html")) {
  modelsummary(
    models_y1_y2,
    coef_map = c(gotminikit = "Minikit Treatment"),
    gof_map = c("nobs", "r2"),
    add_rows = extra_rows,
    stars = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
    notes = table_notes,
    output = file.path(outputs_dir, paste0("table_treatment_effects.", ext))
  )
}

# 4. Descriptive comparison: mean fertilizer intensity (+/- 1 unclustered SE) by group
# Descriptive summary only (not village-clustered inference); avoids boxplot compression on skewed inputs.
fert_summary <- plot_y2_kharif %>%
  filter(!is.na(gotminikit), !is.na(fert_pa), is.finite(fert_pa)) %>%
  mutate(group = if_else(gotminikit == 1, "Minikit (gotminikit = 1)", "Control (gotminikit = 0)")) %>%
  group_by(group) %>%
  summarise(
    n       = n(),
    mean_pa = mean(fert_pa),
    se_pa   = sd(fert_pa) / sqrt(n),
    .groups = "drop"
  ) %>%
  mutate(group_label = paste0(group, "\n(n = ", n, ")"))

fig_fert <- ggplot(fert_summary, aes(x = group_label, y = mean_pa, colour = group)) +
  geom_point(size = 3, show.legend = FALSE) +
  geom_errorbar(
    aes(ymin = mean_pa - se_pa, ymax = mean_pa + se_pa),
    width = 0.12,
    linewidth = 0.8,
    show.legend = FALSE
  ) +
  labs(
    title = "Year 2 Kharif Fertilizer Intensity by Treatment Group",
    subtitle = "Sample mean and +/- 1 unclustered standard error (descriptive; not village-clustered SE)",
    x = NULL,
    y = "Mean Fertilizer per Hectare (fert_pa)"
  ) +
  theme_minimal(base_size = 11)

ggsave(
  filename = file.path(outputs_dir, "fig_y2_fert_by_treatment.png"),
  plot = fig_fert,
  width = 7,
  height = 4.5,
  dpi = 300
)

message("Finished 02_analysis.R; tables and figure saved to outputs/.")