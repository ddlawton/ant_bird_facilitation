# Soil moisture, available nutrients, and temperature.

source("src/utils/config.R")
source("src/utils/plot_utils.R")
source("src/utils/model_utils.R")
source("src/analyses/supplementary/shared_helpers.R")
source("src/analyses/supplementary/soil_properties.R")

soil_data <- readRDS("data/processed/plant_soil_predation.rds")
soil_conditions_results <- analyze_soil_properties(
  soil_data,
  c("soil_moisture_percent", "soil_available_n_mg_kg",
    "soil_available_p_mg_kg", "soil_temperature")
)
patchwork::wrap_plots(
  soil_conditions_results$panels,
  ncol = 3,
  guides = "collect"
) +
  patchwork::plot_annotation(tag_levels = "A") &
  ggplot2::theme(legend.position = "bottom")
