# Mowing and ant-mound vegetation effects on habitat structure.

source("src/utils/config.R")
source("src/utils/plot_utils.R")
source("src/utils/model_utils.R")
source("src/analyses/habitat_structure.R")

plant_data <- readRDS("data/processed/plant_soil_predation.rds")
habitat_results <- analyze_habitat_structure(plant_data)
habitat_figure <- assemble_habitat_structure_figure(habitat_results$panels)

habitat_figure
