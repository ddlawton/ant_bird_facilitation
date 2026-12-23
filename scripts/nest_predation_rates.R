# Mowing and ant-mound vegetation effects on nest predation risk.

source("src/utils/config.R")
source("src/utils/plot_utils.R")
source("src/utils/model_utils.R")
source("src/analyses/nest_predation.R")

predation_data <- readRDS("data/processed/plant_soil_predation.rds")
predation_results <- analyze_nest_predation(predation_data)
predation_figure <- assemble_nest_predation_figure(predation_results$panels)

predation_figure
