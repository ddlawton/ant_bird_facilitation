# Initial plant conditions.

source("src/utils/config.R")
source("src/utils/plot_utils.R")
source("src/utils/model_utils.R")
source("src/analyses/supplementary/shared_helpers.R")
source("src/analyses/supplementary/initial_plant_conditions.R")

initial_conditions <- readRDS(
  "data/processed/july_2015_initial_plant_conditions.rds"
)
initial_plant_results <- analyze_initial_conditions(initial_conditions)
patchwork::wrap_plots(
  initial_plant_results$panels$cover,
  initial_plant_results$panels$height,
  ncol = 2,
  guides = "collect"
) +
  patchwork::plot_annotation(tag_levels = "A") &
  ggplot2::theme(legend.position = "bottom")
