# Ant-mound abundance.

source("src/utils/config.R")
source("src/utils/plot_utils.R")
source("src/utils/model_utils.R")
source("src/analyses/supplementary/ant_mound_abundance.R")

ants <- readRDS("data/processed/ant_bird_nest.rds") |>
  dplyr::mutate(time_period = factor(time_period))
ant_mound_results <- analyze_ant_mound_abundance(ants)
ant_mound_results$panel
