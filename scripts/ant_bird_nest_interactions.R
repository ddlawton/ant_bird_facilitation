# Mowing and ant-mound vegetation effects on bird and nest abundance
# and on-mound distribution.

source("src/utils/config.R")
source("src/utils/plot_utils.R")
source("src/utils/model_utils.R")
source("src/analyses/bird_nest_interactions.R")

ants <- readRDS("data/processed/ant_bird_nest.rds")
bird_nest_results <- analyze_bird_nest_interactions(ants)
bird_nest_figure <- assemble_bird_nest_figure(bird_nest_results$panels)

bird_nest_figure
