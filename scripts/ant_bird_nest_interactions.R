# This script creates the figures for the first figure in the original manuscript
# entitled 'ombined effects of two-year (2018-2019) mowing and ant-mound vegetation 
# removal treatments on the abundance and distribution of A. zonorhyncha birds and 
# nests in the field manipulative experiment.'

# known issues:
# 1) plot 1C and 1D need their letters to be in the same ordering as plot 1A and 1B (e.g. A first than B, C, etc)
# 2) we need to collate the x axis labels. its redundant to have them on all the plots

library(dplyr)
library(ggplot2)
library(here)
library(patchwork)
library(ggpubr)
library(MetBrewer)

library(glmmTMB)
library(DHARMa)
library(emmeans)
library(multcomp)
library(multcompView)

here::i_am('README.md')

ants <- readRDS(here('data/processed/ant_bird_nest.rds')) |>
    mutate(time_period = factor(time_period))

ants |> names()

# Helper functions

run_glmm_analysis <- function(data, response_var, family_type = poisson()) {
  
  # Construct formula dynamically
  formula_str <- paste(response_var, "~ mowing * ant_mound_vegetation + (1|time_period)")
  formula_obj <- as.formula(formula_str)
  
  # Fit model using the passed family type
  mod <- glmmTMB(formula_obj, data = data, family = family_type)
  
  # Residuals
  mod_resid <- simulateResiduals(mod)
  plot(mod_resid)
  
  # Post-hoc
  emms <- emmeans(mod, pairwise ~ mowing : ant_mound_vegetation, type = "response")
  emms_dat <- multcomp::cld(emms$emmeans, Letters = letters, adjust = "tukey", decreasing = TRUE)
  
  return(list(model = mod, emms_data = emms_dat))
}

plot_results <- function(data, emms_data, response_var, y_label, y_max) {
  
  # Identify which of the possible emmeans columns exists in the data
  possible_cols <- c("rate", "response", "emmean")
  detected_col <- intersect(possible_cols, colnames(emms_data))
  
  if(length(detected_col) == 0) {
    stop("Could not find a valid estimate column (rate, response, or emmean) in emms_data")
  }
  
  # Rename the detected column to a standard name for plotting
  emms_data <- emms_data |> 
    dplyr::rename(y_value = !!sym(detected_col[1]))
  
  ggplot(data, aes(x = mowing, y = .data[[response_var]], color = ant_mound_vegetation)) +
    geom_jitter(position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), pch = 21)  +
    # Use the standardized 'y_value' column here
    geom_jitter(data = emms_data, aes(x = mowing, y = y_value, fill = ant_mound_vegetation), 
                position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), size = 5)  +
    geom_text(data = emms_data, aes(label = .group, y = y_max * 0.95, group = ant_mound_vegetation), 
              vjust = -0.5, position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), color = 'black') +
    theme_pubr() +
    xlab('') +
    ylab(y_label) +
    scale_color_manual(values = met.brewer("Troy", 2)) +
    scale_fill_manual(values = met.brewer("Troy", 2)) +
    ylim(0, y_max)
}




# Figure 1 data: Combined effects of two-year (2018-2019) mowing and ant-mound vegetation
# removal treatments on the abundance and distribution of A. zonorhyncha birds and nests in
# the field manipulative experiment.

bird_nest_abundance_dat <- ants |>
    dplyr::select(block,mowing,ant_mound_vegetation,time_period,bird_abundance_num_plot,bird_nest_num_plot,
        proportion_of_birds_on_ant_mound_percent,proportion_of_bird_nests_on_ant_mound_percent) |>
    mutate(mowing = factor(mowing,levels = c('unmowed','mowed')),
      ant_mound_vegetation = factor(ant_mound_vegetation,levels = c('intact','removed')),
      proportion_of_birds_on_ant_mound = proportion_of_birds_on_ant_mound_percent / 100 + 0.0001,
      proportion_of_bird_nests_on_ant_mound = proportion_of_bird_nests_on_ant_mound_percent / 100 + 0.0001)
 

### Figure 1a: Number of A. zonorhyncha bird individuals per plot;
fig1a_model <- run_glmm_analysis(bird_nest_abundance_dat, 'bird_abundance_num_plot', family_type = poisson())
#### Poisson glmm looks fine for this model
fig1a_mod_resid <- simulateResiduals(fig1a_model$model)
plot(fig1a_mod_resid)
#### significant interactions -- lets get posthoc
summary(fig1a_model$model)
#### Now plot the figure with emms
num_bird_per_plot_fig <- plot_results(bird_nest_abundance_dat, fig1a_model$emms_data, 'bird_abundance_num_plot', 'num birds / plot', 20)



### Figure 1b: number of active A. zonorhyncha nests per plot;
fig1b_model <- run_glmm_analysis(bird_nest_abundance_dat, 'bird_nest_num_plot', family_type = poisson())
#### Poisson glmm looks fine for this model
fig1b_mod_resid <- simulateResiduals(fig1b_mod)
plot(fig1b_mod_resid)
#### significant interactions -- lets get posthoc
summary(fig1b_model$model)
#### Now plot the figure with emms
num_nest_per_plot_fig <- plot_results(bird_nest_abundance_dat, fig1b_model$emms_data, 'bird_nest_num_plot', 'num nests / plot', 8)




### Figure 1c: percentage of A. zonorhyncha birds found on ant mounds 
fig1c_model <- run_glmm_analysis(bird_nest_abundance_dat, 'proportion_of_birds_on_ant_mound', family_type = gaussian())
#### Poisson glmm looks fine for this model
fig1c_mod_resid <- simulateResiduals(fig1c_mod$model)
plot(fig1c_mod_resid)
#### significant interactions -- lets get posthoc
summary(fig1c_model$model)

#### Now plot the figure with emms
percent_birds_on_ant_mounts_fig <- plot_results(
  bird_nest_abundance_dat, 
  fig1c_model$emms_data, 
  'proportion_of_birds_on_ant_mound', 
  'bird x ant mound proportion', 
  1
)




### Figure 1d: percentage of A. zonorhyncha nests found on ant mounds
fig1d_model <- run_glmm_analysis(bird_nest_abundance_dat, 'proportion_of_bird_nests_on_ant_mound', family_type = gaussian())

#### Poisson glmm looks fine for this model
fig1d_mod_resid <- simulateResiduals(fig1d_model$model)
plot(fig1d_mod_resid)

#### significant interactions -- lets get posthoc
summary(fig1d_model$model)

#### Now plot the figure with emms
percent_nest_on_ant_mounts_fig <- plot_results(bird_nest_abundance_dat, fig1d_model$emms_data, 'proportion_of_bird_nests_on_ant_mound', 'bird nest x ant mound proportion', 1)



(num_bird_per_plot_fig + num_nest_per_plot_fig) / (percent_birds_on_ant_mounts_fig + percent_nest_on_ant_mounts_fig ) + 
    plot_annotation(tag_levels='a')+
    plot_layout(guides = "collect") & theme(legend.position = 'bottom')




