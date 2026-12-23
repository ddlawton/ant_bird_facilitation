# this script feeds the current supplementary figure 1 for initial plant conditions
# initial plant conditions
# No pre-treatment differences in response variables representing habitat structure 
# (A) plant cover, and (B) plant height in mowed and unmowed grasslands, as measured 
# in July 2015 prior to initiation of mowing and ant-mound vegetation removal treatments. 

library(dplyr)
library(ggplot2)
library(here)
library(patchwork)
library(ggpubr)
library(MetBrewer)

here::i_am('README.md')

plant_conditions <- readRDS(here('data/processed/july_2015_initial_plant_conditions.rds')) |>
    mutate(mowing = factor(mowing, levels=c('unmowed','mowed')))


# Initial plant cover

initial_plant_cover_mod <- glmmTMB(total_plant_cover_percent ~ mowing * ant_mound_vegetation + (1|block:time_period),data=plant_conditions)

# looks like the poisson distribution fits the data nicely
initial_plant_cover_mod_resid <- simulateResiduals(initial_plant_cover_mod)
plot(initial_plant_cover_mod_resid)

summary(initial_plant_cover_mod)

initial_plant_cover_emms <- emmeans(initial_plant_cover_mod, pairwise ~ mowing : ant_mound_vegetation,type='response')
initial_plant_cover_emms_dat <- multcomp::cld(initial_plant_cover_emms, Letters = letters, adjust = "tukey", decreasing = FALSE)

initial_plant_cover <- plant_conditions |>
  ggplot(aes(x= mowing,y = total_plant_cover_percent,color=ant_mound_vegetation)) +
  geom_jitter(position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0),pch=21,alpha=0.3) +
  geom_jitter(data = initial_plant_cover_emms_dat, aes(x = mowing,y = emmean,color=ant_mound_vegetation), 
              position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), size = 5)  +
#   removed because insigificant
#   geom_text(data = initial_plant_cover_emms_dat, aes(label = .group, y = 65 * 1.1,group = ant_mound_vegetation), 
#           vjust = -0.5, position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), color = 'black') +
  theme_pubr() +
  xlab('') +
  ylab('Total plant cover (%)') +
  scale_y_continuous(limits=c(0,100))






# Initial plant cover

initial_plant_height_mod <- glmmTMB(plant_height_cm ~ mowing * ant_mound_vegetation + (1|block:time_period),data=plant_conditions)

# looks like the poisson distribution fits the data nicely
initial_plant_height_mod_resid <- simulateResiduals(initial_plant_height_mod)
plot(initial_plant_height_mod_resid)

summary(initial_plant_height_mod)

initial_plant_height_emms <- emmeans(initial_plant_height_mod, pairwise ~ mowing : ant_mound_vegetation,type='response')
initial_plant_height_emms_dat <- multcomp::cld(initial_plant_height_emms, Letters = letters, adjust = "tukey", decreasing = FALSE)

initial_plant_height <- plant_conditions |>
  ggplot(aes(x= mowing,y = plant_height_cm,color=ant_mound_vegetation)) +
  geom_jitter(position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0),pch=21,alpha=0.3) +
  geom_jitter(data = initial_plant_height_emms_dat, aes(x = mowing,y = emmean,color=ant_mound_vegetation), 
              position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), size = 5)  +
#   removed because insigificant
#   geom_text(data = initial_plant_height_emms_dat, aes(label = .group, y = 65 * 1.1,group = ant_mound_vegetation), 
#           vjust = -0.5, position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), color = 'black') +
  theme_pubr() +
  xlab('') +
  ylab('Plant height (cm)') +
  scale_y_continuous(limits=c(0,60))



# final plot

(initial_plant_cover + initial_plant_height) +
    plot_annotation(tag_levels='A') +
    plot_layout(guides = "collect") & theme(legend.position = 'bottom') 



# this is older code that might be useful, but is no longer used

initial_plant_cover_mod <- glmmTMB(total_plant_cover_percent ~ mowing * ant_mound_vegetation + (1|block:time_period),data=plant_conditions)

# looks like the poisson distribution fits the data nicely
initial_plant_cover_mod_resid <- simulateResiduals(initial_plant_cover_mod)
plot(initial_plant_cover_mod_resid)

summary(initial_plant_cover_mod)

initial_plant_cover_emms <- emmeans(initial_plant_cover_mod, pairwise ~ mowing : ant_mound_vegetation,type='response')
initial_plant_cover_emms_dat <- multcomp::cld(initial_plant_cover_emms, Letters = letters, adjust = "tukey", decreasing = FALSE)

initial_plant_cover <- plant_conditions |>
  ggplot(aes(x= mowing,y = total_plant_cover_percent,color=ant_mound_vegetation)) +
  geom_jitter(position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0),pch=21,alpha=0.3) +
  geom_jitter(data = initial_plant_cover_emms_dat, aes(x = mowing,y = emmean,color=ant_mound_vegetation), 
              position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), size = 5)  +
#   removed because insigificant
#   geom_text(data = initial_plant_cover_emms_dat, aes(label = .group, y = 65 * 1.1,group = ant_mound_vegetation), 
#           vjust = -0.5, position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), color = 'black') +
  theme_pubr() +
  xlab('') +
  ylab('Total plant cover (%)') +
  scale_y_continuous(limits=c(0,100))












plant_cover <- plant_conditions |>
    ggplot(aes(x=mowing,y=total_plant_cover_percent,color = ant_mound_vegetation)) +
    geom_jitter(position=position_jitterdodge()) +
    theme_pubr() +
    xlab('') +
    ylab('plant cover (%)') +
    scale_color_manual(values=met.brewer("Troy", 2))

plant_height <- plant_conditions |>
    ggplot(aes(x=mowing,y=plant_height_cm,color = ant_mound_vegetation)) +
    geom_jitter(position=position_jitterdodge()) +
    theme_pubr()  +
    xlab('') +
    ylab('plant height (cm)')  +
    scale_color_manual(values=met.brewer("Troy", 2))


plant_cover + plant_height  + 
    plot_layout(guides = "collect") & theme(legend.position = 'bottom')
