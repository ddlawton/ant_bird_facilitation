# ========================
# Figure 4
# ========================

# These figures are for the panel with this description:
# Effects of two-year (2018-2019) mowing and ant-mound vegetation removal treatments
# on habitat structure on and off ant mounds in the field manipulative experiment. 

# here are the current issues:
# 1) the significance letters are not currently plotted they are off the axises. we need a smart 
#    way to handle this
# 2) axis labels need to be appropriately handled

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


plant_dat <- readRDS(here('data/processed/plant_soil_predation.rds')) |>
  dplyr::select(block,mowing,ant_mound_vegetation,ant_mound,total_cover_percent,plant_height_cm) |>
  mutate(mowing = factor(mowing,levels=c('unmowed','mowed')),
  ant_mound = factor(ant_mound,levels=c('on','off')))


## Overall

### plant height

overall_plant_height_mod <- glmmTMB(plant_height_cm ~ mowing + (1|block), 
  data=plant_dat,family='gaussian')

overall_plant_height_resid <- simulateResiduals(overall_plant_height_mod)
plot(overall_plant_height_resid)

summary(overall_plant_height_mod)

overall_plant_height_emms <- emmeans(overall_plant_height_mod, ~mowing,type='response')
overall_plant_height_emms_dat <- multcomp::cld(overall_plant_height_emms, Letters = letters, adjust = "tukey", decreasing = TRUE)



overall_plant_height <- plant_dat |>
  ggplot(aes(x= mowing,y = plant_height_cm)) +
  geom_jitter(width=0.2,height=0,pch=21,alpha=0.3) +
  geom_jitter(data = overall_plant_height_emms_dat, aes(x = mowing, y = emmean), 
              position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), size = 5)  +
  geom_text(data = overall_plant_height_emms_dat, aes(label = .group, y = 60 * 1.1), 
          vjust = -0.5, position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), color = 'black') +
  theme_pubr() +
  xlab('') +
  ylab('Plant height (cm)')  +
  scale_y_continuous(limits=c(0,69))



### total Total plant cover

overall_plant_cover_mod <- glmmTMB(total_cover_percent ~ mowing + (1|block), 
  data=plant_dat,family='gaussian')

overall_plant_cover_resid <- simulateResiduals(overall_plant_cover_mod)
plot(overall_plant_cover_resid)

summary(overall_plant_cover_mod)

overall_plant_cover_emms <- emmeans(overall_plant_cover_mod, ~mowing,type='response')
overall_plant_cover_emms_dat <- multcomp::cld(overall_plant_cover_emms, Letters = letters, adjust = "tukey", decreasing = TRUE)


overall_plant_cover <- plant_dat |>
  ggplot(aes(x= mowing,y = total_cover_percent)) +
  geom_jitter(width=0.2,height=0,pch=21,alpha=0.3) +
  geom_jitter(data = overall_plant_cover_emms_dat, aes(x = mowing, y = emmean), 
              position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), size = 5)  +
  geom_text(data = overall_plant_cover_emms_dat, aes(label = .group, y = 95 * 1.005), 
          vjust = -0.5, position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), color = 'black') +
  theme_pubr() +
  xlab('') +
  ylab('Total plant cover (%)')  +
  scale_y_continuous(limits=c(0,NA))


## Unmowed

unmowed_plant_dat <- plant_dat |>
    filter(mowing == 'unmowed')


### plant height
unmowed_plant_height_mod <- glmmTMB(plant_height_cm ~ ant_mound * ant_mound_vegetation + (1|block), 
  data=unmowed_plant_dat)

# looks like the poisson distribution fits the data nicely
unmowed_plant_height_mod_resid <- simulateResiduals(unmowed_plant_height_mod)
plot(unmowed_plant_height_mod_resid)

summary(unmowed_plant_height_mod)

unmowed_plant_height_emms <- emmeans(unmowed_plant_height_mod, pairwise ~ ant_mound : ant_mound_vegetation,type='response')
unmowed_plant_height_emms_dat <- multcomp::cld(unmowed_plant_height_emms, Letters = letters, adjust = "tukey", decreasing = FALSE)


unmowed_plant_height <- unmowed_plant_dat |>
  ggplot(aes(x= ant_mound,y = plant_height_cm,color=ant_mound_vegetation)) +
  geom_jitter(position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0),pch=21,alpha=0.3) +
  geom_jitter(data = unmowed_plant_height_emms_dat, aes(x = ant_mound,y = emmean,color=ant_mound_vegetation), 
              position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), size = 5)  +
  geom_text(data = unmowed_plant_height_emms_dat, aes(label = .group, y = 65 * 1.1,group = ant_mound_vegetation), 
          vjust = -0.5, position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), color = 'black') +
  theme_pubr() +
  xlab('') +
  ylab('Plant height (cm)') +
  ggtitle('unmowed')   +
  scale_y_continuous(limits=c(0,65))


### plant cover

unmowed_plant_cover_mod <- glmmTMB(total_cover_percent ~ ant_mound * ant_mound_vegetation + (1|block), 
  data=unmowed_plant_dat)

# looks like the poisson distribution fits the data nicely
unmowed_plant_cover_mod_resid <- simulateResiduals(unmowed_plant_cover_mod)
plot(unmowed_plant_cover_mod_resid)

summary(unmowed_plant_cover_mod)

unmowed_plant_cover_emms <- emmeans(unmowed_plant_cover_mod, pairwise ~ ant_mound : ant_mound_vegetation,type='response')
unmowed_plant_cover_emms_dat <- multcomp::cld(unmowed_plant_cover_emms, Letters = letters, adjust = "tukey", decreasing = TRUE)


unmowed_plant_cover <- unmowed_plant_dat |>
  ggplot(aes(x= ant_mound,y = total_cover_percent,color=ant_mound_vegetation)) +
  geom_jitter(position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0),pch=21,alpha=0.3) +
  geom_jitter(data = unmowed_plant_cover_emms_dat, aes(x = ant_mound,y = emmean,color=ant_mound_vegetation), 
              position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), size = 5)  +
  geom_text(data = unmowed_plant_cover_emms_dat, aes(label = .group, y = 95 * 1.005,group = ant_mound_vegetation), 
          vjust = -0.5, position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), color = 'black') +
  theme_pubr() +
  xlab('') +
  ylab('Total plant cover (%)') +
  ggtitle('unmowed') +
  scale_y_continuous(limits=c(0,100))



## mowed

mowed_plant_dat <- plant_dat |>
    filter(mowing == 'mowed')


### plant height
mowed_plant_height_mod <- glmmTMB(plant_height_cm ~ ant_mound * ant_mound_vegetation + (1|block), 
  data=mowed_plant_dat)

# looks like the poisson distribution fits the data nicely
mowed_plant_height_mod_resid <- simulateResiduals(mowed_plant_height_mod)
plot(mowed_plant_height_mod_resid)

summary(mowed_plant_height_mod)

mowed_plant_height_emms <- emmeans(mowed_plant_height_mod, pairwise ~ ant_mound : ant_mound_vegetation,type='response')
mowed_plant_height_emms_dat <- multcomp::cld(mowed_plant_height_emms, Letters = letters, adjust = "tukey", decreasing = TRUE)


mowed_plant_height <- mowed_plant_dat |>
  ggplot(aes(x= ant_mound,y = plant_height_cm,color=ant_mound_vegetation)) +
  geom_jitter(position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0),pch=21,alpha=0.3) +
  geom_jitter(data = mowed_plant_height_emms_dat, aes(x = ant_mound,y = emmean,color=ant_mound_vegetation), 
              position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), size = 5)  +
  geom_text(data = mowed_plant_height_emms_dat, aes(label = .group, y = 55 * 1.1,group = ant_mound_vegetation), 
          vjust = -0.5, position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), color = 'black') +
  theme_pubr() +
  xlab('') +
  ylab('Plant height (cm)') +
  ggtitle('mowed')   +
  scale_y_continuous(limits=c(0,65))


### plant cover

mowed_plant_cover_mod <- glmmTMB(total_cover_percent ~ ant_mound * ant_mound_vegetation + (1|block), 
  data=mowed_plant_dat)

# looks like the poisson distribution fits the data nicely
mowed_plant_cover_mod_resid <- simulateResiduals(mowed_plant_cover_mod)
plot(mowed_plant_cover_mod_resid)

summary(mowed_plant_cover_mod)

mowed_plant_cover_emms <- emmeans(mowed_plant_cover_mod, pairwise ~ ant_mound : ant_mound_vegetation,type='response')
mowed_plant_cover_emms_dat <- multcomp::cld(mowed_plant_cover_emms, Letters = letters, adjust = "tukey", decreasing = TRUE)


mowed_plant_cover <- mowed_plant_dat |>
  ggplot(aes(x= ant_mound,y = total_cover_percent,color=ant_mound_vegetation)) +
  geom_jitter(position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0),pch=21,alpha=0.3) +
  geom_jitter(data = mowed_plant_cover_emms_dat, aes(x = ant_mound,y = emmean,color=ant_mound_vegetation), 
              position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), size = 5)  +
  geom_text(data = mowed_plant_cover_emms_dat, aes(label = .group, y = 95 * 1.1,group = ant_mound_vegetation), 
          vjust = -0.5, position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), color = 'black') +
  theme_pubr() +
  xlab('') +
  ylab('Total plant cover (%)') +
  ggtitle('mowed')   +
  scale_y_continuous(limits=c(0,100))




# final plot

(overall_plant_height + unmowed_plant_height + mowed_plant_height) /
(overall_plant_cover + unmowed_plant_cover + mowed_plant_cover) +
    plot_annotation(tag_levels='A') +
    plot_layout(guides = "collect") & theme(legend.position = 'bottom') 








# Other code that is no longer used. likely not needed, but may by useful.

### Total plant cover (%)
unmowed_plant_cover_mod <- glmmTMB(total_cover_percent ~ ant_mound * ant_mound_vegetation + (1|block), 
  data=unmowed_plant_dat)

# looks like the poisson distribution fits the data nicely
unmowed_plant_cover_mod_resid <- simulateResiduals(unmowed_plant_cover_mod)
plot(unmowed_plant_cover_mod_resid)

summary(unmowed_plant_cover_mod)

unmowed_plant_cover_emms <- emmeans(unmowed_plant_cover_mod, pairwise ~ ant_mound : ant_mound_vegetation,type='response')
unmowed_plant_cover_emms_dat <- multcomp::cld(unmowed_plant_cover_emms, Letters = letters, adjust = "tukey", decreasing = TRUE)


unmowed_plant_cover <- unmowed_plant_dat |>
  ggplot(aes(x= ant_mound,y = total_cover_percent,color=ant_mound_vegetation)) +
  geom_jitter(position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0),pch=21,alpha=0.3) +
  geom_jitter(data = unmowed_plant_cover_emms_dat, aes(x = ant_mound,y = emmean,color=ant_mound_vegetation), 
              position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), size = 5)  +
  geom_text(data = unmowed_plant_cover_emms_dat, aes(label = .group, y = 65 * 1.1,group = ant_mound_vegetation), 
          vjust = -0.5, position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), color = 'black') +
  theme_pubr() +
  xlab('') +
  ylab('Total plant cover (%)') +
  ggtitle('unmowed')  



# overall 

plant_height <- plant_dat |>
    ggplot(aes(x=ant_mound,y= plant_height_cm)) +
    geom_jitter(width=0.2,height = 0) +
    theme_pubr() +
    xlab('') +
    ylab('plant height (cm)')

plant_cover <- plant_dat |>
    ggplot(aes(x=ant_mound,y= total_cover_percent)) +
    geom_jitter(width=0.2,height = 0) +
    theme_pubr() +
    xlab('') +
    ylab('Total plant cover (%)')

# broken into factors

factor_plot <- function(data,mowing,xvar,yvar,ylab) {
    plot_data = data |>
        filter(mowing == mowing)
    
    ggplot(data = plot_data,aes(x = .data[[xvar]], y= .data[[yvar]],color=ant_mound_vegetation)) +
    geom_jitter(position = position_jitterdodge()) +
    theme_pubr() +
    xlab('') +
    ylab(ylab)

} 

plant_height_mowed = factor_plot(
    plant_dat,
    mowing = 'mowed', 
    xvar='ant_mound',
    yvar='plant_height_cm',
    ylab = '') +
    ggtitle('mowed')

plant_height_unmowed = factor_plot(
    plant_dat,
    mowing = 'unmowed', 
    xvar='ant_mound',
    yvar='plant_height_cm',
    ylab = 'plant height (cm)')  +
    ggtitle('unmowed')

total_cover_mowed = factor_plot(
    plant_dat,
    mowing = 'mowed', 
    xvar='ant_mound',
    yvar='total_cover_percent',
    ylab = '')

total_cover_unmowed = factor_plot(
    plant_dat,
    mowing = 'unmowed', 
    xvar='ant_mound',
    yvar='total_cover_percent',
    ylab = 'Total plant cover (%)')


# combined plot

(plant_height + plant_cover) / 
(plant_height_unmowed + plant_height_mowed) / 
(total_cover_unmowed + total_cover_mowed) + 
    plot_layout(guides = "collect") & theme(legend.position = 'bottom')
