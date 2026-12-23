# ========================
# Figure 3
# Effects of two-year (2018-2019) mowing and ant-mound vegetation removal
# treatments on nest predation risk of A. zonorhyncha on and off ant mounds in the field
# manipulative experiment.
# ========================

# notes for improvements:
# 1) the top graph needs to be placed in the middle of the sqaure figure. Right now there is a plot_spacer() which should be
#    replaced
# 2) x axis labels need to be added in a sensible way
# 3) y axis breaks need to be whole numbers and sensibl
# 4) like other figures, we need to standardize the colors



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


predation_dat <- readRDS(here('data/processed/plant_soil_predation.rds')) |>
  dplyr::select(block,mowing,ant_mound_vegetation,ant_mound,predated_nests,predation_rate_percent) |>
  mutate(mowing = factor(mowing,levels=c('unmowed','mowed')),
    ant_mound = factor(ant_mound,levels=c('on','off')),
    total_nests=10)


# Six blocks where bird nests were placed
# each block has a mowed and unmowed section
# each mowed section had two ant mounds types where vegetation was mowed or not
# each bird nest on mound had a paired off mound pair
# the question: is birds nesting on ant mounds impacted by mowing

### Analysis one: does mowing overall impact number of predated nests accounting for the block design
overall_mod <- glmmTMB(predated_nests ~ mowing + (1|block), 
  data=predation_dat,family='poisson')

# looks like the poisson distribution fits the data nicely
resid <- simulateResiduals(overall_mod)
plot(resid)

summary(overall_mod)

overalL_emms <- emmeans(overall_mod, ~mowing,type='response')
overall_emms_dat <- multcomp::cld(overalL_emms, Letters = letters, adjust = "tukey", decreasing = FALSE)



overall_predation_rate <- predation_dat |>
  ggplot(aes(x= mowing,y = predated_nests)) +
  geom_jitter(width=0.2,height=0,pch=21,alpha=0.3) +
  geom_jitter(data = overall_emms_dat, aes(x = mowing, y = rate), 
              position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), size = 5)  +
  geom_text(data = overall_emms_dat, aes(label = .group, y = 10 * 1.1), 
          vjust = -0.5, position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), color = 'black') +
  theme_pubr() +
  xlab('') +
  ylab('Number of predated nests')  +
  ylim(0,12)


### Analysis two: In unmowed plots, how does ant mound placement and vegetation influence predated rate

unmowed_dat <- predation_dat |>
  filter(mowing == 'unmowed')

unmowed_mod <- glmmTMB(predated_nests ~ ant_mound * ant_mound_vegetation + (1|block), 
  data=unmowed_dat,family='tweedie')

# looks like the poisson distribution fits the data nicely
unmowed_mod_resid <- simulateResiduals(unmowed_mod)
plot(unmowed_mod_resid)

summary(unmowed_mod)

unmowed_emms <- emmeans(unmowed_mod, pairwise ~ ant_mound : ant_mound_vegetation,type='response')
unmowed_emms_dat <- multcomp::cld(unmowed_emms, Letters = letters, adjust = "tukey", decreasing = FALSE)

unmowed_predation_rate <- unmowed_dat |>
  ggplot(aes(x= ant_mound,y = predated_nests,color=ant_mound_vegetation)) +
  geom_jitter(position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0),pch=21,alpha=0.3) +
  geom_jitter(data = unmowed_emms_dat, aes(x = ant_mound,y = response,color=ant_mound_vegetation), 
              position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), size = 5)  +
  # removing because it is insigificant
  # geom_text(data = unmowed_emms_dat, aes(label = .group, y = 10 * 1.1,group = ant_mound_vegetation), 
  #         vjust = -0.5, position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), color = 'black') +
  theme_pubr() +
  xlab('') +
  ylab('nest predation rate') +
  ggtitle('unmowed')  +
  ylim(0,12)



### Analysis three: In mowed plots, how does ant mound placement and vegetation influence predated rate

mowed_dat <- predation_dat |>
  filter(mowing == 'mowed')

mowed_mod <- glmmTMB(predated_nests ~ ant_mound * ant_mound_vegetation + (1|block), 
  data=mowed_dat,family='tweedie')

# looks like the poisson distribution fits the data nicely
mowed_mod_resid <- simulateResiduals(unmowed_mod)
plot(mowed_mod_resid)

summary(mowed_mod)


mowed_emms <- emmeans(mowed_mod, pairwise ~ ant_mound : ant_mound_vegetation,type='response')
mowed_emms_dat <- multcomp::cld(mowed_emms, Letters = letters, adjust = "tukey", decreasing = FALSE)



mowed_predation_rate <- mowed_dat |>
  ggplot(aes(x= ant_mound,y = predated_nests,color=ant_mound_vegetation)) +
  geom_jitter(position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0),pch=21,alpha=0.3) +
  geom_jitter(data = mowed_emms_dat, aes(x = ant_mound,y = response,color=ant_mound_vegetation), 
              position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), size = 5)  +
  geom_text(data = mowed_emms_dat, aes(label = .group, y = 10 * 1.1,group = ant_mound_vegetation), 
          vjust = -0.5, position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), color = 'black') +
  theme_pubr() +
  xlab('') +
  ylab('nest predation rate') +
  ggtitle('mowed') +
  ylim(0,12)



(overall_predation_rate + plot_spacer()) / (unmowed_predation_rate + mowed_predation_rate) +
    plot_annotation(tag_levels='A') +
    plot_layout(guides = "collect") & theme(legend.position = 'bottom') 



# the code below this may be useful, but likely not. it is abandoned



# There is a significant impact of predated nests with ant_mount, vegetaion removal was not significant. There wasnt
# a signficant interactive effect

ggplot(predation_dat) +
  geom_jitter(aes(
    x=ant_mound_vegetation,
    y=predated_nests),
    width = 0.2) +
    theme_pubr() +
    xlab('') +
    ylab('Predated rate') 

ggplot(predation_dat) +
  geom_jitter(aes(
    x=ant_mound,
    y=predated_nests),
    width = 0.2) +
    theme_pubr() +
    xlab('') +
    ylab('Predated rate') 


ggplot(predation_dat) +
  geom_jitter(aes(
    x=ant_mound,
    y=predated_nests),
    width = 0.2) +
    theme_pubr() +
    xlab('') +
    ylab('Predated rate') 

ggplot(predation_dat) +
  geom_jitter(aes(
    x=block,
    y=predated_nests),
    position = position_jitterdodge()) +
    theme_pubr() +
    xlab('') +
    ylab('Predated rate') 


# Analysis 2: preadtion rate (%)



# used a gaussian 2 factor GLMM to see the impacts vegation mowing and ant_mount of predation
rate_mod <- glmmTMB(predation_rate_percent ~ ant_mound_vegetation + ant_mound + ant_mound_vegetation:ant_mound + (1|block), 
  data=predation_dat,family='gaussian')

# looks like the poisson distribution fits the data nicely
resid <- simulateResiduals(rate_mod)
plot(resid)

summary(rate_mod)

# predation rate data has the same results as the predated count which makes sense. Its two ways to cut the same data.


ggplot(predation_dat) +
  geom_jitter(aes(
    x=ant_mound_vegetation,
    y=predation_rate_percent),
    width = 0.2) +
    theme_pubr() +
    xlab('') +
    ylab('Predated rate') 

ggplot(predation_dat) +
  geom_jitter(aes(
    x=ant_mound,
    y=predation_rate_percent),
    width = 0.2) +
    theme_pubr() +
    xlab('') +
    ylab('Predated rate') 


ggplot(predation_dat) +
  geom_jitter(aes(
    x=ant_mound,
    y=predation_rate_percent),
    width = 0.2) +
    theme_pubr() +
    xlab('') +
    ylab('Predated rate') 

ggplot(predation_dat) +
  geom_jitter(aes(
    x=block,
    y=predation_rate_percent),
    position = position_jitterdodge()) +
    theme_pubr() +
    xlab('') +
    ylab('Predated rate') 

# Final graph

overall_predation <- predation_dat |>
  ggplot(aes(x= ant_mound,y = predation_rate_percent)) +
  geom_jitter(width=0.2,height=0) +
  theme_pubr() +
  xlab('') +
  ylab('nest predation rate')

predation_unmowed <- predation_dat |>
  filter(mowing == 'unmowed') |>
  ggplot(aes(x= ant_mound,y = predation_rate_percent,color = ant_mound_vegetation)) +
  geom_jitter(position = position_jitterdodge(jitter.width = 0.2,jitter.height = 0)) +
  theme_pubr() +
  ggtitle('unmowed') +
  xlab('') +
  ylab('nest predation rate')

predation_mowed <- predation_dat |>
  filter(mowing == 'mowed') |>
  ggplot(aes(x= ant_mound,y = predation_rate_percent,color = ant_mound_vegetation)) +
  geom_jitter(position = position_jitterdodge(jitter.width = 0.2,jitter.height = 0)) +
  theme_pubr()  +
  ggtitle('mowed') +
  xlab('ant mound location') +
  ylab('nest predation rate')