# this script feeds version 1 supplementary figure 2
# Combined effects of two-year (2018-2019) mowing and ant-mound vegetation removal treatments on the 
# abundance of Lasius ant mounds in the field manipulative experiment. Values were averaged across both years,
# yielding one data point per 300 × 300 m plot. No significant interactions between mowing and ant-mound vegetation 
# removal were fund for ant mound abundance. Error bars indicate ±SE.

# here are my noted issues for this figure
# 1) the overall effects in the model are signifincat, but the pairwise comparison is not....why
# 21)

library(dplyr)
library(ggplot2)
library(here)
library(patchwork)
library(ggpubr)
library(MetBrewer)

library(glmmTMB)
library(DHARMa)

ants <- readRDS(here('data/processed/ant_bird_nest.rds')) |>
    mutate(time_period = factor(time_period))|>
    dplyr::select(mowing,ant_mound_vegetation,ant_mound_abundance_no_plot,time_period) |>
    mutate(mowing = factor(mowing, c('unmowed','mowed')),
    )


mod <- glmmTMB(ant_mound_abundance_no_plot ~ mowing * ant_mound_vegetation + (1|time_period:block) + (1|block),
    data=ants,family='tweedie')


summary(mod)

resid <- simulateResiduals(mod)
plot(resid)

#why is the main glmm interactive variable significant but the posthoc comparison is not?

emms <- emmeans(mod, pairwise ~ mowing : ant_mound_vegetation, type = "response")
emms_dat <- multcomp::cld(emms$emmeans, Letters = letters, adjust = "tukey", decreasing = TRUE)

# seems like when not averaged together, there is an impact of ant mound vegetation and an interactive effect of ant mound vegetation and mowing.
# I am not sure how to intrepret this. However for now, lets build out the graph anyway

ant_mound_abundance <- ants |>
  ggplot(aes(x= mowing,y = ant_mound_abundance_no_plot,color=ant_mound_vegetation)) +
  geom_jitter(position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0),pch=21,alpha=0.3) +
  geom_jitter(data = emms_dat, aes(x = mowing,y = response,color=ant_mound_vegetation), 
              position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), size = 5)  +
  # this is weird beause there is no significance
  geom_text(data = emms_dat, aes(label = .group, y = 50 * 1.1,group = ant_mound_vegetation), 
          vjust = -0.5, position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), color = 'black') +
  theme_pubr() +
  xlab('') +
  ylab('num ant monds per plot') +
  scale_y_continuous(limits=c(0,60))


