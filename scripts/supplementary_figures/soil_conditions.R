# this script feeds version 1 supplementary figure 3 and 4
# it will collasp them into one
# here is the title:
# Combined effects of two-year (2018-2019) mowing and ant-mound vegetation removal 
# treatments on the abundance of Lasius ant mounds in the field manipulative experiment.

# here are the current problems
# 1) I am sure theres a better way than a for loop for these plots
# 2) the significant letter y axis position isnt making since and being plotted nicely
# 3) we need a way to ignore the letters when the interaction is significant.
# 4) we need a way to make the y axis labels more reader friendly


library(dplyr)
library(ggplot2)
library(here)
library(patchwork)
library(ggpubr)
library(MetBrewer)

library(glmmTMB)
library(DHARMa)

here::i_am(('README.md'))

prop_keep <- c("soil_moisture_percent","soil_available_n_mg_kg","soil_temperature",
"soil_available_p_mg_kg","soil_bulk_density_g_cm3","soil_ph"
)

soil_properties_dat <- readRDS(here('data/processed/plant_soil_predation.rds')) |>
    dplyr::select(block,mowing,ant_mound_vegetation,ant_mound,all_of(prop_keep),time_period)


# now to do a basic for loop. For every soil property, we need a plot overall (mowed vs unmowed) and the interaction of ant_mound x ant_mound_vegetation


overall_mods <- list()
overall_mods_emms <- list()
overall_mods_plots <- list()

# overall for lopp
for (i in prop_keep){

    print(paste0('now computing ',i))

    # step 1, overall 
    overall_formula_str <- paste(i, " ~ mowing + (1|block:time_period)")
    overall_formula_obj <- as.formula(overall_formula_str)

    overall_mods[[i]] <- glmmTMB(overall_formula_obj,family='gaussian', data = soil_properties_dat)

    emms <- emmeans(overall_mods[[i]], ~mowing,type='response')
    overall_mods_emms[[i]] <- multcomp::cld(emms, Letters = letters, adjust = "tukey", decreasing = FALSE)

    print(max_prop_value)
    overall_mods_plots[[i]] <- soil_properties_dat |>
        ggplot(aes(x= mowing,y = .data[[i]])) +
        geom_jitter(width=0.2,height=0,pch=21,alpha=0.3) +
        geom_jitter(data = overall_mods_emms[[i]], aes(x = mowing, y = emmean), 
                    position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), size = 5)  +
        geom_text(data = overall_mods_emms[[i]], aes(label = .group, y = max(soil_properties_dat[[i]]) * 1.1), 
                vjust = -0.5, position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), color = 'black') +
        theme_pubr() +
        xlab('') +
        ylab(i)  +
        scale_y_continuous(limits=c(0,NA))
}


# unmowed for lopp


unmowed_mods <- list()
unmowed_mods_emms <- list()
unmowed_mods_plots <- list()

unmowed_soil_properties_dat <- soil_properties_dat |>
    filter(mowing == 'unmowed')


for (i in prop_keep){

    print(paste0('now computing ',i))

    # step 1 
    unmowed_formula_str <- paste(i, " ~ ant_mound * ant_mound_vegetation + (1|block:time_period)")
    unmowed_formula_obj <- as.formula(unmowed_formula_str)

    unmowed_mods[[i]] <- glmmTMB(unmowed_formula_obj,family='gaussian', data = soil_properties_dat)

    emms <- emmeans(unmowed_mods[[i]], pairwise ~ ant_mound : ant_mound_vegetation, type = "response")
    unmowed_mods_emms[[i]] <- multcomp::cld(emms, Letters = letters, adjust = "tukey", decreasing = FALSE)

    unmowed_mods_plots[[i]] <- soil_properties_dat |>
        ggplot(aes(x= ant_mound,y = .data[[i]])) +
        geom_jitter(position = position_jitterdodge(jitter.width=0.2,jitter.height=0),pch=21,alpha=0.3,aes(color = ant_mound_vegetation)) +
        geom_jitter(data = unmowed_mods_emms[[i]], aes(x = ant_mound, y = emmean, color = ant_mound_vegetation), 
                    position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), size = 5)  +
        geom_text(data = unmowed_mods_emms[[i]], aes(label = .group, y = max(unmowed_soil_properties_dat[[i]]) * 1.1, group = ant_mound_vegetation), 
                vjust = -0.5, position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), color = 'black') +
        theme_pubr() +
        xlab('') +
        ylab(i)  +
        scale_y_continuous(limits=c(0,NA))
}









# mowed for lopp


mowed_mods <- list()
mowed_mods_emms_obj <- list()
mowed_mods_emms <- list()
mowed_mods_plots <- list()

mowed_soil_properties_dat <- soil_properties_dat |>
    filter(mowing == 'mowed')

for (i in prop_keep){

    print(paste0('now computing ',i))

    # step 1 
    mowed_formula_str <- paste(i, " ~ ant_mound * ant_mound_vegetation + (1|block:time_period)")
    mowed_formula_obj <- as.formula(mowed_formula_str)

    mowed_mods[[i]] <- glmmTMB(mowed_formula_obj,family='gaussian', data = soil_properties_dat)

    mowed_mods_emms_obj[[i]] <- emmeans(mowed_mods[[i]], pairwise ~ ant_mound : ant_mound_vegetation, type = "response")
    mowed_mods_emms[[i]] <- multcomp::cld(mowed_mods_emms_obj[[i]], Letters = letters, adjust = "tukey", decreasing = FALSE)

    mowed_mods_plots[[i]] <- soil_properties_dat |>
        ggplot(aes(x= ant_mound,y = .data[[i]])) +
        geom_jitter(position = position_jitterdodge(jitter.width=0.2,jitter.height=0),pch=21,alpha=0.3,aes(color = ant_mound_vegetation)) +
        geom_jitter(data = mowed_mods_emms[[i]], aes(x = ant_mound, y = emmean, color = ant_mound_vegetation), 
                    position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), size = 5)  +
        geom_text(data = mowed_mods_emms[[i]], aes(label = .group, y = max(mowed_soil_properties_dat[[i]]) * 1.1, group = ant_mound_vegetation), 
                vjust = -0.5, position = position_jitterdodge(jitter.width = 0.2, jitter.height = 0), color = 'black') +
        theme_pubr() +
        xlab('') +
        ylab(i)  +
        scale_y_continuous(limits=c(0,NA))
}

# next step: assemble the panel as a 6 row x 3 column layout. ideally, the significant soil properties will be ordered first.
# each row should be a specific soil property and going left to right: 'overall', 'unmowed', and 'mowed' plots
