library(dplyr)
library(readxl)
library(here)
library(janitor)
library(snakecase)

here::i_am('README.md')



july_2015_initial_plant_conditions <- read_excel(here('data/raw/All raw data_ant_bird facilitation_.xls'),skip=1,sheet=1) |>
    clean_names() |>
    mutate(
       across(where(is.character), to_snake_case),
       block = factor(block),
       mowing = factor(mowing),
       ant_mound_vegetation = factor(ant_mound_vegetation),
       total_plant_cover_percent = as.numeric(total_cover_percent),
       plant_height_cm = as.numeric(plant_height_cm),
       time_period = '2015-06') |>
       select(!total_cover_percent)

ant_bird_nest_2018 <- read_excel(here('data/raw/All raw data_ant_bird facilitation_.xls'),skip=1,sheet=2, range = 'A2:J26') |>
    clean_names() |>
    mutate(
       across(where(is.character), to_snake_case),
       block = factor(block),
       mowing = factor(mowing),
       ant_mound_vegetation = factor(ant_mound_vegetation),
       time_period = '2018') |>
    rename(
        bird_abundance_num_plot = 'bird_abundance_no_plot_may_june',
        ant_mound_abundance_no_plot = 'ant_mound_abundance_no_plot_june',
        num_of_birds_on_ant_mound_num_plot = 'no_of_birds_on_ant_mound_no_plot_may_june',
        proportion_of_birds_on_ant_mound_percent = 'proportion_of_birds_on_ant_mound_percent_may_june',
        bird_nest_num_plot = 'bird_nest_no_plot_may_june',
        num_of_bird_nests_on_ant_mound_num_plot = 'no_of_bird_nests_on_ant_mound_no_plot_may_june',
        proportion_of_bird_nests_on_ant_mound_percent = 'proportion_of_bird_nests_on_ant_mound_percent_may_june'
    )

ant_bird_nest_2019 <- read_excel(here('data/raw/All raw data_ant_bird facilitation_.xls'),skip=1,sheet=2, range = 'L2:R26') |>
    cbind(read_excel(here('data/raw/All raw data_ant_bird facilitation_.xls'),skip=1,sheet=2, range = 'A2:C26')) |>
    clean_names() |>
    mutate(
       across(where(is.character), to_snake_case),
       block = factor(block),
       mowing = factor(mowing),
       ant_mound_vegetation = factor(ant_mound_vegetation),
       time_period = '2019') |>
    rename(
        bird_abundance_num_plot = 'bird_abundance_no_plot_may_june',
        ant_mound_abundance_no_plot = 'ant_mound_abundance_no_plot_june',
        num_of_bird_nests_on_ant_mound_num_plot = 'no_of_bird_nest_on_ant_mound_no_plot_may_june',
        num_of_birds_on_ant_mound_num_plot = 'no_of_birds_on_ant_mound_no_plot_may_june',
        proportion_of_birds_on_ant_mound_percent = 'proportion_of_birds_on_ant_mound_percent_may_june',
        bird_nest_num_plot = 'bird_nest_no_plot_may_june',
        proportion_of_bird_nests_on_ant_mound_percent = 'proportion_of_bird_nest_on_ant_mound_percent_may_june'
    )

ant_bird_nest = rbind(ant_bird_nest_2018,ant_bird_nest_2019)

plant_soil_predation_2018 <- read_excel(here('data/raw/All raw data_ant_bird facilitation_.xls'),skip=1,sheet=3, range = 'A3:O51') |>
    clean_names()  |>
    mutate(
       across(where(is.character), to_snake_case),
       block = factor(block),
       mowing = factor(mowing),
       ant_mound = factor(ant_mound),
       ant_mound_vegetation = factor(ant_mound_vegetation),
       time_period = '2018') |>
    rename(
        soil_ph = 'soil_p_h' 
    )


plant_soil_predation_2019 <- read_excel(here('data/raw/All raw data_ant_bird facilitation_.xls'),skip=2,sheet=3, range = 'Q3:AA51')  |>
    cbind(read_excel(here('data/raw/All raw data_ant_bird facilitation_.xls'),skip=2,sheet=3, range = 'A3:D51')) |>
    clean_names()  |>
    mutate(
       across(where(is.character), to_snake_case),
       block = factor(block),
       mowing = factor(mowing),
       ant_mound = factor(ant_mound),
       ant_mound_vegetation = factor(ant_mound_vegetation),
       time_period = '2019') |>
    rename(
        soil_ph = 'soil_p_h' 
    )


plant_soil_predation = rbind(plant_soil_predation_2018,plant_soil_predation_2019)

saveRDS(plant_soil_predation,file=here('data/processed/plant_soil_predation.rds'))
saveRDS(ant_bird_nest,file=here('data/processed/ant_bird_nest.rds'))
saveRDS(july_2015_initial_plant_conditions,file=here('data/processed/july_2015_initial_plant_conditions.rds'))
