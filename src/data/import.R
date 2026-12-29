# Read the field workbook into tidy tables: one row per observation, with
# lower-case column names and treatment labels.
#
# Sheets 2 and 3 hold 2018 and 2019 side by side. Treatment labels are only
# written beside the 2018 block, so 2019 rows are matched to them by position.

# Read one rectangle of a sheet and tidy its column names and text values
read_field_range <- function(path, sheet, range) {
  readxl::read_excel(path, sheet = sheet, range = range) |>
    janitor::clean_names() |>
    dplyr::mutate(dplyr::across(dplyr::where(is.character), snakecase::to_snake_case))
}

# Sheet 1: plant cover and height before treatments began (one row per plot)
import_initial_plants <- function(path) {
  readxl::read_excel(path, skip = 1, sheet = 1) |>
    janitor::clean_names() |>
    dplyr::mutate(
      dplyr::across(dplyr::where(is.character), snakecase::to_snake_case),
      block = factor(block),
      mowing = factor(mowing),
      ant_mound_vegetation = factor(ant_mound_vegetation),
      total_plant_cover_percent = as.numeric(total_cover_percent),
      plant_height_cm = as.numeric(plant_height_cm),
      time_period = "2015-06"
    ) |>
    dplyr::select(!total_cover_percent)
}

# Sheet 2: birds, nests and ant mounds (one row per plot per year)
import_birds <- function(path) {
  first_year <- read_field_range(path, 2, "A2:J26") |>
    dplyr::mutate(time_period = "2018") |>
    dplyr::rename(
      bird_abundance_num_plot = "bird_abundance_no_plot_may_june",
      ant_mound_abundance_no_plot = "ant_mound_abundance_no_plot_june",
      num_of_birds_on_ant_mound_num_plot = "no_of_birds_on_ant_mound_no_plot_may_june",
      proportion_of_birds_on_ant_mound_percent =
        "proportion_of_birds_on_ant_mound_percent_may_june",
      bird_nest_num_plot = "bird_nest_no_plot_may_june",
      num_of_bird_nests_on_ant_mound_num_plot =
        "no_of_bird_nests_on_ant_mound_no_plot_may_june",
      proportion_of_bird_nests_on_ant_mound_percent =
        "proportion_of_bird_nests_on_ant_mound_percent_may_june"
    )

  # The 2019 column headers differ slightly ("nest" vs "nests")
  second_year <- cbind(
    read_field_range(path, 2, "L2:R26"),
    read_field_range(path, 2, "A2:C26")
  ) |>
    dplyr::mutate(time_period = "2019") |>
    dplyr::rename(
      bird_abundance_num_plot = "bird_abundance_no_plot_may_june",
      ant_mound_abundance_no_plot = "ant_mound_abundance_no_plot_june",
      num_of_birds_on_ant_mound_num_plot = "no_of_birds_on_ant_mound_no_plot_may_june",
      proportion_of_birds_on_ant_mound_percent =
        "proportion_of_birds_on_ant_mound_percent_may_june",
      bird_nest_num_plot = "bird_nest_no_plot_may_june",
      num_of_bird_nests_on_ant_mound_num_plot =
        "no_of_bird_nest_on_ant_mound_no_plot_may_june",
      proportion_of_bird_nests_on_ant_mound_percent =
        "proportion_of_bird_nest_on_ant_mound_percent_may_june"
    )

  rbind(first_year, second_year) |>
    dplyr::mutate(dplyr::across(c(block, mowing, ant_mound_vegetation), factor))
}

# Sheet 3: vegetation, soil and artificial nests
# (one row per plot per year, on and off mounds)
import_locations <- function(path) {
  first_year <- read_field_range(path, 3, "A3:O51") |>
    dplyr::mutate(time_period = "2018")
  second_year <- cbind(
    read_field_range(path, 3, "Q3:AA51"),
    read_field_range(path, 3, "A3:D51")
  ) |>
    dplyr::mutate(time_period = "2019")

  rbind(first_year, second_year) |>
    dplyr::rename(soil_ph = "soil_p_h") |>
    dplyr::mutate(dplyr::across(c(block, mowing, ant_mound, ant_mound_vegetation), factor))
}

# The workbook's own two-year averages, used only to check the import
import_workbook_averages <- function(path) {
  list(
    birds = read_field_range(path, 2, "T2:AC26"),
    locations = read_field_range(path, 3, "AD3:AP51")
  )
}
