# Summarise observations to one value per plot (the experimental unit) by
# averaging the two years. Inputs have already passed data/checks.R.

# Soil variables: readable name = column name
soil_variables <- function() {
  c(
    "soil bulk density" = "soil_bulk_density_g_cm3",
    "soil pH" = "soil_ph",
    "soil moisture" = "soil_moisture_percent",
    "available soil nitrogen" = "soil_available_n_mg_kg",
    "available soil phosphorus" = "soil_available_p_mg_kg",
    "soil temperature" = "soil_temperature"
  )
}

# Mean of the chosen columns for each plot (or plot x mound location)
plot_means <- function(data, columns, by = c("block", "mowing", "ant_mound_vegetation")) {
  factor_levels(data) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::summarise(dplyr::across(dplyr::all_of(columns), mean), .groups = "drop")
}

summarise_birds <- function(birds) {
  plot_means(birds, c("bird_abundance_num_plot", "bird_nest_num_plot"))
}

summarise_ant_mounds <- function(birds) {
  plot_means(birds, "ant_mound_abundance_no_plot")
}

# Percentage of birds, and of nests, found on mounds. A year with no nests has
# no percentage and is left out of that plot's mean (not counted as 0%).
summarise_mound_use <- function(birds) {
  birds <- factor_levels(birds)
  counts <- list(
    "bird observations" = c("num_of_birds_on_ant_mound_num_plot", "bird_abundance_num_plot"),
    "nests" = c("num_of_bird_nests_on_ant_mound_num_plot", "bird_nest_num_plot")
  )
  yearly <- do.call(rbind, lapply(names(counts), function(outcome) {
    on <- birds[[counts[[outcome]][1]]]
    total <- birds[[counts[[outcome]][2]]]
    data.frame(
      block = birds$block, mowing = birds$mowing,
      ant_mound_vegetation = birds$ant_mound_vegetation,
      outcome = outcome,
      percent_on = ifelse(total > 0, 100 * on / total, NA_real_)
    )
  }))
  yearly |>
    dplyr::group_by(block, mowing, ant_mound_vegetation, outcome) |>
    dplyr::summarise(
      observed_years = sum(!is.na(percent_on)),
      percent_on = if (all(is.na(percent_on))) NA_real_ else mean(percent_on, na.rm = TRUE),
      .groups = "drop"
    )
}

# Plant cover, height and artificial-nest predation, on and off mounds
summarise_locations <- function(locations) {
  locations |>
    dplyr::mutate(
      cover = total_cover_percent,
      height = plant_height_cm,
      predation = 100 * predated_nests / total_nests
    ) |>
    plot_means(
      c("cover", "height", "predation"),
      by = c("block", "mowing", "ant_mound_vegetation", "ant_mound")
    )
}

summarise_soil <- function(locations) {
  plot_means(
    locations, unname(soil_variables()),
    by = c("block", "mowing", "ant_mound_vegetation", "ant_mound")
  )
}

# One row per plot with <variable>_on, <variable>_off and <variable>_difference
# (on minus off: positive means higher on mounds)
on_off_differences <- function(data, variables) {
  wide <- tidyr::pivot_wider(
    data, names_from = ant_mound, values_from = dplyr::all_of(variables), names_sep = "_"
  )
  for (variable in variables) {
    wide[[paste0(variable, "_difference")]] <-
      wide[[paste0(variable, "_on")]] - wide[[paste0(variable, "_off")]]
  }
  wide
}
