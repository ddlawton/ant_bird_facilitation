# Check the imported data before any analysis. All input validation lives here:
# the pipeline stops if the design is incomplete or a value is impossible.

# Every expected block x treatment (x year x location) combination appears once
check_design_rows <- function(data, expected, keys, label) {
  actual <- as.data.frame(lapply(data[keys], as.character))
  if (anyNA(actual) || anyDuplicated(actual)) {
    stop(label, " has missing or duplicated design keys.")
  }
  if (nrow(dplyr::anti_join(actual, expected, by = keys)) > 0 ||
        nrow(dplyr::anti_join(expected, actual, by = keys)) > 0) {
    stop(label, " does not match the expected study design.")
  }
}

check_counts <- function(data, columns, label) {
  for (column in columns) {
    values <- data[[column]]
    if (!is.numeric(values) || any(!is.finite(values)) ||
          any(values < 0 | values != floor(values))) {
      stop(label, ": ", column, " must contain non-negative whole counts.")
    }
  }
}

check_measurements <- function(data, columns, label) {
  for (column in columns) {
    if (!is.numeric(data[[column]]) || any(!is.finite(data[[column]]))) {
      stop(label, ": ", column, " must contain finite measurements.")
    }
  }
}

# A recorded percentage agrees with its counts (blank only when the total is 0)
check_proportion <- function(numerator, denominator, percent, label) {
  if (any(numerator > denominator) ||
        any(is.na(percent) != (denominator == 0)) ||
        any(!is.finite(percent[denominator > 0])) ||
        any(abs(percent[denominator > 0] -
                  100 * numerator[denominator > 0] / denominator[denominator > 0]) > 1e-6)) {
    stop(label, " counts and percentages are inconsistent.")
  }
}

# Our two-year means match the averages typed into the workbook.
# `columns` maps workbook average names to our column names.
check_workbook_averages <- function(data, reference, keys, columns, label) {
  actual <- data |>
    dplyr::mutate(dplyr::across(dplyr::all_of(keys), as.character)) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(keys))) |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(unname(columns)), mean),
      .groups = "drop"
    )
  reference <- reference |>
    dplyr::mutate(dplyr::across(dplyr::all_of(keys), as.character)) |>
    dplyr::select(dplyr::all_of(c(keys, names(columns)))) |>
    dplyr::rename_with(~ unname(columns[.x]), dplyr::all_of(names(columns)))
  check_design_rows(reference, actual, keys, paste(label, "workbook averages"))
  matched <- dplyr::left_join(actual, reference, by = keys, suffix = c("_annual", "_workbook"))
  for (column in unname(columns)) {
    if (!isTRUE(all.equal(
      matched[[paste0(column, "_annual")]],
      matched[[paste0(column, "_workbook")]],
      tolerance = 1e-6,
      check.attributes = FALSE
    ))) {
      stop(label, " workbook average does not match annual values for ", column, ".")
    }
  }
}

# Run all checks. Returns the plot list and the open field-record questions.
validate_study_design <- function(initial, birds, locations, averages) {
  plot_keys <- c("block", "mowing", "ant_mound_vegetation")
  blocks <- sort(unique(as.character(initial$block)))
  if (length(blocks) != 6 || anyNA(blocks)) {
    stop("Expected six non-missing blocks in the baseline data.")
  }
  plots <- expand.grid(
    block = blocks,
    mowing = project_config$factors$mowing,
    ant_mound_vegetation = project_config$factors$ant_mound_vegetation,
    stringsAsFactors = FALSE
  )
  plot_years <- merge(plots, data.frame(time_period = c("2018", "2019")))
  plot_locations <- merge(
    plot_years,
    data.frame(ant_mound = project_config$factors$ant_mound)
  )
  check_design_rows(initial, plots, plot_keys, "Baseline data")
  check_design_rows(birds, plot_years, c(plot_keys, "time_period"), "Bird data")
  check_design_rows(
    locations, plot_locations, c(plot_keys, "time_period", "ant_mound"),
    "Vegetation, soil, and predation data"
  )

  check_measurements(initial, c("total_plant_cover_percent", "plant_height_cm"), "Baseline data")
  check_measurements(locations, c(
    "total_cover_percent", "plant_height_cm", "soil_moisture_percent",
    "soil_available_n_mg_kg", "soil_available_p_mg_kg", "soil_bulk_density_g_cm3",
    "soil_ph", "soil_temperature"
  ), "Vegetation and soil data")
  if (any(initial$total_plant_cover_percent < 0 | initial$total_plant_cover_percent > 100) ||
        any(locations$total_cover_percent < 0 | locations$total_cover_percent > 100) ||
        any(locations$soil_moisture_percent < 0 | locations$soil_moisture_percent > 100)) {
    stop("Plant cover and soil moisture percentages must be between 0 and 100.")
  }
  if (any(initial$plant_height_cm < 0) || any(locations$plant_height_cm < 0)) {
    stop("Plant height cannot be negative.")
  }

  check_counts(birds, c(
    "ant_mound_abundance_no_plot", "bird_abundance_num_plot", "bird_nest_num_plot",
    "num_of_birds_on_ant_mound_num_plot", "num_of_bird_nests_on_ant_mound_num_plot"
  ), "Bird data")
  check_proportion(
    birds$num_of_birds_on_ant_mound_num_plot, birds$bird_abundance_num_plot,
    birds$proportion_of_birds_on_ant_mound_percent, "Bird location"
  )
  check_proportion(
    birds$num_of_bird_nests_on_ant_mound_num_plot, birds$bird_nest_num_plot,
    birds$proportion_of_bird_nests_on_ant_mound_percent, "Nest location"
  )
  check_counts(locations, c("predated_nests", "total_nests"), "Predation data")
  if (any(locations$total_nests == 0)) {
    stop("Predation data must include at least one deployed nest per observation.")
  }
  check_proportion(
    locations$predated_nests, locations$total_nests,
    locations$predation_rate_percent, "Predation"
  )

  bird_columns <- c(
    averaged_ant_mound_abundance_no_plot_june = "ant_mound_abundance_no_plot",
    averaged_bird_abundance_no_plot_may_june = "bird_abundance_num_plot",
    averaged_no_of_birds_on_ant_mound_no_plot_may_june = "num_of_birds_on_ant_mound_num_plot",
    averaged_proportion_of_birds_on_ant_mound_percent_may_june =
      "proportion_of_birds_on_ant_mound_percent",
    averaged_bird_nest_no_plot_may_june = "bird_nest_num_plot",
    averaged_no_of_bird_nest_on_ant_mound_no_plot_may_june =
      "num_of_bird_nests_on_ant_mound_num_plot",
    averaged_proportion_of_bird_nest_on_ant_mound_percent_may_june =
      "proportion_of_bird_nests_on_ant_mound_percent"
  )
  location_columns <- c(
    averaged_total_cover_percent = "total_cover_percent",
    averaged_plant_height_cm = "plant_height_cm",
    averaged_soil_moisture_percent = "soil_moisture_percent",
    averaged_soil_available_n_mg_kg = "soil_available_n_mg_kg",
    averaged_soil_available_p_mg_kg = "soil_available_p_mg_kg",
    averaged_soil_bulk_density_g_cm3 = "soil_bulk_density_g_cm3",
    averaged_soil_p_h = "soil_ph",
    averaged_soil_temperature = "soil_temperature",
    averaged_predation_rate_percent = "predation_rate_percent"
  )
  check_workbook_averages(birds, averages$birds, plot_keys, bird_columns, "Bird data")
  check_workbook_averages(
    locations, averages$locations, c(plot_keys, "ant_mound"),
    location_columns, "Vegetation, soil, and predation data"
  )

  plots$plot_key <- paste(plots$block, plots$mowing, plots$ant_mound_vegetation, sep = "_")
  list(
    plots = plots,
    issues = data.frame(
      issue = c("2019 plot identity", "2015 baseline date"),
      status = c("unverified", "unverified"),
      detail = c(
        paste(
          "2019 observations have no independent plot labels and are matched by row position.",
          "The labeled workbook averages agree, but field records must confirm identity."
        ),
        paste(
          "The preparation code labels the baseline June 2015; the draft says July.",
          "Confirm the date from field records."
        )
      )
    )
  )
}
