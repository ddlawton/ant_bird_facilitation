project_config <- list(
  factors = list(
    mowing = c("unmowed", "mowed"),
    ant_mound = c("on", "off"),
    ant_mound_vegetation = c("intact", "removed")
  ),
  labels = list(
    mowing = "mowing",
    ant_mound = "ant mound",
    ant_mound_vegetation = "ant-mound vegetation",
    bird_abundance_num_plot = "bird abundance (birds per plot)",
    bird_nest_num_plot = "bird nest abundance (nests per plot)",
    proportion_of_birds_on_ant_mound_percent = "birds on ant mounds (%)",
    proportion_of_bird_nests_on_ant_mound_percent = "bird nests on ant mounds (%)",
    ant_mound_abundance_no_plot = "ant-mound abundance (mounds per plot)",
    predated_nests = "number of predated nests",
    predation_rate_percent = "nest predation rate (%)",
    plant_height_cm = "plant height (cm)",
    total_cover_percent = "total plant cover (%)",
    soil_moisture_percent = "soil moisture (%)",
    soil_temperature = "soil temperature",
    soil_bulk_density_g_cm3 = "soil bulk density (g/cm3)",
    soil_ph = "soil ph",
    soil_available_n_mg_kg = "available soil nitrogen (mg/kg)",
    soil_available_p_mg_kg = "available soil phosphorus (mg/kg)"
  ),
  colors = list(
    mowing = c(unmowed = "#4D6A9A", mowed = "#C76D3A"),
    ant_mound = c(on = "#5B8C5A", off = "#A7A7A7"),
    ant_mound_vegetation = c(intact = "#2A6F97", removed = "#E09F3E")
  ),
  plot = list(
    raw_point_size = 1.8,
    raw_point_alpha = 0.35,
    raw_jitter_width = 0.18,
    marginal_point_size = 3.2,
    label_size = 3.2,
    base_size = 11,
    width = 7,
    height = 5,
    dpi = 300
  )
)

factor_levels <- function(data) {
  for (column in names(project_config$factors)) {
    if (column %in% names(data) && !is.null(project_config$factors[[column]])) {
      data[[column]] <- factor(data[[column]], levels = project_config$factors[[column]])
    }
  }
  data
}

config_label <- function(variable) {
  if (variable %in% names(project_config$labels)) {
    project_config$labels[[variable]]
  } else {
    gsub("_", " ", variable)
  }
}
