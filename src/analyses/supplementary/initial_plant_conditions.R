prepare_initial_conditions <- function(data) {
  factor_levels(data)
}

analyze_initial_conditions <- function(data) {
  data <- prepare_initial_conditions(data)
  cover <- fit_supplementary_gaussian(
    data,
    "total_plant_cover_percent",
    "mowing * ant_mound_vegetation"
  )
  height <- fit_supplementary_gaussian(
    data,
    "plant_height_cm",
    "mowing * ant_mound_vegetation"
  )

  list(
    data = data,
    models = list(cover = cover$model, height = height$model),
    panels = list(
      cover = plot_supplementary_gaussian(
        data,
        "total_plant_cover_percent",
        cover,
        "total plant cover (%)",
        100,
        color = "ant_mound_vegetation"
      ),
      height = plot_supplementary_gaussian(
        data,
        "plant_height_cm",
        height,
        "plant height (cm)",
        60,
        color = "ant_mound_vegetation"
      )
    )
  )
}
