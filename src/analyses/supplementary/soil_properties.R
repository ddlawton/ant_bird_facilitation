analyze_soil_properties <- function(data, responses) {
  data <- factor_levels(data)

  results <- lapply(responses, function(response) {
    subsets <- list(
      overall = data,
      unmowed = dplyr::filter(data, mowing == "unmowed"),
      mowed = dplyr::filter(data, mowing == "mowed")
    )
    models <- list(
      overall = fit_supplementary_gaussian(subsets$overall, response, "mowing"),
      unmowed = fit_supplementary_gaussian(
        subsets$unmowed, response, "ant_mound * ant_mound_vegetation"
      ),
      mowed = fit_supplementary_gaussian(
        subsets$mowed, response, "ant_mound * ant_mound_vegetation"
      )
    )
    panels <- lapply(names(models), function(group) {
      plot_supplementary_gaussian(
        subsets[[group]], response, models[[group]], config_label(response), NULL,
        x = if (group == "overall") "mowing" else "ant_mound",
        color = if (group == "overall") NULL else "ant_mound_vegetation",
        title = group,
        show_letters = TRUE
      )
    })
    names(panels) <- names(models)
    list(models = lapply(models, `[[`, "model"), panels = panels)
  })
  names(results) <- responses
  list(
    data = data,
    models = lapply(results, `[[`, "models"),
    panels = unlist(lapply(results, `[[`, "panels"), recursive = FALSE)
  )
}
