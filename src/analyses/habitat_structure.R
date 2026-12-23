prepare_habitat_structure_data <- function(data) {
  data |>
    dplyr::select(
      block,
      mowing,
      ant_mound_vegetation,
      ant_mound,
      total_cover_percent,
      plant_height_cm,
      time_period
    ) |>
    factor_levels()
}

fit_habitat_overall <- function(data, response) {
  formula <- stats::as.formula(paste(response, "~ mowing + (1 | block)"))
  model <- glmmTMB::glmmTMB(formula, data = data, family = gaussian())
  comparisons <- multcomp::cld(
    emmeans::emmeans(model, ~ mowing, type = "response"),
    Letters = letters,
    adjust = "tukey",
    decreasing = TRUE
  )
  list(model = model, comparisons = comparisons)
}

fit_habitat_split <- function(data, response, decreasing = FALSE) {
  formula <- stats::as.formula(
    paste(response, "~ ant_mound * ant_mound_vegetation + (1 | block)")
  )
  model <- glmmTMB::glmmTMB(formula, data = data, family = gaussian())
  comparisons <- multcomp::cld(
    emmeans::emmeans(model, ~ ant_mound:ant_mound_vegetation, type = "response"),
    Letters = letters,
    adjust = "tukey",
    decreasing = decreasing
  )
  list(model = model, comparisons = comparisons)
}

plot_habitat_overall <- function(data, response, result, y_label, y_max) {
  result$comparisons$estimate <- result$comparisons$emmean
  result$comparisons$.group <- trimws(result$comparisons$.group)
  label_y <- max(y_max, data[[response]], result$comparisons$estimate, na.rm = TRUE) * 1.08

  ggplot2::ggplot(data, ggplot2::aes(x = mowing, y = .data[[response]])) +
    raw_points() +
    ggplot2::geom_point(
      data = result$comparisons,
      ggplot2::aes(x = mowing, y = estimate),
      size = project_config$plot$marginal_point_size,
      shape = 23,
      stroke = 0.7
    ) +
    ggplot2::geom_text(
      data = result$comparisons,
      ggplot2::aes(x = mowing, y = label_y, label = .group),
      size = project_config$plot$label_size,
      vjust = 1
    ) +
    project_theme() +
    zero_axis() +
    ggplot2::labs(x = "mowing", y = y_label)
}

plot_habitat_split <- function(data, response, result, y_label, y_max, title) {
  result$comparisons$estimate <- result$comparisons$emmean
  result$comparisons$.group <- trimws(result$comparisons$.group)
  label_y <- max(y_max, data[[response]], result$comparisons$estimate, na.rm = TRUE) * 1.08

  ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = ant_mound,
      y = .data[[response]],
      color = ant_mound_vegetation,
      fill = ant_mound_vegetation
    )
  ) +
    grouped_raw_points() +
    ggplot2::geom_point(
      data = result$comparisons,
      ggplot2::aes(
        x = ant_mound,
        y = estimate,
        color = ant_mound_vegetation,
        fill = ant_mound_vegetation
      ),
      position = ggplot2::position_dodge(width = 0.7),
      size = project_config$plot$marginal_point_size,
      shape = 23,
      stroke = 0.7
    ) +
    ggplot2::geom_text(
      data = result$comparisons,
      ggplot2::aes(
        x = ant_mound,
        y = label_y,
        label = .group,
        group = ant_mound_vegetation
      ),
      position = ggplot2::position_dodge(width = 0.7),
      size = project_config$plot$label_size,
      vjust = 1,
      color = "black"
    ) +
    scale_ant_mound_vegetation("color") +
    scale_ant_mound_vegetation("fill") +
    project_theme() +
    zero_axis() +
    ggplot2::labs(x = "ant mound", y = y_label, title = title)
}

analyze_habitat_structure <- function(data) {
  data <- prepare_habitat_structure_data(data)

  overall_height <- fit_habitat_overall(data, "plant_height_cm")
  overall_cover <- fit_habitat_overall(data, "total_cover_percent")

  unmowed <- dplyr::filter(data, mowing == "unmowed")
  mowed <- dplyr::filter(data, mowing == "mowed")

  unmowed_height <- fit_habitat_split(unmowed, "plant_height_cm")
  mowed_height <- fit_habitat_split(mowed, "plant_height_cm", decreasing = TRUE)
  unmowed_cover <- fit_habitat_split(unmowed, "total_cover_percent")
  mowed_cover <- fit_habitat_split(mowed, "total_cover_percent")

  panels <- list(
    overall_height = plot_habitat_overall(
      data, "plant_height_cm", overall_height,
      "plant height (cm)", 69
    ),
    overall_cover = plot_habitat_overall(
      data, "total_cover_percent", overall_cover,
      "total plant cover (%)", 100
    ),
    unmowed_height = plot_habitat_split(
      unmowed, "plant_height_cm", unmowed_height,
      "plant height (cm)", 69, "unmowed"
    ),
    mowed_height = plot_habitat_split(
      mowed, "plant_height_cm", mowed_height,
      "plant height (cm)", 69, "mowed"
    ),
    unmowed_cover = plot_habitat_split(
      unmowed, "total_cover_percent", unmowed_cover,
      "total plant cover (%)", 100, "unmowed"
    ),
    mowed_cover = plot_habitat_split(
      mowed, "total_cover_percent", mowed_cover,
      "total plant cover (%)", 100, "mowed"
    )
  )

  models <- list(
    overall_height = overall_height$model,
    overall_cover = overall_cover$model,
    unmowed_height = unmowed_height$model,
    mowed_height = mowed_height$model,
    unmowed_cover = unmowed_cover$model,
    mowed_cover = mowed_cover$model
  )

  list(
    data = data,
    models = models,
    coefficient_tables = lapply(
      names(models),
      function(name) model_coefficients(models[[name]], name)
    ) |>
      stats::setNames(names(models)),
    model_overviews = lapply(
      names(models),
      function(name) model_overview(models[[name]], name)
    ) |>
      stats::setNames(names(models)),
    panels = panels
  )
}

assemble_habitat_structure_figure <- function(panels) {
  patchwork::wrap_plots(
    panels$overall_height,
    panels$unmowed_height,
    panels$mowed_height,
    panels$overall_cover,
    panels$unmowed_cover,
    panels$mowed_cover,
    ncol = 3,
    byrow = TRUE,
    guides = "collect"
  ) +
    patchwork::plot_annotation(tag_levels = "A") &
    ggplot2::theme(legend.position = "bottom")
}
