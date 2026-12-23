prepare_nest_predation_data <- function(data) {
  data |>
    dplyr::select(
      block,
      mowing,
      ant_mound_vegetation,
      ant_mound,
      predated_nests,
      predation_rate_percent,
      time_period
    ) |>
    factor_levels()
}

fit_predation_overall <- function(data, formula, family) {
  model <- glmmTMB::glmmTMB(
    formula = stats::as.formula(formula),
    data = data,
    family = family
  )

  comparisons <- multcomp::cld(
    emmeans::emmeans(model, ~ mowing, type = "response"),
    Letters = letters,
    adjust = "tukey",
    decreasing = FALSE
  )

  list(model = model, comparisons = comparisons)
}

fit_predation_split <- function(data, family) {
  model <- glmmTMB::glmmTMB(
    predated_nests ~ ant_mound * ant_mound_vegetation + (1 | block),
    data = data,
    family = family
  )
  marginal <- emmeans::emmeans(
    model,
    ~ ant_mound:ant_mound_vegetation,
    type = "response"
  )
  comparisons <- multcomp::cld(
    marginal,
    Letters = letters,
    adjust = "tukey",
    decreasing = FALSE
  )

  list(model = model, comparisons = comparisons)
}

predation_estimate_column <- function(comparisons) {
  candidates <- c("response", "rate", "emmean")
  detected <- intersect(candidates, names(comparisons))
  if (length(detected) == 0) {
    stop("could not find an emmeans estimate column")
  }
  detected[[1]]
}

plot_predation_overall <- function(data, result) {
  comparisons <- result$comparisons
  estimate_column <- predation_estimate_column(comparisons)
  comparisons$estimate <- comparisons[[estimate_column]]
  comparisons$.group <- trimws(comparisons$.group)

  ggplot2::ggplot(
    data,
    ggplot2::aes(x = mowing, y = predated_nests)
  ) +
    raw_points() +
    ggplot2::geom_point(
      data = comparisons,
      ggplot2::aes(x = mowing, y = estimate),
      size = project_config$plot$marginal_point_size,
      shape = 23,
      stroke = 0.7
    ) +
    ggplot2::geom_text(
      data = comparisons,
      ggplot2::aes(x = mowing, y = 11, label = .group),
      size = project_config$plot$label_size,
      vjust = -0.5
    ) +
    project_theme() +
    zero_axis(y_max = 12, breaks = 0:6 * 2) +
    ggplot2::labs(x = "mowing", y = "number of predated nests")
}

plot_predation_split <- function(data, result, title, show_letters = TRUE) {
  comparisons <- result$comparisons
  estimate_column <- predation_estimate_column(comparisons)
  comparisons$estimate <- comparisons[[estimate_column]]
  comparisons$.group <- trimws(comparisons$.group)

  plot <- ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = ant_mound,
      y = predated_nests,
      color = ant_mound_vegetation,
      fill = ant_mound_vegetation
    )
  ) +
    grouped_raw_points() +
    ggplot2::geom_point(
      data = comparisons,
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
      data = comparisons,
      ggplot2::aes(
        x = ant_mound,
        y = 11,
        label = if (show_letters) .group else "",
        group = ant_mound_vegetation
      ),
      position = ggplot2::position_dodge(width = 0.7),
      size = project_config$plot$label_size,
      vjust = -0.5,
      color = "black"
    ) +
    scale_ant_mound_vegetation("color") +
    scale_ant_mound_vegetation("fill") +
    project_theme() +
    zero_axis(y_max = 12, breaks = 0:6 * 2) +
    ggplot2::labs(
      x = "ant mound",
      y = "number of predated nests",
      title = title
    )
  plot
}

analyze_nest_predation <- function(data) {
  data <- prepare_nest_predation_data(data)

  overall <- fit_predation_overall(
    data,
    "predated_nests ~ mowing + (1 | block)",
    poisson()
  )
  unmowed <- fit_predation_split(
    dplyr::filter(data, mowing == "unmowed"),
    glmmTMB::tweedie()
  )
  mowed <- fit_predation_split(
    dplyr::filter(data, mowing == "mowed"),
    glmmTMB::tweedie()
  )

  panels <- list(
    overall = plot_predation_overall(data, overall),
    unmowed = plot_predation_split(
      dplyr::filter(data, mowing == "unmowed"),
      unmowed,
      "unmowed",
      show_letters = FALSE
    ),
    mowed = plot_predation_split(
      dplyr::filter(data, mowing == "mowed"),
      mowed,
      "mowed"
    )
  )

  list(
    data = data,
    models = list(overall = overall$model, unmowed = unmowed$model, mowed = mowed$model),
    comparisons = list(
      overall = overall$comparisons,
      unmowed = unmowed$comparisons,
      mowed = mowed$comparisons
    ),
    coefficient_tables = list(
      overall = model_coefficients(overall$model, "overall mowing effect"),
      unmowed = model_coefficients(unmowed$model, "unmowed"),
      mowed = model_coefficients(mowed$model, "mowed")
    ),
    model_overviews = list(
      overall = model_overview(overall$model, "overall mowing effect"),
      unmowed = model_overview(unmowed$model, "unmowed"),
      mowed = model_overview(mowed$model, "mowed")
    ),
    panels = panels
  )
}

assemble_nest_predation_figure <- function(panels) {
  overall_row <- patchwork::wrap_plots(
    patchwork::plot_spacer(),
    panels$overall,
    patchwork::plot_spacer(),
    ncol = 3,
    widths = c(1, 2, 1)
  )
  split_row <- patchwork::wrap_plots(
    panels$unmowed,
    panels$mowed,
    ncol = 2,
    guides = "collect"
  )

  patchwork::wrap_plots(
    overall_row,
    split_row,
    ncol = 1,
    heights = c(1, 1)
  ) +
    patchwork::plot_annotation(tag_levels = "A") &
    ggplot2::theme(legend.position = "bottom")
}
