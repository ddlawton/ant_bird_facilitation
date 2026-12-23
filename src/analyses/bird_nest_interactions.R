prepare_bird_nest_data <- function(data) {
  data |>
    dplyr::select(
      block,
      mowing,
      ant_mound_vegetation,
      time_period,
      bird_abundance_num_plot,
      bird_nest_num_plot,
      proportion_of_birds_on_ant_mound_percent,
      proportion_of_bird_nests_on_ant_mound_percent
    ) |>
    factor_levels() |>
    dplyr::mutate(
      time_period = factor(time_period),
      proportion_of_birds_on_ant_mound =
        proportion_of_birds_on_ant_mound_percent / 100 + 0.0001,
      proportion_of_bird_nests_on_ant_mound =
        proportion_of_bird_nests_on_ant_mound_percent / 100 + 0.0001
    )
}

fit_bird_nest_model <- function(data, response, family) {
  formula <- stats::as.formula(
    paste(response, "~ mowing * ant_mound_vegetation + (1 | time_period)")
  )

  model <- glmmTMB::glmmTMB(
    formula = formula,
    data = data,
    family = family
  )

  marginal <- emmeans::emmeans(
    model,
    ~ mowing:ant_mound_vegetation,
    type = "response"
  )
  comparisons <- multcomp::cld(
    marginal,
    Letters = letters,
    adjust = "tukey",
    decreasing = TRUE
  )

  list(model = model, comparisons = comparisons)
}

bird_nest_estimate_column <- function(comparisons) {
  candidates <- c("response", "rate", "emmean")
  detected <- intersect(candidates, names(comparisons))
  if (length(detected) == 0) {
    stop("could not find an emmeans estimate column")
  }
  detected[[1]]
}

plot_bird_nest_panel <- function(data, result, response, y_label, y_max,
                               show_x = FALSE, percent = FALSE) {
  comparisons <- result$comparisons
  estimate_column <- bird_nest_estimate_column(comparisons)
  comparisons$estimate <- comparisons[[estimate_column]]
  if (percent) {
    data[[response]] <- (data[[response]] - 0.0001) * 100
    comparisons$estimate <- (comparisons$estimate - 0.0001) * 100
  }
  comparisons$.group <- trimws(comparisons$.group)
  label_y <- max(y_max, data[[response]], comparisons$estimate, na.rm = TRUE) * 1.14

  p <- ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = mowing,
      y = .data[[response]],
      color = ant_mound_vegetation,
      fill = ant_mound_vegetation
    )
  ) +
    grouped_raw_points() +
    ggplot2::geom_point(
      data = comparisons,
      ggplot2::aes(
        x = mowing,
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
        x = mowing,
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
    zero_axis(breaks = if (percent) seq(0, 100, 25) else function(limits) {
      ticks <- pretty(limits)
      ticks[ticks >= 0 & ticks == floor(ticks)]
    }) +
    project_theme() +
    ggplot2::labs(
      x = if (show_x) "mowing" else NULL,
      y = y_label,
      color = "ant-mound vegetation",
      fill = "ant-mound vegetation"
    ) +
    ggplot2::theme(
      axis.text.x = if (show_x) ggplot2::element_text() else ggplot2::element_blank(),
      axis.ticks.x = if (show_x) ggplot2::element_line() else ggplot2::element_blank()
    )

  p
}

analyze_bird_nest_interactions <- function(data) {
  data <- prepare_bird_nest_data(data)

  bird_abundance <- fit_bird_nest_model(
    data,
    "bird_abundance_num_plot",
    poisson()
  )
  bird_nests <- fit_bird_nest_model(
    data,
    "bird_nest_num_plot",
    poisson()
  )
  birds_on_mounds <- fit_bird_nest_model(
    data,
    "proportion_of_birds_on_ant_mound",
    gaussian()
  )
  nests_on_mounds <- fit_bird_nest_model(
    data,
    "proportion_of_bird_nests_on_ant_mound",
    gaussian()
  )

  panels <- list(
    bird_abundance = plot_bird_nest_panel(
      data,
      bird_abundance,
      "bird_abundance_num_plot",
      "bird abundance (birds per plot)",
      20
    ),
    bird_nests = plot_bird_nest_panel(
      data,
      bird_nests,
      "bird_nest_num_plot",
      "bird nest abundance (nests per plot)",
      8
    ),
    birds_on_mounds = plot_bird_nest_panel(
      data,
      birds_on_mounds,
      "proportion_of_birds_on_ant_mound",
      "birds on ant mounds (%)",
      100,
      show_x = TRUE,
      percent = TRUE
    ),
    nests_on_mounds = plot_bird_nest_panel(
      data,
      nests_on_mounds,
      "proportion_of_bird_nests_on_ant_mound",
      "bird nests on ant mounds (%)",
      100,
      show_x = TRUE,
      percent = TRUE
    )
  )

  list(
    data = data,
    models = list(
      bird_abundance = bird_abundance$model,
      bird_nests = bird_nests$model,
      birds_on_mounds = birds_on_mounds$model,
      nests_on_mounds = nests_on_mounds$model
    ),
    comparisons = list(
      bird_abundance = bird_abundance$comparisons,
      bird_nests = bird_nests$comparisons,
      birds_on_mounds = birds_on_mounds$comparisons,
      nests_on_mounds = nests_on_mounds$comparisons
    ),
    coefficient_tables = list(
      bird_abundance = model_coefficients(bird_abundance$model, "bird abundance"),
      bird_nests = model_coefficients(bird_nests$model, "bird nest abundance"),
      birds_on_mounds = model_coefficients(birds_on_mounds$model, "birds on ant mounds"),
      nests_on_mounds = model_coefficients(nests_on_mounds$model, "bird nests on ant mounds")
    ),
    model_overviews = list(
      bird_abundance = model_overview(bird_abundance$model, "bird abundance"),
      bird_nests = model_overview(bird_nests$model, "bird nest abundance"),
      birds_on_mounds = model_overview(birds_on_mounds$model, "birds on ant mounds"),
      nests_on_mounds = model_overview(nests_on_mounds$model, "bird nests on ant mounds")
    ),
    panels = panels
  )
}

assemble_bird_nest_figure <- function(panels) {
  patchwork::wrap_plots(
    panels$bird_abundance,
    panels$bird_nests,
    panels$birds_on_mounds,
    panels$nests_on_mounds,
    ncol = 2,
    byrow = TRUE,
    guides = "collect"
  ) +
    patchwork::plot_annotation(tag_levels = "A") &
    ggplot2::theme(legend.position = "bottom")
}
