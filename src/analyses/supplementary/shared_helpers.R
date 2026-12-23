fit_supplementary_gaussian <- function(data, response, fixed_terms) {
  formula <- stats::as.formula(
    paste(response, "~", fixed_terms, "+ (1 | block:time_period)")
  )
  model <- glmmTMB::glmmTMB(formula, data = data, family = gaussian())
  specs_text <- if (grepl("mowing \\* ant_mound_vegetation", fixed_terms)) {
    "mowing:ant_mound_vegetation"
  } else if (grepl("ant_mound \\*", fixed_terms)) {
    "ant_mound:ant_mound_vegetation"
  } else {
    "mowing"
  }
  specs <- stats::as.formula(paste("~", specs_text))
  comparisons <- multcomp::cld(
    emmeans::emmeans(model, specs, type = "response"),
    Letters = letters,
    adjust = "tukey",
    decreasing = FALSE
  )
  list(model = model, comparisons = comparisons)
}

plot_supplementary_gaussian <- function(data, response, result, y_label, y_max,
                                        x = "mowing", color = NULL,
                                        title = NULL, show_letters = FALSE) {
  result$comparisons$estimate <- result$comparisons$emmean
  result$comparisons$.group <- trimws(result$comparisons$.group)

  mapping <- ggplot2::aes(
    x = .data[[x]],
    y = .data[[response]]
  )
  if (!is.null(color)) {
    mapping <- ggplot2::aes(
      x = .data[[x]],
      y = .data[[response]],
      color = .data[[color]],
      fill = .data[[color]]
    )
  }

  plot <- ggplot2::ggplot(data, mapping)
  if (!is.null(color)) {
    plot <- plot + grouped_raw_points() + scale_ant_mound_vegetation("color") +
      scale_ant_mound_vegetation("fill")
  } else {
    plot <- plot + raw_points()
  }

  plot <- plot +
    ggplot2::geom_point(
      data = result$comparisons,
      ggplot2::aes(
        x = .data[[x]],
        y = estimate,
        color = if (!is.null(color)) .data[[color]] else NULL,
        fill = if (!is.null(color)) .data[[color]] else NULL
      ),
      position = if (!is.null(color)) ggplot2::position_dodge(width = 0.7) else "identity",
      size = project_config$plot$marginal_point_size,
      shape = 23,
      stroke = 0.7
    ) +
    project_theme() +
    zero_axis() +
    ggplot2::labs(x = config_label(x), y = y_label, title = title)

  if (show_letters) {
    label_y <- max(y_max, data[[response]], result$comparisons$estimate, na.rm = TRUE) * 1.08
    plot <- plot + ggplot2::geom_text(
      data = result$comparisons,
      ggplot2::aes(
        x = .data[[x]],
        y = label_y,
        label = .group,
        group = if (!is.null(color)) .data[[color]] else 1
      ),
      position = if (!is.null(color)) ggplot2::position_dodge(width = 0.7) else "identity",
      size = project_config$plot$label_size,
      vjust = 1,
      color = "black",
      inherit.aes = FALSE
    )
  }
  plot
}
