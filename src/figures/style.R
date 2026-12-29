# Look shared by all figures. Settings come from config.R.

project_theme <- function() {
  ggplot2::theme_bw(base_size = project_config$plot$base_size) +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      strip.background = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(face = "plain"),
      legend.position = "bottom",
      legend.title = ggplot2::element_text(size = project_config$plot$base_size - 1),
      axis.title = ggplot2::element_text(size = project_config$plot$base_size),
      axis.text = ggplot2::element_text(size = project_config$plot$base_size - 1)
    )
}

# Intact/removed colours. `aesthetic` is "color" or "fill".
scale_ant_mound_vegetation <- function(aesthetic = "color") {
  scale <- if (aesthetic == "fill") {
    ggplot2::scale_fill_manual
  } else {
    ggplot2::scale_color_manual
  }
  scale(
    name = project_config$labels$ant_mound_vegetation,
    values = project_config$colors$ant_mound_vegetation,
    drop = FALSE
  )
}

# One jittered circle per plot, side by side for intact and removed
grouped_raw_points <- function(...) {
  ggplot2::geom_point(
    position = ggplot2::position_jitterdodge(
      jitter.width = project_config$plot$raw_jitter_width,
      jitter.height = 0,
      dodge.width = 0.7,
      seed = 1
    ),
    size = project_config$plot$raw_point_size,
    alpha = project_config$plot$raw_point_alpha,
    shape = 21,
    show.legend = FALSE,
    ...
  )
}

# Mean and 95% CI of the plotted points (not block-adjusted)
mean_ci <- function(x) {
  n <- length(x)
  center <- mean(x)
  margin <- if (n > 1) stats::qt(0.975, n - 1) * stats::sd(x) / sqrt(n) else NA_real_
  data.frame(y = center, ymin = center - margin, ymax = center + margin)
}
