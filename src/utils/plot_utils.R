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

scale_mowing <- function(aesthetic = "color") {
  if (aesthetic == "fill") {
    ggplot2::scale_fill_manual(
      name = project_config$labels$mowing,
      values = project_config$colors$mowing,
      drop = FALSE
    )
  } else {
    ggplot2::scale_color_manual(
      name = project_config$labels$mowing,
      values = project_config$colors$mowing,
      drop = FALSE
    )
  }
}

scale_ant_mound <- function(aesthetic = "color") {
  if (aesthetic == "fill") {
    ggplot2::scale_fill_manual(
      name = project_config$labels$ant_mound,
      values = project_config$colors$ant_mound,
      drop = FALSE
    )
  } else {
    ggplot2::scale_color_manual(
      name = project_config$labels$ant_mound,
      values = project_config$colors$ant_mound,
      drop = FALSE
    )
  }
}

scale_ant_mound_vegetation <- function(aesthetic = "color") {
  if (aesthetic == "fill") {
    ggplot2::scale_fill_manual(
      name = project_config$labels$ant_mound_vegetation,
      values = project_config$colors$ant_mound_vegetation,
      drop = FALSE
    )
  } else {
    ggplot2::scale_color_manual(
      name = project_config$labels$ant_mound_vegetation,
      values = project_config$colors$ant_mound_vegetation,
      drop = FALSE
    )
  }
}

raw_points <- function(...) {
  ggplot2::geom_jitter(
    width = project_config$plot$raw_jitter_width,
    height = 0,
    size = project_config$plot$raw_point_size,
    alpha = project_config$plot$raw_point_alpha,
    shape = 21,
    ...
  )
}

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

marginal_points <- function(data, estimate_column, x_column, color_column = NULL) {
  mapping <- ggplot2::aes(
    x = .data[[x_column]],
    y = .data[[estimate_column]]
  )
  if (!is.null(color_column)) {
    mapping <- ggplot2::aes(
      x = .data[[x_column]],
      y = .data[[estimate_column]],
      color = .data[[color_column]],
      fill = .data[[color_column]]
    )
  }

  ggplot2::geom_point(
    data = data,
    mapping = mapping,
    size = project_config$plot$marginal_point_size,
    shape = 23,
    stroke = 0.7
  )
}

zero_axis <- function(y_max = NULL, breaks = ggplot2::waiver()) {
  ggplot2::scale_y_continuous(
    limits = c(0, if (is.null(y_max)) NA_real_ else y_max),
    breaks = breaks
  )
}
