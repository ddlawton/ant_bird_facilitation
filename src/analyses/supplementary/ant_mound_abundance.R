analyze_ant_mound_abundance <- function(data) {
  data <- factor_levels(data)
  model <- glmmTMB::glmmTMB(
    ant_mound_abundance_no_plot ~ mowing * ant_mound_vegetation +
      (1 | time_period:block) + (1 | block),
    data = data,
    family = glmmTMB::tweedie()
  )
  comparisons <- multcomp::cld(
    emmeans::emmeans(model, ~ mowing:ant_mound_vegetation, type = "response"),
    Letters = letters,
    adjust = "tukey",
    decreasing = TRUE
  )
  comparisons$estimate <- comparisons$response
  comparisons$.group <- trimws(comparisons$.group)
  label_y <- max(data$ant_mound_abundance_no_plot, comparisons$estimate, na.rm = TRUE) * 1.08

  list(
    data = data,
    model = model,
    comparisons = comparisons,
    panel = ggplot2::ggplot(
      data,
      ggplot2::aes(
        x = mowing,
        y = ant_mound_abundance_no_plot,
        color = ant_mound_vegetation,
        fill = ant_mound_vegetation
      )
    ) +
      grouped_raw_points() +
      ggplot2::geom_point(
        data = comparisons,
        ggplot2::aes(y = estimate),
        position = ggplot2::position_dodge(width = 0.7),
        size = project_config$plot$marginal_point_size,
        shape = 23,
        stroke = 0.7
      ) +
      ggplot2::geom_text(
        data = comparisons,
        ggplot2::aes(y = label_y, label = .group, group = ant_mound_vegetation),
        position = ggplot2::position_dodge(width = 0.7),
        size = project_config$plot$label_size,
        vjust = 1,
        color = "black",
        show.legend = FALSE
      ) +
      scale_ant_mound_vegetation("color") +
      scale_ant_mound_vegetation("fill") +
      project_theme() +
      zero_axis() +
      ggplot2::labs(
        x = "mowing",
        y = "ant-mound abundance (mounds per plot)"
      )
  )
}
