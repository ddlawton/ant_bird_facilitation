# Figures on the Supporting results page (the ant-mound figure reuses
# plot_treatment_outcome() from results.R).

plot_initial_plants <- function(initial_plants) {
  data <- factor_levels(initial_plants)
  patchwork::wrap_plots(
    plot_treatment_outcome(data, "total_plant_cover_percent", "initial plant cover (%)", TRUE),
    plot_treatment_outcome(data, "plant_height_cm", "initial plant height (cm)"),
    ncol = 2, guides = "collect"
  ) & ggplot2::theme(legend.position = "bottom")
}

# Grid of soil variables (rows) by treatments (columns), on vs off mounds
plot_soil <- function(soil, comparisons) {
  variables <- soil_variables()
  row_labels <- c(
    "soil bulk density" = "bulk density (g/cm³)", "soil pH" = "pH",
    "soil moisture" = "moisture (%)", "available soil nitrogen" = "available N (mg/kg)",
    "available soil phosphorus" = "available P (mg/kg)", "soil temperature" = "temperature"
  )
  label_variable <- function(outcome) {
    factor(unname(row_labels[outcome]), levels = row_labels)
  }

  long <- dplyr::bind_rows(lapply(names(variables), function(outcome) {
    data.frame(
      variable = label_variable(outcome), treatment = treatment_label(soil),
      block = soil$block, ant_mound = soil$ant_mound,
      ant_mound_vegetation = soil$ant_mound_vegetation,
      value = soil[[variables[[outcome]]]]
    )
  }))
  stars <- dplyr::bind_rows(lapply(names(variables), function(outcome) {
    values <- soil[[variables[[outcome]]]]
    result <- on_off_stars(comparisons, outcome)
    result$variable <- label_variable(outcome)
    result$treatment <- treatment_label(result)
    result$position <- vapply(seq_len(nrow(result)), function(i) {
      cell <- long$value[long$variable == result$variable[i] &
                           long$treatment == result$treatment[i]]
      max(cell) + 0.08 * diff(range(values))
    }, numeric(1))
    result[result$star != "", ]
  }))

  ggplot2::ggplot(long, ggplot2::aes(x = ant_mound, y = value)) +
    ggplot2::geom_line(
      ggplot2::aes(group = block, color = ant_mound_vegetation), alpha = 0.35
    ) +
    ggplot2::geom_point(
      ggplot2::aes(color = ant_mound_vegetation),
      size = project_config$plot$raw_point_size, alpha = 0.6
    ) +
    ggplot2::stat_summary(
      fun.data = mean_ci, geom = "errorbar", width = 0.1, color = "black"
    ) +
    ggplot2::stat_summary(
      fun = mean, geom = "point", shape = 23, fill = "white", color = "black",
      size = project_config$plot$marginal_point_size
    ) +
    ggplot2::geom_text(
      data = stars, ggplot2::aes(x = 1.5, y = position, label = star), size = 6
    ) +
    ggplot2::facet_grid(variable ~ treatment, scales = "free_y", switch = "y") +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.05, 0.12))) +
    scale_ant_mound_vegetation("color") +
    project_theme() +
    ggplot2::labs(x = "ant mound", y = NULL) +
    ggplot2::theme(legend.position = "none", strip.placement = "outside")
}
