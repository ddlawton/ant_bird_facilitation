# Figures on the Results page. Circles are plots, diamonds are treatment means,
# bars are 95% CI.

# A plot-level value in the four treatments, with optional letters.
# Also used for ant-mound and baseline vegetation figures.
plot_treatment_outcome <- function(data, value, y_label, percent = FALSE, groups = NULL) {
  data <- data[!is.na(data[[value]]), ]
  plot <- ggplot2::ggplot(
    data, ggplot2::aes(x = mowing, y = .data[[value]],
                       color = ant_mound_vegetation, fill = ant_mound_vegetation)
  ) +
    grouped_raw_points() +
    ggplot2::stat_summary(
      fun.data = mean_ci, geom = "errorbar", width = 0.12,
      position = ggplot2::position_dodge(width = 0.7), color = "black"
    ) +
    ggplot2::stat_summary(
      fun = mean, geom = "point", position = ggplot2::position_dodge(width = 0.7),
      size = project_config$plot$marginal_point_size, shape = 23, color = "black"
    ) +
    scale_ant_mound_vegetation("color") +
    scale_ant_mound_vegetation("fill") +
    project_theme() +
    ggplot2::labs(x = "mowing", y = y_label)
  if (!is.null(groups)) {
    # Place each letter above the highest point or error bar of its treatment
    tops <- data |>
      dplyr::group_by(mowing, ant_mound_vegetation) |>
      dplyr::summarise(
        top = max(max(.data[[value]]), mean_ci(.data[[value]])$ymax, na.rm = TRUE),
        .groups = "drop"
      )
    labels <- dplyr::left_join(groups, tops, by = c("mowing", "ant_mound_vegetation"))
    labels <- labels[!is.na(labels$letter), ]
    if (anyNA(labels$top)) stop("Cannot position letters without treatment observations.")
    padding <- if (percent) 4 else max(1, max(data[[value]]) * 0.06)
    plot <- plot + ggplot2::geom_text(
      data = labels,
      ggplot2::aes(x = mowing, y = top + padding, label = letter, group = ant_mound_vegetation),
      inherit.aes = FALSE, position = ggplot2::position_dodge(width = 0.7),
      size = 4, show.legend = FALSE
    )
  }
  if (percent) {
    plot + ggplot2::expand_limits(y = c(0, 100)) +
      ggplot2::scale_y_continuous(breaks = seq(0, 100, 25))
  } else {
    plot + ggplot2::expand_limits(y = 0)
  }
}

plot_birds <- function(bird_means, bird_groups, nest_groups) {
  patchwork::wrap_plots(
    plot_treatment_outcome(bird_means, "bird_abundance_num_plot",
                           "bird observations per plot-year", groups = bird_groups),
    plot_treatment_outcome(bird_means, "bird_nest_num_plot",
                           "nests per surveyed plot-year", groups = nest_groups),
    ncol = 2, guides = "collect"
  ) & ggplot2::theme(legend.position = "bottom")
}

plot_mound_use <- function(mound_use, groups) {
  panel <- function(outcome, y_label) {
    plot_treatment_outcome(
      mound_use[mound_use$outcome == outcome, ], "percent_on", y_label, TRUE,
      groups[groups$outcome == paste(outcome, "on mounds"), ]
    )
  }
  patchwork::wrap_plots(
    panel("bird observations", "bird observations on mounds (%)"),
    panel("nests", "nests on mounds (%)"),
    ncol = 2, guides = "collect"
  ) & ggplot2::theme(legend.position = "bottom")
}

# "*" for each treatment whose on/off mound difference has adjusted p < 0.05
on_off_stars <- function(comparisons, outcome) {
  pattern <- "^on - off, (intact|removed), (unmowed|mowed)$"
  rows <- comparisons[comparisons$outcome == outcome & grepl(pattern, comparisons$contrast), ]
  if (nrow(rows) != 4) stop("Expected four on/off comparisons for ", outcome, ".")
  data.frame(
    mowing = sub(pattern, "\\2", rows$contrast),
    ant_mound_vegetation = sub(pattern, "\\1", rows$contrast),
    star = ifelse(!is.na(rows$p_adjusted) & rows$p_adjusted < 0.05, "*", "")
  )
}

# Panel titles such as "mowed / intact" (on two lines)
treatment_label <- function(data) {
  treatments <- c("unmowed intact", "unmowed removed", "mowed intact", "mowed removed")
  factor(paste(data$mowing, data$ant_mound_vegetation), levels = treatments,
         labels = sub(" ", "\n", treatments))
}

# Values on and off mounds; lines join the two locations within a plot
plot_location_outcome <- function(data, value, y_label, percent = FALSE) {
  data$treatment <- treatment_label(data)
  plot <- ggplot2::ggplot(
    data, ggplot2::aes(x = ant_mound, y = .data[[value]], group = block,
                       color = ant_mound_vegetation)
  ) +
    ggplot2::geom_line(alpha = 0.35) +
    ggplot2::geom_point(size = project_config$plot$raw_point_size, alpha = 0.6) +
    ggplot2::stat_summary(
      ggplot2::aes(group = 1), fun.data = mean_ci, geom = "errorbar",
      width = 0.1, color = "black"
    ) +
    ggplot2::stat_summary(
      ggplot2::aes(group = 1), fun = mean, geom = "point", shape = 23,
      fill = "white", color = "black", size = project_config$plot$marginal_point_size
    ) +
    ggplot2::facet_wrap(~ treatment, nrow = 1) +
    scale_ant_mound_vegetation("color") +
    project_theme() +
    ggplot2::labs(x = "ant mound", y = y_label) +
    ggplot2::theme(legend.position = "none")
  if (percent) {
    plot + ggplot2::expand_limits(y = c(0, 100)) +
      ggplot2::scale_y_continuous(breaks = seq(0, 100, 25))
  } else {
    plot + ggplot2::expand_limits(y = 0)
  }
}

# On - off differences, labelled with letters (compare treatments) and stars
# (difference from zero), plus the interaction p-value
plot_difference_outcome <- function(differences, column, y_label, groups, stars,
                                    interaction_p) {
  differences <- factor_levels(differences)
  labels <- dplyr::left_join(
    dplyr::mutate(
      as.data.frame(groups)[c("mowing", "ant_mound_vegetation", "letter")],
      dplyr::across(c(mowing, ant_mound_vegetation), as.character)
    ),
    stars, by = c("mowing", "ant_mound_vegetation")
  )
  if (anyNA(labels$star)) stop("Every treatment needs an on/off comparison.")
  labels <- factor_levels(labels[!is.na(labels$letter), ])
  limits <- range(differences[[column]], 0)
  padding <- 0.12 * diff(limits)
  position <- ggplot2::position_dodge(width = 0.7)
  ggplot2::ggplot(
    differences, ggplot2::aes(x = mowing, y = .data[[column]],
                              color = ant_mound_vegetation, fill = ant_mound_vegetation)
  ) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
    grouped_raw_points() +
    ggplot2::stat_summary(
      fun.data = mean_ci, geom = "errorbar", width = 0.12,
      position = position, color = "black"
    ) +
    ggplot2::stat_summary(
      fun = mean, geom = "point", position = position,
      size = project_config$plot$marginal_point_size, shape = 23, color = "black"
    ) +
    ggplot2::geom_text(
      data = labels,
      ggplot2::aes(x = mowing, y = limits[2] + padding, label = paste0(letter, star),
                   group = ant_mound_vegetation),
      inherit.aes = FALSE, position = position, size = 4.5
    ) +
    ggplot2::annotate(
      "text", x = 0.5, y = limits[1] - padding, hjust = 0, size = 3.3,
      label = paste(
        "mowing × vegetation: p",
        if (interaction_p < 0.001) "< 0.001" else sprintf("= %.3f", interaction_p)
      )
    ) +
    scale_ant_mound_vegetation("color") +
    scale_ant_mound_vegetation("fill") +
    project_theme() +
    ggplot2::labs(x = "mowing", y = y_label)
}

# The pair of panels (values, then differences) for one on/off response
location_panels <- function(locations, differences, value, outcome, y_label,
                            difference_label, groups, comparisons, percent = FALSE) {
  stars <- on_off_stars(comparisons, outcome)
  interaction_p <- comparisons$p_value[
    comparisons$outcome == outcome &
      comparisons$contrast == "mowed - unmowed vegetation effect on on/off difference"
  ]
  list(
    plot_location_outcome(locations, value, y_label, percent),
    plot_difference_outcome(
      differences, paste0(value, "_difference"), difference_label, groups, stars, interaction_p
    )
  )
}

plot_habitat <- function(locations, differences, cover_groups, height_groups, comparisons) {
  cover <- location_panels(
    locations, differences, "cover", "plant cover", "plant cover (%)",
    "cover on mound − off mound\n(percentage points)", cover_groups, comparisons, TRUE
  )
  height <- location_panels(
    locations, differences, "height", "plant height", "plant height (cm)",
    "height on mound − off mound\n(cm)", height_groups, comparisons
  )
  cover[[2]] <- cover[[2]] + ggplot2::theme(legend.position = "none")
  patchwork::wrap_plots(c(cover, height), ncol = 1) +
    patchwork::plot_annotation(tag_levels = "A")
}

plot_predation <- function(locations, differences, groups, comparisons) {
  panels <- location_panels(
    locations, differences, "predation", "artificial-nest predation",
    "artificial nests predated (%)", "predation on mound − off mound\n(percentage points)",
    groups, comparisons, TRUE
  )
  patchwork::wrap_plots(panels, ncol = 1, heights = c(1, 1.2)) +
    patchwork::plot_annotation(tag_levels = "A")
}
