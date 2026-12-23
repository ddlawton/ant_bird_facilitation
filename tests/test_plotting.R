source("src/utils/config.R")
source("src/utils/plot_utils.R")
source("src/utils/model_utils.R")
source("src/analyses/bird_nest_interactions.R")
source("src/analyses/habitat_structure.R")

grDevices::pdf(file = NULL)

data <- factor_levels(data.frame(
  mowing = rep(c("unmowed", "mowed"), each = 2),
  ant_mound = rep(c("on", "off"), each = 2),
  ant_mound_vegetation = rep(c("intact", "removed"), 2),
  value = c(0, 25, 75, 100)
))
result <- list(comparisons = data.frame(
  mowing = data$mowing,
  ant_mound = data$ant_mound,
  ant_mound_vegetation = data$ant_mound_vegetation,
  emmean = data$value,
  .group = c(" a ", " b ", " a ", " b ")
))

plot <- plot_bird_nest_panel(data, result, "value", "value", 100, show_x = TRUE)
built <- ggplot2::ggplot_build(plot)
stopifnot(
  length(na.omit(built$layout$panel_params[[1]]$y$get_breaks())) > 0,
  identical(built$data[[2]]$x, built$data[[3]]$x),
  length(unique(built$data[[2]]$x)) == 4,
  all(built$data[[3]]$y > max(data$value)),
  all(built$data[[3]]$y < built$layout$panel_params[[1]]$y.range[2]),
  identical(built$data[[3]]$label, c("a", "b", "a", "b"))
)

percent_data <- data
percent_data$value <- data$value / 100 + 0.0001
percent_result <- result
percent_result$comparisons$emmean <- percent_data$value
percent_plot <- plot_bird_nest_panel(
  percent_data, percent_result, "value", "value (%)", 100,
  show_x = TRUE, percent = TRUE
)
percent_built <- ggplot2::ggplot_build(percent_plot)
stopifnot(
  isTRUE(all.equal(percent_built$data[[1]]$y, data$value)),
  isTRUE(all.equal(percent_built$data[[2]]$y, data$value)),
  all(seq(0, 100, 25) %in% percent_built$layout$panel_params[[1]]$y$get_breaks())
)

panels <- list(
  bird_abundance = plot, bird_nests = plot,
  birds_on_mounds = plot, nests_on_mounds = plot
)
layout <- patchwork::patchworkGrob(assemble_bird_nest_figure(panels))$layout
guide <- layout[layout$name == "guide-box", ]
panel_rows <- layout$t[grepl("^panel-[0-9]+$", layout$name)]
stopifnot(nrow(guide) == 1, guide$t > max(panel_rows))

height_plot <- plot_habitat_split(
  data, "value", result, "value", 100, "unmowed"
)
height_built <- ggplot2::ggplot_build(height_plot)
stopifnot(
  identical(height_built$data[[2]]$x, height_built$data[[3]]$x),
  all(height_built$data[[3]]$y > max(data$value)),
  all(height_built$data[[3]]$y < height_built$layout$panel_params[[1]]$y.range[2])
)

grDevices::dev.off()
cat("Plotting regression checks passed\n")
