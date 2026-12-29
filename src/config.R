# Shared settings: treatment order, colours, labels and figure sizing.
# Change a value here and every figure follows.

project_config <- list(
  # The order treatments appear in figures, tables and models
  factors = list(
    mowing = c("unmowed", "mowed"),
    ant_mound = c("on", "off"),
    ant_mound_vegetation = c("intact", "removed")
  ),
  labels = list(
    ant_mound_vegetation = "ant-mound vegetation"
  ),
  colors = list(
    ant_mound_vegetation = c(intact = "#2A6F97", removed = "#E09F3E")
  ),
  plot = list(
    raw_point_size = 1.8,
    raw_point_alpha = 0.35,
    raw_jitter_width = 0.18,
    marginal_point_size = 3.2, # treatment-mean diamonds
    base_size = 11, # text size (pt)
    dpi = 300
  )
)

# Apply the treatment order above to any matching columns
factor_levels <- function(data) {
  for (column in names(project_config$factors)) {
    if (column %in% names(data)) {
      data[[column]] <- factor(data[[column]], levels = project_config$factors[[column]])
    }
  }
  data
}
