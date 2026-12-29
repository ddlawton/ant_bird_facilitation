# Save tables and figures for the website. Both return the file path so that
# `targets` can track the file.

save_table <- function(data, name) {
  path <- file.path("website/generated", paste0(name, ".csv"))
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(data, path, row.names = FALSE, na = "")
  path
}

# Width and height are in inches
save_figure <- function(plot, name, width, height) {
  path <- file.path("website/generated", paste0(name, ".png"))
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(
    path, plot = plot, width = width, height = height,
    dpi = project_config$plot$dpi
  )
  path
}
