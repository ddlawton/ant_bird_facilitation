# Residual and Q-Q plots for every model (input: model_check_data()).

plot_residual_checks <- function(checks) {
  ggplot2::ggplot(checks, ggplot2::aes(x = fitted, y = standardized)) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
    ggplot2::geom_hline(yintercept = c(-2, 2), linetype = "dotted", color = "grey60") +
    ggplot2::geom_point(
      size = project_config$plot$raw_point_size,
      color = project_config$colors$ant_mound_vegetation[["intact"]], alpha = 0.8
    ) +
    ggplot2::facet_wrap(~ outcome, ncol = 3, scales = "free_x") +
    project_theme() +
    ggplot2::labs(x = "fitted value", y = "standardized residual")
}

plot_qq_checks <- function(checks) {
  ggpubr::ggqqplot(
    checks, x = "standardized", facet.by = "outcome", scales = "free", ncol = 3,
    color = project_config$colors$ant_mound_vegetation[["intact"]],
    conf.int = TRUE, size = 1.3, ggtheme = project_theme()
  ) +
    ggplot2::labs(x = "normal quantile", y = "standardized residual")
}
