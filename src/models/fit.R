# The one statistical model used throughout, fitted to plot-level values: the
# effects of mowing, ant-mound vegetation and their interaction, with block.
# The response is a plot mean, or the on-mound minus off-mound difference.

fit_treatment_model <- function(plot_data, response) {
  formula <- stats::reformulate(
    c("mowing * ant_mound_vegetation", "block"), response = response
  )
  model <- stats::lm(formula, data = plot_data, na.action = stats::na.fail)
  if (model$rank != length(stats::coef(model)) || stats::df.residual(model) <= 0) {
    stop("Plot-level model is rank deficient or has no residual degrees of freedom.")
  }
  list(
    model = model,
    # Block-adjusted means of the four treatments, used for all comparisons
    means = emmeans::emmeans(model, ~ mowing * ant_mound_vegetation)
  )
}

# Two models per soil variable: the on-off difference and the off-mound value.
# `soil` is the output of on_off_differences().
fit_soil_models <- function(soil) {
  lapply(soil_variables(), function(variable) {
    list(
      difference = fit_treatment_model(soil, paste0(variable, "_difference")),
      off = fit_treatment_model(soil, paste0(variable, "_off"))
    )
  })
}

# Flatten the soil models into one named list
list_soil_models <- function(soil_models) {
  unlist(lapply(names(soil_models), function(outcome) {
    stats::setNames(
      soil_models[[outcome]][c("difference", "off")],
      paste(outcome, c("on-off difference", "off mound"))
    )
  }), recursive = FALSE)
}

# Fitted values and standardized residuals of every model, for the check plots.
# Panel titles are shortened from the model names.
model_check_data <- function(models) {
  data <- dplyr::bind_rows(lapply(names(models), function(outcome) {
    model <- models[[outcome]]$model
    standardized <- stats::rstandard(model)
    if (any(!is.finite(standardized))) {
      stop("Standardized residuals are unavailable for ", outcome, ".")
    }
    data.frame(
      outcome = outcome, fitted = stats::fitted(model), standardized = standardized,
      row.names = NULL
    )
  }))
  label <- sub(" on-off difference$", ": on − off", data$outcome)
  label <- sub("^off-mound (.*)$", "\\1: off mound", label)
  label <- sub("^(.*[^:]) off mound$", "\\1: off mound", label)
  label <- sub("^(available )?soil ", "\\1", label)
  renamed <- c(
    "bird abundance index" = "birds", "bird nest abundance" = "nests",
    "artificial-nest predation" = "predation: on − off",
    "ant-mound abundance" = "ant mounds"
  )
  label <- ifelse(label %in% names(renamed), renamed[label], label)
  data$outcome <- factor(label, levels = unique(label))
  data
}
