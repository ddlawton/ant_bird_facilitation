fit_glmm <- function(formula, data, family = gaussian()) {
  glmmTMB::glmmTMB(
    formula = formula,
    data = data,
    family = family
  )
}

model_diagnostics <- function(model) {
  residuals <- DHARMa::simulateResiduals(model)
  plot(residuals)
  residuals
}

marginal_means <- function(model, specs, adjust = "tukey", decreasing = FALSE) {
  estimates <- emmeans::emmeans(model, specs = specs, type = "response")
  comparisons <- if (inherits(specs, "formula")) {
    multcomp::cld(
      estimates,
      Letters = letters,
      adjust = adjust,
      decreasing = decreasing
    )
  } else {
    estimates
  }

  list(emmeans = estimates, comparisons = comparisons)
}

model_overview <- function(model, model_name) {
  log_likelihood <- tryCatch(as.numeric(stats::logLik(model)), error = function(error) NA_real_)
  family_name <- tryCatch(
    paste(stats::family(model)$family, stats::family(model)$link, sep = "/"),
    error = function(error) "unknown"
  )

  data.frame(
    model = model_name,
    family = family_name,
    n = stats::nobs(model),
    aic = stats::AIC(model),
    log_likelihood = log_likelihood
  )
}

model_coefficients <- function(model, model_name) {
  coefficient_blocks <- stats::coef(summary(model))
  coefficients <- if ("cond" %in% names(coefficient_blocks)) {
    coefficient_blocks$cond
  } else {
    coefficient_blocks
  }

  result <- as.data.frame(coefficients)
  result$term <- rownames(result)
  rownames(result) <- NULL
  result$model <- model_name

  numeric_columns <- setdiff(names(result), c("model", "term"))
  if (length(numeric_columns) < 4) {
    stop("could not identify estimate, standard error, statistic, and p-value columns")
  }

  numeric_columns <- numeric_columns[seq_len(4)]
  result <- result[, c("model", "term", numeric_columns), drop = FALSE]
  names(result)[3:6] <- c("estimate", "std_error", "statistic", "p_value")
  result
}
