# The planned comparisons behind the results tables: each returns a difference,
# its 95% CI, a p-value and a Holm-adjusted p-value (p_adjusted).
#
# Comparison names read as subtraction: "intact - removed, mowed" is intact
# minus removed, within mowed plots.

# Which treatment means are added (+1) or subtracted (-1) for each comparison.
# Set `location = TRUE` when the model response is an on - off difference.
comparison_weights <- function(grid, location = FALSE) {
  mowing <- ifelse(grid$mowing == "mowed", 1, -1)
  vegetation <- ifelse(grid$ant_mound_vegetation == "intact", 1, -1)
  intact <- grid$ant_mound_vegetation == "intact"
  removed <- grid$ant_mound_vegetation == "removed"
  unmowed <- grid$mowing == "unmowed"
  mowed <- grid$mowing == "mowed"
  if (location) {
    list(
      "on - off, intact, unmowed" = intact * unmowed,
      "on - off, intact, mowed" = intact * mowed,
      "on - off, removed, unmowed" = removed * unmowed,
      "on - off, removed, mowed" = removed * mowed,
      "mowed - unmowed on/off difference, intact" = mowing * intact,
      "mowed - unmowed on/off difference, removed" = mowing * removed,
      "intact - removed on/off difference, unmowed" = vegetation * unmowed,
      "intact - removed on/off difference, mowed" = vegetation * mowed,
      "mowed - unmowed vegetation effect on on/off difference" = mowing * vegetation
    )
  } else {
    list(
      "intact - removed, unmowed" = vegetation * unmowed,
      "intact - removed, mowed" = vegetation * mowed,
      "mowed - unmowed vegetation effect" = mowing * vegetation, # interaction
      "mowed - unmowed, intact" = mowing * intact,
      "mowed - unmowed, removed" = mowing * removed
    )
  }
}

# Holm adjustment within each response across the reported specific comparisons;
# each interaction is a single test and keeps its own p-value.
adjust_p_values <- function(comparisons) {
  interaction <- grepl("vegetation effect", comparisons$contrast)
  reported <- comparisons$contrast != "mowed - unmowed on/off difference, removed"
  comparisons$p_adjusted <- ifelse(interaction, comparisons$p_value, NA_real_)
  for (outcome in unique(comparisons$outcome)) {
    family <- which(comparisons$outcome == outcome & !interaction & reported)
    comparisons$p_adjusted[family] <-
      stats::p.adjust(comparisons$p_value[family], method = "holm")
  }
  comparisons
}

# All comparisons from one fitted model (p-values not yet adjusted)
compare_treatments <- function(fit, outcome, units, location = FALSE) {
  grid <- as.data.frame(fit$means)
  weights <- comparison_weights(grid, location)
  result <- as.data.frame(summary(
    emmeans::contrast(fit$means, weights, adjust = "none"), infer = c(TRUE, TRUE)
  ))
  data.frame(
    outcome = outcome, contrast = result$contrast, estimate = result$estimate,
    lower = result$lower.CL, upper = result$upper.CL, p_value = result$p.value,
    units = units, n_blocks = length(unique(stats::model.frame(fit$model)$block)),
    method = "blocked Gaussian model", status = "available", row.names = NULL
  )
}

# On/off mound comparisons, plus the effect of mowing away from mounds
compare_locations <- function(difference_fit, off_fit, outcome, units) {
  difference <- compare_treatments(difference_fit, outcome, units, location = TRUE)
  off <- compare_treatments(off_fit, outcome, units)
  off <- off[off$contrast %in% c("mowed - unmowed, intact", "mowed - unmowed, removed"), ]
  off$contrast <- paste("off-mound:", off$contrast)
  adjust_p_values(rbind(difference, off))
}

# One-sample t-test on within-block differences; blocks with no value are dropped
paired_t_test <- function(differences) {
  differences <- as.numeric(differences[!is.na(differences)])
  n <- length(differences)
  status <- if (n < 2) {
    "fewer than two complete block contrasts"
  } else if (stats::sd(differences) == 0) {
    "constant block contrasts; test unavailable"
  } else {
    "available"
  }
  test <- if (status == "available") stats::t.test(differences) else NULL
  data.frame(
    estimate = if (n > 0) mean(differences) else NA_real_,
    lower = if (is.null(test)) NA_real_ else unname(test$conf.int[1]),
    upper = if (is.null(test)) NA_real_ else unname(test$conf.int[2]),
    p_value = if (is.null(test)) NA_real_ else test$p.value,
    n_blocks = n, status = status
  )
}

# Mound use is compared with paired t-tests rather than the model, because
# some plot-years have no nests
compare_mound_use <- function(mound_use) {
  wide <- mound_use |>
    dplyr::mutate(treatment = paste(mowing, ant_mound_vegetation, sep = "_")) |>
    dplyr::select(block, outcome, treatment, percent_on) |>
    tidyr::pivot_wider(names_from = treatment, values_from = percent_on)
  # Weights follow the order of `columns`
  columns <- c("unmowed_intact", "unmowed_removed", "mowed_intact", "mowed_removed")
  weights <- list(
    "intact - removed, unmowed" = c(1, -1, 0, 0),
    "intact - removed, mowed" = c(0, 0, 1, -1),
    "mowed - unmowed vegetation effect" = c(-1, 1, 1, -1),
    "mowed - unmowed, intact" = c(-1, 0, 1, 0),
    "mowed - unmowed, removed" = c(0, -1, 0, 1)
  )
  adjust_p_values(do.call(rbind, lapply(unique(wide$outcome), function(outcome) {
    rows <- wide[wide$outcome == outcome, ]
    do.call(rbind, lapply(names(weights), function(contrast) {
      used <- weights[[contrast]] != 0
      test <- paired_t_test(as.matrix(rows[columns[used]]) %*% weights[[contrast]][used])
      data.frame(
        outcome = paste(outcome, "on mounds"), contrast = contrast,
        test[c("estimate", "lower", "upper", "p_value")],
        units = "percentage points", n_blocks = test$n_blocks,
        method = "paired block contrasts", status = test$status, row.names = NULL
      )
    }))
  })))
}

# Ant-mound abundance and soil comparisons for the supporting page
compare_supporting <- function(mound_fit, soil_models) {
  units <- c(
    "soil bulk density" = "g/cm3", "soil pH" = "pH units",
    "soil moisture" = "percentage points",
    "available soil nitrogen" = "mg/kg", "available soil phosphorus" = "mg/kg",
    "soil temperature" = "recorded temperature units (unverified)"
  )
  soil <- lapply(names(soil_models), function(outcome) {
    model <- soil_models[[outcome]]
    compare_locations(model$difference, model$off, outcome, units[[outcome]])
  })
  dplyr::bind_rows(
    adjust_p_values(
      compare_treatments(mound_fit, "ant-mound abundance", "mounds per surveyed 2 ha")
    ),
    dplyr::bind_rows(soil)
  )
}
