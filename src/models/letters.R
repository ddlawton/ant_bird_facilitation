# Figure letters: all six pairs among the four treatments. Treatments that share
# a letter do not differ (adjusted p >= 0.05). Both functions return
# list(groups = one row per treatment, pairs = one row per comparison).

letters_from_pairs <- function(groups, pairs) {
  if (nrow(pairs) != choose(nrow(groups), 2) ||
        anyNA(pairs$p_adjusted) || any(!is.finite(pairs$p_adjusted))) {
    groups$letter <- NA_character_
    groups$status <- "letters unavailable: at least one pair is not estimable"
    return(groups)
  }
  p <- pairs$p_adjusted
  names(p) <- paste(pairs$group_a, pairs$group_b, sep = "-")
  result <- multcompView::multcompLetters(p, threshold = 0.05)$Letters
  if (!setequal(names(result), groups$group_id)) {
    stop("Post-hoc letters do not match the groups being plotted.")
  }
  groups$letter <- unname(result[groups$group_id])
  groups$status <- "available"
  groups
}

# Tukey-adjusted letters from a fitted model. "a" goes to the largest mean.
treatment_letters <- function(fit, outcome) {
  family <- "four treatment groups"
  means <- fit$means[order(as.data.frame(fit$means)$emmean, decreasing = TRUE), ]
  groups <- as.data.frame(means)
  groups$group_id <- paste0("g", seq_len(nrow(groups)))
  labels <- apply(groups[c("mowing", "ant_mound_vegetation")], 1, paste, collapse = " ")
  combinations <- utils::combn(seq_len(nrow(groups)), 2)
  contrasts <- emmeans::contrast(means, method = "pairwise")
  unadjusted <- as.data.frame(summary(contrasts, infer = c(FALSE, TRUE), adjust = "none"))
  adjusted <- as.data.frame(summary(contrasts, infer = c(FALSE, TRUE), adjust = "tukey"))
  expected <- paste(labels[combinations[1, ]], labels[combinations[2, ]], sep = " - ")
  if (!identical(as.character(adjusted$contrast), expected) ||
        !identical(as.character(unadjusted$contrast), expected)) {
    stop("Post-hoc comparison order does not match the reference grid.")
  }
  pairs <- data.frame(
    outcome = outcome, family = family,
    group_a = groups$group_id[combinations[1, ]],
    group_b = groups$group_id[combinations[2, ]],
    comparison = expected, estimate = adjusted$estimate,
    p_value = unadjusted$p.value, p_adjusted = adjusted$p.value,
    adjustment = "tukey", status = "available", row.names = NULL
  )
  pairs$status[!is.finite(pairs$p_value) | !is.finite(pairs$p_adjusted)] <- "not estimable"
  groups <- letters_from_pairs(groups, pairs)
  groups$outcome <- outcome
  groups$family <- family
  list(groups = groups, pairs = pairs)
}

# Holm-adjusted letters for mound use, from paired t-tests
paired_letters <- function(mound_use) {
  columns <- c("unmowed_intact", "unmowed_removed", "mowed_intact", "mowed_removed")
  results <- lapply(unique(mound_use$outcome), function(outcome) {
    rows <- mound_use[mound_use$outcome == outcome, ]
    rows$treatment <- paste(rows$mowing, rows$ant_mound_vegetation, sep = "_")
    wide <- tidyr::pivot_wider(
      rows[c("block", "treatment", "percent_on")],
      names_from = treatment, values_from = percent_on
    )
    if (!all(columns %in% names(wide))) stop("A mound-use treatment group is missing.")
    groups <- data.frame(
      group_id = NA_character_,
      mowing = c("unmowed", "unmowed", "mowed", "mowed"),
      ant_mound_vegetation = c("intact", "removed", "intact", "removed"),
      outcome = paste(outcome, "on mounds"), family = "four treatment groups", row.names = NULL
    )
    # Order treatments from largest to smallest mean so "a" goes to the largest
    group_means <- vapply(columns, function(column) {
      if (all(is.na(wide[[column]]))) -Inf else mean(wide[[column]], na.rm = TRUE)
    }, numeric(1))
    ordering <- order(group_means, decreasing = TRUE)
    ordered <- columns[ordering]
    groups <- groups[ordering, ]
    groups$group_id <- paste0("g", seq_along(ordered))
    combinations <- utils::combn(seq_along(ordered), 2)
    pairs <- do.call(rbind, lapply(seq_len(ncol(combinations)), function(i) {
      pair <- combinations[, i]
      test <- paired_t_test(wide[[ordered[pair[1]]]] - wide[[ordered[pair[2]]]])
      data.frame(
        outcome = paste(outcome, "on mounds"), family = "four treatment groups",
        group_a = groups$group_id[pair[1]], group_b = groups$group_id[pair[2]],
        comparison = paste(ordered[pair], collapse = " - "),
        test[c("estimate", "p_value", "n_blocks", "status")], row.names = NULL
      )
    }))
    pairs$p_adjusted <- stats::p.adjust(pairs$p_value, method = "holm")
    pairs$adjustment <- "holm"
    if (anyNA(wide[ordered])) {
      groups$letter <- NA_character_
      groups$status <- "letters unavailable: incomplete plot-level groups"
    } else {
      groups <- letters_from_pairs(groups, pairs)
    }
    list(groups = groups, pairs = pairs)
  })
  list(
    groups = do.call(rbind, lapply(results, `[[`, "groups")),
    pairs = do.call(rbind, lapply(results, `[[`, "pairs"))
  )
}
