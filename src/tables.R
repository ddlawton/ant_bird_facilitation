# Summary tables shown on the Supporting results page.

# Number of observations per plot, block, treatment and in total
replication_summary <- function(initial, birds, locations) {
  treatment <- c("mowing", "ant_mound_vegetation")
  per_unit <- function(data, columns, amount) {
    totals <- stats::aggregate(amount, data[columns], sum)$x
    if (length(unique(totals)) != 1) stop("Replication is unbalanced.")
    totals[1]
  }
  rows <- list(
    list("Initial plant cover and height", "one baseline visit", initial, rep(1, nrow(initial))),
    list("Bird, nest and ant-mound surveys", "2018 and 2019", birds, rep(1, nrow(birds))),
    list("Vegetation and soil samples", "2018 and 2019, on and off mounds",
         locations, rep(1, nrow(locations))),
    list("Artificial nests deployed", "2018 and 2019, on and off mounds",
         locations, locations$total_nests)
  )
  dplyr::bind_rows(lapply(rows, function(row) {
    data.frame(
      data = row[[1]], sampled = row[[2]],
      per_plot = per_unit(row[[3]], c("block", treatment), row[[4]]),
      per_block = per_unit(row[[3]], "block", row[[4]]),
      per_treatment = per_unit(row[[3]], treatment, row[[4]]),
      total = sum(row[[4]])
    )
  }))
}

# Mean ± SE of each soil variable by treatment and mound location
soil_summary_table <- function(soil) {
  variables <- soil_variables()
  labels <- c(
    "Bulk density (g/cm³)", "pH", "Moisture (%)", "Available N (mg/kg)",
    "Available P (mg/kg)", "Temperature"
  )
  digits <- c(2, 2, 1, 1, 1, 1)
  treatments <- c("unmowed intact", "unmowed removed", "mowed intact", "mowed removed")
  dplyr::bind_rows(lapply(seq_along(variables), function(i) {
    dplyr::bind_rows(lapply(c("on", "off"), function(location) {
      cells <- vapply(treatments, function(treatment) {
        values <- soil[[variables[[i]]]][
          paste(soil$mowing, soil$ant_mound_vegetation) == treatment &
            soil$ant_mound == location
        ]
        sprintf("%.*f ± %.*f", digits[i], mean(values),
                digits[i], stats::sd(values) / sqrt(length(values)))
      }, character(1))
      data.frame(variable = labels[i], location = location, as.list(cells), check.names = FALSE)
    }))
  }))
}

# The interaction rows of the supporting comparisons, formatted for display
supporting_interaction_table <- function(comparisons) {
  selected <- comparisons[comparisons$contrast %in% c(
    "mowed - unmowed vegetation effect",
    "mowed - unmowed vegetation effect on on/off difference"
  ), ]
  data.frame(
    variable = selected$outcome,
    interaction = ifelse(
      selected$contrast == "mowed - unmowed vegetation effect",
      "mowing × vegetation", "mowing × vegetation × location"
    ),
    estimate = sprintf("%.2f", selected$estimate),
    interval = sprintf("%.2f to %.2f", selected$lower, selected$upper),
    p_value = format.pval(selected$p_value, digits = 2, eps = 0.001)
  )
}
