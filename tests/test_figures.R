# Figure letters, significance stars and what the plots actually draw.
source("tests/setup.R")

bird_means <- summarise_birds(birds)
bird_fit <- fit_treatment_model(bird_means, "bird_abundance_num_plot")
bird_letters <- treatment_letters(bird_fit, "bird abundance index")
use <- summarise_mound_use(birds)
use_letters <- paired_letters(use)
location_means <- summarise_locations(locations)
differences <- on_off_differences(location_means, c("cover", "height", "predation"))
predation_fit <- fit_treatment_model(differences, "predation_difference")
predation_letters <- treatment_letters(predation_fit, "predation")

# Treatments share a letter exactly when their adjusted p >= 0.05
check_letters <- function(result) {
  for (i in seq_len(nrow(result$pairs))) {
    pair <- result$pairs[i, ]
    groups <- result$groups[result$groups$outcome == pair$outcome, ]
    letters_of <- function(id) strsplit(groups$letter[groups$group_id == id], "")[[1]]
    shared <- length(intersect(letters_of(pair$group_a), letters_of(pair$group_b))) > 0
    stopifnot(identical(shared, pair$p_adjusted >= 0.05))
  }
}
check_letters(bird_letters)
check_letters(use_letters)
check_letters(predation_letters)
for (outcome in unique(use_letters$pairs$outcome)) {
  pairs <- use_letters$pairs[use_letters$pairs$outcome == outcome, ]
  stopifnot(isTRUE(all.equal(pairs$p_adjusted, stats::p.adjust(pairs$p_value, method = "holm"))))
}

incomplete <- use
incomplete$percent_on[
  incomplete$outcome == "nests" & incomplete$block == incomplete$block[1] &
    incomplete$mowing == "mowed" & incomplete$ant_mound_vegetation == "removed"
] <- NA_real_
nest_groups <- paired_letters(incomplete)$groups
nest_groups <- nest_groups[nest_groups$outcome == "nests on mounds", ]
stopifnot(all(nest_groups$status == "letters unavailable: incomplete plot-level groups"))

# Stars mark only the on/off differences that are significant
stars <- on_off_stars(
  adjust_p_values(compare_treatments(predation_fit, "predation", "points", location = TRUE)),
  "predation"
)
stopifnot(identical(paste(stars$mowing, stars$ant_mound_vegetation)[stars$star == "*"],
                    "mowed intact"))

labels <- ggplot2::ggplot_build(plot_difference_outcome(
  differences, "predation_difference", "difference", predation_letters$groups, stars, 0.013
))$data[[5]]
mowed_intact <- predation_letters$groups$letter[
  predation_letters$groups$mowing == "mowed" &
    predation_letters$groups$ant_mound_vegetation == "intact"
]
stopifnot(
  nrow(labels) == 4,
  # mowed is x = 2 and intact sits to its left
  labels$label[which.min(abs(labels$x - 1.825))] == paste0(mowed_intact, "*"),
  sum(grepl("*", labels$label, fixed = TRUE)) == 1
)

layers <- ggplot2::ggplot_build(
  plot_location_outcome(location_means, "predation", "predation", TRUE)
)$data
stopifnot(nrow(layers[[1]]) == 48, nrow(layers[[2]]) == 48, nrow(layers[[3]]) == 8)

# Error bars are not clipped at 100%
wide <- location_means
wide$cover[wide$mowing == "unmowed" & wide$ant_mound_vegetation == "intact" &
             wide$ant_mound == "on"] <- c(0, 100, 100, 100, 100, 100)
intervals <- ggplot2::ggplot_build(
  plot_location_outcome(wide, "cover", "cover", TRUE)
)$data[[3]]
stopifnot(any(intervals$ymax > 100, na.rm = TRUE))

cat("Figure checks passed\n")
