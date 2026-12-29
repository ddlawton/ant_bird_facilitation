# Model comparisons and p-value adjustment, checked against hand calculations.
source("tests/setup.R")

differences <- on_off_differences(
  summarise_locations(locations), c("cover", "height", "predation")
)
cover <- compare_locations(
  fit_treatment_model(differences, "cover_difference"),
  fit_treatment_model(differences, "cover_off"),
  "plant cover", "percentage points"
)
cell_mean <- function(column, mowing, vegetation) {
  mean(differences[[column]][
    differences$mowing == mowing & differences$ant_mound_vegetation == vegetation
  ])
}
estimate <- function(contrast) cover$estimate[cover$contrast == contrast]
mowing_intact <- cell_mean("cover_difference", "mowed", "intact") -
  cell_mean("cover_difference", "unmowed", "intact")
mowing_removed <- cell_mean("cover_difference", "mowed", "removed") -
  cell_mean("cover_difference", "unmowed", "removed")
stopifnot(
  nrow(cover) == 11,
  all(cover$n_blocks == 6),
  isTRUE(all.equal(
    estimate("on - off, intact, mowed"), cell_mean("cover_difference", "mowed", "intact")
  )),
  isTRUE(all.equal(estimate("mowed - unmowed on/off difference, intact"), mowing_intact)),
  isTRUE(all.equal(
    estimate("mowed - unmowed vegetation effect on on/off difference"),
    mowing_intact - mowing_removed
  )),
  isTRUE(all.equal(
    estimate("off-mound: mowed - unmowed, intact"),
    cell_mean("cover_off", "mowed", "intact") - cell_mean("cover_off", "unmowed", "intact")
  ))
)

# Holm within each response; interactions unadjusted; one comparison not reported
adjusted <- adjust_p_values(data.frame(
  outcome = c("a", "a", "a", "a", "b"),
  contrast = c("x", "y", "mowed - unmowed vegetation effect",
               "mowed - unmowed on/off difference, removed", "x"),
  p_value = c(0.01, 0.04, 0.03, 0.001, 0.04)
))
stopifnot(isTRUE(all.equal(adjusted$p_adjusted, c(0.02, 0.04, 0.03, NA, 0.04))))

# Mound use: a block with no value drops out of the paired comparisons using it
use <- summarise_mound_use(birds)
complete <- compare_mound_use(use)
use$percent_on[
  use$outcome == "nests" & use$block == use$block[1] &
    use$mowing == "mowed" & use$ant_mound_vegetation == "removed"
] <- NA_real_
incomplete <- compare_mound_use(use)
blocks <- function(contrast) {
  incomplete$n_blocks[
    incomplete$outcome == "nests on mounds" & incomplete$contrast == contrast
  ]
}
stopifnot(
  nrow(complete) == 10,
  all(complete$status == "available"),
  all(complete$n_blocks == 6),
  blocks("intact - removed, mowed") == 5,
  blocks("mowed - unmowed, intact") == 6
)

cat("Comparison checks passed\n")
