# Import, data checks, plot summaries and replication counts.
source("tests/setup.R")

# Import and checks
design <- validate_study_design(initial, birds, locations, averages)
stopifnot(nrow(initial) == 24, nrow(birds) == 48, nrow(locations) == 96, nrow(design$plots) == 24)

check_fails <- function(initial_data = initial, bird_data = birds, location_data = locations) {
  fails(validate_study_design(initial_data, bird_data, location_data, averages))
}
negative_nests <- birds
negative_nests$bird_nest_num_plot[1] <- -1
too_many_on_mounds <- birds
too_many_on_mounds$num_of_birds_on_ant_mound_num_plot[1] <-
  birds$bird_abundance_num_plot[1] + 1
too_many_predated <- locations
too_many_predated$predated_nests[1] <- locations$total_nests[1] + 1
negative_height <- locations
negative_height$plant_height_cm[1] <- -1
missing_soil <- locations
missing_soil$soil_ph[1] <- NA_real_
changed_value <- birds
changed_value$ant_mound_abundance_no_plot[1] <- birds$ant_mound_abundance_no_plot[1] + 1
stopifnot(
  check_fails(initial_data = initial[-1, ]),
  check_fails(location_data = locations[-1, ]),
  check_fails(bird_data = negative_nests),
  check_fails(bird_data = too_many_on_mounds),
  check_fails(location_data = too_many_predated),
  check_fails(location_data = negative_height),
  check_fails(location_data = missing_soil),
  check_fails(bird_data = changed_value) # no longer matches the workbook average
)

# Plot means average the two years
soil <- summarise_soil(locations)
first <- soil[1, ]
keys <- c("block", "mowing", "ant_mound_vegetation", "ant_mound")
annual <- merge(locations, first[keys])
differences <- on_off_differences(soil, unname(soil_variables()))
stopifnot(
  nrow(soil) == 48,
  nrow(differences) == 24,
  isTRUE(all.equal(first$soil_ph, mean(annual$soil_ph))),
  isTRUE(all.equal(
    differences$soil_ph_difference,
    differences$soil_ph_on - differences$soil_ph_off
  ))
)

# A year without nests is left out of the percentage, not counted as 0%
use <- summarise_mound_use(birds)
one_year <- use[use$outcome == "nests" & use$observed_years == 1, ][1, ]
same_plot <- birds$block == one_year$block & birds$mowing == one_year$mowing &
  birds$ant_mound_vegetation == one_year$ant_mound_vegetation
observed <- birds[same_plot & birds$bird_nest_num_plot > 0, ]
no_nests <- birds
no_nests$bird_nest_num_plot[same_plot] <- 0
no_nests$num_of_bird_nests_on_ant_mound_num_plot[same_plot] <- 0
empty <- summarise_mound_use(no_nests)
empty <- merge(empty, one_year[c("block", "mowing", "ant_mound_vegetation", "outcome")])
stopifnot(
  nrow(use) == 48,
  sum(use$observed_years == 1) == 3,
  isTRUE(all.equal(
    one_year$percent_on,
    100 * observed$num_of_bird_nests_on_ant_mound_num_plot / observed$bird_nest_num_plot
  )),
  empty$observed_years == 0,
  is.na(empty$percent_on)
)

# Replication table
replication <- replication_summary(initial, birds, locations)
stopifnot(
  identical(replication$per_block, c(4, 8, 16, 160)),
  identical(replication$total, c(24, 48, 96, 960)),
  fails(replication_summary(initial[-1, ], birds, locations))
)

cat("Data checks passed\n")
