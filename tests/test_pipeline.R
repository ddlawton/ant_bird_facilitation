# The pipeline results have the expected shape (needs targets::tar_make()).

design <- targets::tar_read(study_design)
checks <- targets::tar_read(model_checks)
letter_pairs <- read.csv("website/generated/letter_pairs.csv")
letter_groups <- read.csv("website/generated/letter_groups.csv")

stopifnot(
  nrow(design$plots) == 24,
  all(design$issues$status == "unverified"),
  nrow(targets::tar_read(bird_comparisons)) == 10,
  nrow(targets::tar_read(mound_use_comparisons)) == 10,
  nrow(targets::tar_read(habitat_comparisons)) == 22,
  nrow(targets::tar_read(predation_comparisons)) == 11,
  nrow(targets::tar_read(supporting_comparisons)) == 71,
  nrow(targets::tar_read(robustness_results)) == 27,
  nrow(letter_pairs) == 42,
  nrow(letter_groups) == 28,
  all(letter_groups$status == "available"),
  all(targets::tar_read(ant_mound_letters)$groups$status == "available"),
  nlevels(checks$outcome) == 21,
  nrow(checks) == 21 * 24
)

cat("Pipeline output checks passed\n")
