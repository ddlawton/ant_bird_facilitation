# The rendered pages contain the expected sections, tables, figures and downloads.
# Run after: quarto render website

html <- paste(readLines("website/_site/results.html", warn = FALSE), collapse = "\n")
methods_html <- paste(readLines("website/_site/methods.html", warn = FALSE), collapse = "\n")
supporting_html <- paste(readLines("website/_site/supporting.html", warn = FALSE), collapse = "\n")
count_tags <- function(tag) {
  matches <- gregexpr(paste0("<", tag, "\\b"), html, perl = TRUE)[[1]]
  if (matches[1] < 0) 0L else length(matches)
}

bird <- targets::tar_read(bird_comparisons)
use <- targets::tar_read(mound_use_comparisons)
habitat <- targets::tar_read(habitat_comparisons)
predation <- targets::tar_read(predation_comparisons)
headings <- c(
  "Mound vegetation buffered birds and nests against mowing",
  "Birds used mounds more in mowed plots",
  "Intact mounds remained taller than their surroundings",
  "Intact mound vegetation lowered nest predation in mowed plots"
)
positions <- vapply(headings, function(heading) regexpr(heading, html, fixed = TRUE)[1], integer(1))
treatment_comparisons <- c(
  "intact - removed, unmowed", "intact - removed, mowed",
  "mowed - unmowed, intact", "mowed - unmowed, removed",
  "mowed - unmowed vegetation effect"
)
location_comparisons <- c(
  "on - off, intact, unmowed", "on - off, intact, mowed",
  "on - off, removed, unmowed", "on - off, removed, mowed",
  "intact - removed on/off difference, unmowed",
  "intact - removed on/off difference, mowed",
  "mowed - unmowed on/off difference, intact",
  "mowed - unmowed vegetation effect on on/off difference",
  "off-mound: mowed - unmowed, intact", "off-mound: mowed - unmowed, removed"
)
assets <- c(
  "birds.png", "mound_use.png", "habitat.png", "predation.png",
  "bird_comparisons.csv", "mound_use_comparisons.csv", "habitat_comparisons.csv",
  "predation_comparisons.csv", "study_design_plots.csv", "study_design_issues.csv",
  "letter_pairs.csv", "letter_groups.csv"
)
supporting_assets <- c(
  "supporting_initial_plants.png", "supporting_ant_mounds.png", "supporting_soil.png",
  "residual_checks.png", "qq_checks.png",
  "supporting_comparisons.csv", "ant_mound_letter_pairs.csv", "robustness.csv"
)
captions <- c(
  paste0("Figure&nbsp;", 1:4), paste0("Table&nbsp;", 1:4)
)
supporting_captions <- c(
  paste0("Figure S", 1:5), paste0("Table S", 1:4)
)
stopifnot(
  count_tags("table") == 4,
  count_tags("tr") == sum(bird$contrast %in% treatment_comparisons) +
    sum(use$contrast %in% treatment_comparisons) +
    sum(habitat$contrast %in% location_comparisons) +
    sum(predation$contrast %in% location_comparisons) + 4,
  all(positions > 0),
  all(diff(positions) > 0),
  all(file.exists(file.path("website/_site/generated", assets))),
  all(file.exists(file.path("website/_site/generated", supporting_assets))),
  all(vapply(captions, grepl, logical(1), x = html, fixed = TRUE)),
  all(vapply(supporting_captions, grepl, logical(1), x = supporting_html, fixed = TRUE)),
  !grepl("quarto-unresolved-ref", paste(html, supporting_html), fixed = TRUE),
  grepl("before the treatments", supporting_html, fixed = TRUE),
  grepl("Robustness of main findings", supporting_html, fixed = TRUE),
  grepl("not a formal test of differences", supporting_html, fixed = TRUE),
  grepl("Holm-adjusted within each response", html, fixed = TRUE),
  grepl("mowing × vegetation interaction", html, fixed = TRUE),
  grepl("mowing × vegetation interaction on on − off", html, fixed = TRUE),
  grepl("&lt;\\s*0\\.001", html, perl = TRUE),
  !grepl("Comparing repeated-measures models", html, fixed = TRUE),
  any(grepl('id="ref-targets"', methods_html, fixed = TRUE))
)

cat("Website output checks passed\n")
