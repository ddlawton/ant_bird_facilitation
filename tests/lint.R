# Style check for all R code (settings in .lintr): Rscript tests/lint.R

lints <- lintr::lint_dir(".", exclusions = list("renv"))
if (length(lints) > 0) {
  print(lints)
  stop(length(lints), " lint finding(s).")
}
cat("Lint checks passed\n")
