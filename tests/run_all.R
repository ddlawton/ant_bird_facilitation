# Run after targets::tar_make(): Rscript tests/run_all.R
# (test_website.R is separate because it needs the rendered website.)

for (test in c("test_data.R", "test_comparisons.R", "test_figures.R", "test_pipeline.R")) {
  source(file.path("tests", test), local = new.env())
}
