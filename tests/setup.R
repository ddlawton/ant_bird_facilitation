# Shared by the tests: load the functions and the field data.
# Run tests from the repository root.

targets::tar_source("src")

workbook <- "data/raw/All raw data_ant_bird facilitation_.xls"
initial <- import_initial_plants(workbook)
birds <- import_birds(workbook)
locations <- import_locations(workbook)
averages <- import_workbook_averages(workbook)

fails <- function(expression) inherits(tryCatch(expression, error = identity), "error")
