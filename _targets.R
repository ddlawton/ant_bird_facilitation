# The whole analysis, in order: import -> check -> plot means -> models ->
# comparisons -> figures and tables for the website.
#
# Run with targets::tar_make(). Read any result with targets::tar_read(name).
# Functions live in src/; anything saved goes to website/generated/.

library(targets)

tar_source("src")
tar_option_set(
  packages = c("dplyr", "ggplot2", "emmeans", "multcompView", "patchwork"),
  seed = 2026
)

list(
  # 1. Import and check the data ----
  tar_target(workbook, "data/raw/All raw data_ant_bird facilitation_.xls", format = "file"),
  tar_target(imported_initial_plants, import_initial_plants(workbook)),
  tar_target(imported_birds, import_birds(workbook)),
  tar_target(imported_locations, import_locations(workbook)),
  tar_target(workbook_averages, import_workbook_averages(workbook)),
  tar_target(study_design, validate_study_design(
    imported_initial_plants, imported_birds, imported_locations, workbook_averages
  )),
  # Naming study_design first means nothing is analysed until the checks pass
  tar_target(initial_plants, {
    study_design
    imported_initial_plants
  }),
  tar_target(birds, {
    study_design
    imported_birds
  }),
  tar_target(locations, {
    study_design
    imported_locations
  }),
  tar_target(study_design_plots_csv, save_table(study_design$plots, "study_design_plots"),
             format = "file"),
  tar_target(study_design_issues_csv, save_table(study_design$issues, "study_design_issues"),
             format = "file"),

  # 2. One value per plot ----
  tar_target(bird_means, summarise_birds(birds)),
  tar_target(mound_use, summarise_mound_use(birds)),
  tar_target(ant_mound_means, summarise_ant_mounds(birds)),
  tar_target(location_means, summarise_locations(locations)),
  tar_target(location_differences, on_off_differences(
    location_means, c("cover", "height", "predation")
  )),
  tar_target(soil_means, summarise_soil(locations)),
  tar_target(soil_differences, on_off_differences(soil_means, unname(soil_variables()))),

  # 3. Models ----
  tar_target(bird_model, fit_treatment_model(bird_means, "bird_abundance_num_plot")),
  tar_target(nest_model, fit_treatment_model(bird_means, "bird_nest_num_plot")),
  tar_target(cover_model, fit_treatment_model(location_differences, "cover_difference")),
  tar_target(height_model, fit_treatment_model(location_differences, "height_difference")),
  tar_target(predation_model, fit_treatment_model(location_differences, "predation_difference")),
  tar_target(cover_off_model, fit_treatment_model(location_differences, "cover_off")),
  tar_target(height_off_model, fit_treatment_model(location_differences, "height_off")),
  tar_target(predation_off_model, fit_treatment_model(location_differences, "predation_off")),
  tar_target(ant_mound_model, fit_treatment_model(
    ant_mound_means, "ant_mound_abundance_no_plot"
  )),
  tar_target(soil_models, fit_soil_models(soil_differences)),

  # 4. Comparisons reported in the text and tables ----
  tar_target(bird_comparisons, adjust_p_values(rbind(
    compare_treatments(bird_model, "bird abundance index", "observations per plot-year"),
    compare_treatments(nest_model, "nest abundance", "nests per surveyed plot-year")
  ))),
  tar_target(mound_use_comparisons, compare_mound_use(mound_use)),
  tar_target(habitat_comparisons, rbind(
    compare_locations(cover_model, cover_off_model, "plant cover", "percentage points"),
    compare_locations(height_model, height_off_model, "plant height", "cm")
  )),
  tar_target(predation_comparisons, compare_locations(
    predation_model, predation_off_model, "artificial-nest predation", "percentage points"
  )),
  tar_target(supporting_comparisons, compare_supporting(ant_mound_model, soil_models)),
  tar_target(bird_comparisons_csv, save_table(bird_comparisons, "bird_comparisons"),
             format = "file"),
  tar_target(mound_use_comparisons_csv, save_table(
    mound_use_comparisons, "mound_use_comparisons"
  ), format = "file"),
  tar_target(habitat_comparisons_csv, save_table(habitat_comparisons, "habitat_comparisons"),
             format = "file"),
  tar_target(predation_comparisons_csv, save_table(
    predation_comparisons, "predation_comparisons"
  ), format = "file"),
  tar_target(supporting_comparisons_csv, save_table(
    supporting_comparisons, "supporting_comparisons"
  ), format = "file"),

  # 5. Figure letters ----
  tar_target(bird_letters, treatment_letters(bird_model, "bird abundance index")),
  tar_target(nest_letters, treatment_letters(nest_model, "nest abundance")),
  tar_target(mound_use_letters, paired_letters(mound_use)),
  tar_target(cover_letters, treatment_letters(cover_model, "plant cover on-off difference")),
  tar_target(height_letters, treatment_letters(height_model, "plant height on-off difference")),
  tar_target(predation_letters, treatment_letters(
    predation_model, "artificial-nest predation on-off difference"
  )),
  tar_target(ant_mound_letters, treatment_letters(ant_mound_model, "ant-mound abundance")),
  tar_target(letter_pairs_csv, save_table(dplyr::bind_rows(
    bird_letters$pairs, nest_letters$pairs, mound_use_letters$pairs,
    cover_letters$pairs, height_letters$pairs, predation_letters$pairs
  ), "letter_pairs"), format = "file"),
  tar_target(letter_groups_csv, save_table(dplyr::bind_rows(
    bird_letters$groups, nest_letters$groups, mound_use_letters$groups,
    cover_letters$groups, height_letters$groups, predation_letters$groups
  ), "letter_groups"), format = "file"),
  tar_target(ant_mound_letter_pairs_csv, save_table(
    ant_mound_letters$pairs, "ant_mound_letter_pairs"
  ), format = "file"),

  # 6. Results page figures ----
  tar_target(bird_figure, save_figure(
    plot_birds(bird_means, bird_letters$groups, nest_letters$groups), "birds", 9, 4
  ), format = "file"),
  tar_target(mound_use_figure, save_figure(
    plot_mound_use(mound_use, mound_use_letters$groups), "mound_use", 9, 4
  ), format = "file"),
  tar_target(habitat_figure, save_figure(plot_habitat(
    location_means, location_differences, cover_letters$groups, height_letters$groups,
    habitat_comparisons
  ), "habitat", 8, 14), format = "file"),
  tar_target(predation_figure, save_figure(plot_predation(
    location_means, location_differences, predation_letters$groups, predation_comparisons
  ), "predation", 8, 8), format = "file"),

  # 7. Supporting results page ----
  tar_target(replication_csv, save_table(
    replication_summary(initial_plants, birds, locations), "replication"
  ), format = "file"),
  tar_target(soil_summary_csv, save_table(soil_summary_table(soil_means), "soil_means"),
             format = "file"),
  tar_target(supporting_interactions_csv, save_table(
    supporting_interaction_table(supporting_comparisons), "supporting_interactions"
  ), format = "file"),
  tar_target(robustness_results, check_robustness(birds, locations)),
  tar_target(robustness_csv, save_table(robustness_results, "robustness"),
             format = "file"),
  tar_target(initial_plants_figure, save_figure(
    plot_initial_plants(initial_plants), "supporting_initial_plants", 9, 4
  ), format = "file"),
  tar_target(ant_mound_figure, save_figure(plot_treatment_outcome(
    ant_mound_means, "ant_mound_abundance_no_plot", "ant mounds per surveyed 2 ha",
    groups = ant_mound_letters$groups
  ), "supporting_ant_mounds", 7, 4), format = "file"),
  tar_target(soil_figure, save_figure(
    plot_soil(soil_means, supporting_comparisons), "supporting_soil", 9, 12
  ), format = "file"),

  # 8. Model checks ----
  tar_target(model_checks, model_check_data(c(
    list(
      "bird abundance index" = bird_model,
      "bird nest abundance" = nest_model,
      "artificial-nest predation" = predation_model,
      "plant cover on-off difference" = cover_model,
      "plant height on-off difference" = height_model,
      "off-mound plant cover" = cover_off_model,
      "off-mound plant height" = height_off_model,
      "off-mound predation" = predation_off_model,
      "ant-mound abundance" = ant_mound_model
    ),
    list_soil_models(soil_models)
  ))),
  tar_target(residual_check_figure, save_figure(
    plot_residual_checks(model_checks), "residual_checks", 9, 13
  ), format = "file"),
  tar_target(qq_check_figure, save_figure(
    plot_qq_checks(model_checks), "qq_checks", 9, 13
  ), format = "file")
)
