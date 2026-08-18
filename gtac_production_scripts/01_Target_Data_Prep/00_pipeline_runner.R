# 00_pipeline_runner.R
# Minimalist orchestration of target data prep and eval stages.


# Stage toggles
run_stage_00 <- F
run_stage_01_crop_and_mask_to_zone <- F
run_stage_02_prep_disturbance <- F
run_stage_03_crop_mask_resample_daymet <- F
run_stage_04_make_national_tifs_vrts <- F

# Eval toggles
run_eval_05_count_px <- TRUE
run_eval_06_sample_target_layers <- TRUE
run_eval_07_plot_xtable_density <- TRUE


script_path = c(
    "gtac_production_scripts/01_Target_Data_Prep/00_config.R",
    "gtac_production_scripts/01_Target_Data_Prep/01_crop_and_mask_LF_data_by_zone.R",
    "gtac_production_scripts/01_Target_Data_Prep/02_create_LF_Disturbance_inputs.R",
    "gtac_production_scripts/01_Target_Data_Prep/03_crop_resample_Daymet_data_by_zone.R",
    "gtac_production_scripts/01_Target_Data_Prep/04_make_national_vrts_and_tifs.R",
    "gtac_production_scripts/01_Target_Data_Prep/05_eval_count_px_target_layers.R",
    "gtac_production_scripts/01_Target_Data_Prep/06_eval_random_samples_of_target_layer_values.R",
    "gtac_production_scripts/01_Target_Data_Prep/07_eval_plot_target_layer_and_xtable_value_histograms.R"
  )
run = c(
    run_stage_00,
    run_stage_01_crop_and_mask_to_zone,
    run_stage_02_prep_disturbance,
    run_stage_03_crop_mask_resample_daymet,
    run_stage_04_make_national_tifs_vrts,
    run_eval_05_count_px,
    run_eval_06_sample_target_layers,
    run_eval_07_plot_xtable_density
  )


for (i in seq_along(script_path)) {
  if (run[i]) {
    message(glue::glue("Running {script_path[i]}"))
    source(script_path[i])
  } else {
    message(glue::glue("Skipping {script_path[i]}"))
  }
}
