# 00_pipeline_runner.R
# Minimalist orchestration of target data prep and eval stages.


# Stage toggles
run_stage_01_crop_and_mask_to_zone <- FALSE
run_stage_02_prep_disturbance <- TRUE
run_stage_03_crop_mask_resample_daymet <- FALSE

# Eval toggles
run_eval_04_check_lineage_metadata <- FALSE
run_eval_05_count_px <- FALSE
run_eval_06_sample_target_layers <- FALSE
run_eval_07_plot_xtable_density <- FALSE
run_eval_diagnose_disturbance_parity <- FALSE

# Final assembly toggle
run_stage_08_make_national_tifs_vrts <- FALSE

script_path = c(
    "production/02_Target_Data_Prep/01_crop_and_mask_LF_data_by_zone.R",
    "production/02_Target_Data_Prep/02_create_LF_Disturbance_inputs.R",
    "production/02_Target_Data_Prep/03_crop_resample_Daymet_data_by_zone.R",
    "production/02_Target_Data_Prep/04_eval_check_target_layer_lineage_metadata.R",
    "production/02_Target_Data_Prep/05_eval_count_px_target_layers.R",
    "production/02_Target_Data_Prep/06_eval_random_samples_of_target_layer_values.R",
    "production/02_Target_Data_Prep/07_eval_plot_target_layer_and_xtable_value_histograms.R",
    "production/02_Target_Data_Prep/08_make_national_vrts_and_tifs.R",
    "production/08_Non_production/06_Misc_Testing/run_dist_test.R"
    
  )
run = c(
    run_stage_01_crop_and_mask_to_zone,
    run_stage_02_prep_disturbance,
    run_stage_03_crop_mask_resample_daymet,
    run_eval_04_check_lineage_metadata,
    run_eval_05_count_px,
    run_eval_06_sample_target_layers,
    run_eval_07_plot_xtable_density,
    run_stage_08_make_national_tifs_vrts,
    run_eval_diagnose_disturbance_parity
    
  )


for (i in seq_along(script_path)) {
  if (run[i]) {
    message(glue::glue("Running {script_path[i]}"))
    source(script_path[i])
  } else {
    message(glue::glue("Skipping {script_path[i]}"))
  }
}
