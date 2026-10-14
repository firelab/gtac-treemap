### Imputation Pipeline Configuration File
# Contains all user-editable hyperparameters

# 1. RUN SPECIFICATIONS
#-----------------------------------------#
year_input <- 2024
zones_list <- c(2) 
eval_type_list <- c("TargetLayerComparison", "CV")

export_eval_report_stats <- TRUE
override_zonal_params <- FALSE 

# 2. PROJECT INPUTS
#-----------------------------------------#
project_name <- glue::glue("{year_input}_Production")
#project_name <- glue::glue("{year_input}_Production_rerun_w2022model_newConfig_TEST")
output_name <- project_name
target_data_version <- glue::glue("v{year_input}")
ref_data_version <- "v2024"

# 3. MODEL SPECIFICATIONS
#-----------------------------------------#
model_year <- 2024
model_version <- NA # if NA, will use project name as default model version
model_version_name <- NA # if NA, will use project name as default model version name
model_path <- NA # If NA, will use the default model path based on model_year and model_version_name. If a path is provided, will use that path instead of the default path.
model_exists_for_reuse <- FALSE # TRUE uses the older model as read-only but prepares X/Y tables under this project. FALSE builds a new model and tables under this project.
allow_model_artifact_overwrite <- FALSE # Safety guard. Keep FALSE for production. New model builds must use unused paths in the active project; reused model artifacts are never rebuilt.
model_set_seed <- TRUE # TRUE or FALSE; if TRUE, will set a seed for reproducibility of the model build step. If FALSE, will not set a seed and will produce a different model each time the model build step is run.
model_seed_value <- 56789 # Model seed value if model_set_seed is TRUE. If model_set_seed is FALSE, this value will be ignored.

if (is.na(model_version)) {
    model_version <- project_name
}

if (is.na(model_version_name)) {
    model_version_name <- project_name
}

# 4. GEOSPATIAL & VARIABLES
#-----------------------------------------#
dist_layer_type <- "LF"
default_crs_name <- "lf2024_crs"

# Variables used for referencing / modeling
xvars <- c("slope", "elevation", "easting", "northing",
           "prcp", "srad", "swe", "tmax", "tmin", "vp", "vpd",
           "disturb_code_bin", "disturb_year", "evc", "evh", "evt_gp_remap",
           "point_x", "point_y") 
           
yvars <- c("evc", "evh", "evt_gp_remap", "disturb_code_bin") 

eval_vars_cat <- c("evc", "evh", "evt_gp", "disturb_code_bin", "disturb_code", "disturb_year")

targetvars <- c("elevation", "easting", "northing",
                "prcp", "srad", "swe", "tmax", "tmin", "vp", "vpd",
                "disturb_code_bin", "disturb_year", "evc", "evh", "evt_gp_remap")

attributevars <- c("BALIVE", "GSSTK", "QMD", "SDIsum", "CANOPYPCT",
                   "CARBON_D", "CARBON_L", "CARBON_DOWN_DEAD", 
                   "TPA_DEAD", "TPA_LIVE")

# 5. Parallelization settings
#----------------------------------------#
# Number of cores
ncores <- 35

# 6. TEST APPLICATION (Zonal optional overrides)
#-----------------------------------------#
aoi_path <- NA
aoi_name <- NA

# 7. INTERNAL PIPELINE GUARDS
#-----------------------------------------#
# Exclude runner-only script path/runtime objects from saved project and zonal env files.
saved_env_exclusions <- c(
    "dry_run",
    "dry_run_project_env_path",
    "preflight_script",
    "config_script",
    "projectInput_script",
    "zoneInput_script",
    "buildImputation_script",
    "runImputation_script",
    "assembleImputation_script",
    "buildRasterAttr_script",
    "targetLayerComparison_script",
    "OOBEvaluation_script",
    "CV_script",
    "reportGenerator_script",
    "assembleAttribute_script",
    "runner_script_paths",
    "restore_runner_script_paths",
    "runner_runtime_names",
    "runner_runtime_state",
    "restore_runner_runtime_state",
    "run_stage_setup_project_env",
    "run_stage_setup_zonal_env",
    "run_stage_model_build",
    "run_stage_imputation",
    "run_stage_assemble_imputation",
    "run_stage_evaluation",
    "run_stage_report_generation",
    "run_stage_assemble_attribute",
    "run_eval_target_layer_comparison",
    "run_eval_oob_manual",
    "run_eval_cv",
    "configured_eval_type_list",
    "allowed_eval_type_flags",
    "evaluation_type_list",
    "allowed_report_type_flags",
    "report_type_list",
    "run_report_cv",
    "run_report_target_layer_comparison",
    "run_report_oob_manual",
    "run_report_model_eval",
    "run_timestamp",
    "timing_log",
    "timing_output_dir",
    "timing_report_path",
    "append_timing_row",
    "run_timed_step",
    "write_timing_report"
)
