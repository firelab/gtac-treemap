### Imputation Pipeline Configuration File
# Contains all user-editable hyperparameters

# 1. RUN SPECIFICATIONS
#-----------------------------------------#
year_input <- 2024
zones_list <- "all" # set to "all" or a vector of zone numbers (e.g., c(1, 2, 3)) to run. If "all", will run all zones in the project.
#zones_list <- c(1)
eval_type_list <- c("TargetLayerComparison", "CV")

exportEvalReportStats <- TRUE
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
model_version <- "2024_Production_newXtable"
model_version_name <- "2024_Production"
model_path <- NA # If NA, will use the default model path based on model_year and model_version_name. If a path is provided, will use that path instead of the default path.
model_set_seed <- TRUE # TRUE or FALSE; if TRUE, will set a seed for reproducibility of the model build step. If FALSE, will not set a seed and will produce a different model each time the model build step is run.
model_seed_value <- 2024 # Model seed value if model_set_seed is TRUE. If model_set_seed is FALSE, this value will be ignored.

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

# 5. TEST APPLICATION (Zonal optional overrides)
#-----------------------------------------#
aoi_path <- NA
aoi_name <- NA

# 6. INTERNAL PIPELINE GUARDS
#-----------------------------------------#
# Exclude runner-only script path/runtime objects from saved project and zonal env files.
saved_env_exclusions <- c(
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
    "restore_runner_script_paths"
)
