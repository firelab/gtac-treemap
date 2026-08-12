### Imputation Pipeline Configuration File
# Contains all user-editable hyperparameters and run toggles

# 1. RUN TOGGLES
#-----------------------------------------#
skip_ModelBuild <- TRUE # TRUE or FALSE; if TRUE, will skip the model building step and will use an existing model version specified in `model_version`
skip_Imputation <- FALSE
skip_Evaluation <- FALSE
skip_ReportGen  <- FALSE
skip_Assembly   <- FALSE

exportEvalReportStats <- TRUE
override_zonal_params <- FALSE

# 2. RUN SPECIFICATIONS
#-----------------------------------------#
year_input <- 2023
zones_list <- c(34)
eval_type_list <- c("TargetLayerComparison", "CV")

# 3. PROJECT INPUTS
#-----------------------------------------#
#project_name <- glue::glue("{year_input}_Production")
project_name <- glue::glue("{year_input}_Production_rerun_w2022model_z34_TEST")
output_name <- project_name
target_data_version <- glue::glue("v{year_input}")
ref_data_version <- "v2022"

# 4. MODEL SPECIFICATIONS
#-----------------------------------------#
model_year <- 2022
model_version <- "2022_Production_newXtable"
model_version_name <- "2022_Production"
model_path <- NA

# 5. GEOSPATIAL & VARIABLES
#-----------------------------------------#
dist_layer_type <- "LF"
default_crs_name <- "lf230_crs"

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

# 6. TEST APPLICATION (Zonal optional overrides)
#-----------------------------------------#
aoi_path <- NA
aoi_name <- NA

# 7. INTERNAL PIPELINE GUARDS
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
