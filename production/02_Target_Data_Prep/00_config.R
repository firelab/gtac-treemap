### Target Data Prep Pipeline Configuration File
# Contains all user-editable hyperparameters 

########################################################################

# Imports
#----------------------------------------#
# load project inputs for target data
project_input_script = "production/02_Target_Data_Prep/targetDataProjectInputs.R"
zonal_input_script = "production/02_Target_Data_Prep/targetDataZonalInputs.R"
source(project_input_script)
source(zonal_input_script)

# General settings
#----------------------------------------#
# define year
year_input <- "2024"

# define project area
study_area <- "CONUS"

# define zones to run; options are "all" or a vector of zone numbers, e.g., c(1,2,3)
zones_to_run <- "all"
#zones_to_run <- c(seq(12, 66, 1), 98, 99)

# project name; if NULL defaults to glue::glue('{year_input}_Production')
project_name <- NULL
#project_name <- "2023_refactor_test_v2"

# target_data_version; if NUL defaults to glue::glue("v{year_input}")
target_data_version <- NULL
#target_data_version <- "2023_refactor_test_v2"

overwrite_target_layers <- TRUE

# path to zone-specific EVT GP reclassifications; relative to home_dir 
zonal_evt_gp_reclass_path_base <- "01_Data/11_EVG/zonal_evt_gp_reclass_LF2024.csv"

# list of target vars expected
#---------------------------------------#

# list climate vars
clim_vars <- c("prcp", "srad", "swe", "tmax", "tmin", "vp", "vpd")

# list veg vars
veg_vars <- c("evc", "evh", "evt_gp", "evt_gp_remap")

# list topo vars
topo_vars <- c("elevation", "easting", "northing", "slope", "aspect")

# list disturbance vars
disturb_vars <- c("disturb_code", "disturb_year")

# list all target varts together
target_vars <- c(clim_vars, veg_vars, topo_vars, disturb_vars)



# Disturbance data prep settings
#-------------------------------------------------#

# breakup factor - how many tiles to break the area into? as a factor of area px 
# 1 = 1 tile, 5 = many tiles
break.up <- 5

# set number of cores used for parallelization
ncores <- 6

# visualize tiles for debugging
visualize_tiles <- FALSE

# export intermediate files for debugging
export_intermediate_dist_rasters <- FALSE

# visualize intermediate files for debugging
visualize_dist_rasters <- FALSE

# Set NA value for the disturbance code layer. This is used to identify pixels that have no disturbance code data.
NAValue_code <- 0

# Set NA value for the disturbance year layer. This is used to identify pixels that have no disturbance year data.
NAValue_year <- 99

# Climate data prep settings
#-------------------------------------------------#
# set starting focal width for potential resampling in final step.
# focal width increases by 2 if the resampled raster does not match the target raster. 
focal_w = 3 

# Evaluation settings
#-------------------------------------------------#

# When FALSE, zones with existing sample outputs are skipped.
overwrite_existing_zone_samples <- TRUE

# list target vars
target_vars_for_eval <- c(clim_vars, 
                          disturb_vars,
                          "northing",
                          "easting",
                          "elevation",
                          "evc",
                          "evh")

# x table path, relative to home_dir
# used for target layer evaluation and comparison
xtable_path_base <- glue::glue("/03_Outputs/06_Reference_Data/v2024/02_X_table_CONUS/X_Table2024.csv")


# Global terra opts
#-------------------------------------------------#


# Gut check print: 
#-------------------------------------------------------#

message(glue::glue("zones to run: {zones_to_run}"))
message(glue::glue("overwrite target layers: {overwrite_target_layers}"))
message(glue::glue("evt_gp_reclass_path: {zonal_evt_gp_reclass_path_base}"))