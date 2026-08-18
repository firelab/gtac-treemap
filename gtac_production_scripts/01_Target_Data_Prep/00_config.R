### Target Data Prep Pipeline Configuration File
# Contains all user-editable hyperparameters 

########################################################################

# Imports
#----------------------------------------#
# load project inputs for target data
project_input_script = "gtac_production_scripts/01_Target_Data_Prep/targetDataProjectInputs.R"
zonal_input_script = "gtac_production_scripts/01_Target_Data_Prep/targetDataZonalInputs.R"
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
#zones_to_run <- c(1)

# project name; if NULL defaults to glue::glue('{year_input}_Production')
project_name <- NULL
#project_name <- "2023_refactor_test"

# target_data_version; if NUL defaults to glue::glue("v{year_input}")
target_data_version <- NULL
#target_data_version <- "2023_refactor_test"

test_zone = 1

#EVT GP Reclassification settings
#----------------------------------------#
# path to zone-specific EVT GP reclassifications; relative to home_dir 
zonal_evt_gp_reclass_path_base <- "01_Data/11_EVG/zonal_evt_gp_reclass_LF2020.csv"


# Disturbance data prep settings
#-------------------------------------------------#

# breakup factor - how many tiles to break the area into? as a factor of area px 
# 1 = 1 tile, 5 = many tiles
break.up <- 5

# set number of cores used for parallelization
ncores <- 6

# Set NA value for the disturbance code layer. This is used to identify pixels that have no disturbance code data.
NAValue_code <- 0

# Set NA value for the disturbance year layer. This is used to identify pixels that have no disturbance year data.
NAValue_year <- 99

# Climate data prep settings
#-------------------------------------------------#

# list climate vars
clim_vars <- c("prcp", "srad", "swe", "tmax", "tmin", "vp", "vpd")

focal_w = 3 # set focal width for potential resampling in final step

# Evaluation settings
#-------------------------------------------------#

# list target vars
target_vars_for_eval <- c("disturb_code",
                 "disturb_year",
                 "easting",
                 "elevation",
                 "evc",
                 "evh",
                 "northing",
                 "prcp",
                 "slope",
                 "srad",
                 "swe",
                 "tmax",
                 "tmin",
                 "vp",
                 "vpd")

# x table path, relative to home_dir
# used for target layer evaluation and comparison
xtable_path_base <- glue::glue("/03_Outputs/06_Reference_Data/v2023/02_X_table_CONUS/x_table_complete_CONUS_2023.csv")
