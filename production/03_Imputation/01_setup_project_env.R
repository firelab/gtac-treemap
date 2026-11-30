### This script is used to set inputs for all steps in the imputation process
## To ensure that all scripts refer to the same input and output products

# Written by: Lila Leatherman (lila.leatherman@usda.gov)

# Last updated: 8/12/26

###########################################################################
# Set inputs
###########################################################################

year <- year_input

# Load TreeMap script library
#--------------------------------------------------#

# necessary to load this before calling any of the home_dir, fia_dir, or data_dir objects

# load library 
source("production/00_Library/treeMapLib.R")

# Data inputs - less likely to change
#----------------------------------------------------------------#

# Plot coordinates - relative to FIA_dir
coords_path <- glue::glue("{FIA_dir}/06_Coordinates/select_TREEMAP2022_2send/select_TREEMAP2022_2send.csv")

# Dir for X table - relative to home_dir
xtable_dir <- glue::glue("{home_dir}/03_Outputs/06_Reference_Data/{ref_data_version}/01_X_tables_by_zone/")

# Raster Attribute Table used in validation for attribute vars
#rat_path <- glue::glue("{home_dir}/01_Data/01_TreeMap2016_RDA/RDS-2021-0074_Data/Data/TreeMap2016.tif")
rat_path <- glue::glue("{home_dir}/03_Outputs/06_Reference_Data/v{year}/03_Raster_attributes/TM{year}_RAT_tmid.csv")

# Load repository-managed zone metadata and paths.
zone_inputs_CONUS <- load_zones(study_area = "CONUS")
zone_inputs_AK <- load_zones(study_area = "AK")
zone_inputs_HI <- load_zones(study_area = "HI")

zone_metadata <- zone_inputs_CONUS$zone_metadata
validate_required_columns(zone_metadata, c("ZONE_NUM", "STUDY_AREA"), "zone metadata")
zone_metadata_path <- zone_inputs_CONUS$zone_metadata_path
zone_metadata_rds_path <- zone_inputs_CONUS$zone_metadata_rds_path

# Analysis settings
#----------------------------------------------------------------#

# digits to round to in evaluation
round_dig <- 4

# Allow for sufficient digits to differentiate plot cn numbers
options("scipen" = 100, "digits" = 8)

#increase memory fraction available for terra
terra::terraOptions(memfrac = 0.8)



# Build constructed inputs - less likely to change
#-----------------------------------------------------------------#
# data directory - where source data are located
data_dir <- glue::glue("{home_dir}/01_Data/")

project_dir <- glue::glue('{home_dir}/03_Outputs/07_Projects/{year}/{project_name}/')

# Set paths to repository-managed Landfire vector data.
lf_zones_path_CONUS <- zone_inputs_CONUS$lf_zones_path
lf_zones_path_AK <- zone_inputs_AK$lf_zones_path
lf_zones_path_HI <- zone_inputs_HI$lf_zones_path

rm(zone_inputs_CONUS, zone_inputs_AK, zone_inputs_HI)


# Directory where target rasters live
target_dir <- glue::glue("{home_dir}/03_Outputs/05_Target_Rasters/{target_data_version}/masked/")

# Directory where disturbance layers live 
dist_raster_dir <- target_dir 

# Directory where EVT_GP remap table is located
evt_gp_remap_table_dir <- target_dir


# Load CRS
#----------------------------------------------------#

# load lcms projections
lcms_crs <- terra::crs(glue::glue("{data_dir}05_LCMS/00_Supporting/lcms_crs_albers.prj"))

# load treemap projection
tm16_crs <- terra::crs(glue::glue("{data_dir}01_TreeMap2016_RDA/04_CRS/TreeMap2016_crs.prj"))

# lf200
lf200_crs <- terra::crs(glue::glue("{home_dir}/01_Data/02_Landfire/LF_200/CRS/LF_200_crs.prj"))

# lf220
lf220_crs <- terra::crs(glue::glue("{home_dir}/01_Data/02_Landfire/LF_220/CRS/LF_220_crs.prj"))

# lf230
lf230_crs <- terra::crs(glue::glue("{home_dir}/01_Data/02_Landfire/LF_230/CRS/LF_230_crs.prj"))

# lf2024_crs
lf2024_crs <- terra::crs(glue::glue("{home_dir}/01_Data/02_Landfire/LF_2024/CRS/LF_2024_crs.prj"))

#alaska
ak_crs <- terra::crs(glue::glue("{home_dir}/01_Data/02_Landfire/LF_zones/Landfire_zones/alaska_mapzones.prj"))

#hawaii
hi_crs <- terra::crs(glue::glue("{home_dir}/01_Data/02_Landfire/LF_zones/Landfire_zones/hawaii_mapzones.prj"))

# load output crs
default_crs <- eval(parse(text = default_crs_name))

# Paths for exporting data
#--------------------------------------#

# set path to save output rasters
# this directory will be created if it does not already exist
raw_outputs_dir <- glue::glue("{project_dir}/01_Raw_model_outputs/")

#set path for assembled rasters
assembled_dir <- glue::glue("{project_dir}/02_Assembled_model_outputs/")

# Evaluation dir
eval_dir <- glue::glue("{project_dir}/03_Evaluation/")

if(!dir.exists(raw_outputs_dir)) {
  dir.create(raw_outputs_dir, recursive = TRUE)
}
if(!dir.exists(assembled_dir)) {
  dir.create(assembled_dir, recursive = TRUE)
}
if(!dir.exists(eval_dir)) {
  dir.create(eval_dir, recursive = TRUE)
}

# Preflight checks for critical input paths.
required_input_paths <- c(
  xtable_dir = xtable_dir,
  rat_path = rat_path,
  zone_metadata_rds_path = zone_metadata_rds_path,
  target_dir = target_dir
)

missing_input_paths <- names(required_input_paths)[!file.exists(required_input_paths)]
if (length(missing_input_paths) > 0) {
  missing_detail <- paste0(
    missing_input_paths,
    "=",
    unname(required_input_paths[missing_input_paths]),
    collapse = " | "
  )
  stop(glue::glue("Missing required input path(s): {missing_detail}"))
}

# Make RDS of input parameters used
#---------------------------------------------------------#
saved_project_env_objects <- setdiff(ls(), saved_env_exclusions)

# Export to scripts folder for easy access 
# over-writes by default
save(list = saved_project_env_objects, file = glue::glue("production/03_Imputation/params/{project_name}_imputation_inputs.RDS"))

