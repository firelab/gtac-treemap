### This script is used to set inputs for all steps in the imputation process
## To ensure that all scripts refer to the same input and output products

# Written by: Lila Leatherman (lila.leatherman@usda.gov)

# Last updated: 6/8/26

###########################################################################
# Set inputs
###########################################################################

year <- year_input

#project_name <- glue::glue("{year}_Production")
project_name <- glue::glue("{year}_Production_rerun_w2022model_z34")

# name for products - includes params here if desired
#e.g., #output_name <- "2016_GTAC_LCMSDist"
#output_name <- glue::glue("{year}_Production") 
output_name <- project_name

# target data version to use
target_data_version <- glue::glue("v{year}")

# reference data version to use
ref_data_version <- "v2022"

# model version to use - should match with a project name. default is project_name. 
# model version name might be different than project name; eg might not have "_newXtable" suffix
#model_version <- project_name
#model_version_name <- project_name
model_year <- 2022
model_version <- "2022_Production_newXtable"
model_version_name <- "2022_Production"

# disturbance type - options are "LF" or "LFLCMS"
dist_layer_type <- "LF"

# # output crs - desired crs for output products
# #options include: "lcms_crs", "lf200_crs", "lf220_crs", "lf230_crs", "tm16_crs"
default_crs_name <- "lf230_crs"

# list names of xvars in reference / x table used to build model
#xvars <- c("SLOPE", "ELEV", "PARI", "PPTI", "RELHUMI", "TMAXI", "TMINI", "VPDI", "disturb_code", "disturb_year", "canopy_cover", "canopy_height", "EVT_GP", "NORTHING", "EASTING", "POINT_X", "POINT_Y") # 2016 version
xvars <- c("slope", "elevation", "easting", "northing",
           "prcp", "srad", "swe", "tmax", "tmin", "vp", "vpd",
           "disturb_code_bin", "disturb_year", "evc", "evh", "evt_gp_remap",
           "point_x", "point_y") #2020/2022 version
  
# list names of yvars used as response vars for modeling
yvars <- c("evc", "evh", "evt_gp_remap", "disturb_code_bin") 

# list names of vars desired for evaluation
eval_vars_cat <- c("evc", "evh", "evt_gp", "disturb_code_bin", "disturb_code", "disturb_year")
  
# list names of target vars / target layers
#targetvars <- c("SLOPE", "ELEV", "PARI", "PPTI", "RELHUMI", "TMAXI", "TMINI", "VPDI", "disturb_code", "disturb_year", "canopy_cover", "canopy_height", "EVT_GP", "NORTHING", "EASTING", "POINT_X", "POINT_Y") # 2016 version
targetvars <- c("elevation", "easting", "northing",
                "prcp", "srad", "swe", "tmax", "tmin", "vp", "vpd",
                "disturb_code_bin", "disturb_year", "evc", "evh", "evt_gp_remap") # 2020/2022 version
  

# list names of attribute vars to evaluate - these come from RAT table or similar; are not included in imputation
# attributevars <- c("BALIVE", "GSSTK", "QMD_RMRS", "SDIPCT_RMRS",
#                    "CANOPYPCT", "CARBON_D", "CARBON_L", "CARBON_DOWN_DEAD",
#                    "TPA_DEAD", "TPA_LIVE") # 2016 version

attributevars <- c("BALIVE", "GSSTK", "QMD", "SDIsum",	"CANOPYPCT",
                   "CARBON_D", "CARBON_L", "CARBON_DOWN_DEAD", 
                   "TPA_DEAD", "TPA_LIVE")	# 2020/2022 version

# Load TreeMap script library
#--------------------------------------------------#

# necessary to load this before calling any of the home_dir, fia_dir, or data_dir objects

# load library 
this_proj = this.path::this.proj()
lib_path = glue::glue("{this_proj}/gtac_production_scripts/00_Library/treeMapLib.R")
source(lib_path)

# Data inputs - less likely to change
#----------------------------------------------------------------#

# Plot coordinates - relative to FIA_dir
coords_path <- glue::glue("{FIA_dir}/06_Coordinates/select_TREEMAP2022_2send/select_TREEMAP2022_2send.csv")

# Dir for X table - relative to home_dir
xtable_dir <- glue::glue("{home_dir}/03_Outputs/06_Reference_Data/{ref_data_version}/01_X_tables_by_zone/")

# Raster Attribute Table used in validation for attribute vars
#rat_path <- glue::glue("{home_dir}/01_Data/01_TreeMap2016_RDA/RDS-2021-0074_Data/Data/TreeMap2016.tif")
rat_path <- glue::glue("{home_dir}/03_Outputs/06_Reference_Data/v{year}/03_Raster_attributes/TM{year}_RAT_tmid.csv")

# path to zone metadata
zone_metadata_path <- glue::glue('{home_dir}/01_Data/02_Landfire/metadata/LF_zones_all_byStudyArea.csv')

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

# set paths to landfire vector data
lf_zones_path_CONUS <- glue::glue('{data_dir}/02_Landfire/LF_zones/Landfire_zones/refreshGeoAreas_041210.shp')
lf_zones_path_AK <- glue::glue('{data_dir}/02_Landfire/LF_zones/Landfire_zones/alaska_mapzones.shp')
lf_zones_path_HI <- glue::glue('{data_dir}/02_Landfire/LF_zones/Landfire_zones/hawaii_mapzones.shp')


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
  zone_metadata_path = zone_metadata_path,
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

# Export to scripts folder for easy access 
# over-writes by default
save(list = ls(), file = glue::glue("{this.path::this.dir()}/params/{project_name}_imputation_inputs.RDS"))

