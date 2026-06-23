### Generate attribute layers, for single zone, for evaluation and inspection
### Load RAT and build specific attribute layers of interest prior to final attribute layer generation

# This script does the following: 

# - Load preliminary imputation output rasters, with TM_ID
# - Load RAT as a lookup table
# - For specific attributes of interest, assemble attribute layers as raster layers 
# - Export attribute rasters

##########################################################
# SET INPUTS
##########################################################

# Specific inputs
#-----------------------------------------------------#
all_attributes = c("FORTYPCD", "FLDTYPCD", "STDSZCD", "FLDSZCD", "BALIVE", "CANOPYPCT", "STANDHT", "ALSTK", "GSSTK", "QMD", "SDIsum", "TPA_LIVE", "TPA_DEAD", "VOLCFNET_L", "VOLCFNET_D", "VOLBFNET_L", "DRYBIO_L", "DRYBIO_D", "CARBON_L", "CARBON_D", "CARBON_DWN")
#attributes_export <- c("TPA_DEAD", "TPA_LIVE", "TPA_DEAD_LIVE_RATIO")
attributes_export <- all_attributes


# Set inputs manually - if running standalone
#-----------------------------------------------------#

standalone <- "Y"
cur_zone_zero_standalone <- "z34"
year_standalone <- 2023
project_name_standalone <- glue::glue("{year_standalone}_Production_rerun_w2022model_take2_optimized")



#####################################################################
# Load data
####################################################################



get_attribute_datatype <- function(attribute_name) {
  # List attributes and terra::writeRaster datatypes for each
  datatype_lookup <- c(
    FORTYPCD = "INT2U",
    FLDTYPCD = "INT2U",
    STDSZCD = "INT1U",
    FLDSZCD = "INT1U",
    BALIVE = "FLT4S",
    CANOPYPCT = "INT2U",
    STANDHT = "INT2U",
    ALSTK = "FLT4S",
    GSSTK = "FLT4S",
    QMD = "FLT4S",
    SDIsum = "FLT4S",
    TPA_LIVE = "FLT4S",
    TPA_DEAD = "FLT4S",
    VOLCFNET_L = "FLT4S",
    VOLCFNET_D = "FLT4S",
    VOLBFNET_L = "FLT4S",
    DRYBIO_L = "FLT4S",
    DRYBIO_D = "FLT4S",
    CARBON_L = "FLT4S",
    CARBON_D = "FLT4S",
    CARBON_DWN = "FLT4S",
    TM_ID = "INT2U"
  )
  datatype <- unname(datatype_lookup[attribute_name])

  if (length(datatype) == 0 || is.na(datatype)) {
    stop(glue::glue("No terra datatype mapping found for attribute: {attribute_name}"))
  }

  datatype
}

# Set inputs manually - if running standalone
#-----------------------------------------------------#

if(standalone == 'N') {
  
  # assign main variables
  cur_zone_zero <- cur_zone_zero_standalone
  year <- year_standalone
  
  this_proj <- this.path::this.proj()
  this_dir <- this.path::this.dir()
  
  ## load treemap library
  lib_path = glue::glue('{this_proj}/gtac_production_scripts/00_Library/treeMapLib.R')
  source(lib_path)
  
  #load settings for zone
  zone_settings <- glue::glue("{home_dir}/03_Outputs/07_Projects/{year}/{project_name_standalone}/01_Raw_model_outputs/{cur_zone_zero}/params/{cur_zone_zero}_{project_name_standalone}_env.RDS")
  
  load(zone_settings)

  assembled_dir <- glue::glue("{home_dir}/03_Outputs/07_Projects/{year}/{project_name_standalone}/02_Assembled_model_outputs/{cur_zone_zero}")
  
  # load library again in case functions have been updated since initial creation of RDS
  source(lib_path)
}


# - Make export folder for attribute vars - 
dir.create(glue::glue("{assembled_dir}/03_Attribute_vars"))

###########################################################
# LOAD DATA
###########################################################

message("Loading data for attribute layer assembly")

# Imputed raster
#-------------------------------------------#
# name of raster to validate
raster_name <- glue::glue("{output_name}_Imputation")

#load raw imputation output raster
ras <- terra::rast(glue::glue("{assembled_dir}/01_Imputation/{raster_name}.tif"))

# trim off NA values
ras <- terra::trim(ras)

# check projection - an inspection
#crs(ras, describe = TRUE)

#set name of input column
names(ras) <- c("value")

# inspect
ras
plot(ras,
     main = glue::glue("Raw imputed ids: Zone {zone_num}"))

# Load and prep Raster Attribute Table
#-----------------------------------------------------------------#

rat <- load_RAT(rat_path, 
         CN_column = "PLT_CN", 
         ID_column = "TM_ID")

# rename CARBON_DOWN_DEAD to comply with short names
if("CARBON_DOWN_DEAD" %in% names(rat)){
  names(rat)[names(rat) == "CARBON_DOWN_DEAD"] <- "CARBON_DWN"
}


########################################################################
# Assemble from RAT
########################################################################

message("Assembling attribute layers from RAT")

#assembleExport() function


attributes_export %>%
  purrr::walk(\(x) assembleExport(
    x,
    raster = ras,
    lookup = rat,
    id_field = "TM_ID",
    export_path = glue::glue("{assembled_dir}/03_Attribute_vars/{output_name}"),
    datatype = get_attribute_datatype(x),
    plot = TRUE
  ))




