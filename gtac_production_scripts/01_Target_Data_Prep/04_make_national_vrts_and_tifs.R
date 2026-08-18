# Script: 04_make_national_vrts_and_tifs.R
# Purpose: Make national VRTs and TIFs for each target layer

# Authors: 
# Scott Zimmer (scott.zimmer@usda.gov)
# Lila Leatherman (lila.leatherman@usda.gov)

# Inputs: 
# - Zone-specific target layers (tifs) for each target layer type

# Outputs: 
# - national vrts and tifs for each target layer type

# Notes: 
# will need to be updated to account for zone numbers for CONUS vs AK and HI

######################################################

# Set up
#----------------------------------------------------#
source("gtac_production_scripts/01_Target_Data_Prep/00_config.R")
source("gtac_production_scripts/00_Library/treeMapLib.R")
source("gtac_production_scripts/01_Target_Data_Prep/targetDataProjectInputs.R")


targetDataProjectInputs(year_input = year_input,
                        study_area = study_area,
                        project_name = project_name, 
                        target_data_version = target_data_version,
                        start_year = 1999,
                        home_dir = home_dir,
                        data_dir = data_dir)

#------------------------------------------------------------

# Get files
layer_types<- list.files(glue::glue("{target_dir_mask}/z01/"), pattern=".tif$")

for (i in seq_along(layer_types)){
  
  #i = 1 # for testing

  message(glue::glue("Making national vrt and tif for {layer_types[i]}"))
  
  # Get files of the given layer type
  files<- list.files(target_dir_mask, recursive = T, pattern=layer_types[i], full.names = T)   
  
  # Make vrt
  vrt_fname = glue::glue('{target_dir_vrts}/{gsub(".tif","",layer_types[i])}.vrt')
  vrt<- terra::vrt(files, 
            filename = vrt_fname,
            overwrite = TRUE) 
  
  # Use gdal translate to convert vrt to tif - overwrites by default
  gdalUtilities::gdal_translate(vrt_fname, 
                                glue::glue('{target_dir_vrt_tifs}/{gsub(".vrt", ".tif", layer_types[i])}'))

  message(glue::glue("Finished making national vrt and tif for {layer_types[i]}"))
  
  }
  
  
 
  
  
    