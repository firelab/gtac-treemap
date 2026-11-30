# Script: 01_crop_and_mask_LF_data_by_zone.R
# Purpose: Crop and mask Landfire data to each Landfire zone in the study area
# Stage: 01 - Target Data Prep

# Authors: 
# Lila Leatherman (lila.leatherman@usda.gov)
# Scott Zimmer (scott.zimmer@usda.gov)

# Inputs: 
# - Landfire data (EVC, EVH, EVT, slope, aspect, elevation)
# - Landfire zones shapefile
# - Zonal EVT GP reclassifications for each zone, derived from X tables

# Outputs:
# - Cropped and masked Landfire data for each zone in the study area
#   - With zone-specific EVT GP classifications applied in treemasking step

# Notes: 


#======================================================================

# Setup
#--------------------------------------------------#

#1) Config
config_path <- "production/02_Target_Data_Prep/00_config.R"
source(config_path)

# 2) TreeMap Library 
lib_path = "production/00_Library/treeMapLib.R"
source(lib_path)
source("production/00_Library/lineageLib.R")

# 3) Script-level functions
source("production/02_Target_Data_Prep/targetDataProjectInputs.R")

# 4) Project-level object and path resolution 
targetDataProjectInputs(year_input = year_input,
                        study_area = study_area,
                        project_name = project_name, 
                        target_data_version = target_data_version,
                        start_year = 1999,
                        home_dir = home_dir,
                        data_dir = data_dir)


# 5) Identify zones to run based on inputs
zones_list <- resolve_zones_to_run(zones_to_run)

# Execute
#####################################################

# Function to assign metadata tags to EVT GP remap raster for lineage tracking
build_evt_gp_lineage_tags <- function(zone_input,
                                      year_input,
                                      study_area,
                                      evt_gp_remap_table_csv,
                                      evt_gp_remap_table,
                                      zonal_evt_gp_reclass_path,
                                      zone_reclass_rows) {
  remap_preview <- evt_gp_remap_table %>%
    dplyr::arrange(EVT_GP_remap) %>%
    dplyr::slice_head(n = 12) %>%
    dplyr::transmute(pair = paste0(EVT_GP_remap, "->", EVT_GP)) %>%
    dplyr::pull(pair) %>%
    paste(collapse = ",")

  build_common_tm_lineage_tags(
    stage = "02_Target_Data_Prep",
    script_name = "01_crop_and_mask_LF_data_by_zone.R",
    year_input = year_input,
    study_area = study_area,
    zone_input = zone_input,
    extra_tags = c(
    glue::glue("TM_EVT_GP_REMAP_TABLE={evt_gp_remap_table_csv}"),
    glue::glue("TM_EVT_GP_REMAP_TABLE_ROWS={nrow(evt_gp_remap_table)}"),
    glue::glue("TM_EVT_GP_RECLASS_SOURCE={zonal_evt_gp_reclass_path}"),
    glue::glue("TM_EVT_GP_RECLASS_ZONE_ROWS={zone_reclass_rows}"),
    glue::glue("TM_EVT_GP_REMAP_PREVIEW={remap_preview}")
    )
  )
}

# Load table of zone-specific EVT GP reclasses
zonal_evt_gp_reclass <- read_resilient_csv(zonal_evt_gp_reclass_path)

# Load a landfire raster as a template to match
lf_raster<- terra::rast(evc_path)

# Load the landfire zones 
lf_zones <- load_zones(study_area = study_area)$lf_zones

# Reproject the landfire zones to match the lf raster
lf_zones<- terra::project(lf_zones, lf_raster)

# Load all LandFire rasters ----
evc<- terra::rast(evc_path)
evh<- terra::rast(evh_path)
evt<- terra::rast(evt_path)
aspect<- terra::rast(asp_path)
elevation<- terra::rast(elev_path)
slope<- terra::rast(slopeD_path)

# Settings for Landfire Rasters
activeCat(evc) <- 'Value'
activeCat(evh) <- 'Value'
activeCat(evt) <- 'EVT_GP'

##########################################################

# Set up variables to reclassify ----

# EVC codes that represent forest
# represented as range start, range end, desired end value
# Attribute table: https://landfire.gov/sites/default/files/DataDictionary/2024/LF24_EVCADD.pdf
evc_forest_codes_mat <- matrix(c(
  -9999,100,NA,
  110,119,15, 
  120,129,25, 
  130,139,35, 
  140,149,45, 
  150,159,55,
  160,169,65,
  170,179,75, 
  180,189,85, 
  190,199,95,
  200,399,NA), 
  nrow = 11, ncol = 3, byrow = TRUE)

# EVH classes to reclass
# data dictionary: https://landfire.gov/sites/default/files/DataDictionary/2024/LF24_EVHADD.pdf
evh_class_mat <- matrix(c(
  -9999,100,NA, # noData or non-tree land cover
  101,105,3, # 1-5m tree height: gets class = 3
  106,110,8, # 6-10m tree height: gets class = 8
  111,125,18, # 11-25m tree height: gets class = 18
  126,150,38, # 26-50m tree height: gets class = 38
  151,199, NA, # 51m - 99 m tree height: NA
  200,500, NA), 
  nrow = 7, ncol = 3, byrow = TRUE)

# get evt levels - to reclassify evt to evt_gp
evt_levels <- levels(evt)[[1]] %>%
  mutate(EVT_GP = as.numeric(EVT_GP))

# These EVT_GPs are reclassified to NA for all zones. These are Developed and Agricultural
evt_gps_na <- c(
  13,
  14,
  15,
  26,
  60,
  730
)

#######################################################################
# Crop and mask layers to each landfire zone---
######################################################################## 

source("production/00_Library/crop_to_lf_zone.R")

for (zone_input in zones_list){
  zone_input = 1
  
  print(glue::glue('working on target veg and topo data for zone {zone_input}'))
  
  targetDataZonalInputs(zone_input)
  
  message("cropping, masking, and processing layers")
  lf_zone = lf_zones[lf_zones$ZONE_NUM == zone_input, ]
  
  # EVC and EVT GP prep
  ########################################################################
  
  # Crop and Reclassify EVC to forested areas
  evc_zone <- terra::classify(terra::crop(evc, lf_zone, mask = TRUE),
                             evc_forest_codes_mat, right = NA)
  
  # Crop EVT, mask by EVC, Reclassify to EVT_GP, and Reclassify some gps to NA
  evt_gp_zone <- terra::classify(
    terra::classify(terra::crop(evt, lf_zone, mask = TRUE),evt_levels),
    cbind(evt_gps_na, NA))
  
  # Then reclassify further groups if necessary in this zone
  
  # Identify if the zone has any EVT GPs to reclassify, then reclassify
  zone_reclass_rows <- 0

  if(zone_input %in%  unique(zonal_evt_gp_reclass$zone)){
    zonal_evt_gp_reclass_sub<- zonal_evt_gp_reclass[zonal_evt_gp_reclass$zone == zone_input,]  # limit the reclassify df to that zone
    zone_reclass_rows <- nrow(zonal_evt_gp_reclass_sub)
    evt_gp_zone<- terra::classify(evt_gp_zone, zonal_evt_gp_reclass_sub[,c(2:3)]) # reclassify the remaining relevant codes for the zone
  }
  
  # Create the EVT GP Remap table to track how EVT GP gets remapped to 1,2,3,4,etc
  evt_gp_list <- unique(evt_gp_zone)
  evt_gp_remap_table <- data.frame(EVT_GP = evt_gp_list, 
                                   EVT_GP_remap = seq(1:nrow(evt_gp_list)))
  
  # Make EVT_GP remap raster
  evt_gp_remap <- terra::classify(evt_gp_zone, evt_gp_remap_table) 
  
  # Make mask from the EVT_GP remap raster
  evt_gp_remap_mask <- terra::classify(evt_gp_remap, cbind(unique(evt_gp_remap), 1))

  # Save the EVT GP Remap table for the zone 
  evt_gp_remap_table_csv <- glue::glue('{evt_gp_remap_table_path}/evt_gp_remap_table.csv')
  write.csv(evt_gp_remap_table, evt_gp_remap_table_csv, row.names=F, quote=F)

  lineage_tags <- build_evt_gp_lineage_tags(
    zone_input = zone_input,
    year_input = year_input,
    study_area = study_area,
    evt_gp_remap_table_csv = evt_gp_remap_table_csv,
    evt_gp_remap_table = evt_gp_remap_table,
    zonal_evt_gp_reclass_path = zonal_evt_gp_reclass_path,
    zone_reclass_rows = zone_reclass_rows
  )
  
  # Apply new mask to EVC
  evc_zone<- terra::classify(terra::crop(evc, evt_gp_remap_mask, mask = TRUE),
                             evc_forest_codes_mat, right = NA)
  
  # Masking subsequent layers with EVT_GP mask
  ############################################################################
  
  # Crop and Reclassify EVH to classes
  evh_zone <- terra::classify(terra::crop(evh, evt_gp_remap_mask, mask = TRUE),
                             evh_class_mat, right = NA)
  
  # Crop and mask EVT, set as EVT_NAME
  evt_name_zone <- terra::crop(evt, evt_gp_remap_mask, mask = TRUE)
  activeCat(evt_name_zone) <- 'EVT_NAME'
  
  # Update the EVT categories so only valid categories are still present
  cats_update <- cats(evt_name_zone)[[1]][cats(evt_name_zone)[[1]]$EVT_NAME %in% freq(evt_name_zone)[,2],]
  set.cats(x=evt_name_zone, value=cats_update)
  
  # For topo layers, crop and mask to zone
  aspect_zone<- terra::crop(aspect, evt_gp_remap_mask, mask = TRUE)
  elevation_zone<- terra::crop(elevation, evt_gp_remap_mask, mask = TRUE)
  slope_zone<- terra::crop(slope, evt_gp_remap_mask, mask = TRUE)
  
  # Calculate northing and easting
  north_east <- terra::app(aspect_zone, fun = function(i) cbind(cos((pi/180)*i), sin((pi/180)*i)))
  northing_zone <- north_east[[1]]
  easting_zone  <- north_east[[2]]
  
  # Correct an issue with northing and easting. Where aspect = -1, these layers should be 0. 
  # Mask aspect = -1 pixels to 0 in easting and northing.
  northing_zone <- mask(northing_zone, aspect_zone, maskvalues=-1, updatevalue=0)
  easting_zone <- mask(easting_zone, aspect_zone, maskvalues=-1, updatevalue=0)
  
  # Save the intermediate rasters for the zone ----
  message("exporting layers")
  write_raster_with_lineage(evc_zone, glue::glue("{target_dir_mask_z}/evc.tif"), datatype = "INT2S", lineage_tags = lineage_tags, overwrite = overwrite_target_layers)
  write_raster_with_lineage(evh_zone, glue::glue("{target_dir_mask_z}/evh.tif"), datatype = "INT2S", lineage_tags = lineage_tags, overwrite = overwrite_target_layers)
  write_raster_with_lineage(evt_gp_zone, glue::glue("{target_dir_mask_z}/evt_gp.tif"), datatype = "INT4S", lineage_tags = lineage_tags, overwrite = overwrite_target_layers)
  write_raster_with_lineage(evt_gp_remap, glue::glue("{target_dir_mask_z}/evt_gp_remap.tif"), datatype = "INT2S", lineage_tags = lineage_tags, overwrite = overwrite_target_layers)
  write_raster_with_lineage(evt_name_zone, glue::glue("{target_dir_mask_z}/evt_name.tif"), datatype = "INT4S", lineage_tags = lineage_tags, overwrite = overwrite_target_layers)
  write_raster_with_lineage(aspect_zone, glue::glue("{target_dir_mask_z}/aspect.tif"), datatype = "FLT4S", lineage_tags = lineage_tags, overwrite = overwrite_target_layers)
  write_raster_with_lineage(elevation_zone, glue::glue("{target_dir_mask_z}/elevation.tif"), datatype = "FLT4S", lineage_tags = lineage_tags, overwrite = overwrite_target_layers)
  write_raster_with_lineage(slope_zone, glue::glue("{target_dir_mask_z}/slope.tif"), datatype = "FLT4S", lineage_tags = lineage_tags, overwrite = overwrite_target_layers)
  write_raster_with_lineage(northing_zone, glue::glue("{target_dir_mask_z}/northing.tif"), datatype = "FLT4S", lineage_tags = lineage_tags, overwrite = overwrite_target_layers)
  write_raster_with_lineage(easting_zone, glue::glue("{target_dir_mask_z}/easting.tif"), datatype = "FLT4S", lineage_tags = lineage_tags, overwrite = overwrite_target_layers)
  
  
  # Clear garbage
  gc()


}

