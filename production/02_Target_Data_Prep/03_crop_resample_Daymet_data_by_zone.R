# Script: 03_crop_resample_Daymet_data_by_zone.R
# Purpose: Crop, resample, and mask Daymet climate data to each Landfire zone
# Stage: 01 - Target Data Prep

# Authors: 
# Lila Leatherman (lila.leatherman@usda.gov)
# Scott Zimmer (scott.zimmer@usda.gov)

# Inputs: 
# - Raw climate layers
# - Reclassed final EVT_GP layers for each zone

# Outputs: 
# - Cropped, resampled, and masked climate layers for each zone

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

# Identify path to Daymet rasters
daymet_dir <- glue::glue('{home_dir}/01_Data/07_Daymet/daymet_north_america_normal/')

build_daymet_lineage_tags <- function(zone_input,
                                      var,
                                      zmask_path,
                                      daymet_source_path,
                                      focal_w_used,
                                      inherited_mask_tags,
                                      year_input,
                                      study_area) {
  build_common_tm_lineage_tags(
    stage = "02_Target_Data_Prep",
    script_name = "03_crop_resample_Daymet_data_by_zone.R",
    year_input = year_input,
    study_area = study_area,
    zone_input = zone_input,
    inherited_tags = inherited_mask_tags,
    extra_tags = c(
      glue::glue("TM_MASK_SOURCE={zmask_path}"),
      glue::glue("TM_MASK_SOURCE_LAYER=evt_gp.tif"),
      glue::glue("TM_DAYMET_SOURCE={daymet_source_path}"),
      glue::glue("TM_DAYMET_VAR={var}"),
      "TM_DAYMET_BASELINE=1981to2010",
      glue::glue("TM_DAYMET_FOCAL_WIDTH={focal_w_used}")
    )
  )
}

#-----------------------------------------------------------------------

# Loop through landfire zones, masking, reprojecting, resampling, and saving data by zone ------------

for (zone_input in zones_list){
    
  print(glue::glue("working on zone {zone_input}"))
  
  # set up target data env for zone
  targetDataZonalInputs(zone_input)
  
  # load desired mask for cropping and masking
  zmask_path <- glue::glue('{target_dir_mask_z}/evt_gp.tif')
  zmask <- terra::rast(zmask_path)
  inherited_mask_tags <- extract_metag_kv(zmask)
  zone_focal_w_used <- "none"
    
  for(var in clim_vars) {
    
    # for testing
    #var = clim_vars[1]
    
    print(glue::glue("working on {var}"))
    
    # load climate var
    daymet_source_path <- glue::glue("{daymet_dir}/{var}_normal_1981to2010.tif")
    clim <- terra::rast(daymet_source_path)

    # Track focal width per zone so all variables reuse the same successful value.
    focal_w_attempt <- if (zone_focal_w_used == "none") focal_w else as.numeric(zone_focal_w_used)
    focal_w_used <- zone_focal_w_used
    
    if(zone_input == 56) {
      # fill any holes in Dry Tortugas with custom function
      clim <- fillDayMetDryTortugas(clim, var)
    }
  
    # Make a reprojected extent for cropping the climate data
    zmask_extent_reproj<-  terra::project(ext(zmask), 
                                          from = crs(zmask), 
                                          to = crs(clim))  
      
    # First crop climate data by the reprojected extent ----
    clim_crop <- terra::crop(clim, zmask_extent_reproj, snap="out")
    
    # Then reproject, resample, and mask to the tree mask for the given landfire zone ----
    clim_zone <- terra::crop(terra::project(x = clim_crop, 
                                            y = zmask,
                                            method = "cubic",
                                            align = TRUE,
                                            res = res(zmask),
                                            threads = TRUE),
                             zmask, mask = TRUE, touches = TRUE)
  
    
    
    # Check valid pixel length
    #------------------------------------------------------------------------------------#
    
    # Check that the number of valid pixels between Mask and Daymet are the same
    zmask_px <- length(values(zmask, na.rm = T))
    clim_px <- length(values(clim_zone, na.rm = T))
    
    print(glue::glue("zmask pixels: {zmask_px}, clim pixels: {clim_px} "))
    
    
    # Either Export layer, or apply focal zone to make the reprojection align 
    export_ready <- FALSE

    if(zmask_px == clim_px) {
      
      print(glue::glue("Mask layer and DayMet have the same number of pixels! Exporting {var} for zone {zone_input}"))
      export_ready <- TRUE
      
    } else {
    
      # Start 
      repeat {
      
        # Fill holes if necessary - Try focal widths
        #--------------------------------------------------------------------------------------#
        
        print(glue::glue("zmask and {var} have different pixel numbers; filling DayMet holes using focal width = {focal_w_attempt}"))
        
        # Initial crop and perform focal analysis on the original Daymet rasters
        clim_focal<- terra::focal(terra::crop(clim, zmask_extent_reproj, touches=T), w=focal_w_attempt, fun="mean", na.policy="only", na.rm=T)
        
        # Final mask
        clim_zone<- terra::crop(terra::project(x = clim_focal, 
                                               y = zmask,
                                               method = "cubic",
                                               align = TRUE,
                                               res = res(zmask),
                                               threads = TRUE),
                                zmask, mask = TRUE, touches = TRUE)
        
        # Test for number of pixels again
        zmask_px <- length(values(zmask, na.rm = T))
        clim_px <- length(values(clim_zone, na.rm = T))
        zmask_px == clim_px
        #print(glue::glue("zmask pixels: {zmask_px}, clim pixels: {clim_px} "))
        
        
        # Either export the final output, or try again
        #----------------------------------------------------------------#
        if(zmask_px == clim_px) {
          
          print(glue::glue("zmask and DayMet have the same number of pixels! Exporting {var} for zone {zone_input}"))
         
          focal_w_used <- as.character(focal_w_attempt)
          zone_focal_w_used <- focal_w_used
          export_ready <- TRUE
          
          break
        } else {
          # If focal width is unsuccessful, increase by 2 for the next attempt
          # on this layer only.
          focal_w_attempt = focal_w_attempt + 2
        }
        }

    if (isTRUE(export_ready)) {
      daymet_lineage_tags <- build_daymet_lineage_tags(
        zone_input = zone_input,
        var = var,
        zmask_path = zmask_path,
        daymet_source_path = daymet_source_path,
        focal_w_used = focal_w_used,
        inherited_mask_tags = inherited_mask_tags,
        year_input = year_input,
        study_area = study_area
      )

      write_raster_with_lineage(clim_zone,
                                glue::glue('{target_dir_mask_z}/{var}.tif'),
                                datatype = "FLT4S",
                                lineage_tags = daymet_lineage_tags,
                                overwrite = TRUE)
    }
  
  # Clear garbage
  gc()

  
  
}
  }
}
