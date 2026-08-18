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
config_path <- "gtac_production_scripts/01_Target_Data_Prep/00_config.R"
source(config_path)

# 2) TreeMap Library 
lib_path = "gtac_production_scripts/00_Library/treeMapLib.R"
source(lib_path)

# 3) Script-level functions
source("gtac_production_scripts/01_Target_Data_Prep/targetDataProjectInputs.R")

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

#-----------------------------------------------------------------------

# Loop through landfire zones, masking, reprojecting, resampling, and saving data by zone ------------

for (zone_input in zones_list){
    
  print(glue::glue("working on zone {zone_input}"))
  
  # set up target data env for zone
  targetDataZonalInputs(zone_input)
  
  # load desired mask for cropping and masking
  zmask <- terra::rast(glue::glue('{target_dir_mask_z}/evt_gp.tif'))
    
  for(var in clim_vars) {
    
    # for testing
    #var = clim_vars[1]
    
    print(glue::glue("working on {var}"))
    
    # load climate var
    clim <- terra::rast(glue::glue("{daymet_dir}/{var}_normal_1981to2010.tif"))
    
    # fill any holes in Dry Tortugas with custom function
    clim <- fillDayMetDryTortugas(clim, var)
  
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
    if(zmask_px == clim_px) {
      
      print(glue::glue("Mask layer and DayMet have the same number of pixels! Exporting {var} for zone {zone_input}"))
      
      #If zmask pixels = clim px, then export
      writeRaster(clim_zone,
                  glue::glue('{target_dir_mask_z}/{var}.tif'),
                  datatype = "FLT4S", overwrite = TRUE)
      
    } else {
    
      # Start 
      repeat {
      
        # Fill holes if necessary - Try focal widths
        #--------------------------------------------------------------------------------------#
        
        print(glue::glue("zmask and {var} have different pixel numbers; filling DayMet holes using focal width = {focal_w}"))
        
        # Initial crop and perform focal analysis on the original Daymet rasters
        clim_focal<- terra::focal(terra::crop(clim, zmask_extent_reproj, touches=T), w=focal_w, fun="mean", na.policy="only", na.rm=T)
        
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
         
          #If zmask pixels = clim px, then export
          writeRaster(clim_zone,
                        glue::glue('{target_dir_mask_z}/{var}.tif'),
                        datatype = "FLT4S", overwrite = TRUE) 
          
          break
        } else {
          # if focal width unsuccessful, increase by 2 for next attempt 
          # otherwise, keep focal_w the same for vars in the same zone
          focal_w = focal_w+2 
        }
        }
  
  # Clear garbage
  gc()

  
  
}
  }
}
