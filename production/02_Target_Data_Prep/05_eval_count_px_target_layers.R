# Script: 05_eval_count_px_target_layers.R
# Purpose: # Compare all target layers to make sure they have the same number of pixels and extents match for each zone

# Authors: 
# Lila Leatherman (lila.leatherman@usda.gov)
# Scott Zimmer (scott.zimmer@usda.gov)

# Inputs: 
# - Target layers for each zone

# Outputs:
# - CSV file with the number of pixels for each target layer in each zone

# Notes:

#===========================================================================

# Set up
#----------------------------------------------------#
source("production/02_Target_Data_Prep/00_config.R")
source("production/00_Library/treeMapLib.R")
source("production/02_Target_Data_Prep/targetDataProjectInputs.R")

targetDataProjectInputs(year_input = year_input,
                        study_area = study_area,
                        project_name = project_name, 
                        target_data_version = target_data_version,
                        start_year = 1999,
                        home_dir = home_dir,
                        data_dir = data_dir)

# Identify zones to run based on inputs
zones_list <- resolve_zones_to_run(zones_to_run)

# Run
#----------------------------------------------------------------#

message("Zones to run: ", zones_list)

# create data frame to hold outputs
layer_info_all <- data.frame()

# expected target layer names (without file extension)
expected_layer_names <- unique(target_vars)

for(zone_input in zones_list){
 
  zone_num = zone_input
 
  message(glue::glue("Checking target layer pixel numbers for zone {zone_input}"))
  targetDataZonalInputs(zone_input)
  
  # list all tifs in target folder
  layer_fns <- list.files(target_dir_mask_z, pattern = ".tif$", full.names = TRUE)
  
  # we don't care about evt_name
  layer_fns <- layer_fns[(str_detect(layer_fns,"evt_name", negate = TRUE))]

  # derive layer names from discovered files and check for missing/extra layers
  found_layer_names <- gsub("\\.tif$", "", basename(layer_fns))
  missing_layers <- setdiff(expected_layer_names, found_layer_names)
  unexpected_layers <- setdiff(found_layer_names, expected_layer_names)

  if (length(missing_layers) > 0) {
    warning(glue::glue(
      "zone {zone_input} - missing expected target layers: {paste(sort(missing_layers), collapse = ', ')}"
    ))
  }

  if (length(unexpected_layers) > 0) {
    warning(glue::glue(
      "zone {zone_input} - found unexpected target layers: {paste(sort(unexpected_layers), collapse = ', ')}"
    ))
  }

  if (length(layer_fns) == 0) {
    warning(glue::glue("zone {zone_input} - no target layer rasters found in {target_dir_mask_z}"))

    # carry forward missing expected layers so output table flags this zone.
    layer_info <- data.frame(
      layer_fns = NA_character_,
      name = expected_layer_names,
      numpx = NA_real_,
      zone = zone_input
    )
    layer_info_all <- rbind(layer_info_all, layer_info)
    write.csv(layer_info_all, glue::glue('{target_dir_layer_pixel_counts}/px_counts.csv'), row.names = FALSE)
    next
  }
  
  # create data frame
  layer_info <- data.frame(
    layer_fns = layer_fns,
    name = gsub("\\.tif$", "", basename(layer_fns)),
    numpx = NA_real_,
    zone = zone_input
  )
  
  # add rows for missing expected layers so downstream outputs show gaps explicitly
  if (length(missing_layers) > 0) {
    missing_layer_info <- data.frame(
      layer_fns = NA_character_,
      name = missing_layers,
      numpx = NA_real_,
      zone = zone_input
    )
    layer_info <- rbind(layer_info, missing_layer_info)
  }

  # load all .tifs in target folder
  target_stack <- terra::vrt(layer_fns, filename = glue::glue("{tmp_dir}/target_layers.vrt"), options = "-separate", overwrite = TRUE)
  names(target_stack) = gsub("\\.tif$", "", basename(layer_fns))
  
  message("counting number of px in each layer")
  
  # loop over each layer
  for (i in seq_along(names(target_stack))){
    
    # count px in each tif and append to data frame
    r <- target_stack[[i]]
    layer_info$numpx[layer_info$name == names(target_stack)[[i]]] <- length(values(r, na.rm = TRUE))
    
  }
  
  gc()
  
  # bind with data frame
  layer_info_all <- rbind(layer_info_all, layer_info)
  
  # write out to file
  write.csv(layer_info_all, glue::glue('{target_dir_layer_pixel_counts}/px_counts.csv'), row.names = FALSE)
  
  # look at data frame; report out if any layers don't have the same # of px   
  
  valid_numpx <- layer_info$numpx[!is.na(layer_info$numpx)]

  if (length(missing_layers) > 0) {
    message(glue::glue("zone {zone_input} - ALERT: missing expected layers; see warnings and px_counts.csv"))
  }

  if(length(valid_numpx) > 0 && n_distinct(valid_numpx) == 1) {
    print(glue::glue("zone {zone_input} - all target layers have the same number of px"))
  } else if(length(valid_numpx) > 0 && n_distinct(valid_numpx) > 1){
    print(layer_info)
    print(glue::glue("zone {zone_input} - target layers have different numbers of pixels, see table"))
    

  }
  
  
}
 


