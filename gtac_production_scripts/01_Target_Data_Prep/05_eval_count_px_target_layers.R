# For each zone:
# Compare all target layers to make sure they have the same number of pixels, 
# extents match, etc 

###########################################

################################################################
# Set up
################################################################

# Load config
#-------------------------------------------------#
config_path <- "gtac_production_scripts/01_Target_Data_Prep/00_config.R"
source(config_path)

# Load TreeMap script library
#--------------------------------------------------#

# necessary to load this before calling any of the home_dir, fia_dir, or data_dir objects
lib_path = "gtac_production_scripts/00_Library/treeMapLib.R"
source(lib_path)


###################################################
# LOAD DATA
###################################################

targetDataProjectInputs(year_input = year_input,
                        study_area = study_area,
                        project_name = project_name,
                        target_data_version = target_data_version,
                        start_year = 1999,
                        home_dir = home_dir,
                        data_dir = data_dir
                        )

# create data frame to hold outputs
layer_info_all <- data.frame()

# Identify zones to run based on inputs
zones_list <- resolve_zones_to_run(zones_to_run)


for(zone_input in zones_list){
 
  zone_num = zone_input
 
  message(glue::glue("Checking target layer pixel numbers for zone {zone_input}"))
  targetDataZonalInputs(zone_input)
  
  # list all tifs in target folder
  layer_fns <- list.files(target_dir_mask_z, pattern = ".tif$", full.names = TRUE)
  
  # we don't care about evt_name
  layer_fns <- layer_fns[(str_detect(layer_fns,"evt_name", negate = TRUE))]
  
  # create data frame
  layer_info = data.frame(layer_fns)
  layer_info$name = NA
  layer_info$numpx = NA
  layer_info$zone = zone_input
  
  # get layer names from fnames using regex / gsub
    for (i in seq_along(layer_info$layer_fns)) {
      layer_info$name[i] = gsub(".tif", "", str_split(layer_info$layer_fns, "/")[[i]][length(str_split(layer_info$layer_fns,"/")[[i]])])
  }
  
  
  # load all .tifs in target folder
  target_stack <- terra::vrt(layer_fns, filename = glue::glue("{tmp_dir}/target_layers.vrt"), options = "-separate", overwrite = TRUE)
  names(target_stack) = layer_info$name
  
  message("counting number of px in each layer")
  
  # loop over each layer
  for (i in seq_along(names(target_stack))){
    
    # count px in each tif and append to data frame
    r <- target_stack[[i]]
    layer_info$numpx[[i]] <- length(values(r, na.rm=T))
    
  }
  
  gc()
  
  # bind with data frame
  layer_info_all <- rbind(layer_info_all, layer_info)
  
  # write out to file
  write.csv(layer_info_all, glue::glue('{target_dir_layer_pixel_counts}/px_counts.csv'), row.names = FALSE)
  
  # look at data frame; report out if any layers don't have the same # of px   
  
  if(n_distinct(layer_info$numpx) == 1) {
    print(glue::glue("zone {zone_input} - all target layers have the same number of px"))
  } else if(n_distinct(layer_info$numpx) > 1){
    print(layer_info)
    print(glue::glue("zone {zone_input} - target layers have different numbers of pixels, see table"))
    

  }
  
  
}
 


