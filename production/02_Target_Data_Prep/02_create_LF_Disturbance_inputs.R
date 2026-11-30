# Script: 02_create_LF_Disturbance_inputs.R
# Purpose: Prepare disturbance code and disturbance year input variables
# Stage: 01 - Target Data Prep

# Authors: 
# Lila Leatherman (lila.leatherman@usda.gov)
# Scott Zimmer (scott.zimmer@usda.gov)

# Final Output Rasters: 
# - disturbance code (0/1/2 for none/Fire/Other)
# - disturbance year - years since disturbance

# Optional Intermediate Output Rasters: 
# - landfire fire years 
# - landfire fire binary
# - landfire insect and disease years
# - landfire insect and disease binary

# Notes: 
# Based on script "rmrs_production_scripts/00_USDA_TreeMap_2014/reclass_Landfire_disturbance_rasters_for_tree_list.py" by Karin Riley (karin.riley@usda.gov)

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

# CRS target for gated reprojection and QA checks
target_crs <- output_crs

# Load Landfire disturbance data
#-----------------------------------------------------#

# Load the landfire zones 
lf_zones <- terra::vect(lf_zones_path)

# Reproject the landfire zones to match the desired CRS
lf_zones <- project_if_needed(lf_zones, target_crs)

message("Identifying landfire disturbance data to load")

lf_files <- list.files(lf_dist_dir, full.names = TRUE, recursive = TRUE, pattern = ".tif$")

# filter files to only files we're interested in 
lf_files %<>% 
  #str_subset(pattern = "HDst", negate = TRUE)  %>% # remove historic disturbance
  str_subset(pattern = file_pattern) %>% # select only files from the map area of choice
  cbind(str_extract(., "[1-2][0,9][0-9][0-9]")) %>% # bind with year
  as.data.frame() %>% # convert the list to a data.frame
  dplyr::rename("year" = "V2",
                "path" = ".") %>%
  dplyr::mutate(year = as.numeric(year)) %>%
  arrange(year) %>% # sort by year
  filter(year %in% year_list) # filter to years of interest

# #inspect
# lf_files$path
# terra::rast(lf_files[25,1])

# VRT is created per-zone after targetDataZonalInputs(), because tmp_dir is
# cleared there and would otherwise delete a prebuilt VRT path.

##### Get change codes to reclassify
##############################################################

message("Setting up reclassification")

# field info in metadata: https://apps.fs.usda.gov/fsgisx01/rest/services/RDW_Landfire/US_Disturbance_v200/ImageServer/info/metadata
# for landfire: classes of change are denoted by middle digit
# first digit = source; third digit = severity (1-3 low to high)
# key to middle digit:
#0: wildland fire
#1: development; fire
#2: clearcut; fire
#3: chemical; fire; harvest
#4: thinning (441-443; 741-743); insects (541-543; 841-843; 1041-1043)
#5: mastication; disease (551-553; 851-853; 1051-1053)
#6: exotics: (561-563; 1061-1063; )
#7: herbicide; wildfire
#8: biological (581-583; 881-883; 1081-1083)
#9: prescribed fire
#10:
#11: unknown

# list codes that correspond to disturbance of interest
# ranges taken from karin riley's reclass script "reclass_Landfire_disturbance_rasters_for_tree_list.py"
# values > 2000 are for 2024 disturbance and onward, where classification schema changed and new codes were added.
# watch out for code 16 - water 
fire_codes <- c(seq(10,15,1), seq(17,234,1), seq(470,504,1), seq(770,804, 1), seq(970,1002,1),  
seq(2011, 2024), seq(2480,2487), seq(2490,2497), seq(2500,2507))
ind_codes <- c(seq(540,564,1), seq(840,854,1), seq(861, 863, 1), seq(1040,1062,1),
seq(2540,2547), seq(2550, 2557), seq(2560,2567), seq(2580,2587) )


# Create matrices for reclassifying
#---------------------------------------------#

# set NA value for reclass
NAValue = NA

# list all possible codes 
nums <- c(-9999, -1111, seq(0, 2733, 1))

# list numbers
rcl_fire <- nums
rcl_ind <- nums

# replace fire codes with 1, all others with na
fire_code = 1
rcl_fire[rcl_fire %in% fire_codes] <- fire_code 
rcl_fire[rcl_fire !=fire_code] <- NAValue
rcl_fire_matrix <- cbind(nums, rcl_fire)

# replace ind codes with 2, all others with na
ind_code = 2
rcl_ind[rcl_ind %in% ind_codes] <- ind_code 
rcl_ind[rcl_ind != ind_code] <- NAValue
rcl_ind_matrix <- cbind(nums, rcl_ind)

# reclass matrices for tiles
rcl_index_to_year <- cbind(c(seq(1:length(lf_files$year))), lf_files$year)
fire_years_reclass <- cbind(year_list, fire_code)
ind_years_reclass <- cbind(year_list, ind_code)
na_value_year_rcl <- cbind(c(NAValue, NAValue_year))
na_value_code_rcl <- cbind(c(NAValue, NAValue_code))

#####################################################
# Prep Landfire Disturbance - by zone
####################################################

# Resolve immediately before the loop so an interactive session cannot reuse a
# stale `zones_list` created by another script or an earlier partial run.
disturbance_zones <- resolve_zones_to_run(zones_to_run)
message(glue::glue("Disturbance zones to process: {toString(disturbance_zones)}"))

for(zone_input in disturbance_zones){
  
  zone_num = zone_input
  
  message(glue::glue("Creating disturbance layers for zone {zone_input}"))
  targetDataZonalInputs(zone_input)

  # Build a fresh shared VRT for this zone after tmp_dir reset.
  lf_dist_vrt_path <- glue::glue("{tmp_dir}/lf_dist.vrt")
  lf_dist <- terra::vrt(lf_files$path,
                        filename = lf_dist_vrt_path,
                        options = "-separate",
                        overwrite = TRUE)
  
  tic()
  
  # Subset to zone
  #----------------------------------------------------#
  lf_zone <- lf_zones[lf_zones$ZONE_NUM == zone_input,]
  
  # Make tiles
  #----------------------------------------------------#
  message("making tiles")
  
  # how big is the zone? 
  # maybe: if zone > size, then tile
  #expanse <- terra::expanse(zone, unit = "km")
  
  # convert zone shp to raster
  bbox <- terra::rast(lf_zone, crs = terra::crs(lf_zone), resolution = terra::res(lf_dist))
  lf_zone_r <- terra::rasterize(lf_zone, bbox)
  
  # break up zone into multiple sections to speed up processing
  h <- base::ceiling(ncol(lf_zone_r)/break.up)
  v <- base::ceiling(nrow(lf_zone_r)/break.up)
  
  # aggregate - template for making tiles to divvy up zone
  agg <- terra::aggregate(lf_zone_r, fact = c(h,v))
  agg[] <- 1:ncell(agg)
  
  # inspect tiles
  if(visualize_tiles){
    plot(agg)
    plot(lf_zone, add = TRUE, main = glue::glue('tiles for zone {zone_num}'))
  }

  # subset the raster and create temporary files
  # tiles with only NA values are omitted
  # the function returns file names for the temporary files
  tiles <- lf_zone_r %>%
    terra::makeTiles(agg, paste0(tempfile(), '_.tif'), na.rm = TRUE)
  
  message(glue::glue('n tiles = {length(tiles)}; tile size = {h}px x {v}px'))
  
  rm(agg, bbox)
  gc()
  
  # Loop over tiles
  #---------------------------------------------------------------#
  message("Looping over tiles: Getting most recent year of change from Landfire stack")
  
  cl <- NULL
  tile_progress <- NULL
  tryCatch({
    # set up dopar
    cl <- makeCluster(ncores, outfile = glue::glue("{tmp_dir}/cl_report.txt"))
    registerDoParallel(cl)
    #registerDoSEQ() # option to register sequentially - for testing
    
    # load packages to each cluster
    clusterCall(cl, function(){
      library(tidyverse);
      library(glue);
      library(terra)
    })

    # preflight shared VRT access on each worker and keep a worker-local handle
    worker_vrt_ready <- clusterCall(cl, function(vrt_path) {
      r <- terra::rast(vrt_path)
      if (terra::nlyr(r) < 1) {
        stop(glue::glue("VRT opened but has no layers: {vrt_path}"))
      }
      assign(".lf_dist_worker", r, envir = .GlobalEnv)
      TRUE
    }, lf_dist_vrt_path)

    if (!all(unlist(worker_vrt_ready))) {
      stop(glue::glue("One or more workers could not open shared VRT path: {lf_dist_vrt_path}"))
    }
    
    total_tiles <- length(tiles)
    tile_chunk_size <- max(1, floor(total_tiles / max(1, ncores * 4)))
    tile_chunks <- split(seq_len(total_tiles), ceiling(seq_len(total_tiles) / tile_chunk_size))
    tile_progress <- utils::txtProgressBar(min = 0, max = total_tiles, style = 3)
    processed_tiles <- 0

    # foreach loop dopar over tiles in chunks so progress can be updated on main process
    for (tile_idx in tile_chunks) {
      foreach(i = tile_idx,
              .packages= c("terra", "magrittr", "glue"),
              .export=c("tmp_dir", "rcl_fire_matrix", "rcl_ind_matrix", "rcl_index_to_year")
      ) %dopar% {
    
    # for testing
    #i = 1
    #message(glue::glue("working on tile {i}"))
    
    fn <- tiles[i]
    
    # read raster tile into memory
    tile <- terra::rast(fn) %>%
      terra::trim(value = NA)
    
    # Crop landfire disturbance layers to tile
    #---------------------------------------------#
    tile_r <- terra::crop(.lf_dist_worker, tile)
    tile_r_mask <- terra::classify(tile_r[[1]], cbind(-9999, NA))
    
    
    # Prep Landfire fire layers
    # --------------------------------------------#
    # get year of most recent fire
    lf_fire_years_tile <- 
      tile_r %>%
      terra::classify(rcl_fire_matrix) %>% # reclass fire codes to binary indicator for each year
      terra::app(which.max.hightie) %>% # get most recent year
      terra::classify(rcl_index_to_year) %>% # reclassify index values to years
      terra::mask(tile_r_mask) # mask to zone
    
    # Export
    #---------------------------------------#
    writeRaster(lf_fire_years_tile, 
                filename = glue::glue('{tmp_dir}/lf/fire_years_tile{i}.tif'),
                datatype = "INT2S",
                overwrite = TRUE)
    
    
    # remove unused files
    rm(lf_fire_years_tile)
    gc()
    
    # Prep Landfire insect and disease
    # -----------------------------------------#
    
    # get year of most recent insect and disease
    lf_ind_years_tile <- 
      tile_r %>%
      terra::classify(rcl_ind_matrix) %>% # reclass disturbance codes to binary for each year
      terra::app(which.max.hightie) %>% # get most recent year of disturbance
      terra::classify(rcl_index_to_year)%>% # reclassify index values to years
      terra::mask(tile_r_mask) # mask to zone
    
    # Export tiles
    #---------------------------------------#
    
    writeRaster(lf_ind_years_tile, 
                filename = paste0(tmp_dir, "/lf/ind_years_tile", i, ".tif"),
                datatype = "INT2S",
                overwrite = TRUE)
    
    # remove unused files
    rm(lf_ind_years_tile, tile, tile_r)
    
    gc()
    
      } # end loop over tiles in chunk

      processed_tiles <- processed_tiles + length(tile_idx)
      utils::setTxtProgressBar(tile_progress, processed_tiles)
    }

    close(tile_progress)
    tile_progress <- NULL
  },
  finally = {
    if (!is.null(tile_progress)) {
      try(close(tile_progress), silent = TRUE)
    }
    if (!is.null(cl)) {
      try(stopCluster(cl), silent = TRUE)
    }
    registerDoSEQ()
  })
  
  
  #############################################
  # MERGE TILES TO ZONE 
  #############################################
  
  message("merging tiles to zone")
  
  # load forest mask
  zmask_path <- glue::glue('{target_dir_mask_z}/evt_gp_remap.tif')
  zmask_source <- terra::rast(zmask_path)
  zmask <- project_if_needed(zmask_source, target_crs)

  inherited_mask_tags <- extract_metag_kv(zmask_source)

  disturbance_lineage_tags <- build_common_tm_lineage_tags(
    stage = "02_Target_Data_Prep",
    script_name = "02_create_LF_Disturbance_inputs.R",
    year_input = year_input,
    study_area = study_area,
    zone_input = zone_input,
    inherited_tags = inherited_mask_tags,
    extra_tags = c(
      glue::glue("TM_MASK_SOURCE={zmask_path}"),
      glue::glue("TM_MASK_SOURCE_LAYER=evt_gp_remap.tif")
    )
  )
  
  # list fire tiles
  fire_tiles <- list.files(path = glue::glue('{tmp_dir}/lf/'), 
                           pattern = "fire",
                           full.names = TRUE)
  
  # list ind tiles
  ind_tiles <- list.files(path = glue::glue('{tmp_dir}/lf/'), 
                          pattern = "ind",
                          full.names = TRUE)
  
  # Read in tiles as vrt
  lf_fire_years <- terra::vrt(fire_tiles,  glue('{tmp_dir}/lf_fire.vrt'), overwrite = TRUE) 
  lf_ind_years <- terra::vrt(ind_tiles, glue('{tmp_dir}/lf_ind.vrt'), overwrite = TRUE) 
  
  # Reclass to binary 
  #----------------------------------------_---#
  
  # reclassify to binary indicator of fire over all years
  lf_fire_binary <-
    lf_fire_years %>%
    terra::classify(fire_years_reclass) 
  
  # reclassify to binary indicator of insect and disease (ind) over all years
  lf_ind_binary <-
    lf_ind_years %>%
    terra::classify(ind_years_reclass) 
  
  if(export_intermediate_dist_rasters){
    message("exporting intermediate disturbance rasters")
    # export intermediate files
    lf_fire_years_outpath <- glue::glue('{target_dir_mask_z}/lf_fire_years.tif')
    lf_fire_binary_outpath <- glue::glue('{target_dir_mask_z}/lf_fire_binary.tif')
    lf_ind_years_outpath <- glue::glue('{target_dir_mask_z}/lf_ind_years.tif')
    lf_ind_binary_outpath <- glue::glue('{target_dir_mask_z}/lf_ind_binary.tif')

    # Export intermediate files
    #-------------------------------------------------#
    message("Exporting lf fire years and binary raster...")
    # write these files out
    writeRaster(lf_fire_years, lf_fire_years_outpath,
                datatype = "INT2U",
                overwrite = overwrite_target_layers)
    writeRaster(lf_fire_binary, lf_fire_binary_outpath,
                datatype = "INT1U",
                overwrite = overwrite_target_layers)
    
    message("Exporting lf insect-disease years and binary raster....")
    # write these files out
    writeRaster(lf_ind_years, lf_ind_years_outpath,
                datatype = "INT2U",
                overwrite = overwrite_target_layers)
    writeRaster(lf_ind_binary, lf_ind_binary_outpath,
                datatype = "INT1U",
                overwrite = overwrite_target_layers)
    
    #rm(lf_ind_binary, lf_ind_years, lf_fire_binary, lf_fire_years)
  
  }
  
  #####################################################
  # MERGE DISTURBANCE TYPE TO FINAL DISTURBANCE LAYERS
  ######################################################
  
  message("creating final disturbance layers")
  
  dist_year <- terra::merge(lf_fire_years, lf_ind_years) %>% # merge fire and slow loss 
    terra::app(function(x) model_year - x ) %>% # calculate years since disturbance 
    terra::classify(cbind(NAValue,NAValue_year)) %>% # set no data values
    terra::project(output_crs) %>% # make sure it's in the desired projection
    terra::extend(zmask, fill = NAValue_year) %>% # make sure extents match
    terra::crop(zmask, mask = TRUE) # crop and mask
  
  dist_code <- terra::merge(lf_fire_binary, lf_ind_binary) %>% # merge fire and slow loss
    terra::classify(cbind(NAValue,NAValue_code)) %>% # set no data values
    terra::project(output_crs) %>% # make sure it's in the desired projection
    terra::extend(zmask, fill = NAValue_code) %>% # make sure extents match
    terra::crop(zmask, mask = TRUE) # crop and mask
      
  if(visualize_dist_rasters){
    message("visualizing disturbance rasters")
    plot(lf_fire_years)
    plot(dist_year)
    plot(lf_fire_binary)
    plot(dist_code)
  }
  
  # Export
  # -------------------------------------------------#
    
  message("exporting disturbance year and disturbance type")

  assert_target_crs(dist_year, target_crs, "dist_year pre-write")
  assert_target_crs(dist_code, target_crs, "dist_code pre-write")

  dist_year_outpath <- glue::glue('{target_dir_mask_z}/disturb_year.tif')
  dist_code_outpath <- glue::glue('{target_dir_mask_z}/disturb_code.tif')
    
  #export
  write_raster_with_lineage(dist_year,
                            dist_year_outpath,
                            datatype = "INT1U",
                            lineage_tags = c(disturbance_lineage_tags, "TM_OUTPUT_LAYER=disturb_year"))
  
  write_raster_with_lineage(dist_code,
                            dist_code_outpath,
                            datatype = "INT1U",
                            lineage_tags = c(disturbance_lineage_tags, "TM_OUTPUT_LAYER=disturb_code"))

  dist_year_written <- terra::rast(dist_year_outpath)
  dist_code_written <- terra::rast(dist_code_outpath)
  assert_target_crs(dist_year_written, target_crs, "disturb_year.tif post-write")
  assert_target_crs(dist_code_written, target_crs, "disturb_code.tif post-write")
  message(glue::glue("CRS check passed for zone {zone_input}"))
  
  # Remove unused and files to start prep for next zone
  rm(lf_ind_binary, lf_fire_binary, lf_ind_years, lf_fire_years)
  rm(dist_year, dist_code, zmask, dist_year_written, dist_code_written, lf_dist)
  
  gc()
    
  message(glue::glue('done with zone {zone_input}'))
  toc()

  
  }

