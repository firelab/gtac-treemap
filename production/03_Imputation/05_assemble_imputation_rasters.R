# TreeMap Imputation Assembly
# Written by Lila Leatherman, lila.leatherman@usda.gov

# This script accomplishes the following: 
# - Load tiles from output
# - Assemble into one raster per zone
# - Calculate frequency table and export as .dbf attribute table

# Last updated: 8/12/2026

##################################################
# Set inputs
###################################################

#------------------------------------------------#
# # input raster tile base name
tile_name <- output_name

# desired name for output raster
rout_name <- glue::glue("{output_name}_Imputation")


#####################################################################
# Load supporting data
#####################################################################

message("loading data for raster assembly")

# Load target rasters - for reference and comparison
# ---------------------------------------------------------- #

# list raster files
flist_tif <- list.files(path = target_dir, pattern = glue::glue("*.tif$"), recursive = TRUE, full.names = TRUE)

# filter to target rasters of interest
flist_tif <- filter_disturbance_rasters(flist_tif, dist_layer_type) # custom function

# # remove aspect if it's present 
# flist_tif %<>%
#   str_subset("aspect", negate = TRUE)

# load rasters using custom function
rs2 <- load_and_name_rasters(flist_tif)

# # Prep binary disturbance code layer
# # ---------------------------------------------------------- #
# # Reclass disturbance to binary
# rs2$disturb_code_bin <- terra::classify(rs2$disturb_code, cbind(2, 1))
# names(rs2$disturb_code_bin) <- "disturb_code_bin"
# varnames(rs2$disturb_code_bin) <- "disturb_code_bin"
# 
# # remove original disturb code - model runs with binary
# rs2$disturb_code <- NULL
# 
# # subset layers to target vars
# rs2 <- subset(rs2, targetvars)

gc()

# FOR TESTING: Conditionally crop to aoi
#---------------------------------------------------#
if (!is.na(aoi_path)) {
  
  print("using input shapefile as AOI")
  
  # get input crs
  lf_crs <- crs(rs2)
  
  # crop and mask
  aoi <- terra::vect(aoi_path) %>% terra::project(lf_crs)
  rs2 <- terra::crop(rs2, aoi, mask = TRUE)
  
  gc()
  
} else {print("using extent of input raster stack as AOI")} 


#######################################################################
# Run
#######################################################################

message("assembling imputed tiles")

# list tiles from path
if(exists("k")) 
{
tile_list <- list.files(path = tile_dir, pattern = glue::glue("*k{k}.tif$"), recursive = TRUE, full.names = TRUE)
} else {
  tile_list <- list.files(path = tile_dir, pattern = glue::glue("*.tif$"), recursive = TRUE, full.names = TRUE)
}
# filter to tiles of interest - match tile name
tile_list <- tile_list[str_detect(tile_list, tile_name)]

if (length(tile_list) == 0) {
  stop(glue::glue("No imputation tiles were found for zone {zone_num} in {tile_dir}."))
}

tile_manifest_path <- glue::glue("{params_dir}/{output_name}_tile_manifest.RDS")
if (file.exists(tile_manifest_path)) {
  tile_manifest <- readRDS(tile_manifest_path)
  missing_tile_files <- tile_manifest$expected_tile_files[!file.exists(tile_manifest$expected_tile_files)]

  if (length(missing_tile_files) > 0) {
    missing_tile_labels <- basename(missing_tile_files)
    preview_count <- min(length(missing_tile_labels), 10)
    missing_tile_preview <- paste(missing_tile_labels[seq_len(preview_count)], collapse = ", ")

    stop(glue::glue(
      "Imputation tile completeness check failed for zone {zone_num}: missing {length(missing_tile_files)} of {length(tile_manifest$expected_tile_files)} expected tile files. Missing tiles include: {missing_tile_preview}"
    ))
  }

  message(glue::glue(
    "Imputation tile completeness check passed for zone {zone_num}: found all {length(tile_manifest$expected_tile_files)} expected tile files."
  ))
} else {
  message(glue::glue(
    "No tile manifest found for zone {zone_num}; skipping pre-assembly completeness check."
  ))
}

# load tiles as .vrt
vrt <- terra::vrt(tile_list, filename = glue::glue("{tmp_dir}/t_assemble.tif"),
                  overwrite = TRUE)

# extend to match dimension / number of NAs in target raster
vrt <- terra::extend(vrt, rs2)

# inspect
plot(vrt,
     main = glue::glue("Zone {zone_num}"))

# check that imputed output has the same number of data pixels as the target layers
#-------------------------------------------------------------------#
# only checking one layer in the target data stack because at this point, they are ostensibly the same
px_imputed <- global(vrt, fun = "notNA")[[1]]
px_target <- global(rs2[[1]], fun = "notNA")[[1]]

na_imputed <- global(vrt, fun = "isNA")[[1]]
na_target <- global(rs2[[1]], fun = "isNA")[[1]]

if (px_imputed == px_target) {
  message("Imputed and target layers have the same number of valid pixels-- you are good to go!")
} else {
  stop(glue::glue("Imputed and target layers have different numbers of valid pixels:
                  Imputed: {px_imputed}
                  Target: {px_target}"))
}

if (na_imputed == na_target) {
  message("Imputed and target layers have the same number of NA pixels-- you are good to go!")
} else {
  stop(glue::glue("Imputed and target layers have different numbers of NA pixels:
                  Imputed: {na_imputed}
                  Target: {na_target}"))
}

assembled_ras_out_path <- glue('{assembled_dir}/01_Imputation/{rout_name}.tif')

# export as single raster per zone
writeRaster(vrt, 
            assembled_ras_out_path,
            overwrite = TRUE,
            datatype="INT4U")

# Calculate frequency table
f<- freq(vrt)[,c(2:3)]
names(f)<-c("Value","Count")

#Write as dbf / attribute table
foreign::write.dbf(f,gsub(".tif",".tif.vat.dbf",assembled_ras_out_path))
print(paste0("Finished writing attribute table ",assembled_ras_out_path,".vat.dbf"))

message(glue::glue("Finished assembling imputed tiles; exported to {assembled_ras_out_path}"))

# clear unused memory
gc()

rm(tile_list, vrt, f, px_imputed, px_target, na_imputed, na_target, rs2)
