# Script: 

# Purpose: 
# Evaluate target layer values against X table values
# Get random samples from target layers to compare against values in X table

# Authors: 
# Scott Zimmer (scott.zimmer@usda.gov)
# Lila Leatherman (lila.leatherman@usda.gov)

# Inputs: 

# Outputs:

#=======================================================================S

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


# Run
#--------------------------------------------------#

# keys for layers and output names
layer_specs <- data.frame(
  short_name = c("dc", "dy", "easting", "elevation", "evc", "evh", "northing", "prcp", "slope", "srad", "swe", "tmax", "tmin", "vp", "vpd"),
  pattern = c("disturb_code.tif$", "disturb_year.tif$", "easting.tif$", "elevation.tif$", "evc.tif$", "evh.tif$", "northing.tif$", "prcp.tif$", "slope.tif$", "srad.tif$", "swe.tif$", "tmax.tif$", "tmin.tif$", "vp.tif$", "vpd.tif$"),
  stringsAsFactors = FALSE
)

# function to build zone 0 prefix for file paths
zone_key <- function(zone_num) {
  paste0("z", sprintf("%02d", as.integer(zone_num)))
}

zone_key_from_path <- function(path) {
  # Expected masked target path includes /zNN/.
  stringr::str_match(path, "[\\/](z[0-9]{2})[\\/]")[, 2]
}

build_zone_raster_lookup <- function(pattern) {
  rasters <- list.files(target_dir_mask, pattern = pattern, full.names = TRUE, recursive = TRUE)
  if (length(rasters) == 0) {
    stop(glue::glue("No rasters found for pattern: {pattern}"))
  }

  zkeys <- zone_key_from_path(rasters)
  keep <- !is.na(zkeys)
  rasters <- rasters[keep]
  zkeys <- zkeys[keep]

  duplicated_zones <- unique(zkeys[duplicated(zkeys)])
  if (length(duplicated_zones) > 0) {
    stop(glue::glue("Multiple rasters matched for zones {paste(duplicated_zones, collapse = ', ')} and pattern '{pattern}'."))
  }

  stats::setNames(rasters, zkeys)
}

# function to sample non-NA values from a raster given a set of random ids
sample_non_na_values <- function(raster_path, random_ids = NULL, sample_divisor = 1000) {
  r <- terra::rast(raster_path)
  vals <- terra::values(r, na.rm = TRUE)

  if (length(vals) == 0) {
    stop(glue::glue("Raster has no non-NA values: {raster_path}"))
  }

  if (is.null(random_ids)) {
    sample_size <- max(1, floor(length(vals) / sample_divisor))
    random_ids <- sample(seq_along(vals), sample_size, replace = FALSE)
  }

  if (length(vals) < max(random_ids)) {
    stop(glue::glue("Raster has fewer valid pixels than expected for shared random_ids: {raster_path}"))
  }

  vals[random_ids]
}

layer_raster_lookup <- setNames(
  lapply(layer_specs$pattern, build_zone_raster_lookup),
  layer_specs$short_name
)

# Loop through all target layers by zone.
#---------------------------------------------------------#
zones_list <- resolve_zones_to_run(zones_to_run)

for (zone_input in zones_list) {

  message(glue::glue("Getting sample target data values from zone {zone_input}"))

  current_zone_key <- zone_key(zone_input)
  zone_out_dir <- file.path(target_dir_layer_comparison, "target_layer_vectors",current_zone_key)
  if (!dir.exists(zone_out_dir)) {
    dir.create(zone_out_dir, recursive = TRUE, showWarnings = FALSE)
  }

  expected_zone_outputs <- file.path(zone_out_dir, paste0(layer_specs$short_name, ".rds"))
  existing_output_count <- sum(file.exists(expected_zone_outputs))

  if (!overwrite_existing_zone_samples && existing_output_count > 0) {
    message(glue::glue(
      "Skipping zone {zone_input}: {existing_output_count}/{length(expected_zone_outputs)} sample outputs already exist. Set overwrite_existing_zone_outputs = TRUE to rerun."
    ))
    next
  }

  # Use disturbance_code as the reference raster for random id selection.
  dc_path <- layer_raster_lookup$dc[[current_zone_key]]
  if (is.null(dc_path)) {
    stop(glue::glue("No disturb_code raster found for zone {current_zone_key}."))
  }

  reference_vals <- terra::values(terra::rast(dc_path), na.rm = TRUE)
  if (length(reference_vals) == 0) {
    stop(glue::glue("disturb_code raster has no non-NA values for zone {current_zone_key}."))
  }
  sample_size <- max(1, floor(length(reference_vals) / 1000))
  random_ids <- sample(seq_along(reference_vals), sample_size, replace = FALSE)
  saveRDS(reference_vals[random_ids], file.path(zone_out_dir, "dc.rds"))

  for (row_i in seq_len(nrow(layer_specs))) {
    layer_short_name <- layer_specs$short_name[[row_i]]

    if (layer_short_name == "dc") {
      next
    }

    layer_path <- layer_raster_lookup[[layer_short_name]][[current_zone_key]]
    if (is.null(layer_path)) {
      stop(glue::glue("No raster found for zone {current_zone_key} and layer {layer_short_name}."))
    }

    sampled_vals <- sample_non_na_values(layer_path, random_ids = random_ids)
    saveRDS(sampled_vals, file.path(zone_out_dir, paste0(layer_short_name, ".rds")))
  }

  gc()
  message(glue::glue("Finished getting sample target data values from zone {zone_input}"))
}
