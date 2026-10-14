# TreeMap Imputation
# Original script written by Isaac Grenfell, RMRS (igrenfell@gmail.com) 
# original script: "rmrs_production_scripts/2016_updated_production_scripts/yai-treemap commented.R"

# Updated script written by Lila Leatherman (Lila.Leatherman@usda.gov) and Scott Zimmer

# Last updated: 10/12/26

# This script accomplishes the following tasks: 
# - Run imputation over provided input area and target rasters
# - Save outputs as raster tiles


###########################################################################
# Set inputs
###########################################################################

# Parallelization settings
#----------------------------------------#
# Number of cores
ncores <- 35

# Tiling settings
# ---------------------------------------#
# set dimensions of tile - value is the length of one side of a tile, in pixels
tile_size <- 2000

# Select tiles to run
# if NA, defaults to all tiles in list
#----------------------------------------#
which_tiles <- NA
resume_existing_tiles <- TRUE
tile_write_attempts <- 3
tile_write_retry_seconds <- 10

####################################################################
# Load data
####################################################################

message("  Loading data...")

# Load imputation model
# ---------------------------------------------------------- #

#load model
yai <- readr::read_rds(model_path)
message(glue::glue("Loaded model from {model_path}"))

# get names of variables included in model
model_vars_names <- names(yai$xRefs)
model_vars <- model_vars_names %>% str_subset("point_", negate = TRUE) %>% sort() # remove point_x and point_y as these are calculated tile by tile in the imputation step

# Load target rasters
# ---------------------------------------------------------- #

message("  Loading target rasters...")

# list raster files
flist_tif <- list.files(path = target_dir, pattern = "*.tif$", recursive = TRUE, full.names = TRUE)

# filter to target rasters of interest
flist_tif <- filter_disturbance_rasters(flist_tif, dist_layer_type) # custom function

# remove aspect if it's present 
flist_tif %<>%
  str_subset("aspect", negate = TRUE)

# load rasters using custom function
rs2 <- load_and_name_rasters(flist_tif)

# Prep binary disturbance code layer
# ---------------------------------------------------------- #
# Reclass disturbance to binary
rs2$disturb_code_bin <- terra::classify(rs2$disturb_code, cbind(2, 1))
names(rs2$disturb_code_bin) <- "disturb_code_bin"
varnames(rs2$disturb_code_bin) <- "disturb_code_bin"

# remove original disturb code - model runs with binary
rs2$disturb_code <- NULL

# subset layers to vars present in model
rs2 <- subset(rs2, model_vars)

# Target layer checks
#----------------------------------------------------------------- #
# CHECK if all target layers have the same # of NA / non-NA pixels

# get count of non-NA px for all layers 
px_count <- data.frame(global(rs2, fun = "notNA"))
na_count <- data.frame(global(rs2, fun = "isNA"))

if (!identical(min(px_count[, 1]), max(px_count[, 1]))) {
  stop("ERROR: Target layers have different numbers of valid pixels. Check px_count object for details.")
} else {
  message("Target layers all have identical numbers of valid pixels.")
}

if (!identical(min(na_count[, 1]), max(na_count[, 1]))) {
  stop("ERROR: Target layers have different numbers of NA pixels. Check na_count object for details.")
} else {
  message("Target layers all have identical numbers of NA pixels.")
}

# check if we have all the same layers as are included in the model
if (!identical(model_vars, sort(names(rs2)))) {
  stop("ERROR: Target layer names don't match variables in input model")
} else {
  message("Target layer names match variables in input model - you're good to go!")
}

gc()

# FOR TESTING: Conditionally crop to aoi
# ---------------------------------------------------------- #
if (!is.na(aoi_path)) {
  
  print("using input shapefile as AOI")
  
  # get desired crs
  lf_crs <- terra::crs(rs2)
  
  # crop and mask
  aoi <- terra::vect(aoi_path)%>% terra::project(lf_crs)
  rs2 <- terra::crop(rs2, aoi, mask = TRUE)
  
  gc()
  
} else {
  print("using extent of input raster stack as AOI") 
}

##################################################################
#Set up for applying imputation
###################################################################

message("  Setting up tiles for imputation...")

# Set inputs for run
# ---------------------------------------------------------- #

# first row to start test on
#test_row <- 1 # adjust this if using a test AOI or tiles vs whole zone

#ntest_rows <- tile_size

# set up rows to run over
row1 <- 1
row2 <- tile_size

# Set up tiles for imputation
# ---------------------------------------------------------- #

# aggregate - template for making tiles
# get values so i can see which tiles overlap the zone
agg <- terra::aggregate(rs2[[1]], fact = tile_size,
                        fun = "median", na.rm = TRUE)

# subset the raster and create temporary files
# tiles with only NA values are omitted
# the function returns file names for the temporary files
tiles <- rs2 %>%   
  terra::makeTiles(agg, paste0(tempfile(), "_.tif"), na.rm = TRUE)

# garbage collector
gc()


# Inspect tiles
# ---------------------------------------------------------- #
# prepare tiles for plotting
p <- terra::init(agg, "cell") %>%
  terra::mask(agg) %>%
  terra::as.polygons(values  = TRUE)

names(p) <- "cell"
p$cell <- seq_len(nrow(p))

# # plot tiles
# plot(rs2[[2]], legend = FALSE)
# plot(p, "cell", alpha = 0.25, add=TRUE, main = glue::glue("Tiles for imputation over zone {zone_num}"))

# Select tiles to run
# ---------------------------------------------------------- #

n_tiles <- length(tiles)

# if which_tiles is NA, default to all tiles
if (is.na(which_tiles[1])) {
  which_tiles <- seq_along(tiles)
}

if (!length(which_tiles)) {
  stop("ERROR: No tiles were selected for imputation.")
}

invalid_tiles <- setdiff(which_tiles, seq_len(n_tiles))
if (length(invalid_tiles) > 0) {
  stop(glue::glue(
    "ERROR: which_tiles contains invalid tile indices: {paste(invalid_tiles, collapse = ', ')}. Valid tile range is 1 to {n_tiles}."
  ))
}

if (!dir.exists(tile_dir)) {
  dir.create(tile_dir, recursive = TRUE, showWarnings = FALSE)
}
if (!dir.exists(tile_dir)) {
  stop(glue::glue("ERROR: Imputation tile output directory is unavailable: {tile_dir}"))
}

tile_output_paths <- file.path(
  tile_dir,
  glue::glue("{output_name}_tile{seq_len(n_tiles)}.tif")
)
tile_manifest_path <- glue::glue("{params_dir}/{output_name}_tile_manifest.RDS")
compatible_manifest_exists <- FALSE

if (isTRUE(resume_existing_tiles) && file.exists(tile_manifest_path)) {
  previous_manifest <- readRDS(tile_manifest_path)
  manifest_fields <- c("zone_num", "output_name", "tile_size", "n_tiles")
  incompatible_fields <- manifest_fields[!vapply(
    manifest_fields,
    function(field) identical(previous_manifest[[field]], get(field)),
    logical(1)
  )]
  if (length(incompatible_fields) > 0) {
    stop(glue::glue(
      "ERROR: Existing tile manifest is incompatible with this run ({paste(incompatible_fields, collapse = ', ')}): {tile_manifest_path}"
    ))
  }
  compatible_manifest_exists <- TRUE
}

is_readable_tile <- function(path) {
  if (!file.exists(path) || is.na(file.info(path)$size) || file.info(path)$size <= 0) {
    return(FALSE)
  }

  tryCatch({
    candidate <- terra::rast(path)
    nlyr(candidate) == 1 && ncell(candidate) > 0
  }, error = function(e) FALSE)
}

completed_tiles <- integer()
if (isTRUE(resume_existing_tiles) && compatible_manifest_exists) {
  completed_tiles <- which(vapply(tile_output_paths, is_readable_tile, logical(1)))
}
tiles_to_run <- setdiff(sort(unique(as.integer(which_tiles))), completed_tiles)

tile_manifest <- list(
  zone_num = zone_num,
  output_name = output_name,
  tile_dir = tile_dir,
  tile_size = tile_size,
  n_tiles = n_tiles,
  which_tiles = sort(unique(as.integer(which_tiles))),
  tiles_to_run = tiles_to_run,
  completed_tiles_at_start = completed_tiles,
  expected_tile_files = tile_output_paths,
  created_at = as.character(Sys.time())
)
saveRDS(tile_manifest, tile_manifest_path)
message(glue::glue("Saved imputation tile manifest: {tile_manifest_path}"))

if (length(completed_tiles) > 0) {
  message(glue::glue(
    "Resuming imputation: preserving {length(completed_tiles)} readable existing tile(s)."
  ))
}


# Set up parallel processing
# ---------------------------------------------------------- #
write_tile_atomic <- function(tile_out, final_path, tile_number) {
  last_error <- NULL

  for (attempt in seq_len(tile_write_attempts)) {
    partial_path <- file.path(
      dirname(final_path),
      glue::glue(".{tools::file_path_sans_ext(basename(final_path))}_partial_{Sys.getpid()}.tif")
    )
    unlink(partial_path)

    write_succeeded <- tryCatch({
      if (!dir.exists(dirname(final_path))) {
        dir.create(dirname(final_path), recursive = TRUE, showWarnings = FALSE)
      }
      if (!dir.exists(dirname(final_path))) {
        stop(glue::glue("output directory is unavailable: {dirname(final_path)}"))
      }

      terra::writeRaster(
        tile_out,
        filename = partial_path,
        datatype = "INT4U",
        overwrite = TRUE
      )
      if (!is_readable_tile(partial_path)) {
        stop("temporary tile could not be reopened after writing")
      }
      if (file.exists(final_path) && !file.remove(final_path)) {
        stop("existing invalid tile could not be removed")
      }
      if (!file.rename(partial_path, final_path)) {
        stop("temporary tile could not be renamed to its final filename")
      }
      TRUE
    }, error = function(e) {
      last_error <<- e
      FALSE
    }, finally = {
      if (file.exists(partial_path)) {
        unlink(partial_path)
      }
    })

    if (write_succeeded) {
      return(invisible(final_path))
    }
    if (attempt < tile_write_attempts) {
      message(glue::glue(
        "Tile {tile_number} write attempt {attempt} of {tile_write_attempts} failed: {conditionMessage(last_error)}. Retrying in {tile_write_retry_seconds} seconds..."
      ))
      Sys.sleep(tile_write_retry_seconds)
    }
  }

  stop(glue::glue(
    "Failed to write tile {tile_number} after {tile_write_attempts} attempts to {final_path}: {conditionMessage(last_error)}"
  ))
}

run_tile_imputation <- function() {
  if (length(tiles_to_run) == 0) {
    message("All requested imputation tiles already exist and are readable; no tiles need to run.")
    return(invisible(NULL))
  }

  message("  Setting up parallel processing...")
  cl <- parallel::makeCluster(ncores)
  on.exit({
    try(parallel::stopCluster(cl), silent = TRUE)
    foreach::registerDoSEQ()
  }, add = TRUE)

  backend <- tryCatch(
    {
      doParallel::registerDoParallel(cl)
      "doParallel"
    },
    error = function(e) {
      message("doParallel registration failed; falling back to doSNOW.")
      doSNOW::registerDoSNOW(cl)
      "doSNOW"
    }
  )
  message(glue::glue("Using parallel backend: {backend}"))

  parallel::clusterCall(cl, function() {
    library(yaImpute)
    library(randomForest)
  })
  parallel::clusterExport(cl, varlist = c("yai", "impute_row_optimize"))

  message(glue::glue(
    "Total tiles: {n_tiles}. Running {length(tiles_to_run)} tile(s), {min(tiles_to_run)} to {max(tiles_to_run)}!"
  ))

for (j in tiles_to_run) {
  
  #j <- 1 # for test
  
  # select tile to run
  fn <- tiles[j]
  message(glue::glue("working on tile {j} of {n_tiles}!"))
  
  # read raster tile into memory
  ras <- terra::rast(fn)
  
  # get metadata from raster tile
  nrow_r <- nrow(ras)
  ncol_r <- ncol(ras)
  ext_r <- terra::ext(ras)
  crs_r <- terra::crs(ras)
  
  gc()
  
  # add XY coords to raster
  ras$point_x <- terra::init(ras, "x")
  names(ras$point_x) <- "point_x"
  ras$point_y <- terra::init(ras, "y")
  names(ras$point_y) <- "point_y"
  
  gc()
  
  # Convert raster values to data frame
  mat_df <- as.data.frame(terra::values(ras, mat = TRUE))
  
  # Identify rows that have valid pixels
  is_valid <- !is.na(mat_df[[1]]) 
  valid_indices <- which(is_valid)
  
  # Divide the valid data into chunks - up to 10 per core
  n_chunks <- 10 * ncores
  group_id <- cut(seq_along(valid_indices), breaks = n_chunks, labels = FALSE)
  
  # Split by chunk ID
  chunk_list <- split(mat_df[valid_indices, ], group_id)
  
  
  # Do work on tile - parallel with foreach and %dopar%
  # ---------------------------------------------------------- #
  
  # Parallelize over the row list and collect row imputations into list
  mout_list <- foreach(d = chunk_list, 
                       .packages = c("yaImpute"),
                       .noexport = c("yai"),
                       .options.snow = list(preschedule = FALSE)) %dopar% { 
                        impute_row_optimize(dat = d, yai = yai) # nolint: indentation_linter.
                      }

  # Bind the nested list, with NA's filled in where they should be at the invalid indices
  final_vector <- rep(NA_integer_, nrow(mat_df))
  final_vector[valid_indices] <- unlist(mout_list, use.names = FALSE)
  
  
  # Arrange vector data to matrix with correct dimensions
  mout <- matrix(final_vector, 
                 nrow = nrow_r, # raster input nrow
                 ncol = ncol_r, # raster input ncol
                 byrow = TRUE)
  
  
  # Turn imputed values from matrix into a raster tile
  # ---------------------------------------------------------- #
  if (nrow(mout) < nrow_r) {
    # fill any missing rows in tile, when compared to input raster tile
    tile_out <- fill_matrix_to_raster(mout, ncol_r, nrow_r, row1)
  } else {
    # convert to raster
    tile_out <- mout %>% terra::rast()
  }
  
  # Post-process raster tile - assign metadata from input raster
  terra::ext(tile_out) <- ext_r
  terra::crs(tile_out) <- crs_r
  
  # Trim NAs from tile, now that we have appropriate extent and CRS
  tile_out <- terra::trim(tile_out)
  
  
  # # inspect
  # plot(tile_out,
  #      main = glue::glue('Zone {zone_num} ; tile {j} of {n_tiles}'))

  # export
  write_tile_atomic(tile_out, tile_output_paths[j], j)

  # Remove objects
  rm(mout_list)
  rm(mout)
  rm(tile_out)
  
  gc() # end of work on this tile
  
  message(glue::glue("    done with tile {j} of {n_tiles}!"))

}

  invisible(NULL)
}

##################################################################################
# Apply imputation over tiles
##################################################################################

rm(rs2) # remove input raster to save some space
gc()

run_tile_imputation()

message(glue::glue("Done with zone {zone_num}!"))

rm(list = intersect(
  c("p", "agg", "yai", "ras", "tile_out", "mout", "mout_list", "mat_df", "ext_r", "ncol_r", "nrow_r", "j"),
  ls()
))
