# This library contains helper functions and dictionaries for TreeMap production scripts.

# Author: Lila Leatherman (lila.leatherman@usda.gov)

# Last Updated:
# 6/5/2025

#################################################################
# Load required packages
#################################################################

required_r_version <- "4.6.0"
if (getRversion() < required_r_version) {
  stop(
    sprintf(
      "TreeMap production scripts require R >= %s. Current R version: %s",
      required_r_version,
      as.character(getRversion())
    ),
    call. = FALSE
  )
}

# packages required for this project
list_of_packages <- c("glue", "this.path", "rprojroot", "digest", "terra", "tidyverse", 
                      "magrittr", "tictoc", "caret", "randomForest", "ggplot2",
                      "Metrics", "foreach", "doParallel", "yaImpute", "docstring",
                      "stringr", "stringi", "devtools", "philentropy", "skimr",
                      "data.table", "RSQLite", "sqldf", "gdalUtilities", "foreign", 
                      "gdtools", "doSNOW", "plotly", "pandoc", "rmarkdown", "knitr", 
                      "kableExtra", "ggpubr", "cowplot", "gridExtra", "ggrepel", "here")

# #check for packages and install if needed
new_packages <- tryCatch(
  
  # try to get list of packages installed
  {suppressWarnings(list_of_packages[!(list_of_packages %in% installed.packages()[, "Package"])]) }, 
  
  error= function(cond) {
    message("Can't access list of packages")
    message("Here's the original error message:")
    message(conditionMessage(cond))
    
    # return value in case of error:
    NA
  }
)
  
if (length(new_packages) > 0) install.packages(new_packages)

# load all packages
load_project_package <- function(pkg) {
  suppressPackageStartupMessages(
    library(pkg, character.only = TRUE, logical.return = TRUE, warn.conflicts = FALSE)
  )
}

vapply(list_of_packages, load_project_package, logical(1L))

# remove unused objects
rm(list_of_packages, new_packages, load_project_package)

#########################################################################
# General options
#########################################################################

# Terra options
# --------------------------------#

#increase memory fraction available
terraOptions(memfrac = 0.8)

# Other options
# --------------------------------#

# Allow for sufficient digits to differentiate plot cn numbers
options("scipen" = 100, "digits" = 8)

###########################
# Run other scripts in this folder
###########################

# Id where script is located
this_path <- this.path::this.path()
this_dir <- this.path::this.dir()

# List other scripts in library
snames <- list.files(this_dir, full.names = TRUE, pattern = ".R$")
snames <- snames[snames != this_path]

# source other scripts in library
lapply(snames, source)

# remove unused objects
rm(this_path, this_dir, snames)

###########################
# Helper functions
###########################

# make a mode function
mode <- function(x, na.rm){
  
  if (missing(na.rm)) {
    na.rm = FALSE
  }
  
  if (na.rm == TRUE) {
    x <- x[!is.na(x)]
  }
  which.max(tabulate(x))
}

#' Project Raster/Vector Only When CRS Differs
#'
#' Projects a SpatRaster/SpatVector only if its CRS differs from `target_crs`.
#' This avoids unnecessary reprojection work in production pipelines.
#'
#' @param x A terra SpatRaster or SpatVector.
#' @param target_crs Target CRS accepted by [terra::project()].
#'
#' @return `x` unchanged if CRS already matches; otherwise projected object.
#' @export
project_if_needed <- function(x, target_crs) {
  if (terra::same.crs(x, target_crs)) {
    return(x)
  }
  terra::project(x, target_crs)
}

#' Assert Object Matches Target CRS
#'
#' Stops execution with a clear error if a SpatRaster/SpatVector does not match
#' the expected target CRS.
#'
#' @param x A terra SpatRaster or SpatVector.
#' @param target_crs Target CRS expected for `x`.
#' @param label Character label used in error messages.
#'
#' @return Invisibly returns `TRUE` when CRS matches.
#' @export
assert_target_crs <- function(x, target_crs, label = deparse(substitute(x))) {
  if (!terra::same.crs(x, target_crs)) {
    stop(glue::glue("CRS mismatch for {label}. Expected target CRS but got: {terra::crs(x)}"))
  }
  invisible(TRUE)
}

# Canonical list of valid Landfire zones for TreeMap CONUS workflows.
# Zone 11 is intentionally omitted because it does not exist.
LF_VALID_ZONE_NUMS <- c(1:10, 12:66, 98, 99)

#' Resolve Zones to Run from User Input
#'
#' Shared helper for target-data-prep scripts to normalize and validate
#' `zones_to_run` against available Landfire zone ids.
#'
#' @param zones_to_run Character `"all"` or a vector/list of zone numbers.
#' @param valid_zone_nums Vector of valid zone numbers available for the run.
#' @param arg_name Name of the user input argument for error messaging.
#' @param valid_name Name of the valid-zone object for error messaging.
#'
#' @return A vector of validated zone numbers to process.
#' @export
resolve_zones_to_run <- function(zones_to_run,
                                 valid_zone_nums = LF_VALID_ZONE_NUMS,
                                 arg_name = "zones_to_run",
                                 valid_name = "lf_zone_nums") {

  if (identical(zones_to_run, "all")) {
    return(valid_zone_nums)
  }

  if (is.list(zones_to_run) || is.vector(zones_to_run)) {
    zones_list <- unlist(zones_to_run, use.names = FALSE)
    missing_zones <- setdiff(zones_list, valid_zone_nums)

    if (length(missing_zones) > 0) {
      stop(glue::glue(
        "{arg_name} contains zone numbers not found in {valid_name}: {paste(missing_zones, collapse = ', ')}"
      ))
    }

    return(zones_list)
  }

  stop(glue::glue("{arg_name} must be 'all' or a vector of zone numbers"))
}

#' Build Canonical Zone IDs
#'
#' Returns canonical zone identifiers used across production scripts.
#' `cur_zone` is unpadded (for example, `z1`) and `cur_zone_zero` is
#' zero-padded for single-digit zones (for example, `z01`).
#'
#' @param zone_input Numeric or character zone number (for example, `1`, `"1"`, `34`).
#'
#' @return Named list with `cur_zone`, `cur_zone_zero`, and `zone_num`.
#' @export
build_zone_ids <- function(zone_input) {

  zone_num <- suppressWarnings(as.integer(zone_input))

  if (is.na(zone_num) || zone_num < 0) {
    stop(glue::glue("`zone_input` must be a non-negative integer. Received: {zone_input}"))
  }

  cur_zone <- glue::glue("z{zone_num}")
  cur_zone_zero <- if (zone_num < 10) glue::glue("z0{zone_num}") else cur_zone

  list(
    cur_zone = cur_zone,
    cur_zone_zero = cur_zone_zero,
    zone_num = zone_num
  )
}

#' Resolve Required Input from Argument, Global, or Default
#'
#' Returns an explicit argument value when provided, otherwise falls back to a
#' same-named global variable or supplied default. Throws a consistent error
#' when no usable value is available.
#'
#' @param value Current argument value.
#' @param arg_name Character string name of the argument being resolved.
#' @param caller_name Character string name of the calling function for error
#'   messages.
#' @param default Optional fallback value to use when neither `value` nor the
#'   global variable is set.
#' @param global_name Optional global variable name to look up. Defaults to
#'   `arg_name`.
#' @param envir Environment to search for the global fallback. Defaults to
#'   `.GlobalEnv`.
#'
#' @return The resolved value.
#' @export
resolve_required_input <- function(value,
                                   arg_name,
                                   caller_name,
                                   default = NULL,
                                   global_name = arg_name,
                                   envir = .GlobalEnv) {

  resolved_value <- value

  if (is.null(resolved_value)) {
    resolved_value <- get0(global_name, envir = envir, inherits = FALSE)
  }

  if (is.null(resolved_value) && !is.null(default)) {
    resolved_value <- default
  }

  if (is.null(resolved_value) || (is.character(resolved_value) && !nzchar(resolved_value))) {
    stop(glue::glue(
      "`{arg_name}` is not set. Pass `{arg_name}` explicitly or define global `{global_name}` before calling {caller_name}()."
    ))
  }

  resolved_value
}

#' Ensure Temporary Directory Exists and Is Prepared
#'
#' Creates the main temporary directory when missing, optionally clears its
#' contents, writes `TMPDIR` to the user `.Renviron`, and creates any requested
#' subdirectories after clearing.
#'
#' @param tmp_dir Character string path to the temporary directory.
#' @param subdirs Optional character vector of subdirectories to create beneath
#'   `tmp_dir`.
#' @param clear Logical; if `TRUE`, remove existing files beneath `tmp_dir`
#'   before creating `subdirs`.
#' @param set_renviron Logical; if `TRUE`, write `TMPDIR` to the user
#'   `.Renviron` file.
#'
#' @return Invisibly returns `tmp_dir`.
#' @export
ensure_tmp_dir <- function(tmp_dir,
                           subdirs = NULL,
                           clear = FALSE,
                           set_renviron = TRUE) {

  if (is.null(tmp_dir) || !nzchar(tmp_dir)) {
    stop("`tmp_dir` is not set. Pass `tmp_dir` explicitly or define global `tmp_dir` before calling ensure_tmp_dir().")
  }

  message("Checking for temporary directory...")
  if (file.exists(tmp_dir)) {
    message(glue::glue("Temporary directory exists: {tmp_dir}"))
  } else {
    dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
    message(glue::glue("Creating temporary directory: {tmp_dir}"))
  }

  if (isTRUE(set_renviron)) {
    write(paste0("TMPDIR = ", tmp_dir), file = file.path(Sys.getenv("R_USER"), ".Renviron"))
  }

  if (isTRUE(clear)) {
    message("emptying tmp dir")
    tmp_files <- list.files(tmp_dir, full.names = TRUE, recursive = TRUE)
    if (length(tmp_files) > 0) {
      do.call(file.remove, list(tmp_files))
    }
  }

  if (!is.null(subdirs) && length(subdirs) > 0) {
    for (subdir in subdirs) {
      dir.create(file.path(tmp_dir, subdir), recursive = TRUE, showWarnings = FALSE)
    }
  }

  invisible(tmp_dir)
}

#' Read CSV with Encoding/NUL Fallbacks
#'
#' Robustly read a CSV from local or shared storage by retrying through common
#' encoding and parser combinations when input-connection errors occur.
#'
#' @param path Character string path to the CSV file.
#'
#' @return A `data.frame` containing the parsed CSV.
#' @examples
#' \dontrun{
#' dat <- read_resilient_csv(
#'   "//afssxgtacnas104/TreeMap/01_Data/02_Landfire/metadata/LF_zones_all_byStudyArea.csv"
#' )
#' }
#' @export
read_resilient_csv <- function(path) {

  if (!file.exists(path)) {
    stop(glue::glue("File not found: {path}"))
  }

  read_attempt <- function(...) {
    warning_message <- NULL

    result <- withCallingHandlers(
      read.csv(path, stringsAsFactors = FALSE, check.names = FALSE, ...),
      warning = function(w) {
        warning_message <<- conditionMessage(w)
        invokeRestart("muffleWarning")
      }
    )

    if (!is.null(warning_message) &&
          grepl("invalid input found on input connection|embedded nul", warning_message, ignore.case = TRUE)) {
      stop(warning_message)
    }

    result
  }

  attempts <- list(
    list(reader = "read.csv", args = list(skipNul = TRUE, fileEncoding = "UTF-8-BOM"), label = "UTF-8-BOM + skipNul"),
    list(reader = "read.csv", args = list(skipNul = TRUE, fileEncoding = "UTF-16LE"), label = "UTF-16LE + skipNul"),
    list(reader = "read.csv", args = list(skipNul = TRUE), label = "skipNul only"),
    list(reader = "fread", args = list(encoding = "UTF-8", data.table = FALSE), label = "data.table::fread UTF-8"),
    list(reader = "fread", args = list(encoding = "Latin-1", data.table = FALSE), label = "data.table::fread Latin-1"),
    list(reader = "read.csv", args = list(), label = "default read.csv")
  )

  last_error <- NULL
  for (attempt in attempts) {
    result <- tryCatch(
      if (attempt$reader == "read.csv") {
        do.call(read_attempt, attempt$args)
      } else {
        do.call(data.table::fread, c(list(input = path), attempt$args))
      },
      error = function(e) {
        last_error <<- paste0(attempt$label, ": ", conditionMessage(e))
        NULL
      }
    )

    if (!is.null(result)) {
      return(result)
    }
  }

  stop(glue::glue(
    "Unable to read CSV at {path}. Last read error: {last_error}. ",
    "If this file was saved from Excel, re-save it as UTF-8 CSV and retry."
  ))
}

#' Read CSV with Optional RDS Cache
#'
#' Reads from an `.rds` cache when available, otherwise reads the CSV using
#' [read_resilient_csv()], validates required columns, and writes an updated
#' `.rds` cache for subsequent runs.
#'
#' @param csv_path Character string path to the source CSV.
#' @param rds_path Character string path to the cache RDS. Defaults to
#'   `csv_path` with `.csv` replaced by `.rds`.
#' @param required_cols Optional character vector of required column names.
#' @param object_name Character label used in validation error messages.
#' @param rebuild_rds Logical; if `TRUE`, force CSV read and rebuild the cache
#'   even when `rds_path` exists.
#'
#' @return A `data.frame` read from `rds_path` or `csv_path`.
#' @examples
#' \dontrun{
#' dat <- read_csv_with_rds_cache(
#'   csv_path = "//afssxgtacnas104/TreeMap/01_Data/02_Landfire/metadata/LF_zones_all_byStudyArea.csv",
#'   required_cols = c("ZONE_NUM", "STUDY_AREA"),
#'   object_name = "zone metadata"
#' )
#' }
#' @export
read_csv_with_rds_cache <- function(csv_path,
                                    rds_path = sub("\\\\.csv$", ".rds", csv_path),
                                    required_cols = NULL,
                                    object_name = "CSV data",
                                    rebuild_rds = FALSE) {

  if (!rebuild_rds && file.exists(rds_path)) {
    dat <- readRDS(rds_path)
    if (!is.null(required_cols)) {
      validate_required_columns(dat, required_cols, object_name)
    }
    return(dat)
  }

  dat <- read_resilient_csv(csv_path)

  if (!is.null(required_cols)) {
    validate_required_columns(dat, required_cols, object_name)
  }

  # Write atomically to reduce chance of partial cache files on network paths.
  dir.create(dirname(rds_path), recursive = TRUE, showWarnings = FALSE)
  tmp_rds <- tempfile(tmpdir = dirname(rds_path), fileext = ".rds")
  saveRDS(dat, tmp_rds)

  if (file.exists(rds_path)) {
    file.remove(rds_path)
  }

  ok <- file.rename(tmp_rds, rds_path)
  if (!ok) {
    file.copy(tmp_rds, rds_path, overwrite = TRUE)
    file.remove(tmp_rds)
  }

  dat
}

#' Force Safe CSV to RDS Conversion
#'
#' Convenience wrapper around [read_csv_with_rds_cache()] that always forces a
#' CSV read and cache rebuild.
#'
#' @param csv_path Character string path to the source CSV.
#' @param rds_path Character string path to output RDS cache. Defaults to
#'   `csv_path` with `.csv` replaced by `.rds`.
#' @param required_cols Optional character vector of required column names.
#' @param object_name Character label used in validation error messages.
#'
#' @return A `data.frame` loaded from the rebuilt cache.
#' @examples
#' \dontrun{
#' dat <- convert_csv_to_rds_safe(
#'   csv_path = "//afssxgtacnas104/TreeMap/01_Data/02_Landfire/metadata/LF_zones_all_byStudyArea.csv",
#'   rds_path = "//afssxgtacnas104/TreeMap/01_Data/02_Landfire/metadata/LF_zones_all_byStudyArea.rds",
#'   required_cols = c("ZONE_NUM", "STUDY_AREA"),
#'   object_name = "zone metadata"
#' )
#' }
#' @export
convert_csv_to_rds_safe <- function(csv_path,
                                    rds_path = sub("\\\\.csv$", ".rds", csv_path),
                                    required_cols = NULL,
                                    object_name = "CSV data") {
  read_csv_with_rds_cache(
    csv_path = csv_path,
    rds_path = rds_path,
    required_cols = required_cols,
    object_name = object_name,
    rebuild_rds = TRUE
  )
}

# Validate that required columns are present in a data frame.
validate_required_columns <- function(df, required_cols, object_name = "data frame") {
  missing_cols <- setdiff(required_cols, names(df))
  if (length(missing_cols) > 0) {
    stop(glue::glue(
      "{object_name} missing required column(s): {paste(missing_cols, collapse = ', ')}"
    ))
  }
}

# which.max analog
# in the case of a tie, returns the index with the highest value
which.max.hightie <- function(x) {
  
  if(all(is.na(x))) {
    NA
  } else {
    z <- which(x == max(x, na.rm = TRUE))
    as.integer(z[length(z)])
  }
}

#######################################################
# Data download
#######################################################

download_attempt <- function(url,dir,
                             maxDownload_count = 5,
                             unzip = FALSE
                             ) {
  
  
  # set error and download counts to 0
  error_count = 0
  downloadcount = 0
  
  # get name of file from url
  s = strsplit(url, "/")[[1]]
  filename = s[length(s)]
  
  # set path for downloaded file
  filepath = glue::glue("{dir}/{filename}")
  
  message(glue::glue("output file: {filepath}"))
  
  repeat{
    tryCatch({download.file(url, filepath, mode = "wb", quiet = FALSE)
      downloadcount <- downloadcount + 1}, # successful download
      error = function(e) {error_count <- error_count + 1 # unsuccessful download, add to error count
      print("Downloading did not work.")
      return(e)})
    if (downloadcount > 0){
      break # stop repeat loop due to successful download
    }
    
    if (error_count == maxDownload_count){
      print("~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~")
      print(paste0("Tried downloading ", maxDownload_count, " times. Please check URL, internet connection, and system."))
      print("~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~")
      break # stop repeat loop due to maximum download tries reached
    }
    print("Retrying...") # error count still less than max download count, repeat loop to retry
    Sys.sleep(0.5)
  }
  
  print(paste0("successful download (Y = 1, N = 0): ", downloadcount))
  print(paste("number of download errors: ", error_count))
  
  print("Download complete!")
  
  ##########################################################################
  # Unzip downloaded file if desired
  
  if (unzip == TRUE && grepl(".zip$", filepath)) {
    
    print("-- unzipping file")
    
    zipfilename = filepath
    
    #unzip
    unzip(zipfilename, exdir = dir, overwrite = TRUE)
  
    print("-- extraction complete")
  
    #remove zipped files
    print(paste0("- removing compressed (.zip) folder: ", gsub(dir, "", zipfilename)))
    file.remove(zipfilename)
    print(paste0("-- removed ", gsub(dir, "", zipfilename)))
  
  }
}

#####################################################
# Parallel processing
#####################################################
#Progress combine function
# use in foreach loop 
# ex. 

# # Run the loop in parallel
# k <- foreach(i = icount(n), .final=sum, .combine=f()) %dopar% {
#   log2(i)
# }

progress_foreach <- function(n){
  pb <- txtProgressBar(min=1, max=n-1,style=3)
  count <- 0
  function(...) {
    count <<- count + length(list(...)) - 1
    setTxtProgressBar(pb,count)
    Sys.sleep(0.01)
    flush.console()
    c(...)
  }
}


#####################################################
# Raster operations
#####################################################

# Load target rasters
#####################################################

load_and_name_rasters <- function(flist_tif, n) {
  
  require(terra)
  require(tidyverse)
  require(stringr)
  require(magrittr)
  
  # Objective: Load target rasters from a list into a single raster object
  
  # handle missing n param
  if (missing(n)) {
    n <- NA
  }
  
  if (!is.na(n)) {
    flist_tif <- flist_tif[n]
  }
  
  rs2 <- terra::rast(flist_tif)
  
  # get raster layer names
  layer_names <- flist_tif %>%
    str_extract(., "z[0-9][0-9]/([^.])*") %>%
    str_replace("z[0-9][0-9]/", "") %>%
    str_remove("_LFLCMS") %>%
    str_remove("_LF")
  
  #add names to raster list
  names(rs2) <- layer_names
  
  return(rs2)
}

# Filter to disturbance rasters of interest

# filter to target rasters of interest
#####################################

filter_disturbance_rasters <- function(flist_tif, dist_layer_type) {
  
  # get list of disturbance rasters
  flist_dist <- flist_tif %>%
    str_subset("disturb") 
  
  if (dist_layer_type == "LCMS") {
    flist_dist %<>%
      str_subset(glue::glue("{dist_layer_type}.tif"))  
  }
  
  
  # get list of all other rasters
  flist_nondist <- flist_tif %>%
    str_subset("disturb", negate = TRUE) 

  # recombine lists
  flist_tif <- c(flist_dist, flist_nondist) %>%
    sort()

  return(flist_tif)

}

#########################################################################

fill_matrix_to_raster <- function(mout, ncol_r, nrow_r, row1) { 
  
  require(terra) 

  # make rows with NAs to make full raster of test 
  ncols.out <- ncol_r
  nrows.out <- nrow_r
  d <- rep(NA, ncols.out)
  blank_rows_top <- do.call("rbind", replicate(row1-1, d, simplify = FALSE))
  blank_rows_bottom <- do.call("rbind", replicate(nrows.out-nrow(mout), d, simplify = FALSE))
  
  # will the output raster, with blank rows, be the same size as the input raster?
  #identical(as.numeric(nrows.out), as.numeric(nrow(blank_rows_top) + nrow(mout) + nrow(blank_rows_bottom)))
  
  #bind test rows with NAs to make full raster
  tile_out <- terra::rast(rbind(blank_rows_top,
                                mout,
                                blank_rows_bottom))
  
  return(tile_out)

}


###########################
# Validation
###########################

# Get Predicted and Reference from a Random Forest object and the X table used to build it
###########################################################################################

get_pr_RF <- function(rf_in, X_df, var) {
  
  require(dplyr)

  # get predictions from random forest model and convert to data frame
  preds <- rf_in[[1]]$predicted
  ID_col <- names(preds)
  preds_df <- data.frame(ID = ID_col, 
                         pred = as.numeric(preds))
  rownames(preds_df) <- NULL
  
  # get references from X_df
  refs_df <- X_df %>%
    dplyr::select(all_of(var)) %>%
    dplyr::rename(ref = any_of(var)) %>%
    rownames_to_column("ID")
  
  # join refs and preds
  p_r <- full_join(preds_df, refs_df, by = c("ID")) %>%
    select(-ID)
  
  # if values are not identical, make a key
  
  if(!identical(sort(unique(p_r$pred)), sort(unique(p_r$ref)))) {
    
    # make a key for pred to ref
    #--------------------------------#
    
    # get reference vars
    key_r <- p_r %>%
      select(ref) %>%
      rename(key_r = ref) %>%
      distinct() %>%
      filter(!is.na(key_r)) %>%
      arrange(key_r)
    
    # get pred vars
    key_p <- p_r %>%
      select(pred) %>%
      rename(key_p = pred) %>%
      distinct() %>%
      filter(!is.na(key_p)) %>%
      arrange(key_p)
    
    # make sure pred vars are the same  as ref vars
    if(nrow(key_p) != nrow(key_r)) {
      
      # find rows that are not in key_p
      diffs <- setdiff(key_r$key_r, key_p$key_p)
      
      # add each value that's each missing 
      for(i in diffs){
          val <- diffs[i]
          key_p = rbind(key_p, val)
      }
    }
    
    # sort
    key_p %<>%
      arrange(key_p)
    
    # make sure preds are a factor if ref is a factor
    if(is.factor(key_r$key_r)) {
      p_r$pred <- factor(p_r$pred, levels = levels(key_r$key_r))
      key_p$key_p <- factor(key_p$key_p, levels = levels(key_r$key_r))
    } 
    
    key <- cbind(key_p, key_r)
    
    # reclass preds to match refs
    p_r_out <- left_join(p_r, key, by = c("pred" = "key_p") ) %>%
      mutate(pred = key_r) %>%
      select(pred, ref)
    
    } else {p_r_out <- p_r} 
  
  return(p_r_out)

}

#' Build a Confusion Matrix Table
#'
#' Takes a two-column data frame with predicted values in column 1 and
#' reference values in column 2, then formats confusion matrix tables.
#'
#' @param t Data frame with predicted values in column 1 and reference values
#'   in column 2.
#' @param noDataVal Value used to represent no-data cells. Defaults to `NA`.
#'
#' @return A confusion matrix table.
#' @export
eval_cm_function <- function(t, noDataVal = NA) {
  
  #require(c(tidyverse, caret))
  
  # # handle missing param
  # if(missing(noDataVal)) {
  #   noDataVal <- NA
  # }
  
  #apply column names
  names(t) <- c("pred", "ref")
  
  # set levels for factors
  # get maximum value of table that's not the noDataValue
  tn <- t
  tn[tn == noDataVal] <- NA
  
  # get levels - all levels that appear in each of pred and ref
  levels_t <- unique(c(as.numeric(unlist((unique(tn$pred)))),
                       as.numeric(unlist((unique(tn$ref))))))
  levels_t <- sort(levels_t)
  
  # ensure columns are factors with the same levels
  tn %<>%
    mutate(pred = factor(pred, levels = levels_t),
           ref = factor(ref, levels = levels_t)
    )  
  
  # Get confusion matrix
  #---------------------------------------------#
  
  # confusion matrix
  cm <- caret::confusionMatrix(tn$pred, # pred
                               tn$ref # ref
  )
  
  # Process data frames for export
  #---------------------------------#
  
  # raw confusion matrix
  cm_raw <- as.table(cm)
  cm_raw <- addmargins(cm_raw)
  
  # make data frame of classes
  cm_t_classes <- data.frame(as.matrix(cm, what = "classes"))
  
  if(ncol(cm_t_classes) < 2) {
    names(cm_t_classes) <- cm$positive
  } else {
    names(cm_t_classes) <- levels_t 
  }
  cm_t_classes %<>% 
    rownames_to_column(., var = 'metric')
  
  # overall eval stats
  cm_t_overall <- data.frame(as.matrix(cm, what = "overall"))
  names(cm_t_overall) <- c("value")
  cm_t_overall$metric <- rownames(cm_t_overall)
  
  # calculate frequency table
  tfreq <- 
    cbind(table(tn$pred),
          table(tn$ref)
    ) %>%
    data.frame()
  
  # manipulate frequency table
  names(tfreq) <- c("pred", "ref")
  tfreq$class <- factor(rownames(tfreq), levels = levels_t)
  rownames(tfreq) <- NULL
  
  #Calculate normalized frequency table 
  #----------------------------------------------#

  # calc total to use in normalizing
  total_pred = sum(tfreq$pred)
  total_ref = sum(tfreq$ref)
  
  # add normalized frequency
  tfreq_norm <- tfreq %>%
    mutate(pred = pred/total_pred, 
           ref = ref/total_ref)
  
  # Calculate class-wise stats for a binary confusion matrix
  # Currently only includes stats for: 
  # - Precision
  # - Recall
  # - Balanced Accuracy 
  #----------------------------------------------------------#
  
  if(length(levels_t) == 2) {
  
    
    # calculate recall / users acc for class 1
    rec1 <- (cm_raw[1,1]  / cm_raw[3,1] )
    
    # calculate precision / producers acc for class 1
    prec1 <- (cm_raw[1,1] / cm_raw[1,3])
    
    # calculate recall / users acc for class2
    rec2 <- (cm_raw[2,2]  / cm_raw[3,2])
    
    # calculate precision / producers acc for class 2
    prec2 <- (cm_raw[2,2]  / cm_raw[2,3])
    
    # approximate balanced accuracy for class 1
    ba1 <- (rec1 + prec1) / 2
    
    # approximate ba for class 2
    ba2 <- (rec2 + prec2) / 2
    
    
    # join classes
    cm_t_classes <- data.frame(metric = c("Recall", "Precision", "Balanced Accuracy"),
                               c1 = c(rec1, prec1, ba1),
                               c2 = c(rec2, prec2, ba2))
    
    # apply field names
    names(cm_t_classes) <- c("metric", levels_t)
    
  }
  
  

  # format output into list 
  # ---------------------------- #
  out_list <- list(cm_raw,
                   cm_t_classes,
                   cm_t_overall,
                   tfreq,
                   tfreq_norm)
  
  names(out_list) <- c("raw", "classes", "overall", "freq", "freq_norm")
  
  return(out_list)
  
}

################################################################################
# Write function to reclass rasters from id field to variable field, and export
##################################################################

assembleExport <- function(layer_field, raster, lookup, id_field, export_path, plot = FALSE, time = FALSE, datatype="INT4U", progress = TRUE, overwrite = TRUE) {

  #' Function to reclass a raster from an id field to a variable field using a lookup table, and export the result
  #' @param layer_field STRING - the name of the field in the lookup table to reclass to
  #' @param raster SpatRaster - the input raster with id values
  #' @param lookup DATAFRAME - the lookup table with id and variable fields
  #' @param id_field STRING - the name of the id field in the lookup table that corresponds to the values in the input raster
  #' @param export_path STRING - the file path (without extension) to export the reclassified raster to. "layer_field.tif" is later appended to file path.
  #' @param plot BOOLEAN - whether to plot the reclassified raster after export (default = FALSE)
  #' @param time BOOLEAN - whether to print the time taken for the operation (default = FALSE)
  #' @param datatype STRING - the data type for the output raster (default = "INT4U")
  #' @param progress BOOLEAN - whether to show progress during raster processing (default = TRUE)
  #' @param overwrite BOOLEAN - whether to overwrite existing output file (default = TRUE)
  ################################################################################
  #' @return None (writes out the reclassified raster to the specified path)
  
  require(tictoc)
  require(glue)
  require(terra)
  
  tic()
  
  progress_opt = FALSE

  if (progress) {
    # make sure terra progress option is set
    terraOptions(progress = 1)
    progress_opt = TRUE
  }
  
  print(glue::glue('assembleExport: {layer_field}'))

  output_path = glue('{export_path}_{layer_field}.tif')

  # check if output file exists
  if (file.exists(output_path) & !overwrite) {
    stop(glue::glue("Output file {output_path} already exists and overwrite is set to FALSE. Set overwrite to TRUE to overwrite existing file."))
  } 

  # otherwise, proceed with reclassification
  lt <- cbind(lookup[id_field], lookup[layer_field])
  #print(head(lt))
  rout <- terra::classify(raster, lt, progress = progress_opt)
  writeRaster(rout,
              output_path,
              overwrite = overwrite,
              datatype=datatype,
              progress = progress_opt)
  
  # conditionally plot
  if(plot == TRUE) {
    plot(rout)
  }
  
  # delete raster from memory 
  rm(rout)
  
  time_out <- toc(quiet = !time)
  # conditionally report time
  if(time == TRUE) {
    print(time_out)
  }
  
  gc()
  
}

########################################################################
# Returns a confusion matrix of lookup raster vs. reference raster
###############################################################################

assembleCM <- function(layer_field, raster, lookup, id_field, 
                       stackin_compare, stackin_compare_name,  
                       exportTF, export_path, 
                       plot = FALSE, time = FALSE) {
  
  tic()
  
  print(glue::glue("assembleCM: {layer_field}"))
  print(glue::glue("export?: {exportTF}"))
  
  #print("make lookup table")
  #make lookup table
  lt <- cbind(lookup[id_field], lookup[layer_field])
  
  #print("make imp1")
  # make raster to compare
  imp1 <-  terra::classify(raster, lt) 
  
  # if(!identical(crs(imp1), crs(stackin_compare))) {
  #   imp1 %<>% terra::project(crs(stackin_compare))
  # }
  
  if(exportTF) {
    writeRaster(imp1,
                glue::glue("{export_path}_{layer_field}.tif"),
                overwrite = TRUE,
                datatype="INT4U")
  }
  
  gc()
  
  #print("get lf1")
  # get single target layer raster
  lf1 <- stackin_compare[layer_field]
  
  # make sure to get disturb code ONLY, not disturb_code_bin
  if(layer_field == "disturb_code") {
    
    if(!is.null(lf1$disturb_code_bin)) {
      lf1$disturb_code_bin <- NULL
    }
  }
  
  # make sure to get evt_gp ONLY, not evt_gp_remap
  if(layer_field == "evt_gp") {
    
    if(!is.null(lf1$evt_gp_remap)) {
      lf1$evt_gp_remap <- NULL
    }
  }
  
  # remove NA values on borders
  lf1 %<>% terra::trim() 
  
  # crop and mask reference raster with input raster
  # necessary for testing on subset 
  if(!compareGeom(lf1, imp1, ext = TRUE)) { # if the extents don't match
    lf1 <- terra::crop(lf1, imp1, mask = TRUE) # crop and mask 
  }
  
  gc()
  
  #print("get levels")
  # make both rasters categorical - get levels of layer field
  # levels <- data.frame(id = sort(unique(lt[,2])),
  #                      levels = levels(as.factor(lt[,2])))
  
  # #print("set levels")
  # # set levels for rasters to make them categorical
  # levels(imp1) <- levels
  # levels(lf1) <- levels
  
  # Conditionally plot
  #---------------------------------------#
  # conditionally plot
  if(plot == TRUE) {
    plot(imp1)
  }

  
  # Calculate confusion matrix
  #--------------------------------------#
  
  #print("calculating and exporting confusion matrix")
  t <- data.frame(cbind(terra::values(imp1),
                        terra::values(lf1)))
  
  #update names
  names(t) <- c("pred", "ref")
  
  #inspect
  #summary(t)
  
  # replace any NaN with NA
  t %<>% mutate_all(~ifelse(is.nan(.), NA, .))

  # remove rows that are only na
  t %<>% drop_na()
  
  # calculate cms 
  cms <- eval_cm_function(t, NA)
  
  rm(imp1, lf1)
  gc()
  
  # Conditionally report time
  #-----------------------------------------------#
  if(time == TRUE) {
    print(toc())
  }
  
  return(cms)
  
}

#' Lookup and Concatenate Raster Categories
#'
#' Looks up a variable by ID from a table, compares it against the same layer
#' in another raster stack, and returns a concatenated categorical raster in
#' `p_r` format where `p` is the predicted value and `r` is the reference
#' value.
#'
#' @param layer_field Character. Name of the field in the lookup table to
#'   reclass to.
#' @param raster Raster. Input raster with ID values.
#' @param lookup Data frame. Lookup table with ID and variable fields.
#' @param id_field Character. Name of the ID field in the lookup table that
#'   corresponds to the values in the input raster.
#' @param stackin_compare Raster. Raster to compare against.
#' @param stackin_compare_name Character. Name of the comparison raster stack.
#' @param export_path Character. File path, without extension, used for export.
#'
#' @return A concatenated raster written to disk.
#' @export
assembleConcat <- function(layer_field, raster, lookup, id_field, 
                         stackin_compare, stackin_compare_name, export_path) {
  
  print(glue('assembleConcat: {layer_field}'))
  
  #print("make lookup table")
  #make lookup table
  lt <- cbind(lookup[id_field], lookup[layer_field])
  
  #print("make imp1")
  # make raster to compare
  imp1 <-  terra::classify(raster, lt) %>%
    terra::project(crs(stackin_compare)) %>%
    as.int()
  
  #print("get lf1")
  # get single lf raster
  lf1 <- lf[layer_field]
  
  # mask reference raster with input raster - necessary for testing on subset 
  lf1 <- terra::crop(lf1, imp1, mask = TRUE)
  
  #print("make diff")
  # get difference; set to NA where layers are the same
  diff <- imp1-as.int(lf1)
  diff %<>% terra::classify(cbind(0,NA))
  
  #print("get levels")
  # make both rasters categorical - get levels of layer field
  levels <- data.frame(id = sort(unique(lt[,2])),
                       levels = levels(as.factor(lt[,2])))
  
  #print("set levels")
  # set levels for rasters to make them categorical
  levels(imp1) <- levels
  levels(lf1) <- levels
  
  #print("concat")
  # concat and mask with difference
  out1 <- terra::concats(imp1, lf1)
  out1 %<>% terra::mask(diff)
  
  # # TO DO: 
  # #remove non-existent levels in raster
  # # l <- levels(out1)[[1]][,2]
  # # l1 <- data.frame(id = 1:length(l), 
  # #                  l1 = l)
  # # 
  # # lp <- freq(out1)$value
  # # l2 <- data.frame(l2  = l[l %in% lp],
  # #                  level = l[l %in% lp])
  # # 
  # # relevel <- left_join(l1, l2, by = c("l1" = "level")) %>%
  # #   dplyr::rename('level' = l2) %>%
  # #   dplyr::select(id, level)
  # # 
  # # levels(out1) <- relevel
  
  #export
  writeRaster(out1, 
              glue('{export_path}_{layer_field}_v{stackin_compare_name}.tif'),
              overwrite = TRUE,
              datatype="INT4U")
  rm(out1)
  gc()
  
}



