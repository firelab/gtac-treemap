# compare_target_layers_by_args.R
#
# Sourceable helper to compare target raster layers between two versions
# for a single zone.
#
# Usage example (from repo root):
# source("gtac_production_scripts/08_Non_production/00_Utilities/compare_target_layers_by_args.R")
#
# Edit the configuration block below before sourcing.

# ---------------------------
# User-editable configuration
# ---------------------------
zone <- "1"
original_version <- "v2023"
refactor_version <- "2023_refactor_test"
base_target_dir <- "//afssxgtacnas104/TreeMap/03_Outputs/05_Target_Rasters"
comparison_tolerance <- 0
check_layer_names <- TRUE

# Left-pad zone number and build zone folder name used by target rasters.
format_zone_dir <- function(zone) {
  zone_num <- suppressWarnings(as.integer(zone))
  if (is.na(zone_num) || zone_num < 1) {
    stop("zone must be a positive integer.")
  }
  paste0("z", sprintf("%02d", zone_num))
}

source("gtac_production_scripts/08_Non_production/00_Utilities/compare_rasters.R")

# Build a named list of raster paths keyed by file name.
build_named_raster_list <- function(dir_path, pattern = "\\.tif$") {
  if (!dir.exists(dir_path)) {
    stop(paste0("Directory does not exist: ", dir_path))
  }

  rasters <- list.files(
    path = dir_path,
    pattern = pattern,
    full.names = TRUE,
    ignore.case = TRUE
  )

  if (length(rasters) == 0) {
    stop(paste0("No rasters found in directory: ", dir_path))
  }

  raster_names <- basename(rasters)
  ord <- order(raster_names)

  rasters <- rasters[ord]
  raster_names <- raster_names[ord]

  out <- as.list(rasters)
  names(out) <- raster_names
  out
}

normalize_logical_flag <- function(value, arg_name) {
  if (is.logical(value) && length(value) == 1 && !is.na(value)) {
    return(value)
  }

  if (is.character(value) && length(value) == 1) {
    normalized <- tolower(value)
    if (normalized %in% c("true", "t", "1", "yes", "y")) {
      return(TRUE)
    }
    if (normalized %in% c("false", "f", "0", "no", "n")) {
      return(FALSE)
    }
  }

  stop(paste0(arg_name, " must be TRUE/FALSE (or a recognizable true/false string)."))
}

run_target_layer_comparison <- function(
  zone = "1",
  original_version = "v2023",
  refactor_version = "2023_refactor_test",
  base_target_dir = "//afssxgtacnas104/TreeMap/03_Outputs/05_Target_Rasters",
  comparison_tolerance = 0,
  check_layer_names = TRUE
) {
  comparison_tolerance <- as.numeric(comparison_tolerance)
  if (!is.finite(comparison_tolerance) || comparison_tolerance < 0) {
    stop("tolerance must be a non-negative numeric value.")
  }

  check_layer_names <- normalize_logical_flag(check_layer_names, "check_layer_names")
  zone_dir <- format_zone_dir(zone)

  original_dir <- file.path(base_target_dir, original_version, "masked", zone_dir)
  refactor_dir <- file.path(base_target_dir, refactor_version, "masked", zone_dir)

  message("Comparing target rasters for ", zone_dir)
  message("- Original: ", original_dir)
  message("- Refactor: ", refactor_dir)

  original_rasters <- build_named_raster_list(original_dir)
  refactor_rasters <- build_named_raster_list(refactor_dir)

  comparison <- compare_raster_lists(
    rasters_a = original_rasters,
    rasters_b = refactor_rasters,
    tolerance = comparison_tolerance,
    check_layer_names = check_layer_names,
    match_by_names = TRUE,
    verbose = TRUE
  )

  out_csv <- file.path(
    getwd(),
    paste0(
      "target_layer_comparison_",
      zone_dir,
      "_",
      original_version,
      "_vs_",
      refactor_version,
      "_",
      format(Sys.time(), "%Y%m%d_%H%M%S"),
      ".csv"
    )
  )

  write.csv(comparison$pair_summary, out_csv, row.names = FALSE, quote = TRUE)
  message("Pairwise comparison summary written to: ", out_csv)

  if (!comparison$identical) {
    failed_pairs <- comparison$pair_summary$pair_label[!comparison$pair_summary$identical]
    message("Non-identical raster pairs: ", paste(failed_pairs, collapse = ", "))
  }

  invisible(comparison)
}

comparison_result <- run_target_layer_comparison(
  zone = zone,
  original_version = original_version,
  refactor_version = refactor_version,
  base_target_dir = base_target_dir,
  comparison_tolerance = comparison_tolerance,
  check_layer_names = check_layer_names
)

invisible(comparison_result)
