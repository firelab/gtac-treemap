# compare_target_layers_zone1.R
#
# Compare target raster layers for zone 1 between the original 2023 target
# layers and the refactor output.

# Paths to zone 1 target layer folders
original_zone1_dir <- "//afssxgtacnas104/TreeMap/03_Outputs/05_Target_Rasters/v2023/masked/z01"
refactor_zone1_dir <- "//afssxgtacnas104/TreeMap/03_Outputs/05_Target_Rasters/2023_refactor_test/masked/z01"

# Comparison settings
comparison_tolerance <- 0
check_layer_names <- TRUE

# Source reusable raster comparison helpers
source("gtac_production_scripts/08_Non_production/00_Utilities/compare_rasters.R")

# Build a named list of rasters from a directory, keyed by file name.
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

original_rasters <- build_named_raster_list(original_zone1_dir)
refactor_rasters <- build_named_raster_list(refactor_zone1_dir)

comparison <- compare_raster_lists(
  rasters_a = original_rasters,
  rasters_b = refactor_rasters,
  tolerance = comparison_tolerance,
  check_layer_names = check_layer_names,
  match_by_names = TRUE,
  verbose = TRUE
)

# Write pairwise summary to CSV for QA tracking.
out_csv <- file.path(
  getwd(),
  paste0("zone1_target_layer_comparison_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
)

write.csv(comparison$pair_summary, out_csv, row.names = FALSE, quote = TRUE)
message("Pairwise comparison summary written to: ", out_csv)

if (!comparison$identical) {
  failed_pairs <- comparison$pair_summary$pair_label[!comparison$pair_summary$identical]
  message("Non-identical raster pairs: ", paste(failed_pairs, collapse = ", "))
}

invisible(comparison)
