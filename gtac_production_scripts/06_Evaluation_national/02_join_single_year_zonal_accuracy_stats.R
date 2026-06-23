# Run zonal accuracy aggregation for a single year/model run.
# This script reads zonal evaluation RDS files and writes single-year CSV outputs.

# Inputs
######################################################
year <- 2023
study_area <- "CONUS"

# Project names are tried in order until a matching eval file is found.
# Fallback names are used only for locating evaluation files.
# The primary project is used for the main raster/zonal output paths.
primary_project_name_suffix <- "Production_rerun_final_zone_imputations"
fallback_project_name_suffixes <- c(
  "Production_rerun_w2022model_take2_optimized",
  "Production",
  "Production_rerun_w2022model_z34"
)

zones <- "all" # options: "all" or numeric vector, e.g., c(1, 2, 3)
response_vars <- c("evc", "evh", "evt_gp", "disturb_code_bin")
eval_vars <- c(response_vars, "disturb_code", "disturb_year")
eval_types <- c("TargetLayerComparison")

zonal_accuracies <- FALSE # Set to FALSE to skip extracting zonal accuracy
count_pixels <- TRUE # Set to FALSE to skip counting unique pixels in the mosaic

# Load libraries and shared functions
######################################################
lib_path <- glue::glue("{this.path::this.proj()}/gtac_production_scripts/00_Library/treeMapLib.R")
source(lib_path)

assembly_lib_path <- glue::glue("{this.path::this.proj()}/gtac_production_scripts/00_Library/zonal_accuracy_assembly_lib.R")
source(assembly_lib_path)

# r_path = glue::glue("{home_dir}03_Outputs/07_Projects/2023/2023_Production_rerun_final_zone_imputations/04_Mosaic_assembled_model_outputs/TreeMap2023_CONUS.tif")

# r <- terra::rast(r_path)

# dbf_path <- gsub(".tif$", ".tif.vat.dbf", r_path)
# rat <- foreign::read.dbf(dbf_path)
# str(rat)
# Run single-year export
######################################################
# Point to the selection table produced by the mosaic assembly script to ensure matching model evaluations
primary_project_name <- glue::glue("{year}_{primary_project_name_suffix}")
zone_selection_table_path <- glue::glue("{home_dir}03_Outputs/07_Projects/{year}/{primary_project_name}/04_Mosaic_assembled_model_outputs/zone_raster_selection_table.csv")

result <- run_single_year_accuracy(
  year = year,
  primary_project_name_suffix = primary_project_name_suffix,
  fallback_project_name_suffixes = fallback_project_name_suffixes,
  study_area = study_area,
  zones = zones,
  response_vars = response_vars,
  eval_vars = eval_vars,
  eval_types = eval_types,
  home_dir = home_dir,
  zone_selection_table_path = zone_selection_table_path,
  zonal_accuracies = zonal_accuracies,
  count_pixels = count_pixels,
  debug = FALSE
)

message("Wrote single-year accuracy outputs:")
print(result$output_paths)

zonal_acc_df <- read.csv(result$output_paths$zonal_accuracy)

message("Visualizing zonal accuracy outputs for single year...")
visualize_single_year_accuracy(
  zonal_accuracy_dat = zonal_acc_df,
  year = year,
  study_area = study_area,
  output_dir = dirname(result$output_paths$zonal_accuracy)
)
