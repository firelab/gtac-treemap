# Script: 04a_repair_target_layer_lineage_metadata.R
# Purpose: Backfill required lineage metadata tags for existing target rasters.
# Stage: 01 - Target Data Prep (Evaluation / Repair)

# Setup
#--------------------------------------------------#

# 1) Config
config_path <- "production/02_Target_Data_Prep/00_config.R"
source(config_path)

# 2) TreeMap libraries
source("production/00_Library/treeMapLib.R")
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

# 5) Identify zones to run based on inputs
zones_list <- resolve_zones_to_run(zones_to_run)

# Settings
#--------------------------------------------------#
write_repairs <- TRUE
stage_name <- "02_Target_Data_Prep"

# Helpers
#--------------------------------------------------#
kv_to_named_vector <- function(kv_pairs) {
  if (length(kv_pairs) == 0) {
    return(stats::setNames(character(0), character(0)))
  }

  keys <- sub("=.*$", "", kv_pairs)
  vals <- sub("^[^=]*=", "", kv_pairs)
  stats::setNames(vals, keys)
}

build_repair_tags <- function(layer_name,
                              zone_input,
                              zone_paths,
                              existing_tag_map) {
  script_name <- if (layer_name %in% clim_vars) {
    "03_crop_resample_Daymet_data_by_zone.R"
  } else if (layer_name %in% c("disturb_code", "disturb_year")) {
    "02_create_LF_Disturbance_inputs.R"
  } else {
    "01_crop_and_mask_LF_data_by_zone.R"
  }

  repaired_tags <- build_common_tm_lineage_tags(
    stage = stage_name,
    script_name = script_name,
    year_input = year_input,
    study_area = study_area,
    zone_input = zone_input
  )

  if (layer_name %in% clim_vars) {
    daymet_source_path <- glue::glue("{home_dir}/01_Data/07_Daymet/daymet_north_america_normal/{layer_name}_normal_1981to2010.tif")
    daymet_baseline <- if ("TM_DAYMET_BASELINE" %in% names(existing_tag_map)) {
      existing_tag_map[["TM_DAYMET_BASELINE"]]
    } else {
      NA_character_
    }

    if (is.null(daymet_baseline) || !nzchar(daymet_baseline)) {
      daymet_baseline <- "1981to2010"
    }

    repaired_tags <- c(
      repaired_tags,
      glue::glue("TM_MASK_SOURCE={zone_paths$evt_gp_path}"),
      "TM_MASK_SOURCE_LAYER=evt_gp.tif",
      glue::glue("TM_DAYMET_SOURCE={daymet_source_path}"),
      glue::glue("TM_DAYMET_VAR={layer_name}"),
      glue::glue("TM_DAYMET_BASELINE={daymet_baseline}")
    )
  }

  if (layer_name %in% c("disturb_code", "disturb_year")) {
    repaired_tags <- c(
      repaired_tags,
      glue::glue("TM_MASK_SOURCE={zone_paths$evt_gp_remap_path}"),
      "TM_MASK_SOURCE_LAYER=evt_gp_remap.tif"
    )
  }

  if (file.exists(zone_paths$evt_gp_remap_table_csv)) {
    repaired_tags <- c(repaired_tags, glue::glue("TM_EVT_GP_REMAP_TABLE={zone_paths$evt_gp_remap_table_csv}"))
  }

  unique(repaired_tags)
}

# Repair pass
#--------------------------------------------------#
repair_log <- data.frame(
  zone = numeric(0),
  layer = character(0),
  file_path = character(0),
  status = character(0),
  detail = character(0),
  stringsAsFactors = FALSE
)

for (zone_input in zones_list) {
  message(glue::glue("Repairing lineage metadata for zone {zone_input}"))

  targetDataZonalInputs(zone_input)

  zone_paths <- list(
    evt_gp_path = glue::glue("{target_dir_mask_z}/evt_gp.tif"),
    evt_gp_remap_path = glue::glue("{target_dir_mask_z}/evt_gp_remap.tif"),
    evt_gp_remap_table_csv = glue::glue("{evt_gp_remap_table_path}/evt_gp_remap_table.csv")
  )

  for (layer_name in unique(target_vars)) {
    layer_path <- glue::glue("{target_dir_mask_z}/{layer_name}.tif")

    if (!file.exists(layer_path)) {
      repair_log <- rbind(
        repair_log,
        data.frame(zone = zone_input,
                   layer = layer_name,
                   file_path = layer_path,
                   status = "skipped_missing_layer",
                   detail = "Layer file does not exist.",
                   stringsAsFactors = FALSE)
      )
      next
    }

    existing_kv <- extract_metag_kv(layer_path)
    existing_map <- kv_to_named_vector(existing_kv)

    repaired_tm_kv <- build_repair_tags(
      layer_name = layer_name,
      zone_input = zone_input,
      zone_paths = zone_paths,
      existing_tag_map = existing_map
    )

    if (isTRUE(write_repairs)) {
      write_status <- tryCatch({
        final_kv <- persist_raster_metadata_tags(
          raster_path = layer_path,
          metadata_kv = repaired_tm_kv,
          replace_tm_tags = TRUE
        )

        list(status = "updated", tag_count = length(final_kv))
      }, error = function(e) {
        list(status = paste0("failed: ", e$message), tag_count = NA_integer_)
      })
    } else {
      write_status <- list(status = "dry_run", tag_count = length(unique(c(existing_kv[!grepl("^TM_", existing_kv)], repaired_tm_kv))))
    }

    repair_log <- rbind(
      repair_log,
      data.frame(zone = zone_input,
                 layer = layer_name,
                 file_path = layer_path,
                 status = write_status$status,
                 detail = glue::glue("wrote {write_status$tag_count} metadata tags"),
                 stringsAsFactors = FALSE)
    )
  }
}

repair_report_dir <- glue::glue("{target_dir_eval}/metadata_lineage_checks/")
dir.create(repair_report_dir, recursive = TRUE, showWarnings = FALSE)
repair_report_path <- glue::glue("{repair_report_dir}/lineage_repairs.csv")

write.csv(repair_log, repair_report_path, row.names = FALSE)
message(glue::glue("Lineage metadata repair report written to: {repair_report_path}"))
