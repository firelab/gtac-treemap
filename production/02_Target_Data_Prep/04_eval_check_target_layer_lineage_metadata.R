# Script: 08_eval_check_target_layer_lineage_metadata.R
# Purpose: Validate target-layer lineage metadata for completeness and consistency.
# Stage: 01 - Target Data Prep (Evaluation)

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
fail_on_lineage_issues <- TRUE
report_dir <- glue::glue("{target_dir_eval}/metadata_lineage_checks/")
dir.create(report_dir, recursive = TRUE, showWarnings = FALSE)

# Helpers
#--------------------------------------------------#
kv_to_named_vector <- function(kv_pairs) {
  if (length(kv_pairs) == 0) {
    return(setNames(character(0), character(0)))
  }

  keys <- sub("=.*$", "", kv_pairs)
  vals <- sub("^[^=]*=", "", kv_pairs)
  stats::setNames(vals, keys)
}

get_tag_value <- function(tag_map, key) {
  if (!key %in% names(tag_map)) {
    return(NA_character_)
  }
  tag_map[[key]]
}

append_issue <- function(issue_df, zone_input, layer_name, issue_type, detail, file_path = NA_character_) {
  rbind(issue_df,
        data.frame(zone = zone_input,
                   layer = layer_name,
                   issue_type = issue_type,
                   detail = detail,
                   file_path = file_path,
                   stringsAsFactors = FALSE))
}

# Run checks
#--------------------------------------------------#
expected_layers <- unique(target_vars)
required_base_tags <- c("TM_STAGE", "TM_SCRIPT", "TM_YEAR", "TM_STUDY_AREA", "TM_ZONE")
disturbance_layers <- c("disturb_code", "disturb_year")
climate_layers <- unique(clim_vars)

layer_summary <- data.frame()
issues <- data.frame(zone = numeric(0),
                     layer = character(0),
                     issue_type = character(0),
                     detail = character(0),
                     file_path = character(0),
                     stringsAsFactors = FALSE)

for (zone_input in zones_list) {
  message(glue::glue("Checking lineage metadata for zone {zone_input}"))

  targetDataZonalInputs(zone_input)

  zone_layer_rows <- data.frame()

  for (layer_name in expected_layers) {
    layer_path <- glue::glue("{target_dir_mask_z}/{layer_name}.tif")

    layer_result <- tryCatch(
      withCallingHandlers(
        {
          layer_exists <- file.exists(layer_path)

          if (!layer_exists) {
            issues <<- append_issue(issues,
                                    zone_input = zone_input,
                                    layer_name = layer_name,
                                    issue_type = "missing_layer",
                                    detail = "Expected layer file not found.",
                                    file_path = layer_path)

            data.frame(zone = zone_input,
                       layer = layer_name,
                       file_path = layer_path,
                       file_exists = FALSE,
                       tag_count = 0,
                       TM_STAGE = NA_character_,
                       TM_SCRIPT = NA_character_,
                       TM_YEAR = NA_character_,
                       TM_STUDY_AREA = NA_character_,
                       TM_ZONE = NA_character_,
                       TM_MASK_SOURCE_LAYER = NA_character_,
                       TM_EVT_GP_REMAP_TABLE = NA_character_,
                       TM_EVT_GP_RECLASS_SOURCE = NA_character_,
                       TM_DAYMET_VAR = NA_character_,
                       TM_DAYMET_BASELINE = NA_character_,
                       stringsAsFactors = FALSE)
          } else {
            tag_map <- kv_to_named_vector(extract_metag_kv(layer_path))

          # Required base tags on all produced layers.
          for (tag_key in required_base_tags) {
            tag_val <- get_tag_value(tag_map, tag_key)
            if (is.na(tag_val) || !nzchar(tag_val)) {
              issues <<- append_issue(issues,
                                      zone_input = zone_input,
                                      layer_name = layer_name,
                                      issue_type = "missing_required_tag",
                                      detail = glue::glue("Required tag '{tag_key}' is missing or empty."),
                                      file_path = layer_path)
            }
          }

          # Config-aligned checks.
          tag_year <- get_tag_value(tag_map, "TM_YEAR")
          tag_study_area <- get_tag_value(tag_map, "TM_STUDY_AREA")
          tag_zone <- get_tag_value(tag_map, "TM_ZONE")

          if (!is.na(tag_year) && tag_year != as.character(year_input)) {
            issues <<- append_issue(issues,
                                    zone_input = zone_input,
                                    layer_name = layer_name,
                                    issue_type = "year_mismatch",
                                    detail = glue::glue("TM_YEAR='{tag_year}' does not match config year_input='{year_input}'."),
                                    file_path = layer_path)
          }

          if (!is.na(tag_study_area) && tag_study_area != as.character(study_area)) {
            issues <<- append_issue(issues,
                                    zone_input = zone_input,
                                    layer_name = layer_name,
                                    issue_type = "study_area_mismatch",
                                    detail = glue::glue("TM_STUDY_AREA='{tag_study_area}' does not match config study_area='{study_area}'."),
                                    file_path = layer_path)
          }

          if (!is.na(tag_zone) && tag_zone != as.character(zone_input)) {
            issues <<- append_issue(issues,
                                    zone_input = zone_input,
                                    layer_name = layer_name,
                                    issue_type = "zone_mismatch",
                                    detail = glue::glue("TM_ZONE='{tag_zone}' does not match loop zone '{zone_input}'."),
                                    file_path = layer_path)
          }

          # Family-specific checks.
          if (layer_name %in% climate_layers) {
            tag_mask_source <- get_tag_value(tag_map, "TM_MASK_SOURCE_LAYER")
            if (!identical(tag_mask_source, "evt_gp.tif")) {
              issues <<- append_issue(issues,
                                      zone_input = zone_input,
                                      layer_name = layer_name,
                                      issue_type = "daymet_mask_mismatch",
                                      detail = "Expected TM_MASK_SOURCE_LAYER='evt_gp.tif' for climate layer.",
                                      file_path = layer_path)
            }

            tag_daymet_var <- get_tag_value(tag_map, "TM_DAYMET_VAR")
            if (!identical(tag_daymet_var, layer_name)) {
              issues <<- append_issue(issues,
                                      zone_input = zone_input,
                                      layer_name = layer_name,
                                      issue_type = "daymet_var_mismatch",
                                      detail = glue::glue("Expected TM_DAYMET_VAR='{layer_name}'."),
                                      file_path = layer_path)
            }

            if (is.na(get_tag_value(tag_map, "TM_DAYMET_BASELINE"))) {
              issues <<- append_issue(issues,
                                      zone_input = zone_input,
                                      layer_name = layer_name,
                                      issue_type = "missing_daymet_baseline",
                                      detail = "Expected TM_DAYMET_BASELINE tag for climate layer.",
                                      file_path = layer_path)
            }
          }

          if (layer_name %in% disturbance_layers) {
            tag_mask_source <- get_tag_value(tag_map, "TM_MASK_SOURCE_LAYER")
            if (!identical(tag_mask_source, "evt_gp_remap.tif")) {
              issues <<- append_issue(issues,
                                      zone_input = zone_input,
                                      layer_name = layer_name,
                                      issue_type = "disturbance_mask_mismatch",
                                      detail = "Expected TM_MASK_SOURCE_LAYER='evt_gp_remap.tif' for disturbance layer.",
                                      file_path = layer_path)
            }
          }

            data.frame(zone = zone_input,
                       layer = layer_name,
                       file_path = layer_path,
                       file_exists = TRUE,
                       tag_count = length(tag_map),
                       TM_STAGE = get_tag_value(tag_map, "TM_STAGE"),
                       TM_SCRIPT = get_tag_value(tag_map, "TM_SCRIPT"),
                       TM_YEAR = tag_year,
                       TM_STUDY_AREA = tag_study_area,
                       TM_ZONE = tag_zone,
                       TM_MASK_SOURCE_LAYER = get_tag_value(tag_map, "TM_MASK_SOURCE_LAYER"),
                       TM_EVT_GP_REMAP_TABLE = get_tag_value(tag_map, "TM_EVT_GP_REMAP_TABLE"),
                       TM_EVT_GP_RECLASS_SOURCE = get_tag_value(tag_map, "TM_EVT_GP_RECLASS_SOURCE"),
                       TM_DAYMET_VAR = get_tag_value(tag_map, "TM_DAYMET_VAR"),
                       TM_DAYMET_BASELINE = get_tag_value(tag_map, "TM_DAYMET_BASELINE"),
                       stringsAsFactors = FALSE)
          }
        },
        warning = function(w) {
          issues <<- append_issue(issues,
                                  zone_input = zone_input,
                                  layer_name = layer_name,
                                  issue_type = "layer_check_warning",
                                  detail = conditionMessage(w),
                                  file_path = layer_path)
          invokeRestart("muffleWarning")
        }
      ),
      error = function(e) {
        issues <<- append_issue(issues,
                                zone_input = zone_input,
                                layer_name = layer_name,
                                issue_type = "layer_check_error",
                                detail = conditionMessage(e),
                                file_path = layer_path)

        data.frame(zone = zone_input,
                   layer = layer_name,
                   file_path = layer_path,
                   file_exists = file.exists(layer_path),
                   tag_count = NA_integer_,
                   TM_STAGE = NA_character_,
                   TM_SCRIPT = NA_character_,
                   TM_YEAR = NA_character_,
                   TM_STUDY_AREA = NA_character_,
                   TM_ZONE = NA_character_,
                   TM_MASK_SOURCE_LAYER = NA_character_,
                   TM_EVT_GP_REMAP_TABLE = NA_character_,
                   TM_EVT_GP_RECLASS_SOURCE = NA_character_,
                   TM_DAYMET_VAR = NA_character_,
                   TM_DAYMET_BASELINE = NA_character_,
                   stringsAsFactors = FALSE)
      }
    )

    zone_layer_rows <- rbind(zone_layer_rows, layer_result)
  }

  # Cross-layer consistency checks for this zone.
  existing_rows <- zone_layer_rows[zone_layer_rows$file_exists, , drop = FALSE]

  if (nrow(existing_rows) > 0) {
    for (tag_key in c("TM_STAGE", "TM_YEAR", "TM_STUDY_AREA", "TM_ZONE")) {
      vals <- unique(existing_rows[[tag_key]][!is.na(existing_rows[[tag_key]])])
      if (length(vals) > 1) {
        issues <- append_issue(issues,
                               zone_input = zone_input,
                               layer_name = "ALL",
                               issue_type = "cross_layer_inconsistency",
                               detail = glue::glue("Tag {tag_key} has multiple values in zone: {paste(vals, collapse = ', ')}"))
      }
    }

    evt_rows <- existing_rows[existing_rows$layer %in% setdiff(expected_layers, c(climate_layers, disturbance_layers)), , drop = FALSE]
    evt_remap_vals <- unique(evt_rows$TM_EVT_GP_REMAP_TABLE[!is.na(evt_rows$TM_EVT_GP_REMAP_TABLE)])
    if (length(evt_remap_vals) > 1) {
      issues <- append_issue(issues,
                             zone_input = zone_input,
                             layer_name = "EVT_GROUP",
                             issue_type = "evt_remap_table_inconsistency",
                             detail = glue::glue("TM_EVT_GP_REMAP_TABLE differs across EVT/topo layers: {paste(evt_remap_vals, collapse = ', ')}"))
    }

    daymet_rows <- existing_rows[existing_rows$layer %in% climate_layers, , drop = FALSE]
    daymet_baseline_vals <- unique(daymet_rows$TM_DAYMET_BASELINE[!is.na(daymet_rows$TM_DAYMET_BASELINE)])
    if (length(daymet_baseline_vals) > 1) {
      issues <- append_issue(issues,
                             zone_input = zone_input,
                             layer_name = "DAYMET_GROUP",
                             issue_type = "daymet_baseline_inconsistency",
                             detail = glue::glue("TM_DAYMET_BASELINE differs across climate layers: {paste(daymet_baseline_vals, collapse = ', ')}"))
    }
  }

  layer_summary <- rbind(layer_summary, zone_layer_rows)
}

# Save reports
#--------------------------------------------------#
summary_out <- glue::glue("{report_dir}/lineage_layer_summary.csv")
issues_out <- glue::glue("{report_dir}/lineage_issues.csv")

write.csv(layer_summary, summary_out, row.names = FALSE)
write.csv(issues, issues_out, row.names = FALSE)

if (nrow(issues) == 0) {
  message(glue::glue("Lineage metadata check passed. Summary report: {summary_out}"))
} else {
  warning(glue::glue("Lineage metadata check found {nrow(issues)} issue(s). Issues report: {issues_out}"))

  if (fail_on_lineage_issues) {
    stop(glue::glue("Failing due to lineage metadata issues. See {issues_out}"))
  }
}
