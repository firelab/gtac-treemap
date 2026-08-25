# diagnose_disturbance_parity.R
#
# Purpose:
# Diagnose parity differences between baseline and refactor disturbance outputs
# for a single zone. The script compares intermediate and final rasters in
# sequence to identify the first divergence and writes focused diagnostics.
#
# Usage (from repo root):
#   Rscript production/08_Non_production/06_Misc_Testing/diagnose_disturbance_parity.R \
#     --baseline_dir "C:/path/to/baseline/zone_dir" \
#     --candidate_dir "C:/path/to/candidate/zone_dir" \
#     --output_dir "C:/path/to/diagnostics/z02" \
#     --zone_label "z02"
#
# Usage (source in R):
#   source("production/08_Non_production/06_Misc_Testing/diagnose_disturbance_parity.R")
#   diagnose_disturbance_parity(
#     baseline_dir = "C:/path/to/baseline/zone_dir",
#     candidate_dir = "C:/path/to/candidate/zone_dir",
#     output_dir = "C:/path/to/diagnostics/z02",
#     zone_label = "z02"
#   )
#
# Notes:
# - Geometry must match between compared rasters.
# - Intermediate files are optional. Missing files are reported and skipped.

suppressPackageStartupMessages({
  library(terra)
})

# -----------------------------------------------------------------------------
# Argument parsing helpers
# -----------------------------------------------------------------------------
parse_args <- function(args) {
  out <- list()
  i <- 1
  while (i <= length(args)) {
    token <- args[[i]]

    if (grepl("^--", token)) {
      key <- sub("^--", "", token)

      if (grepl("=", key, fixed = TRUE)) {
        parts <- strsplit(key, "=", fixed = TRUE)[[1]]
        out[[parts[[1]]]] <- parts[[2]]
      } else {
        if (i == length(args)) {
          stop(paste0("Missing value for argument --", key))
        }
        out[[key]] <- args[[i + 1]]
        i <- i + 1
      }
    }

    i <- i + 1
  }

  out
}

arg_or_default <- function(arg_list, key, default = NULL, required = FALSE) {
  value <- arg_list[[key]]
  if (is.null(value) || identical(value, "")) {
    value <- default
  }
  if (required && (is.null(value) || identical(value, ""))) {
    stop(paste0("Required argument missing: --", key))
  }
  value
}

status_message <- function(msg) {
  cat(sprintf("[%s] %s\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), msg))
}

resolve_compare_script_path <- function() {
  cwd_path <- "production/08_Non_production/06_Misc_Testing/compare_rasters.R"
  if (file.exists(cwd_path)) {
    return(cwd_path)
  }

  this_file <- NULL
  if (!is.null(sys.frames()[[1]]$ofile)) {
    this_file <- sys.frames()[[1]]$ofile
  }

  if (!is.null(this_file)) {
    sibling_path <- file.path(dirname(this_file), "compare_rasters.R")
    if (file.exists(sibling_path)) {
      return(sibling_path)
    }
  }

  stop("Could not locate compare_rasters.R. Set working directory to repo root or source this script from its folder.")
}

diagnose_disturbance_parity <- function(
  baseline_dir,
  candidate_dir,
  output_dir,
  zone_label = "zone"
) {
  source(resolve_compare_script_path())

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  # Ordered artifacts used to identify first divergence point.
  # Intermediates may be absent if export_intermediate_dist_rasters is FALSE.
  stage_files <- data.frame(
    stage = c(
      "evt_gp",
      "lf_fire_years",
      "lf_ind_years",
      "lf_fire_binary",
      "lf_ind_binary",
      "disturb_year",
      "disturb_code"
    ),
    filename = c(
      "evt_gp.tif",
      "lf_fire_years.tif",
      "lf_ind_years.tif",
      "lf_fire_binary.tif",
      "lf_ind_binary.tif",
      "disturb_year.tif",
      "disturb_code.tif"
    ),
    stringsAsFactors = FALSE
  )

  status_message(paste0("Zone label: ", zone_label))
  status_message(paste0("Baseline dir: ", baseline_dir))
  status_message(paste0("Candidate dir: ", candidate_dir))
  status_message("Starting staged comparisons")

  compare_rows <- vector("list", nrow(stage_files))

  for (i in seq_len(nrow(stage_files))) {
    stage_name <- stage_files$stage[[i]]
    file_name <- stage_files$filename[[i]]

    baseline_path <- file.path(baseline_dir, file_name)
    candidate_path <- file.path(candidate_dir, file_name)

    baseline_exists <- file.exists(baseline_path)
    candidate_exists <- file.exists(candidate_path)

    if (!baseline_exists || !candidate_exists) {
      compare_rows[[i]] <- data.frame(
        stage = stage_name,
        filename = file_name,
        compared = FALSE,
        identical = NA,
        geometry_identical = NA,
        value_identical = NA,
        na_mismatch_count = NA,
        max_abs_diff = NA,
        cells_exceeding_tolerance = NA,
        baseline_exists = baseline_exists,
        candidate_exists = candidate_exists,
        baseline_path = baseline_path,
        candidate_path = candidate_path,
        stringsAsFactors = FALSE
      )

      status_message(paste0(
        "Skipping ", stage_name,
        " (baseline_exists=", baseline_exists,
        ", candidate_exists=", candidate_exists, ")"
      ))

      next
    }

    status_message(paste0("Comparing stage: ", stage_name))

    cmp <- compare_two_rasters(
      raster_a = baseline_path,
      raster_b = candidate_path,
      tolerance = 0,
      check_layer_names = FALSE,
      verbose = FALSE,
      progress_label = stage_name,
      show_progress = FALSE
    )

    compare_rows[[i]] <- data.frame(
      stage = stage_name,
      filename = file_name,
      compared = TRUE,
      identical = cmp$identical,
      geometry_identical = cmp$geometry_identical,
      value_identical = cmp$value_identical,
      na_mismatch_count = cmp$na_mismatch_count,
      max_abs_diff = cmp$max_abs_diff,
      cells_exceeding_tolerance = cmp$cells_exceeding_tolerance,
      baseline_exists = TRUE,
      candidate_exists = TRUE,
      baseline_path = baseline_path,
      candidate_path = candidate_path,
      stringsAsFactors = FALSE
    )

    status_message(paste0(
      "Stage result ", stage_name,
      ": identical=", cmp$identical,
      ", geometry_identical=", cmp$geometry_identical,
      ", value_identical=", cmp$value_identical
    ))
  }

  compare_summary <- do.call(rbind, compare_rows)
  summary_csv <- file.path(output_dir, paste0(zone_label, "_stage_comparison_summary.csv"))
  write.csv(compare_summary, summary_csv, row.names = FALSE)

  # Identify the first stage where a compared raster is not identical.
  # `isTRUE()` is scalar and cannot be used on a whole column here.
  first_div <- compare_summary[
    compare_summary$compared & (is.na(compare_summary$identical) | !compare_summary$identical),
    , drop = FALSE
  ]

  first_divergence_stage <- if (nrow(first_div) > 0) first_div$stage[[1]] else NA_character_

  status_message(paste0("Wrote stage summary: ", summary_csv))
  status_message(paste0("First divergence stage: ", first_divergence_stage))

  # ---------------------------------------------------------------------------
  # Disturbance code deep-dive diagnostics
  # ---------------------------------------------------------------------------
  disturb_code_base <- file.path(baseline_dir, "disturb_code.tif")
  disturb_code_cand <- file.path(candidate_dir, "disturb_code.tif")

  if (!file.exists(disturb_code_base) || !file.exists(disturb_code_cand)) {
    stop("disturb_code.tif was not found in both baseline and candidate directories.")
  }

  status_message("Computing disturb_code transition diagnostics")

  r_old <- terra::rast(disturb_code_base)
  r_new <- terra::rast(disturb_code_cand)

  geom_ok <- isTRUE(
    terra::compareGeom(
      r_old,
      r_new,
      lyrs = TRUE,
      crs = TRUE,
      ext = TRUE,
      rowcol = TRUE,
      res = TRUE,
      stopOnError = FALSE
    )
  )

  if (!geom_ok) {
    stop("disturb_code geometry differs; cannot build per-cell transition table.")
  }

  # Map NA to 9 so transitions remain countable via freq().
  pair_code <- terra::lapp(
    c(r_old, r_new),
    fun = function(a, b) {
      a2 <- ifelse(is.na(a), 9, a)
      b2 <- ifelse(is.na(b), 9, b)
      (a2 * 10) + b2
    }
  )

  pair_freq <- terra::freq(pair_code, digits = 0, value = TRUE)
  if (is.null(pair_freq) || nrow(pair_freq) == 0) {
    pair_freq <- data.frame(value = numeric(0), count = numeric(0))
  }

  decode_value <- function(v) {
    old_class <- floor(v / 10)
    new_class <- v %% 10
    c(old_class, new_class)
  }

  if (nrow(pair_freq) > 0) {
    decoded <- t(vapply(pair_freq$value, decode_value, numeric(2)))
    transitions <- data.frame(
      old_class = decoded[, 1],
      new_class = decoded[, 2],
      count = pair_freq$count,
      stringsAsFactors = FALSE
    )
  } else {
    transitions <- data.frame(
      old_class = numeric(0),
      new_class = numeric(0),
      count = numeric(0),
      stringsAsFactors = FALSE
    )
  }

  label_class <- function(x) {
    ifelse(x == 9, "NA", as.character(x))
  }

  transitions$old_label <- label_class(transitions$old_class)
  transitions$new_label <- label_class(transitions$new_class)
  transitions$changed <- transitions$old_class != transitions$new_class
  transitions <- transitions[order(-transitions$count), c("old_label", "new_label", "count", "changed")]

  transitions_csv <- file.path(output_dir, paste0(zone_label, "_disturb_code_transition_table.csv"))
  write.csv(transitions, transitions_csv, row.names = FALSE)
  status_message(paste0("Wrote transition table: ", transitions_csv))

  # Change mask: 1 where old != new (including NA mismatch), 0 otherwise.
  change_mask <- terra::ifel((is.na(r_old) != is.na(r_new)) | (r_old != r_new), 1, 0)
  change_mask_path <- file.path(output_dir, paste0(zone_label, "_disturb_code_change_mask.tif"))
  terra::writeRaster(change_mask, change_mask_path, overwrite = TRUE, datatype = "INT1U")
  status_message(paste0("Wrote change mask raster: ", change_mask_path))

  # Summary text report
  changed_cells <- terra::global(change_mask, "sum", na.rm = TRUE)[1, 1]
  total_cells <- terra::ncell(change_mask)
  changed_pct <- if (total_cells > 0) (changed_cells / total_cells) * 100 else NA_real_

  first_div_row <- if (nrow(first_div) > 0) first_div[1, ] else NULL
  report_path <- file.path(output_dir, paste0(zone_label, "_diagnostic_report.txt"))

  report_lines <- c(
    paste0("zone_label: ", zone_label),
    paste0("baseline_dir: ", baseline_dir),
    paste0("candidate_dir: ", candidate_dir),
    paste0("first_divergence_stage: ", ifelse(is.na(first_divergence_stage), "NONE", first_divergence_stage)),
    paste0("disturb_code_changed_cells: ", changed_cells),
    paste0("disturb_code_total_cells: ", total_cells),
    paste0("disturb_code_changed_percent: ", sprintf("%.6f", changed_pct)),
    paste0("stage_summary_csv: ", summary_csv),
    paste0("transition_table_csv: ", transitions_csv),
    paste0("change_mask_tif: ", change_mask_path)
  )

  if (!is.null(first_div_row)) {
    report_lines <- c(
      report_lines,
      paste0("first_divergence_geometry_identical: ", first_div_row$geometry_identical),
      paste0("first_divergence_value_identical: ", first_div_row$value_identical),
      paste0("first_divergence_na_mismatch_count: ", first_div_row$na_mismatch_count),
      paste0("first_divergence_max_abs_diff: ", first_div_row$max_abs_diff),
      paste0("first_divergence_cells_exceeding_tolerance: ", first_div_row$cells_exceeding_tolerance)
    )
  }

  writeLines(report_lines, con = report_path)
  status_message(paste0("Wrote diagnostic report: ", report_path))
  status_message("Diagnostic run complete")

  invisible(list(
    first_divergence_stage = first_divergence_stage,
    stage_summary_csv = summary_csv,
    transition_table_csv = transitions_csv,
    change_mask_tif = change_mask_path,
    diagnostic_report = report_path
  ))
}

# Optional CLI entrypoint retained for batch runs.
if (sys.nframe() == 0) {
  args <- parse_args(commandArgs(trailingOnly = TRUE))

  baseline_dir <- arg_or_default(args, "baseline_dir", required = TRUE)
  candidate_dir <- arg_or_default(args, "candidate_dir", required = TRUE)
  output_dir <- arg_or_default(args, "output_dir", required = TRUE)
  zone_label <- arg_or_default(args, "zone_label", default = "zone")

  diagnose_disturbance_parity(
    baseline_dir = baseline_dir,
    candidate_dir = candidate_dir,
    output_dir = output_dir,
    zone_label = zone_label
  )
}
