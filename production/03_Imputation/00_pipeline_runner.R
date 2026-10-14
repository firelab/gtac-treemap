# Clear workspace
rm(list = ls())
gc()

# User inputs
# =======================================================

dry_run <- FALSE # Set to TRUE to test the runner without executing the imputation and evaluation stages.

# Runner stage controls (preferred location)
# ------------------------------------------
# These toggles standardize orchestration control in the pipeline runner.
run_stage_setup_project_env <- TRUE # must be enabled
run_stage_setup_zonal_env <- TRUE # must be enabled
run_stage_model_build <- TRUE
run_stage_imputation <- TRUE
run_stage_assemble_imputation <- TRUE
run_stage_evaluation <- TRUE
run_stage_report_generation <- TRUE
run_stage_assemble_attribute <- FALSE

# Optional evaluation sub-stage toggles.
run_eval_target_layer_comparison <- TRUE
run_eval_cv <- TRUE
run_eval_oob_manual <- FALSE

# Optional report sub-stage toggles. Reports use existing evaluation artifacts
# and do not rerun the corresponding evaluation.
run_report_cv <- TRUE
run_report_target_layer_comparison <- TRUE
run_report_oob_manual <- FALSE
run_report_model_eval <- TRUE

#=======================================================================

# Script inputs
#------------------------------------------------------------------

# Imputation scripts
config_script <- "production/03_Imputation/00_config.R"
projectInput_script <- "production/03_Imputation/01_setup_project_env.R"
zoneInput_script <- "production/03_Imputation/02_setup_zonal_env.R"
buildImputation_script <- "production/03_Imputation/03_build_imputation.R"
runImputation_script <- "production/03_Imputation/04_run_imputation.R"
assembleImputation_script <- "production/03_Imputation/05_assemble_imputation_rasters.R"

# Evaluation scripts
targetLayerComparison_script <- "production/04_Evaluation_zonal/01_target_layer_comparison.R"
OOBEvaluation_script <- "production/04_Evaluation_zonal/02_oob_evaluation.R"
CV_script <- "production/04_Evaluation_zonal/03_cross_validation.R"
reportGenerator_script <- "production/04_Evaluation_zonal/04a_run_zonal_report_modularPlotting.R"

# Attribute layer assembly script
assembleAttribute_script <- "production/04_Evaluation_zonal/05_assemble_attribute_layers.R"

# Run-level timing stamp used in output report filenames.
run_timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")

runner_script_paths <- list(
  config_script = config_script,
  projectInput_script = projectInput_script,
  zoneInput_script = zoneInput_script,
  buildImputation_script = buildImputation_script,
  runImputation_script = runImputation_script,
  assembleImputation_script = assembleImputation_script,
  targetLayerComparison_script = targetLayerComparison_script,
  OOBEvaluation_script = OOBEvaluation_script,
  CV_script = CV_script,
  reportGenerator_script = reportGenerator_script,
  assembleAttribute_script = assembleAttribute_script
)

restore_runner_script_paths <- function() {
  list2env(runner_script_paths, envir = .GlobalEnv)
}

# Timing helpers
timing_log <- data.frame(
  run_timestamp = character(),
  zone = integer(),
  step = character(),
  status = character(),
  start_time = character(),
  end_time = character(),
  duration_seconds = numeric(),
  notes = character(),
  stringsAsFactors = FALSE
)

timing_output_dir <- NA_character_
timing_report_path <- NA_character_

append_timing_row <- function(zone_id,
                              step_name,
                              status,
                              start_time,
                              end_time,
                              notes = NA_character_) {
  duration_seconds <- as.numeric(difftime(end_time, start_time, units = "secs"))
  timing_log <<- rbind(
    timing_log,
    data.frame(
      run_timestamp = run_timestamp,
      zone = as.integer(zone_id),
      step = as.character(step_name),
      status = as.character(status),
      start_time = format(start_time, "%Y-%m-%d %H:%M:%S"),
      end_time = format(end_time, "%Y-%m-%d %H:%M:%S"),
      duration_seconds = round(duration_seconds, 3),
      notes = ifelse(is.na(notes), "", as.character(notes)),
      stringsAsFactors = FALSE
    )
  )
}

run_timed_step <- function(zone_id,
                           step_name,
                           enabled = TRUE,
                           skip_reason = "Step disabled by runner toggle.",
                           code) {
  code_expr <- substitute(code)

  if (!isTRUE(enabled)) {
    now_time <- Sys.time()
    append_timing_row(
      zone_id = zone_id,
      step_name = step_name,
      status = "skipped",
      start_time = now_time,
      end_time = now_time,
      notes = skip_reason
    )
    return(invisible(NULL))
  }

  step_start <- Sys.time()
  step_end <- step_start
  step_status <- "completed"
  step_notes <- NA_character_

  on.exit({
    append_timing_row(
      zone_id = zone_id,
      step_name = step_name,
      status = step_status,
      start_time = step_start,
      end_time = step_end,
      notes = step_notes
    )
  }, add = TRUE)

  tryCatch(
    {
      eval(code_expr, envir = parent.frame())
      step_end <- Sys.time()
      invisible(NULL)
    },
    error = function(e) {
      step_status <<- "failed"
      step_notes <<- conditionMessage(e)
      step_end <<- Sys.time()
      stop(e)
    }
  )
}

write_timing_report <- function() {
  if (is.na(timing_report_path)) {
    return(invisible(NULL))
  }

  if (!dir.exists(timing_output_dir)) {
    dir.create(timing_output_dir, recursive = TRUE, showWarnings = FALSE)
  }
  if (!dir.exists(timing_output_dir)) {
    stop(glue::glue("Timing report directory is unavailable: {timing_output_dir}"))
  }

  write.csv(timing_log, timing_report_path, row.names = FALSE)
  message(glue::glue("Step timing report written: {timing_report_path}"))
}

################################################################
# END USER INPUTS
################################################################

# Make sure required packages are installed
#################################################################

# Only bootstrap packages needed before sourcing the config script.
if (!requireNamespace("glue", quietly = TRUE)) {
  install.packages("glue")
}

# Load pipeline configuration after minimal bootstrap dependencies are available
source(config_script)

# Apply optional evaluation and report sub-stage filtering.
configured_eval_type_list <- eval_type_list

allowed_eval_type_flags <- c(
  TargetLayerComparison = isTRUE(run_eval_target_layer_comparison),
  OOB_manual = isTRUE(run_eval_oob_manual),
  CV = isTRUE(run_eval_cv)
)
evaluation_type_list <- intersect(
  configured_eval_type_list,
  names(allowed_eval_type_flags)[allowed_eval_type_flags]
)

allowed_report_type_flags <- c(
  TargetLayerComparison = isTRUE(run_report_target_layer_comparison),
  OOB_manual = isTRUE(run_report_oob_manual),
  CV = isTRUE(run_report_cv),
  model_eval = isTRUE(run_report_model_eval)
)
report_type_list <- intersect(
  configured_eval_type_list,
  names(allowed_report_type_flags)[allowed_report_type_flags]
)

message("Effective runner stage controls:")
message(glue::glue("  setup_project_env: {run_stage_setup_project_env}"))
message(glue::glue("  setup_zonal_env: {run_stage_setup_zonal_env}"))
message(glue::glue("  model_build: {run_stage_model_build}"))
message(glue::glue("  imputation: {run_stage_imputation}"))
message(glue::glue("  assemble_imputation: {run_stage_assemble_imputation}"))
message(glue::glue("  evaluation: {run_stage_evaluation}"))
message(glue::glue("  report_generation: {run_stage_report_generation}"))
message(glue::glue("  assemble_attribute: {run_stage_assemble_attribute}"))
message(glue::glue("  evaluation types after runner filters: {paste(evaluation_type_list, collapse = ', ')}"))
message(glue::glue("  report types after runner filters: {paste(report_type_list, collapse = ', ')}"))

##############################################################################
# Do the work
##############################################################################

ptm_start <- Sys.time() # Processing time: Start
pipeline_error <- NULL

tryCatch({

message(paste0("Running imputation preparation for year: ", year_input))

# PASS variables to `01_setup_project_env.R` to SET project directory for each year
if (isTRUE(run_stage_setup_project_env)) {
  source(projectInput_script) # calls TreeMap Library and installs any necessary packages

  timing_output_dir <- glue::glue("{project_dir}/00_Run_Reports")
  if (!dir.exists(timing_output_dir)) {
    dir.create(timing_output_dir, recursive = TRUE)
  }
  timing_report_path <- glue::glue("{timing_output_dir}/{project_name}_step_timing_report_{run_timestamp}.csv")
} else {
  stop("run_stage_setup_project_env must be TRUE for this runner. Project environment setup is required.")
}

# Normalize the user-facing "all" sentinel to validated numeric zone IDs
# before zone IDs are used for metadata lookup, paths, or timing reports.
zones_list <- resolve_zones_to_run(
  zones_list,
  arg_name = "zones_list",
  valid_name = "LF_VALID_ZONE_NUMS"
)

# LOOP by zones 
for (zone_input in zones_list){
  
  #zone_input <- zones_list[1] # for testing
  
  message(glue::glue("current zone: {zone_input}"))
  
  ptm_zone_imp <- Sys.time()
  
  run_timed_step(zone_input, "Load project inputs RDS", TRUE, code = {
    load(glue::glue('production/03_Imputation/params/{project_name}_imputation_inputs.RDS'))
    restore_runner_script_paths()
  })

  # Reuse existing zonal params when available unless override is requested.
  cur_zone <- glue::glue('z{zone_input}')
  cur_zone_zero <- if (zone_input < 10) {
    glue::glue('z0{zone_input}')
  } else {
    cur_zone
  }

  expected_output_name <- glue::glue('{cur_zone_zero}_{output_name}')
  expected_zonal_params_dir <- glue::glue('{raw_outputs_dir}{cur_zone_zero}/params')
  expected_zonal_env <- glue::glue('{expected_zonal_params_dir}/{expected_output_name}_env.RDS')

  run_timed_step(zone_input, "Resolve zonal params env", TRUE, code = {
    if (!override_zonal_params && file.exists(expected_zonal_env)) {
      message(glue::glue('Reusing existing zonal params for zone {zone_input}: {expected_zonal_env}'))
      load(expected_zonal_env)
      restore_runner_script_paths()
    } else {
      if (!isTRUE(run_stage_setup_zonal_env)) {
        stop(glue::glue(
          "run_stage_setup_zonal_env is FALSE, but zonal params for zone {zone_input} must be built or refreshed. Set run_stage_setup_zonal_env <- TRUE."
        ))
      }

      if (override_zonal_params) {
        message(glue::glue('override_zonal_params is TRUE. Rebuilding zonal params for zone {zone_input}.'))
      } else {
        message(glue::glue('No existing zonal params found for zone {zone_input}. Building new zonal params.'))
      }

      # PASS variables to `02_setup_zonal_env.R` to SET variables by zone
      source(zoneInput_script)

      if (!file.exists(expected_zonal_env)) {
        stop(glue::glue('Expected zonal params RDS was not created: {expected_zonal_env}'))
      }
    }
  })

    # Pre-refactor zonal environments stored the source reference table as
    # xtable_path. Restore the explicit name expected by current scripts.
    tm_restore_legacy_xtable_path_source(.GlobalEnv)

    required_zone_objects <- c(
      "output_name",
      "model_path",
      "model_exists_for_reuse",
      "allow_model_artifact_overwrite",
      "xtable_path_source",
      "xtable_path_model",
      "ytable_path_model",
      "project_dir",
      "target_dir",
      "raw_outputs_dir",
      "assembled_dir",
      "eval_dir",
      "tile_dir",
      "params_dir",
      "zone_num",
      "study_area",
      "zones_path",
      "zone_output_crs",
      "file_pattern",
      "evt_gp_remap_table_path"
    )

    missing_zone_objects <- required_zone_objects[!vapply(required_zone_objects, exists, logical(1), inherits = TRUE)]
    if (length(missing_zone_objects) > 0) {
      stop(glue::glue('Missing required zonal object(s) for zone {zone_input}: {paste(missing_zone_objects, collapse = ", ")}'))
    }

    if (!identical(output_name, expected_output_name)) {
      stop(glue::glue("Zonal output_name mismatch for zone {zone_input}. Expected {expected_output_name}, found {output_name}. Set override_zonal_params <- TRUE to rebuild."))
    }

  interrupted_tile_manifest_path <- glue::glue(
    "{params_dir}/{output_name}_tile_manifest.RDS"
  )
  resume_interrupted_imputation <- FALSE
  if (isTRUE(run_stage_imputation) && file.exists(interrupted_tile_manifest_path)) {
    interrupted_tile_manifest <- readRDS(interrupted_tile_manifest_path)
    expected_resume_tiles <- interrupted_tile_manifest$expected_tile_files
    resume_interrupted_imputation <- length(expected_resume_tiles) > 0 &&
      any(!file.exists(expected_resume_tiles))
  }
  effective_model_reuse <- isTRUE(model_exists_for_reuse) ||
    !isTRUE(run_stage_model_build) ||
    resume_interrupted_imputation
  if (resume_interrupted_imputation && !isTRUE(model_exists_for_reuse)) {
    message(glue::glue(
      "Interrupted imputation detected for zone {zone_input}; preserving its existing model and X/Y tables while missing tiles are resumed."
    ))
  }

  model_artifact_mode <- tm_validate_model_artifact_policy(
    reuse_model = effective_model_reuse,
    model_path = model_path,
    x_table_path_model = xtable_path_model,
    y_table_path_model = ytable_path_model,
    active_project_dir = project_dir,
    allow_model_artifact_overwrite = allow_model_artifact_overwrite
  )
  reuse_existing_model <- model_artifact_mode %in% c(
    "reuse_existing_tables",
    "reuse_prepare_tables"
  )
  if (identical(model_artifact_mode, "reuse_prepare_tables") &&
      !isTRUE(run_stage_model_build)) {
    stop(glue::glue(
      "The reused model exists, but project-local X/Y tables are missing for zone {zone_input}. Set run_stage_model_build <- TRUE to prepare the tables without rebuilding or modifying the reused model."
    ))
  }
  prepare_model_artifacts_enabled <- isTRUE(run_stage_model_build) &&
    model_artifact_mode %in% c("build", "reuse_prepare_tables")
  build_model_skip_reason <- if (!isTRUE(run_stage_model_build)) {
    "run_stage_model_build is FALSE."
  } else if (identical(model_artifact_mode, "reuse_existing_tables")) {
    glue::glue(
      "Reusing model from {model_path} and preserving existing project-local X/Y tables; skipping model preparation stage."
    )
  } else {
    "Model preparation not required."
  }

  run_timed_step(
    zone_input,
    "Prepare model X/Y tables and model",
    prepare_model_artifacts_enabled,
    build_model_skip_reason,
    {
      if (reuse_existing_model) {
        message(paste0(
          "Preparing project-local X/Y tables for reused model in zone: ",
          zone_input
        ))
      } else {
        message(paste0("Building imputation model for zone: ", zone_input))
      }
      source(buildImputation_script)
    }
  )
  
  run_timed_step(
    zone_input,
    "Run imputation",
    isTRUE(run_stage_imputation),
    "run_stage_imputation is FALSE.",
    {
      # SOURCE script 02 to run the imputation model for each zone
      message(paste0("Applying imputation model for zone: ", zone_input))
      source(runImputation_script)
    }
  )

  run_timed_step(
    zone_input,
    "Assemble imputation rasters",
    isTRUE(run_stage_imputation) && isTRUE(run_stage_assemble_imputation),
    "run_stage_imputation or run_stage_assemble_imputation is FALSE.",
    {
      # SOURCE script 03 to assemble the imputation outputs tiles into a single raster
      message(paste0("Assembling imputation tiles into final imputation raster for zone: ", zone_input))
      source(assembleImputation_script)
    }
  )

  #############################################################################
  message(paste0("Imputation complete for zone: ", zone_input, ". Moving to evaluation..."))
  print(Sys.time() - ptm_zone_imp)
  message("---------------------------------------------------------------------------")
  
  ############################################################## 
  # Run evaluation for zone
  ##############################################################
  
  ptm_zone_eval <- Sys.time()
  
  run_timed_step(
    zone_input,
    "Evaluation - TargetLayerComparison",
    isTRUE(run_stage_evaluation) && "TargetLayerComparison" %in% evaluation_type_list,
    "run_stage_evaluation is FALSE or TargetLayerComparison not enabled.",
    {
      message("Performing target layer comparison")
      source(targetLayerComparison_script)
    }
  )

  run_timed_step(
    zone_input,
    "Evaluation - OOB_manual",
    isTRUE(run_stage_evaluation) && "OOB_manual" %in% evaluation_type_list,
    "run_stage_evaluation is FALSE or OOB_manual not enabled.",
    {
      message("Performing manual OOB evaluation")
      source(OOBEvaluation_script)
    }
  )

  run_timed_step(
    zone_input,
    "Evaluation - CV",
    isTRUE(run_stage_evaluation) && "CV" %in% evaluation_type_list,
    "run_stage_evaluation is FALSE or CV not enabled.",
    {
      message("Performing cross-validation")
      source(CV_script)
    }
  )
  
  run_timed_step(
    zone_input,
    "Generate evaluation reports",
    isTRUE(run_stage_report_generation),
    "run_stage_report_generation is FALSE.",
    {
      message("Generating evaluation reports...")
      if (length(report_type_list) == 0) {
        message("No report types enabled after runner filters. Skipping report generation loop.")
      }

      # For each evaluation type specified
      for (i in seq_along(report_type_list)) {
        eval_type_in <- report_type_list[i]

        message(glue::glue("Generating evaluation report for {eval_type_in}"))
        source(reportGenerator_script)
        eval_figs_list <- list() # re-initialize list for next loop
      }
    }
  )

  
  
  message(paste0("Evaluation complete for zone: ", zone_input))
  
  #############################################################
  # Assemble attribute layers
  #############################################################
  
  run_timed_step(
    zone_input,
    "Assemble attribute layers",
    isTRUE(run_stage_assemble_attribute),
    "run_stage_assemble_attribute is FALSE.",
    {
      message("Assembling attribute layers...")
      source(assembleAttribute_script)
    }
  )

  append_timing_row(
    zone_id = zone_input,
    step_name = "Zone total",
    status = "completed",
    start_time = ptm_zone_imp,
    end_time = Sys.time(),
    notes = NA_character_
  )
  
  
  #############################################################
  message("---------------------------------------------------------------------------")
  message("Processing complete for zone ", zone_input)
  print(Sys.time() - ptm_zone_eval)
  message("Total time for zone ", zone_input, ":")
  print(Sys.time() - ptm_zone_imp)
  message("===========================================================================")
  message("===========================================================================")
  
  
  # Remove all variables except the ones in the list (described below)
  rm(list=setdiff(ls(), c("year_input",
                          "zones_list",
                          "eval_type_list",
                          "configured_eval_type_list",
                          "allowed_eval_type_flags",
                          "evaluation_type_list",
                          "allowed_report_type_flags",
                          "report_type_list",
                          "runner_script_paths",
                          "restore_runner_script_paths",
                          "tm_restore_legacy_xtable_path_source",
                          "config_script",
                          "projectInput_script",
                          "zoneInput_script",
                          "buildImputation_script",
                          "runImputation_script",
                          "assembleImputation_script",
                          "targetLayerComparison_script",
                          "OOBEvaluation_script",
                          "CV_script",
                          "reportGenerator_script",
                          "assembleAttribute_script",
                          "project_name",
                          "override_zonal_params",
                          "ptm_start",
                          "pipeline_error",
                          "run_stage_setup_project_env",
                          "run_stage_setup_zonal_env",
                          "run_stage_model_build",
                          "run_stage_imputation",
                          "run_stage_assemble_imputation",
                          "run_stage_evaluation",
                          "run_stage_report_generation",
                          "run_stage_assemble_attribute",
                          "run_eval_target_layer_comparison",
                          "run_eval_oob_manual",
                          "run_eval_cv",
                          "run_report_cv",
                          "run_report_target_layer_comparison",
                          "run_report_oob_manual",
                          "run_report_model_eval",
                          "export_eval_report_stats",
                          "run_timestamp",
                          "timing_log",
                          "timing_output_dir",
                          "timing_report_path",
                          "append_timing_row",
                          "run_timed_step",
                          "write_timing_report")))
  gc()
  
} # end of loop over zone


# Code block to catch warnings, although removing files from tmp almost always causes warning messages.
message("~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~")
message("Warning messages (if any:)")
scriptWarnings <- warnings()
if (is.null(scriptWarnings) == TRUE){
  message("There were no warning messages during script execution.")
} else {
  scriptWarnings
}

message("~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~\n")
message("!==================================================================!")
message("!    Imputation and Evaluation complete, script run successfully!      !")
message("!==================================================================!")

print(Sys.time() - ptm_start)

}, error = function(e) {
  pipeline_error <<- e
  message("!==================================================================!")
  message("!    Imputation pipeline stopped due to an error. See details below. !")
  message("!==================================================================!")
  message(conditionMessage(e))
})

timing_report_error <- tryCatch(
  {
    write_timing_report()
    NULL
  },
  error = function(e) {
    message(glue::glue("Unable to write the timing report: {conditionMessage(e)}"))
    e
  }
)

if (!is.null(pipeline_error)) {
  message("Elapsed time before failure:")
  print(Sys.time() - ptm_start)
  stop(pipeline_error)
}

if (!is.null(timing_report_error)) {
  stop(timing_report_error)
}
