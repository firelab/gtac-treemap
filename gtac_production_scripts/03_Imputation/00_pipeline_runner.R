# Clear workspace
rm(list = ls())
gc()

# User inputs
# =======================================================

# Runner stage controls (preferred location)
# ------------------------------------------
# These toggles standardize orchestration control in the pipeline runner.
run_stage_setup_project_env <- TRUE
run_stage_setup_zonal_env <- TRUE
run_stage_model_build <- TRUE
run_stage_imputation <- TRUE
run_stage_assemble_imputation <- TRUE
run_stage_evaluation <- TRUE
run_stage_report_generation <- TRUE
run_stage_assemble_attribute <- TRUE

# Optional evaluation sub-stage toggles.
run_eval_target_layer_comparison <- TRUE
run_eval_cv <- TRUE
run_eval_oob_manual <- TRUE

#=======================================================================

# Script inputs
#------------------------------------------------------------------

# Imputation scripts
config_script <- "gtac_production_scripts/03_Imputation/00_config.R"
projectInput_script <- "gtac_production_scripts/03_Imputation/01_setup_project_env.R"
zoneInput_script <- "gtac_production_scripts/03_Imputation/02_setup_zonal_env.R"
buildImputation_script <- "gtac_production_scripts/03_Imputation/03_build_imputation.R"
runImputation_script <- "gtac_production_scripts/03_Imputation/04_run_imputation.R"
assembleImputation_script <- "gtac_production_scripts/03_Imputation/05_assemble_imputation_rasters.R"
buildRasterAttr_script <- "gtac_production_scripts/03_Imputation/06_build_imputation_raster_attribute_tables.R"

# Evaluation scripts
targetLayerComparison_script <- "gtac_production_scripts/04_Evaluation_zonal/01_target_layer_comparison.R"
OOBEvaluation_script <- "gtac_production_scripts/04_Evaluation_zonal/02_oob_evaluation.R"
CV_script <- "gtac_production_scripts/04_Evaluation_zonal/03_cross_validation.R"
reportGenerator_script <- "gtac_production_scripts/04_Evaluation_zonal/04a_run_zonal_report_modularPlotting.R"

# Attribute layer assembly script
assembleAttribute_script <- "gtac_production_scripts/04_Evaluation_zonal/05_assemble_attribute_layers.R"

runner_script_paths <- list(
  config_script = config_script,
  projectInput_script = projectInput_script,
  zoneInput_script = zoneInput_script,
  buildImputation_script = buildImputation_script,
  runImputation_script = runImputation_script,
  assembleImputation_script = assembleImputation_script,
  buildRasterAttr_script = buildRasterAttr_script,
  targetLayerComparison_script = targetLayerComparison_script,
  OOBEvaluation_script = OOBEvaluation_script,
  CV_script = CV_script,
  reportGenerator_script = reportGenerator_script,
  assembleAttribute_script = assembleAttribute_script
)

restore_runner_script_paths <- function() {
  list2env(runner_script_paths, envir = .GlobalEnv)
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

# Apply optional evaluation sub-stage filtering.
allowed_eval_type_flags <- c(
  TargetLayerComparison = isTRUE(run_eval_target_layer_comparison),
  OOB_manual = isTRUE(run_eval_oob_manual),
  CV = isTRUE(run_eval_cv)
)
eval_type_list <- intersect(eval_type_list, names(allowed_eval_type_flags)[allowed_eval_type_flags])

message("Effective runner stage controls:")
message(glue::glue("  setup_project_env: {run_stage_setup_project_env}"))
message(glue::glue("  setup_zonal_env: {run_stage_setup_zonal_env}"))
message(glue::glue("  model_build: {run_stage_model_build}"))
message(glue::glue("  imputation: {run_stage_imputation}"))
message(glue::glue("  assemble_imputation: {run_stage_assemble_imputation}"))
message(glue::glue("  evaluation: {run_stage_evaluation}"))
message(glue::glue("  report_generation: {run_stage_report_generation}"))
message(glue::glue("  assemble_attribute: {run_stage_assemble_attribute}"))
message(glue::glue("  eval_type_list after runner filters: {paste(eval_type_list, collapse = ', ')}"))

##############################################################################
# Do the work
##############################################################################

ptm_start <- Sys.time() # Processing time: Start

message(paste0("Running imputation preparation for year: ", year_input))

# PASS variables to `01_setup_project_env.R` to SET project directory for each year
if (isTRUE(run_stage_setup_project_env)) {
  source(projectInput_script) # calls TreeMap Library and installs any necessary packages
} else {
  stop("run_stage_setup_project_env must be TRUE for this runner. Project environment setup is required.")
}

# LOOP by zones 
for (zone_input in zones_list){
  
  #zone_input <- zones_list[1] # for testing
  
  message(glue::glue("current zone: {zone_input}"))
  
  ptm_zone_imp <- Sys.time()
  
  # load project inputs RDS
  load(glue::glue('gtac_production_scripts/03_Imputation/params/{project_name}_imputation_inputs.RDS'))
  restore_runner_script_paths()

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

  required_zone_objects <- c(
    'output_name',
    'model_path',
    'xtable_path_model',
    'target_dir',
    'raw_outputs_dir',
    'assembled_dir',
    'eval_dir',
    'tile_dir',
    'params_dir'
  )
  missing_zone_objects <- required_zone_objects[!vapply(required_zone_objects, exists, logical(1), inherits = TRUE)]
  if (length(missing_zone_objects) > 0) {
    stop(glue::glue('Missing required zonal object(s) for zone {zone_input}: {paste(missing_zone_objects, collapse = ", ")}'))
  }

  if (!identical(output_name, expected_output_name)) {
    stop(glue::glue('Zonal output_name mismatch for zone {zone_input}. Expected {expected_output_name}, found {output_name}. Set override_zonal_params <- TRUE to rebuild.'))
  }

  if (isTRUE(run_stage_model_build)) {
    # SOURCE script 01 to build the imputation model for each zone
    message(paste0("Building imputation model for zone: ", zone_input))
    source(buildImputation_script)
  } else {
    message("---------------------------------------------------------------------------")
    message("Skipping model building as `run_stage_model_build` was set to FALSE. Moving to imputation...")
  }
  
  if (isTRUE(run_stage_imputation)) {
    
    # SOURCE script 02 to run the imputation model for each zone
    message(paste0("Applying imputation model for zone: ", zone_input))
    source(runImputation_script)
    
    # SOURCE script 03 to assemble the imputation outputs tiles into a single raster
    if (isTRUE(run_stage_assemble_imputation)) {
      message(paste0("Assembling imputation tiles into final imputation raster for zone: ", zone_input))
      source(assembleImputation_script)
    } else {
      message("---------------------------------------------------------------------------")
      message("Skipping raster assembly as `run_stage_assemble_imputation` was set to FALSE.")
    }
    
    #############################################################################
    message(paste0("Imputation complete for zone: ", zone_input, ". Moving to evaluation..."))
    print(Sys.time() - ptm_zone_imp)
    message("---------------------------------------------------------------------------")
  } else {
    message("---------------------------------------------------------------------------")
    message("Skipping imputation as `run_stage_imputation` was set to FALSE. Moving to evaluation...")
  }
  
  ############################################################## 
  # Run evaluation for zone
  ##############################################################
  
  ptm_zone_eval <- Sys.time()
  
  if (isTRUE(run_stage_evaluation)) {
    # SOURCE eval scripts: 
    
    # NOTE: OOB Model evaluation is done by default in the 01_build_imputation step.
    
    if("TargetLayerComparison" %in% eval_type_list) {
      # SOURCE target layer comparison
      message("Performing target layer comparison")
      source(targetLayerComparison_script)
    }
    
    if("OOB_manual" %in% eval_type_list) {  
      # SOURCE OOB evaluation
      message("Performing manual OOB evaluation")
      source(OOBEvaluation_script)
    }
    
    if("CV" %in% eval_type_list) {
      # SOURCE cross-validation
      message("Performing cross-validation")
      source(CV_script)
    }
  } else {
    message("---------------------------------------------------------------------------")
    message("Skipping evaluation as `run_stage_evaluation` was set to FALSE. Moving to report generation...")
  }
  
  if (isTRUE(run_stage_report_generation)) {
    # SOURCE eval report generator
    message("Generating evaluation reports...")
    if (length(eval_type_list) == 0) {
      message("No evaluation types enabled after runner filters. Skipping report generation loop.")
    }
    # SOURCE eval report generator
    # For each evaluation type specified
    for (i in seq_along(eval_type_list)) {
    
    # set eval type
      eval_type_in <- eval_type_list[i]
    
      message(glue::glue("Generating evaluation report for {eval_type_in}"))
      source(reportGenerator_script)
      eval_figs_list <- list() # re-initialize list for next loop
  }
  } else {
    message("---------------------------------------------------------------------------")
    message("Skipping evaluation report generation as `run_stage_report_generation` was set to FALSE.")
  }

  
  
  message(paste0("Evaluation complete for zone: ", zone_input))
  
  #############################################################
  # Assemble attribute layers
  #############################################################
  
  if (isTRUE(run_stage_assemble_attribute)) {
    message("Assembling attribute layers...")
    source(assembleAttribute_script)
  } else {
    message("---------------------------------------------------------------------------")
    message("Skipping layer assembly as `run_stage_assemble_attribute` was set to FALSE.")
  }
  
  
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
                          "runner_script_paths",
                          "restore_runner_script_paths",
                          "config_script",
                          "projectInput_script",
                          "zoneInput_script",
                          "buildImputation_script",
                          "runImputation_script",
                          "assembleImputation_script",
                          "buildRasterAttr_script",
                          "targetLayerComparison_script",
                          "OOBEvaluation_script",
                          "CV_script",
                          "reportGenerator_script",
                          "assembleAttribute_script",
                          "project_name",
                          "override_zonal_params",
                          "ptm_start",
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
                          "exportEvalReportStats")))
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