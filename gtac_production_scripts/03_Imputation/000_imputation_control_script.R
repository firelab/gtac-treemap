# Clear workspace
rm(list = ls())
gc()


#################################################################
# Control script INPUTS
#################################################################

# Initialize projects (years) and zones
year_input <- 2023

# manually list zones
# zones_list <- c(seq(from = 1, to = 10, by = 1), # all CONUS zones, skipping zone 11
#                seq(from = 12, to = 66, by = 1),
#                98, 99)

zones_list <- c(34)

# # Which models differ in how unchanged px are treated between 2022 and 2023?
# rds_path <- "C:/Users/lleatherman/Desktop/zones_with_differing_models_2022_2023.rds"

# df <- readr::read_rds(rds_path)
# # remove zones that were previously ran in 2023 production
# zones_to_omit <- c(seq(1,8), 58)
# zones_list <- df
# zones_list <- zones_list[!zones_list %in% zones_to_omit]
# message(glue::glue("Zones to run: {paste(zones_list, collapse = ', ')}"))

### Additional code for sub-setting zones list (for production)
## Filter out certain run zones (unordered list)
# zones_prev_ran <- c(1) # manually type zones previously ran
# zones_list <- zones_list[-c(which(zones_list %in% zones_prev_ran))] # for sequential, zones_list[-c(zones_prev_ran)] works

## Filter out zones before a certain zone (ordered)
# zones_run_from <- 36 # RUN AFTER THIS ZONE (exclusive)
# zones_list <- zones_list[-c(which(zones_list %in% c(1:zones_run_from)))]

# Types of evaluation to run and prepare reports for 
# Options: "model_eval", "TargetLayerComparison", "OOB_manual", "CV"
eval_type_list <- c("TargetLayerComparison", "CV")

# Export evaluation report stats (parameters, metrics, and accuracies) 
exportEvalReportStats <- TRUE # TRUE or FALSE

# SKIP MODEL BUILDING - if using an existing model version and just want to run imputation and/or evaluation
skip_ModelBuild <- TRUE # TRUE or FALSE; if TRUE, will skip the model building step and will use an existing model version specified in `model_version` variable in `00a_project_inputs_for_imp.R`

# RUN EVAL ONLY (skips imputation -- assumes already done)
skip_Imputation <- FALSE

# RUN EVAL REPORT GENERATION ONLY (skips evaluation script -- assumes eval RDS is already saved in zone folder)
skip_Evaluation <- FALSE

# Skip report generation
skip_ReportGen <- FALSE

# Skip additional layer assembly - optional
skip_Assembly <- FALSE


# Script inputs - changed less frequently 
########################################################

# Initialize paths to scripts
this_dir <- this.path::this.dir()
this_proj <- this.path::this.proj()

# Imputation scripts
project_inputScript <- glue::glue("{this_dir}/00a_project_inputs_for_imp.R")
zone_inputScript <- glue::glue("{this_dir}/00b_zonal_inputs_for_imp.R")
buildImputation_script <-  glue::glue("{this_dir}/01_build_imputation.R")
runImputation_script <- glue::glue("{this_dir}/02_run_imputation.R")
assembleImputation_script <- glue::glue("{this_dir}/03_assemble_imputation_rasters.R")

# Evaluation scripts
targetLayerComparison_script <- glue::glue("{this_proj}/gtac_production_scripts/04_Evaluation_zonal/01_target_layer_comparison.R")
OOBEvaluation_script <- glue::glue("{this_proj}/gtac_production_scripts/04_Evaluation_zonal/02_oob_evaluation.R")
CV_script <- glue::glue("{this_proj}/gtac_production_scripts/04_Evaluation_zonal/03_cross_validation.R")

reportGenerator_script <- glue::glue("{this_proj}/gtac_production_scripts/04_Evaluation_zonal/04a_run_zonal_report_modularPlotting.R")

# Attribute layer assembly script
assembleAttribute_script <- glue::glue("{this_proj}/gtac_production_scripts/04_Evaluation_zonal/05_assemble_attribute_layers.R")


################################################################
# END USER INPUTS
################################################################

# Make sure required packages are installed
#################################################################

# packages required
list.of.packages <- c("glue", "this.path", "rprojroot", "terra", "tidyverse", 
                      "magrittr", "tictoc", "caret", "randomForest", 
                      "Metrics", "foreach", "doParallel", "yaImpute",
                      "docstring","stringr", "stringi", "devtools",
                      "philentropy", "skimr", "foreign","doSNOW")

# #check for packages and install if needed
new.packages <- tryCatch(
  
  # try to get list of packages installed
  {suppressWarnings(list.of.packages[!(list.of.packages %in% installed.packages()[,"Package"])]) }, 
  
  error= function(cond) {
    message("Can't access list of packages")
    message("Here's the original error message:")
    message(conditionMessage(cond))
    
    # return value in case of error:
    NA
  }
  
)

if(length(new.packages) > 0) install.packages(new.packages)

# remove unused objects
rm(list.of.packages, new.packages)

##############################################################################
# Do the work
##############################################################################

ptm_start <- Sys.time() # Processing time: Start

message(paste0("Running imputation preparation for year: ", year_input))

# PASS variables to `00a_project_inputs_for_imp.R` to SET project directory for each year
source(project_inputScript) # calls TreeMap Library and installs any necessary packages

# LOOP by zones 
for (zone_input in zones_list){
  
  #zone_input <- zones_list[1] # for testing
  
  message(glue::glue("current zone: {zone_input}"))
  
  ptm_zone_imp <- Sys.time()
  
  # load project inputs RDS
  load(glue::glue('{this.path::this.dir()}/params/{project_name}_imputation_inputs.RDS'))
  
  # PASS variables to `00b_zone_inputs_imp.R` to SET variables by zone
  source(zone_inputScript)

  if(skip_ModelBuild == FALSE) {
    # SOURCE script 01 to build the imputation model for each zone
    message(paste0("Building imputation model for zone: ", zone_input))
    source(buildImputation_script)
  } else {
    message("---------------------------------------------------------------------------")
    message("Skipping model building as `skip_ModelBuild` was set to TRUE. Moving to imputation...")
  }
  
  if (skip_Imputation == FALSE){
    
    # SOURCE script 02 to run the imputation model for each zone
    message(paste0("Applying imputation model for zone: ", zone_input))
    source(runImputation_script)
    
    # SOURCE script 03 to assemble the imputation outputs tiles into a single raster
    message(paste0("Assembling imputation tiles into final imputation raster for zone: ", zone_input))
    source(assembleImputation_script)
    
    #############################################################################
    message(paste0("Imputation complete for zone: ", zone_input, ". Moving to evaluation..."))
    print(Sys.time() - ptm_zone_imp)
    message("---------------------------------------------------------------------------")
  } else {
    message("---------------------------------------------------------------------------")
    message("Skipping imputation as `skip_Imputation` was set to TRUE. Moving to evaluation...")
  }
  
  ############################################################## 
  # Run evaluation for zone
  ##############################################################
  
  ptm_zone_eval <- Sys.time()
  
  if (skip_Evaluation == FALSE){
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
    message("Skipping evaluation as `skip_Evaluation` was set to TRUE. Moving to report generation...")
  }
  
  if (skip_ReportGen == FALSE) {
    # SOURCE eval report generator
    message("Generating evaluation reports...")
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
    message("Skipping evaluation report generation as `skip_ReportGen` was set to TRUE.")
  }

  
  
  message(paste0("Evaluation complete for zone: ", zone_input))
  
  #############################################################
  # Assemble attribute layers
  #############################################################
  
  if (skip_Assembly == FALSE){
    message("Assembling attribute layers...")
    source(assembleAttribute_script)
  } else {
    message("---------------------------------------------------------------------------")
    message("Skipping layer assembly as `skip_Assembly` was set to TRUE.")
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
                          "this_dir",
                          "this_proj",
                          "project_inputScript",
                          "zone_inputScript",
                          "buildImputation_script",
                          "runImputation_script",
                          "assembleImputation_script",
                          "eval_inputScript",
                          "targetLayerComparison_script",
                          "OOBEvaluation_script",
                          "reportGenerator_script",
                          "project_name",
                          "ptm_start")))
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