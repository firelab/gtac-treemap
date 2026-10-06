# Preflight checks for 00_pipeline_runner.R dry-run mode. The runner completes
# lightweight project/zonal environment setup before calling this function;
# this function does not run model, imputation, evaluation, or report work.

run_pipeline_preflight <- function() {
  preflight_errors <- character()
  preflight_warnings <- character()
  checked_paths <- character()

  add_error <- function(message) {
    preflight_errors <<- c(preflight_errors, as.character(message))
  }

  add_warning <- function(message) {
    preflight_warnings <<- c(preflight_warnings, as.character(message))
  }

  check_path <- function(path, label, type = c("either", "file", "dir"), required = TRUE) {
    type <- match.arg(type)
    path <- if (length(path) == 0) NA_character_ else as.character(path)[1]
    checked_paths <<- c(checked_paths, path)

    valid_value <- length(path) == 1 && !is.na(path) && nzchar(path)
    exists_ok <- valid_value && file.exists(path)
    type_ok <- exists_ok && (
      type == "either" ||
        (type == "file" && !dir.exists(path)) ||
        (type == "dir" && dir.exists(path))
    )

    if (isTRUE(required) && !type_ok) {
      add_error(glue::glue("{label} is missing or has the wrong type: {path}"))
    }

    invisible(type_ok)
  }

  check_columns <- function(path, required_columns, label) {
    if (!file.exists(path) || dir.exists(path)) {
      return(invisible(FALSE))
    }

    columns <- tryCatch(
      names(utils::read.csv(path, nrows = 0, check.names = FALSE)),
      error = function(e) {
        add_error(glue::glue("Could not read {label} header at {path}: {conditionMessage(e)}"))
        character()
      }
    )
    missing_columns <- setdiff(required_columns, columns)
    if (length(missing_columns) > 0) {
      add_error(glue::glue(
        "{label} is missing required column(s): {paste(missing_columns, collapse = ', ')}"
      ))
      return(invisible(FALSE))
    }

    invisible(TRUE)
  }

  env_value <- function(env, name, required = TRUE) {
    if (!exists(name, envir = env, inherits = FALSE)) {
      if (required) {
        add_error(glue::glue("Saved parameter environment is missing required object: {name}"))
      }
      return(NULL)
    }
    get(name, envir = env, inherits = FALSE)
  }

  message("===========================================================")
  message("TreeMap pipeline DRY RUN: validating plan without computation")
  message("===========================================================")

  flag_names <- c(
    "dry_run",
    "run_stage_setup_project_env",
    "run_stage_setup_zonal_env",
    "run_stage_model_build",
    "run_stage_imputation",
    "run_stage_assemble_imputation",
    "run_stage_evaluation",
    "run_stage_report_generation",
    "run_stage_assemble_attribute",
    "run_eval_target_layer_comparison",
    "run_eval_cv",
    "run_eval_oob_manual",
    "run_report_cv",
    "run_report_target_layer_comparison",
    "run_report_oob_manual",
    "run_report_model_eval"
  )
  for (flag_name in flag_names) {
    flag_value <- get0(flag_name, envir = .GlobalEnv, inherits = FALSE)
    if (!is.logical(flag_value) || length(flag_value) != 1 || is.na(flag_value)) {
      add_error(glue::glue("{flag_name} must be one non-missing logical value."))
    }
  }

  if (!is.numeric(zones_list) || length(zones_list) == 0 || anyNA(zones_list) ||
      any(zones_list != as.integer(zones_list)) || anyDuplicated(zones_list)) {
    add_error("zones_list must contain one or more unique, non-missing integer zone numbers.")
  }
  if (11 %in% zones_list) {
    add_error("Zone 11 is not a valid TreeMap processing zone.")
  }
  if (!is.numeric(ncores) || length(ncores) != 1 || is.na(ncores) || ncores < 1) {
    add_error("ncores must be one numeric value greater than or equal to 1.")
  } else {
    detected_cores <- parallel::detectCores(logical = TRUE)
    if (!is.na(detected_cores) && ncores > detected_cores) {
      add_warning(glue::glue("ncores ({ncores}) exceeds detected logical cores ({detected_cores})."))
    }
  }

  valid_eval_types <- c("TargetLayerComparison", "OOB_manual", "CV", "model_eval")
  unknown_eval_types <- setdiff(configured_eval_type_list, valid_eval_types)
  if (length(unknown_eval_types) > 0) {
    add_error(glue::glue(
      "eval_type_list contains unsupported value(s): {paste(unknown_eval_types, collapse = ', ')}"
    ))
  }
  if (isTRUE(run_stage_assemble_imputation) && !isTRUE(run_stage_imputation)) {
    add_warning("Raster assembly is enabled but imputation is disabled; the runner will skip assembly.")
  }
  if (isTRUE(run_stage_report_generation) && length(report_type_list) == 0) {
    add_warning("Report generation is enabled, but no report types remain after runner filtering.")
  }
  if (isTRUE(run_report_model_eval) && !"model_eval" %in% configured_eval_type_list) {
    add_warning("run_report_model_eval is TRUE, but model_eval is absent from eval_type_list and will not run.")
  }

  script_paths <- unlist(runner_script_paths, use.names = TRUE)
  for (script_name in names(script_paths)) {
    script_path <- script_paths[[script_name]]
    if (check_path(script_path, script_name, type = "file")) {
      tryCatch(
        parse(file = script_path, keep.source = FALSE),
        error = function(e) add_error(glue::glue(
          "R syntax check failed for {script_name} ({script_path}): {conditionMessage(e)}"
        ))
      )
    }
  }

  report_template_path <- file.path(dirname(reportGenerator_script), "04b_zonal_eval_report_generator_modularPlotting.Rmd")
  check_path(report_template_path, "Zonal report R Markdown template", type = "file")

  library_script <- "production/00_Library/treeMapLib.R"
  if (check_path(library_script, "TreeMap library", type = "file")) {
    library_expressions <- tryCatch(parse(file = library_script), error = function(e) NULL)
    package_names <- character()
    if (!is.null(library_expressions)) {
      for (expression in library_expressions) {
        if (is.call(expression) && identical(expression[[1]], as.name("<-")) &&
            identical(expression[[2]], as.name("list_of_packages"))) {
          package_names <- eval(expression[[3]], envir = baseenv())
          break
        }
      }
    }
    if (isTRUE(run_stage_report_generation)) {
      package_names <- unique(c(package_names, "flextable"))
    }
    missing_packages <- package_names[!vapply(package_names, requireNamespace, logical(1), quietly = TRUE)]
    if (length(missing_packages) > 0) {
      add_error(glue::glue(
        "Required R package(s) are not installed: {paste(missing_packages, collapse = ', ')}"
      ))
    }
  }

  if (getRversion() < "4.6.0") {
    add_error(glue::glue("TreeMap requires R >= 4.6.0; current version is {getRversion()}."))
  }

  project_env_path <- file.path(
    "production",
    "03_Imputation",
    "params",
    glue::glue("{project_name}_imputation_inputs.RDS")
  )
  project_env <- new.env(parent = baseenv())
  if (check_path(project_env_path, "Saved project parameter environment", type = "file")) {
    tryCatch(
      load(project_env_path, envir = project_env),
      error = function(e) add_error(glue::glue(
        "Could not load saved project parameter environment {project_env_path}: {conditionMessage(e)}"
      ))
    )
  }

  project_required_objects <- c(
    "project_dir", "raw_outputs_dir", "assembled_dir", "eval_dir", "target_dir",
    "xtable_dir", "coords_path", "rat_path", "zone_metadata_rds_path",
    "lf_zones_path_CONUS", "lf_zones_path_AK", "lf_zones_path_HI"
  )
  for (object_name in project_required_objects) {
    env_value(project_env, object_name)
  }

  project_inputs <- list(
    xtable_dir = env_value(project_env, "xtable_dir", required = FALSE),
    coords_path = env_value(project_env, "coords_path", required = FALSE),
    rat_path = env_value(project_env, "rat_path", required = FALSE),
    zone_metadata_rds_path = env_value(project_env, "zone_metadata_rds_path", required = FALSE),
    target_dir = env_value(project_env, "target_dir", required = FALSE)
  )
  project_input_types <- c("dir", "file", "file", "file", "dir")
  for (i in seq_along(project_inputs)) {
    check_path(project_inputs[[i]], names(project_inputs)[i], type = project_input_types[i])
  }

  coords_path <- env_value(project_env, "coords_path", required = FALSE)
  if (!is.null(coords_path)) {
    check_columns(coords_path, c("PLT_CN", "ACTUAL_LON", "ACTUAL_LAT"), "Coordinate table")
  }

  for (zone_input_preflight in zones_list) {
    cur_zone_zero <- if (zone_input_preflight < 10) {
      glue::glue("z0{zone_input_preflight}")
    } else {
      glue::glue("z{zone_input_preflight}")
    }
    expected_output_name <- glue::glue("{cur_zone_zero}_{output_name}")
    project_raw_outputs <- env_value(project_env, "raw_outputs_dir", required = FALSE)
    if (is.null(project_raw_outputs)) {
      next
    }
    zonal_env_path <- file.path(
      project_raw_outputs,
      cur_zone_zero,
      "params",
      glue::glue("{expected_output_name}_env.RDS")
    )
    zone_env <- new.env(parent = baseenv())

    message(glue::glue("Checking zone {zone_input_preflight} using {zonal_env_path}"))
    if (!check_path(zonal_env_path, glue::glue("Zone {zone_input_preflight} parameter environment"), type = "file")) {
      next
    }
    tryCatch(
      load(zonal_env_path, envir = zone_env),
      error = function(e) add_error(glue::glue(
        "Could not load zone {zone_input_preflight} parameter environment: {conditionMessage(e)}"
      ))
    )

    if (!exists("xtable_path_source", envir = zone_env, inherits = FALSE) &&
        exists("xtable_path", envir = zone_env, inherits = FALSE)) {
      assign("xtable_path_source", get("xtable_path", envir = zone_env), envir = zone_env)
    }

    required_zone_objects <- c(
      "output_name", "zone_num", "cur_zone_zero", "project_dir", "model_path",
      "model_exists_for_reuse", "allow_model_artifact_overwrite", "xtable_path_source",
      "xtable_path_model", "ytable_path_model", "evt_gp_remap_table_path", "target_dir",
      "raw_outputs_dir", "assembled_dir", "eval_dir", "tile_dir", "params_dir",
      "rat_path", "zones_path", "zone_output_crs"
    )
    for (object_name in required_zone_objects) {
      env_value(zone_env, object_name)
    }

    zonal_output_name <- env_value(zone_env, "output_name", required = FALSE)
    if (!is.null(zonal_output_name) && !identical(as.character(zonal_output_name), as.character(expected_output_name))) {
      add_error(glue::glue(
        "Zone {zone_input_preflight} output_name mismatch: expected {expected_output_name}, found {zonal_output_name}."
      ))
    }

    source_xtable <- env_value(zone_env, "xtable_path_source", required = FALSE)
    model_path_preflight <- env_value(zone_env, "model_path", required = FALSE)
    model_xtable <- env_value(zone_env, "xtable_path_model", required = FALSE)
    model_ytable <- env_value(zone_env, "ytable_path_model", required = FALSE)
    remap_path <- env_value(zone_env, "evt_gp_remap_table_path", required = FALSE)
    target_dir_preflight <- env_value(zone_env, "target_dir", required = FALSE)
    rat_path_preflight <- env_value(zone_env, "rat_path", required = FALSE)
    assembled_dir_preflight <- env_value(zone_env, "assembled_dir", required = FALSE)
    tile_dir_preflight <- env_value(zone_env, "tile_dir", required = FALSE)
    params_dir_preflight <- env_value(zone_env, "params_dir", required = FALSE)
    zones_path_preflight <- env_value(zone_env, "zones_path", required = FALSE)

    model_tables_planned <- isTRUE(run_stage_model_build)
    imputation_planned <- isTRUE(run_stage_imputation)
    assembly_planned <- imputation_planned && isTRUE(run_stage_assemble_imputation)

    if (isTRUE(run_stage_model_build)) {
      if (!is.null(source_xtable)) {
        check_path(source_xtable, glue::glue("Zone {zone_input_preflight} source X table"), type = "file")
        check_columns(
          source_xtable,
          c("PLT_CN", "TM_ID", "SLOPE", "ASPECT", "ELEV", "EVT_GP"),
          glue::glue("Zone {zone_input_preflight} source X table")
        )
      }
      if (!is.null(remap_path)) {
        check_path(remap_path, glue::glue("Zone {zone_input_preflight} EVT remap table"), type = "file")
        check_columns(remap_path, c("EVT_GP", "EVT_GP_remap"), "EVT remap table")
      }
      reuse_model <- env_value(zone_env, "model_exists_for_reuse", required = FALSE)
      if (isTRUE(reuse_model) && !is.null(model_path_preflight)) {
        check_path(model_path_preflight, glue::glue("Zone {zone_input_preflight} reused model"), type = "file")
      }
    }

    if (imputation_planned && !is.null(model_path_preflight)) {
      check_path(model_path_preflight, glue::glue("Zone {zone_input_preflight} imputation model"), type = "file")
    }
    if ((imputation_planned || assembly_planned || "TargetLayerComparison" %in% evaluation_type_list) &&
        !is.null(target_dir_preflight)) {
      if (check_path(target_dir_preflight, glue::glue("Zone {zone_input_preflight} target directory"), type = "dir")) {
        target_tifs <- list.files(target_dir_preflight, pattern = "\\.tif$", recursive = TRUE, full.names = TRUE)
        if (length(target_tifs) == 0) {
          add_error(glue::glue("Zone {zone_input_preflight} target directory contains no TIFF files."))
        }
      }
    }

    if (isTRUE(run_stage_assemble_imputation) && !imputation_planned && !is.null(tile_dir_preflight)) {
      if (check_path(tile_dir_preflight, glue::glue("Zone {zone_input_preflight} tile directory"), type = "dir")) {
        tile_files <- list.files(tile_dir_preflight, pattern = "\\.tif$", recursive = TRUE, full.names = TRUE)
        if (length(tile_files) == 0) {
          add_error(glue::glue("Zone {zone_input_preflight} has no existing imputation tiles to assemble."))
        }
      }
    }

    assembled_raster <- if (!is.null(assembled_dir_preflight) && !is.null(zonal_output_name)) {
      file.path(assembled_dir_preflight, "01_Imputation", glue::glue("{zonal_output_name}_Imputation.tif"))
    } else {
      NA_character_
    }
    needs_assembled_raster <- length(evaluation_type_list) > 0 ||
      isTRUE(run_stage_report_generation) || isTRUE(run_stage_assemble_attribute)
    if (needs_assembled_raster && !assembly_planned) {
      check_path(
        assembled_raster,
        glue::glue("Zone {zone_input_preflight} assembled imputation raster"),
        type = "file"
      )
    }

    needs_model_table <- length(evaluation_type_list) > 0 || isTRUE(run_stage_report_generation)
    if (needs_model_table && !model_tables_planned && !is.null(model_xtable)) {
      check_path(model_xtable, glue::glue("Zone {zone_input_preflight} model X table"), type = "file")
    }
    if ("CV" %in% c(evaluation_type_list, report_type_list) && !model_tables_planned && !is.null(model_ytable)) {
      check_path(model_ytable, glue::glue("Zone {zone_input_preflight} model Y table"), type = "file")
    }
    if ((length(evaluation_type_list) > 0 || isTRUE(run_stage_report_generation) ||
         isTRUE(run_stage_assemble_attribute)) && !is.null(rat_path_preflight)) {
      check_path(rat_path_preflight, glue::glue("Zone {zone_input_preflight} raster attribute table"), type = "file")
    }
    if ("OOB_manual" %in% evaluation_type_list &&
        !is.null(rat_path_preflight) && tolower(tools::file_ext(rat_path_preflight)) == "csv") {
      add_error(
        "OOB_manual currently calls terra::rast() for rat_path and cannot use the configured CSV RAT."
      )
    }

    if (isTRUE(run_stage_report_generation) && length(report_type_list) > 0) {
      if (!is.null(zones_path_preflight)) {
        check_path(zones_path_preflight, glue::glue("Zone {zone_input_preflight} zone vector"), type = "file")
      }
      params_table <- if (!is.null(params_dir_preflight) && !is.null(zonal_output_name)) {
        file.path(params_dir_preflight, glue::glue("{zonal_output_name}_paramsTable.csv"))
      } else {
        NA_character_
      }
      check_path(params_table, glue::glue("Zone {zone_input_preflight} parameter table"), type = "file")

      report_artifacts <- c(
        TargetLayerComparison = file.path(
          env_value(zone_env, "eval_dir", required = FALSE),
          "01_Target_Layer_Comparison",
          glue::glue("{zonal_output_name}_CMs_TargetLayerComparison.RDS")
        ),
        OOB_manual = file.path(
          env_value(zone_env, "eval_dir", required = FALSE),
          "02_OOB_Manual_Evaluation",
          glue::glue("{zonal_output_name}_CMs_OOB_manual.RDS")
        ),
        CV = file.path(
          env_value(zone_env, "eval_dir", required = FALSE),
          "03_Cross_Validation",
          glue::glue("{zonal_output_name}_CMs_CV.RDS")
        ),
        model_eval = file.path(
          env_value(zone_env, "raw_outputs_dir", required = FALSE),
          "model_eval",
          glue::glue("{zonal_output_name}_CMs_ResponseVariables.RDS")
        )
      )
      for (report_type in report_type_list) {
        produced_in_plan <- report_type %in% evaluation_type_list && isTRUE(run_stage_evaluation)
        if (report_type == "model_eval") {
          produced_in_plan <- model_tables_planned
        }
        check_path(
          report_artifacts[[report_type]],
          glue::glue("Zone {zone_input_preflight} {report_type} report input"),
          type = "file",
          required = !produced_in_plan
        )
      }
    }

    if (isTRUE(run_stage_assemble_attribute)) {
      add_error(
        "Attribute assembly cannot safely run from the pipeline: its standalone setup condition is currently inverted (standalone == 'N')."
      )
    }
  }

  checked_paths <- unique(checked_paths[!is.na(checked_paths) & nzchar(checked_paths)])
  if (length(preflight_warnings) > 0) {
    message("Dry-run warnings:")
    for (warning_message in unique(preflight_warnings)) {
      message("  - ", warning_message)
    }
  }

  if (length(preflight_errors) > 0) {
    message("Dry-run failures:")
    for (error_message in unique(preflight_errors)) {
      message("  - ", error_message)
    }
    stop(glue::glue(
      "Dry run failed with {length(unique(preflight_errors))} issue(s). No pipeline computation was performed."
    ), call. = FALSE)
  }

  message(glue::glue(
    "DRY RUN PASSED for {length(zones_list)} zone(s); checked {length(checked_paths)} unique path(s)."
  ))
  message("Project/zonal environments were prepared; no model, imputation, evaluation, report, or attribute computation was performed.")
  invisible(TRUE)
}
