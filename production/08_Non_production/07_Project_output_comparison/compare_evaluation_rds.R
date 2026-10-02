# compare_evaluation_rds.R
#
# Compare Target Layer Comparison and Cross Validation RDS outputs from two
# TreeMap projects. Files are paired by zone, evaluation type, and artifact
# type rather than by full filename, so project and run names may differ.
#
# Run from any working directory by sourcing this file. Results are written to
# a timestamped folder beside this script.

library(tidyverse)


###########################################################################
# Set inputs
###########################################################################

projects_dir <- "//afssxgtacnas104/TreeMap/03_Outputs/07_Projects/2023"

candidate_project <- "2023_Production_rerun_w2022model_newConfig_TEST"
baseline_project <- "2023_Production_rerun_final_zone_imputations"

candidate_project_dir <- file.path(projects_dir, candidate_project)
baseline_project_dir <- file.path(projects_dir, baseline_project)

# NULL compares all zones found in either project. To compare a subset, use
# c("z01") or c(1, 2, 3).
#zones <- NULL
zones <- c(1, 13, 35, 66)

# Cross-validation calculations can differ slightly because of floating-point
# behavior. Target Layer Comparison always requires exact numeric equality.
cross_validation_numeric_tolerance <- 1e-12

# Metadata identifies the model run but does not represent evaluation results.
ignored_metadata_fields <- c("run_name")

# Optional archived-table CV replay. Leave FALSE for the normal project-level
# comparison. Set TRUE to regenerate z01 with the historical X/Y tables and
# compare its raw confusion matrices directly with the baseline CV artifact.
run_archived_cv_replay <- FALSE

archived_cv_replay <- list(
  zone = "z01",
  environment_path = file.path(
    candidate_project_dir,
    "01_Raw_model_outputs/z01/params",
    "z01_2023_Production_rerun_w2022model_newConfig_TEST_env.RDS"
  ),
  x_table_path = paste0(
    "//afssxgtacnas104/TreeMap/03_Outputs/07_Projects/2022/",
    "2022_Production_RH_ReRun/2022_Production/01_Raw_model_outputs/",
    "z01/xytables/z01_2022_Production_Xdf_bin.csv"
  ),
  y_table_path = paste0(
    "//afssxgtacnas104/TreeMap/03_Outputs/07_Projects/2022/",
    "2022_Production_RH_ReRun/2022_Production/01_Raw_model_outputs/",
    "z01/xytables/z01_2022_Production_Ydf_bin.csv"
  ),
  baseline_cm_path = file.path(
    baseline_project_dir,
    "03_Evaluation/z01/03_Cross_Validation",
    paste0(
      "z01_2023_Production_rerun_w2022model_take2_optimized_",
      "CMs_CV.RDS"
    )
  ),
  output_name = "z01_archived_pre_overwrite_seed123_replay",
  use_per_fold_seeds = FALSE
)


###########################################################################
# Inventory evaluation RDS files
###########################################################################

format_zones <- function(zones) {
  if (is.null(zones)) {
    return(NULL)
  }

  zone_numbers <- zones %>%
    str_remove(regex("^z", ignore_case = TRUE)) %>%
    as.integer()

  if (anyNA(zone_numbers) || any(!between(zone_numbers, 1, 99))) {
    stop("zones must contain zone numbers or values formatted as zNN.")
  }

  zone_numbers %>%
    str_pad(width = 2, pad = "0") %>%
    str_c("z", .) %>%
    unique()
}

parse_evaluation_file <- function(path) {
  cm_pattern <- regex(
    "^(z[0-9]{2})_(.+)_CMs_(TargetLayerComparison|CV)\\.RDS$",
    ignore_case = TRUE
  )
  stats_pattern <- regex(
    "^(z[0-9]{2})_(.+)_(TargetLayerComparison|CV)_STATS\\.RDS$",
    ignore_case = TRUE
  )

  file_name <- basename(path)
  cm_parts <- str_match(file_name, cm_pattern)
  stats_parts <- str_match(file_name, stats_pattern)

  if (!is.na(cm_parts[1, 1])) {
    parts <- cm_parts
    artifact <- "CMs"
  } else if (!is.na(stats_parts[1, 1])) {
    parts <- stats_parts
    artifact <- "STATS"
  } else {
    return(NULL)
  }

  tibble(
    zone = str_to_lower(parts[1, 2]),
    eval_type = if_else(
      str_to_lower(parts[1, 4]) == "cv",
      "CV",
      "TargetLayerComparison"
    ),
    artifact = artifact,
    run_prefix = parts[1, 3],
    path = path
  )
}

inventory_evaluation_rds <- function(project_dir, selected_zones = NULL) {
  eval_dir <- file.path(project_dir, "03_Evaluation")

  if (!dir.exists(eval_dir)) {
    stop("Evaluation directory does not exist: ", eval_dir)
  }

  inventory <- list.files(
    eval_dir,
    pattern = "\\.RDS$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  ) %>%
    tibble(path = .) %>%
    mutate(normalized_path = str_replace_all(path, fixed("\\"), "/")) %>%
    filter(str_detect(
      normalized_path,
      regex(
        "/(01_Target_Layer_Comparison|03_Cross_Validation)/[^/]+\\.RDS$",
        ignore_case = TRUE
      )
    )) %>%
    pull(path) %>%
    map_dfr(parse_evaluation_file)

  if (!is.null(selected_zones)) {
    inventory <- inventory %>%
      filter(zone %in% selected_zones)
  }

  duplicate_keys <- inventory %>%
    count(zone, eval_type, artifact) %>%
    filter(n > 1) %>%
    unite("key", zone, eval_type, artifact, sep = "|") %>%
    pull(key)

  if (length(duplicate_keys) > 0) {
    stop(
      "Duplicate evaluation artifacts found in ", project_dir, ": ",
      str_c(duplicate_keys, collapse = ", "),
      ". Remove duplicates or narrow the inventory logic before comparing."
    )
  }

  inventory %>%
    arrange(zone, eval_type, artifact)
}


###########################################################################
# Standardize R objects for comparison
###########################################################################

comparison_key_columns <- function(x) {
  c(".row", "metric", "class", "Var", "variable", "dataset", "cv_id") %>%
    intersect(names(x))
}

simplify_scalar_list_column <- function(column) {
  is_scalar_atomic <- is.list(column) &&
    all(lengths(column) == 1L) &&
    every(column, is.atomic)

  if (is_scalar_atomic) {
    return(vctrs::vec_c(!!!column))
  }

  column
}

canonicalize_object <- function(x, ignored_fields = character()) {
  if (inherits(x, "table") || is.matrix(x)) {
    x <- x %>%
      as.data.frame.matrix(stringsAsFactors = FALSE) %>%
      rownames_to_column(var = ".row")
  }

  if (is.data.frame(x)) {
    x <- x %>%
      as_tibble() %>%
      mutate(
        across(where(is.factor), as.character),
        across(where(is.list), simplify_scalar_list_column)
      )

    key_columns <- comparison_key_columns(x)

    if (length(key_columns) > 0 && nrow(x) > 1) {
      x <- x %>%
        arrange(across(all_of(key_columns)))
    }

    return(x %>% select(all_of(key_columns), sort(setdiff(names(x), key_columns))))
  }

  if (is.list(x)) {
    if (is.null(names(x))) {
      return(map(x, canonicalize_object, ignored_fields = ignored_fields))
    }

    item_names <- names(x) %>%
      setdiff(ignored_fields) %>%
      sort()

    return(item_names %>%
      map(
        ~ canonicalize_object(x[[.x]], ignored_fields = ignored_fields)
      ) %>%
      set_names(item_names))
  }

  if (is.factor(x) || inherits(x, c("Date", "POSIXct", "POSIXlt"))) {
    return(as.character(x))
  }

  unname(x)
}

value_as_text <- function(value) {
  if (length(value) == 0) {
    return("<EMPTY>")
  }
  if (is.nan(value)) {
    return("<NaN>")
  }
  if (is.na(value)) {
    return("<NA>")
  }
  if (is.infinite(value)) {
    return(if_else(value > 0, "<Inf>", "<-Inf>"))
  }
  if (is.raw(value)) {
    return(value %>% format() %>% str_c(collapse = ""))
  }

  as.character(value)
}

make_leaf <- function(path, value, value_type = typeof(value)) {
  is_numeric_value <- is.numeric(value) || is.integer(value)
  numeric_value <- if (is_numeric_value) as.numeric(value) else NA_real_

  tibble(
    object_path = path,
    value_type = value_type,
    value = value_as_text(value),
    numeric_value = numeric_value,
    is_numeric = is_numeric_value
  )
}

flatten_object <- function(x, path = "root") {
  if (is.data.frame(x)) {
    if (nrow(x) == 0 || ncol(x) == 0) {
      return(make_leaf(
        str_c(path, "<EMPTY_DATA_FRAME>"),
        str_c(dim(x), collapse = "x"),
        "data.frame"
      ))
    }

    return(seq_len(nrow(x)) %>%
      map_dfr(function(row_number) {
        names(x) %>%
          map_dfr(function(column_name) {
            flatten_object(
              x[[column_name]][row_number],
              str_glue("{path}[{row_number}]${column_name}")
            )
          })
      }))
  }

  if (is.list(x)) {
    if (length(x) == 0) {
      return(make_leaf(str_c(path, "<EMPTY_LIST>"), "<EMPTY>", "list"))
    }

    item_names <- if (is.null(names(x))) {
      str_glue("[[{seq_along(x)}]]")
    } else {
      str_c("$", names(x))
    }

    return(map2_dfr(x, item_names, ~ flatten_object(.x, str_c(path, .y))))
  }

  if (length(x) == 0) {
    return(make_leaf(str_c(path, "<EMPTY_VECTOR>"), "<EMPTY>", typeof(x)))
  }

  if (length(x) > 1) {
    return(map_dfr(
      seq_along(x),
      ~ flatten_object(x[.x], str_glue("{path}[{.x}]"))
    ))
  }

  make_leaf(path, x)
}


###########################################################################
# Compare standardized RDS contents
###########################################################################

compare_leaf_tables <- function(candidate, baseline, tolerance) {
  candidate <- candidate %>%
    rename_with(~ str_c("candidate_", .x), -object_path)

  baseline <- baseline %>%
    rename_with(~ str_c("baseline_", .x), -object_path)

  candidate %>%
    full_join(baseline, by = "object_path") %>%
    mutate(
      candidate_exists = !is.na(candidate_value_type),
      baseline_exists = !is.na(baseline_value_type),
      both_numeric = coalesce(candidate_is_numeric, FALSE) &
        coalesce(baseline_is_numeric, FALSE),
      both_nan = both_numeric & is.nan(candidate_numeric_value) &
        is.nan(baseline_numeric_value),
      both_na = both_numeric & is.na(candidate_numeric_value) &
        !is.nan(candidate_numeric_value) & is.na(baseline_numeric_value) &
        !is.nan(baseline_numeric_value),
      both_same_infinite = both_numeric & is.infinite(candidate_numeric_value) &
        is.infinite(baseline_numeric_value) &
        sign(candidate_numeric_value) == sign(baseline_numeric_value),
      finite_numeric = both_numeric & is.finite(candidate_numeric_value) &
        is.finite(baseline_numeric_value),
      absolute_difference = if_else(
        both_numeric,
        abs(candidate_numeric_value - baseline_numeric_value),
        NA_real_
      ),
      status = case_when(
        !candidate_exists ~ "missing_from_candidate",
        !baseline_exists ~ "missing_from_baseline",
        both_na | both_nan | both_same_infinite ~ "equal",
        finite_numeric & absolute_difference <= tolerance ~ "equal",
        both_numeric ~ "numeric_difference",
        candidate_value == baseline_value ~ "equal",
        TRUE ~ "value_difference"
      )
    ) %>%
    transmute(
      object_path,
      candidate_exists,
      baseline_exists,
      candidate_type = candidate_value_type,
      baseline_type = baseline_value_type,
      candidate_value,
      baseline_value,
      absolute_difference,
      status
    ) %>%
    arrange(object_path)
}

compare_metadata <- function(candidate_object, baseline_object, ignored_fields) {
  shared_fields <- ignored_fields %>%
    intersect(names(candidate_object)) %>%
    intersect(names(baseline_object))

  shared_fields %>%
    map_dfr(function(field) {
      candidate_value <- candidate_object[[field]] %>%
        as.character() %>%
        str_c(collapse = "; ")
      baseline_value <- baseline_object[[field]] %>%
        as.character() %>%
        str_c(collapse = "; ")

      tibble(
        object_path = str_c("root$", field),
        candidate_value = candidate_value,
        baseline_value = baseline_value,
        status = if_else(
          candidate_value == baseline_value,
          "metadata_equal",
          "metadata_difference"
        )
      )
    })
}

compare_rds_pair <- function(candidate_path, baseline_path, tolerance, ignored_fields) {
  candidate_object <- read_rds(candidate_path)
  baseline_object <- read_rds(baseline_path)

  metadata <- if (is.list(candidate_object) && is.list(baseline_object)) {
    compare_metadata(candidate_object, baseline_object, ignored_fields)
  } else {
    tibble()
  }

  candidate_leaves <- candidate_object %>%
    canonicalize_object(ignored_fields = ignored_fields) %>%
    flatten_object()

  baseline_leaves <- baseline_object %>%
    canonicalize_object(ignored_fields = ignored_fields) %>%
    flatten_object()

  if (anyDuplicated(candidate_leaves$object_path) ||
      anyDuplicated(baseline_leaves$object_path)) {
    stop("Canonicalized object paths are not unique; comparison would be ambiguous.")
  }

  comparison <- compare_leaf_tables(candidate_leaves, baseline_leaves, tolerance)

  list(
    equal = all(comparison$status == "equal"),
    differences = comparison %>% filter(status != "equal"),
    metadata = metadata,
    compared_values = nrow(comparison)
  )
}


###########################################################################
# Optional archived-table CV replay
###########################################################################

validate_existing_paths <- function(paths) {
  missing_paths <- paths[!file.exists(paths)]

  if (length(missing_paths) > 0) {
    stop(
      "Required archived CV replay input(s) do not exist: ",
      str_c(missing_paths, collapse = ", ")
    )
  }
}

compare_raw_confusion_matrices <- function(replay_cms, baseline_cms) {
  variables <- union(names(replay_cms), names(baseline_cms))

  map_dfr(variables, function(variable) {
    replay_raw <- replay_cms[[variable]]$raw
    baseline_raw <- baseline_cms[[variable]]$raw
    comparable_dimensions <- !is.null(replay_raw) &&
      !is.null(baseline_raw) &&
      identical(dim(replay_raw), dim(baseline_raw))

    tibble(
      variable = variable,
      present_in_replay = !is.null(replay_raw),
      present_in_baseline = !is.null(baseline_raw),
      raw_identical = identical(replay_raw, baseline_raw),
      replay_total = if (is.null(replay_raw)) NA_real_ else sum(replay_raw),
      baseline_total = if (is.null(baseline_raw)) NA_real_ else sum(baseline_raw),
      differing_cells = if (comparable_dimensions) {
        sum(as.numeric(replay_raw) != as.numeric(baseline_raw))
      } else {
        NA_integer_
      }
    )
  })
}

run_archived_cv_verification <- function(settings, repository_root, output_dir) {
  required_paths <- unlist(settings[c(
    "environment_path",
    "x_table_path",
    "y_table_path",
    "baseline_cm_path"
  )])
  validate_existing_paths(required_paths)

  library_path <- file.path(
    repository_root,
    "production/00_Library/treemapLib.R"
  )
  cv_script_path <- file.path(
    repository_root,
    "production/04_Evaluation_zonal/03_cross_validation.R"
  )
  validate_existing_paths(c(library_path, cv_script_path))

  replay_environment <- new.env(parent = globalenv())
  load(settings$environment_path, envir = replay_environment)
  sys.source(library_path, envir = replay_environment)

  replay_eval_dir <- file.path(output_dir, "evaluation")
  dir.create(
    file.path(replay_eval_dir, "03_Cross_Validation", "figs"),
    recursive = TRUE,
    showWarnings = FALSE
  )

  replay_environment$xtable_path_model <- settings$x_table_path
  replay_environment$ytable_path_model <- settings$y_table_path
  replay_environment$output_name <- settings$output_name
  replay_environment$eval_dir <- replay_eval_dir
  replay_environment$cv_use_per_fold_seeds <- settings$use_per_fold_seeds

  sys.source(cv_script_path, envir = replay_environment)

  replay_cm_path <- file.path(
    replay_eval_dir,
    "03_Cross_Validation",
    str_c(settings$output_name, "_CMs_CV.RDS")
  )
  validate_existing_paths(replay_cm_path)

  replay_cms <- read_rds(replay_cm_path)
  baseline_cms <- read_rds(settings$baseline_cm_path)
  raw_summary <- compare_raw_confusion_matrices(replay_cms, baseline_cms)

  write_csv(
    raw_summary,
    file.path(output_dir, "raw_confusion_matrix_comparison.csv"),
    na = ""
  )

  result <- list(
    settings = settings,
    replay_cm_path = normalizePath(
      replay_cm_path,
      winslash = "/",
      mustWork = TRUE
    ),
    baseline_cm_path = normalizePath(
      settings$baseline_cm_path,
      winslash = "/",
      mustWork = TRUE
    ),
    raw_matrices_all_identical = all(raw_summary$raw_identical),
    raw_summary = raw_summary
  )

  write_rds(result, file.path(output_dir, "replay_comparison_result.RDS"))

  message(
    "Archived CV replay raw matrices all identical: ",
    result$raw_matrices_all_identical
  )

  result
}


###########################################################################
# Compare projects and export results
###########################################################################

pair_project_inventories <- function(candidate_inventory, baseline_inventory) {
  key_columns <- c("zone", "eval_type", "artifact")

  candidate_inventory %>%
    rename(
      candidate_run_prefix = run_prefix,
      candidate_path = path
    ) %>%
    full_join(
      baseline_inventory %>%
        rename(
          baseline_run_prefix = run_prefix,
          baseline_path = path
        ),
      by = key_columns
    ) %>%
    arrange(zone, eval_type, artifact)
}

compare_artifact_pair <- function(
  zone,
  eval_type,
  artifact,
  candidate_run_prefix,
  candidate_path,
  baseline_run_prefix,
  baseline_path,
  tolerance,
  ignored_fields
) {
  artifact_key <- tibble(
    zone = zone,
    eval_type = eval_type,
    artifact = artifact,
    numeric_tolerance = tolerance
  )

  if (is.na(candidate_path) || is.na(baseline_path)) {
    status <- if_else(
      is.na(candidate_path),
      "missing_from_candidate",
      "missing_from_baseline"
    )

    return(list(
      summary = artifact_key %>%
        mutate(
          status = status,
          compared_values = 0L,
          difference_count = 1L,
          max_absolute_difference = NA_real_,
          candidate_run_prefix = candidate_run_prefix,
          baseline_run_prefix = baseline_run_prefix,
          candidate_path = candidate_path,
          baseline_path = baseline_path
        ),
      differences = tibble(),
      metadata = tibble(),
      result = NULL
    ))
  }

  comparison <- tryCatch(
    compare_rds_pair(
      candidate_path,
      baseline_path,
      tolerance = tolerance,
      ignored_fields = ignored_fields
    ),
    error = function(error) error
  )

  if (inherits(comparison, "error")) {
    status <- "read_or_compare_error"
    differences <- artifact_key %>%
      mutate(
        object_path = "root",
        candidate_exists = TRUE,
        baseline_exists = TRUE,
        candidate_type = NA_character_,
        baseline_type = NA_character_,
        candidate_value = conditionMessage(comparison),
        baseline_value = NA_character_,
        absolute_difference = NA_real_,
        status = status
      )

    return(list(
      summary = artifact_key %>%
        mutate(
          status = status,
          compared_values = 0L,
          difference_count = 1L,
          max_absolute_difference = NA_real_,
          candidate_run_prefix = candidate_run_prefix,
          baseline_run_prefix = baseline_run_prefix,
          candidate_path = candidate_path,
          baseline_path = baseline_path
        ),
      differences = differences,
      metadata = tibble(),
      result = comparison
    ))
  }

  differences <- comparison$differences %>%
    bind_cols(artifact_key[rep(1, nrow(.)), ], .)

  metadata <- comparison$metadata %>%
    bind_cols(artifact_key[rep(1, nrow(.)), ], .)

  finite_differences <- differences %>%
    filter(is.finite(absolute_difference)) %>%
    pull(absolute_difference)

  max_difference <- if (length(finite_differences) > 0) {
    max(finite_differences)
  } else if (comparison$equal) {
    0
  } else {
    NA_real_
  }

  list(
    summary = artifact_key %>%
      mutate(
        status = if_else(comparison$equal, "equal", "different"),
        compared_values = comparison$compared_values,
        difference_count = nrow(comparison$differences),
        max_absolute_difference = max_difference,
        candidate_run_prefix = candidate_run_prefix,
        baseline_run_prefix = baseline_run_prefix,
        candidate_path = candidate_path,
        baseline_path = baseline_path
      ),
    differences = differences,
    metadata = metadata,
    result = comparison
  )
}

run_evaluation_rds_comparison <- function(
  candidate_project_dir,
  baseline_project_dir,
  zones = NULL,
  cross_validation_numeric_tolerance = 1e-12,
  ignored_metadata_fields = "run_name",
  output_dir
) {
  cross_validation_numeric_tolerance <- as.numeric(
    cross_validation_numeric_tolerance
  )

  if (length(cross_validation_numeric_tolerance) != 1 ||
      !is.finite(cross_validation_numeric_tolerance) ||
      cross_validation_numeric_tolerance < 0) {
    stop(
      "cross_validation_numeric_tolerance must be one finite, ",
      "non-negative number."
    )
  }

  selected_zones <- format_zones(zones)

  candidate_inventory <- inventory_evaluation_rds(
    candidate_project_dir,
    selected_zones
  ) %>%
    mutate(project_role = "candidate")

  baseline_inventory <- inventory_evaluation_rds(
    baseline_project_dir,
    selected_zones
  ) %>%
    mutate(project_role = "baseline")

  inventory <- bind_rows(candidate_inventory, baseline_inventory)

  if (nrow(inventory) == 0) {
    stop("No recognized Target Layer Comparison or Cross Validation RDS files were found.")
  }

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  write_csv(inventory, file.path(output_dir, "rds_inventory.csv"), na = "")

  artifact_pairs <- pair_project_inventories(
    candidate_inventory %>% select(-project_role),
    baseline_inventory %>% select(-project_role)
  )

  comparisons <- artifact_pairs %>%
    pmap(function(
      zone,
      eval_type,
      artifact,
      candidate_run_prefix,
      candidate_path,
      baseline_run_prefix,
      baseline_path
    ) {
      compare_artifact_pair(
        zone = zone,
        eval_type = eval_type,
        artifact = artifact,
        candidate_run_prefix = candidate_run_prefix,
        candidate_path = candidate_path,
        baseline_run_prefix = baseline_run_prefix,
        baseline_path = baseline_path,
        tolerance = if_else(
          eval_type == "CV",
          cross_validation_numeric_tolerance,
          0
        ),
        ignored_fields = ignored_metadata_fields
      )
    })

  artifact_summary <- comparisons %>%
    map("summary") %>%
    list_rbind()

  differences <- comparisons %>%
    map("differences") %>%
    list_rbind()

  metadata <- comparisons %>%
    map("metadata") %>%
    list_rbind()

  pair_results <- comparisons %>%
    map("result") %>%
    set_names(artifact_pairs %>% unite("key", zone, eval_type, artifact, sep = "|") %>% pull(key))

  write_csv(artifact_summary, file.path(output_dir, "artifact_summary.csv"), na = "")
  write_csv(differences, file.path(output_dir, "content_differences.csv"), na = "")
  write_csv(metadata, file.path(output_dir, "metadata_comparison.csv"), na = "")

  result <- list(
    projects = list(
      candidate = candidate_project_dir,
      baseline = baseline_project_dir
    ),
    settings = list(
      zones = selected_zones,
      cross_validation_numeric_tolerance = cross_validation_numeric_tolerance,
      target_layer_comparison_numeric_tolerance = 0,
      ignored_metadata_fields = ignored_metadata_fields
    ),
    all_comparable_artifacts_equal = all(artifact_summary$status == "equal"),
    artifact_summary = artifact_summary,
    content_differences = differences,
    metadata_comparison = metadata,
    inventory = inventory,
    pair_results = pair_results
  )

  write_rds(result, file.path(output_dir, "comparison_result.RDS"))

  status_counts <- artifact_summary %>%
    count(status, sort = TRUE) %>%
    transmute(summary = str_glue("{status}={n}")) %>%
    pull(summary) %>%
    str_c(collapse = ", ")

  message("Comparison complete: ", status_counts)
  message(
    "Results written to: ",
    normalizePath(output_dir, winslash = "/", mustWork = FALSE)
  )

  if (result$all_comparable_artifacts_equal) {
    message("All compared evaluation RDS contents are equal within tolerance.")
  } else {
    message(
      "One or more artifacts differ or are missing. Review artifact_summary.csv ",
      "and content_differences.csv."
    )
  }

  invisible(result)
}


###########################################################################
# Run configured comparison
###########################################################################

get_script_path <- function() {
  script_argument <- commandArgs(trailingOnly = FALSE) %>%
    str_subset("^--file=")

  if (length(script_argument) > 0) {
    return(script_argument[1] %>%
      str_remove("^--file=") %>%
      normalizePath(winslash = "/", mustWork = TRUE))
  }

  tryCatch(
    normalizePath(sys.frame(1)$ofile, winslash = "/", mustWork = TRUE),
    error = function(error) NA_character_
  )
}

script_path <- get_script_path()
script_dir <- if_else(is.na(script_path), getwd(), dirname(script_path))
repository_root <- if (is.na(script_path)) {
  normalizePath(getwd(), winslash = "/", mustWork = TRUE)
} else {
  normalizePath(
    file.path(script_dir, "../../.."),
    winslash = "/",
    mustWork = TRUE
  )
}
comparison_timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
comparison_output_dir <- file.path(
  script_dir,
  "comparison_results",
  comparison_timestamp
)

comparison_result <- run_evaluation_rds_comparison(
  candidate_project_dir = candidate_project_dir,
  baseline_project_dir = baseline_project_dir,
  zones = zones,
  cross_validation_numeric_tolerance = cross_validation_numeric_tolerance,
  ignored_metadata_fields = ignored_metadata_fields,
  output_dir = comparison_output_dir
)

archived_cv_replay_result <- NULL
if (isTRUE(run_archived_cv_replay)) {
  archived_cv_replay_result <- run_archived_cv_verification(
    settings = archived_cv_replay,
    repository_root = repository_root,
    output_dir = file.path(comparison_output_dir, "archived_cv_replay")
  )
}

invisible(list(
  project_comparison = comparison_result,
  archived_cv_replay = archived_cv_replay_result
))
