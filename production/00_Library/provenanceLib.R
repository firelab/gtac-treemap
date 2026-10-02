# Helpers for preserving reproducibility metadata for TreeMap model runs.

tm_file_hashes <- function(paths) {
  path_names <- names(paths)
  paths <- as.character(paths)
  if (is.null(path_names)) {
    path_names <- basename(paths)
  }

  stats::setNames(
    lapply(paths, function(path) {
      normalized_path <- normalizePath(path, winslash = "/", mustWork = FALSE)
      list(
        path = normalized_path,
        exists = file.exists(path),
        size_bytes = if (file.exists(path)) unname(file.info(path)$size) else NA_real_,
        sha256 = if (file.exists(path)) {
          digest::digest(file = path, algo = "sha256", serialize = FALSE)
        } else {
          NA_character_
        }
      )
    }),
    path_names
  )
}

tm_git_provenance <- function(start = getwd()) {
  run_git <- function(args) {
    output <- tryCatch(
      suppressWarnings(system2("git", args, stdout = TRUE, stderr = TRUE)),
      error = function(error) structure(character(), status = 1L)
    )

    if (!is.null(attr(output, "status")) && attr(output, "status") != 0L) {
      return(NA_character_)
    }

    paste(output, collapse = "\n")
  }

  start <- normalizePath(start, winslash = "/", mustWork = FALSE)
  git_args <- c("-C", shQuote(start))
  root <- run_git(c(git_args, "rev-parse", "--show-toplevel"))

  if (is.na(root)) {
    return(list(
      repository_root = NA_character_,
      commit_sha = NA_character_,
      is_dirty = NA,
      diff_sha256 = NA_character_
    ))
  }

  status <- run_git(c(git_args, "status", "--porcelain", "--untracked-files=normal"))
  diff <- run_git(c(git_args, "diff", "--binary", "HEAD"))

  list(
    repository_root = normalizePath(root, winslash = "/", mustWork = FALSE),
    commit_sha = run_git(c(git_args, "rev-parse", "HEAD")),
    is_dirty = !is.na(status) && nzchar(status),
    diff_sha256 = if (!is.na(diff) && nzchar(diff)) {
      digest::digest(charToRaw(diff), algo = "sha256", serialize = FALSE)
    } else if (identical(diff, "")) {
      digest::digest(raw(), algo = "sha256", serialize = FALSE)
    } else {
      NA_character_
    }
  )
}

tm_runtime_provenance <- function(packages = character()) {
  packages <- sort(unique(c(packages, loadedNamespaces())))
  package_versions <- stats::setNames(
    lapply(packages, function(package) {
      if (requireNamespace(package, quietly = TRUE)) {
        as.character(utils::packageVersion(package))
      } else {
        NA_character_
      }
    }),
    packages
  )

  list(
    r_version = R.version.string,
    platform = R.version$platform,
    rng_kind = RNGkind(),
    package_versions = package_versions,
    session_info = utils::sessionInfo()
  )
}

tm_rng_state <- function() {
  if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
    get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  } else {
    NULL
  }
}

tm_write_provenance <- function(provenance, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  saveRDS(provenance, path)
  message(glue::glue("Run provenance written: {path}"))
  invisible(path)
}

tm_normalize_path <- function(path) {
  normalized <- normalizePath(path, winslash = "/", mustWork = FALSE)
  sub("/+$", "", normalized)
}

tm_path_is_within <- function(path, directory) {
  normalized_path <- tm_normalize_path(path)
  normalized_directory <- tm_normalize_path(directory)

  identical(normalized_path, normalized_directory) ||
    startsWith(normalized_path, paste0(normalized_directory, "/"))
}

tm_restore_legacy_xtable_path_source <- function(envir = parent.frame()) {
  if (exists("xtable_path_source", envir = envir, inherits = FALSE)) {
    return(invisible(FALSE))
  }

  if (!exists("xtable_path", envir = envir, inherits = FALSE)) {
    return(invisible(FALSE))
  }

  assign(
    "xtable_path_source",
    get("xtable_path", envir = envir, inherits = FALSE),
    envir = envir
  )
  message(
    "Legacy zonal environment detected: restored xtable_path_source from ",
    "xtable_path. Rebuild zonal parameters when practical."
  )
  invisible(TRUE)
}

tm_validate_model_artifact_policy <- function(
  reuse_model,
  model_path,
  x_table_path_model,
  y_table_path_model,
  active_project_dir,
  allow_model_artifact_overwrite = FALSE
) {
  artifacts <- c(
    model = model_path,
    x_table_path_model = x_table_path_model,
    y_table_path_model = y_table_path_model
  )
  existing <- file.exists(artifacts)

  if (isTRUE(reuse_model)) {
    if (!file.exists(model_path)) {
      stop(
        "model_exists_for_reuse is TRUE, but the saved model does not exist: ",
        model_path,
        call. = FALSE
      )
    }

    table_paths <- artifacts[c("x_table_path_model", "y_table_path_model")]
    tables_outside_active_project <- !vapply(
      table_paths,
      tm_path_is_within,
      logical(1L),
      directory = active_project_dir
    )
    if (any(tables_outside_active_project)) {
      stop(
        "X/Y tables for a reused model must be written inside the active ",
        "project, not beside the source model. Active project: ",
        active_project_dir,
        " | Refused table path(s): ",
        paste(table_paths[tables_outside_active_project], collapse = " | "),
        call. = FALSE
      )
    }

    tables_exist <- file.exists(table_paths)
    if (any(tables_exist) && !all(tables_exist)) {
      stop(
        "The active project contains an incomplete X/Y table pair. Refusing ",
        "to overwrite either table. Existing/missing paths: ",
        paste0(
          names(table_paths),
          "=",
          tables_exist,
          ":",
          table_paths,
          collapse = " | "
        ),
        call. = FALSE
      )
    }

    if (all(tables_exist)) {
      return(invisible("reuse_existing_tables"))
    }

    return(invisible("reuse_prepare_tables"))
  }

  outside_active_project <- !vapply(
    artifacts,
    tm_path_is_within,
    logical(1L),
    directory = active_project_dir
  )
  if (any(outside_active_project)) {
    outside_detail <- paste0(
      names(artifacts)[outside_active_project],
      "=",
      unname(artifacts[outside_active_project]),
      collapse = " | "
    )
    stop(
      "A new model build may only write model artifacts inside the active ",
      "project directory. Use a new project/model version instead of writing ",
      "into a reused model project. Active project: ",
      active_project_dir,
      " | Refused path(s): ",
      outside_detail,
      call. = FALSE
    )
  }

  if (any(existing) && !isTRUE(allow_model_artifact_overwrite)) {
    existing_detail <- paste0(
      names(artifacts)[existing],
      "=",
      unname(artifacts[existing]),
      collapse = " | "
    )
    stop(
      "Refusing to overwrite existing model artifacts: ",
      existing_detail,
      ". Create a new project/model version. Set ",
      "allow_model_artifact_overwrite <- TRUE only for an intentional, ",
      "documented replacement.",
      call. = FALSE
    )
  }

  if (any(existing)) {
    warning(
      "allow_model_artifact_overwrite is TRUE; existing model artifacts will ",
      "be replaced.",
      call. = FALSE
    )
  }

  invisible("build")
}