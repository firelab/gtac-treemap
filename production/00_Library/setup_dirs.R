# TreeMap path bootstrap
#
# This file is intentionally committed so branch switches do not remove the
# setup entrypoint used by many production and non-production scripts.
#
# Path values can be provided by either:
# 1) environment variables TREEMAP_HOME_DIR, TREEMAP_DATA_DIR,
#    TREEMAP_FIA_DIR, and optional TREEMAP_TMP_DIR, or
# 2) a local override file: production/00_Library/setup_dirs.local.R
#
# The local override file is gitignored and should contain only local machine
# paths.

normalize_dir_path <- function(path_value) {
  path_value <- gsub("\\\\", "/", path_value)
  path_value <- sub("/+$", "", path_value)
  paste0(path_value, "/")
}

coalesce_non_empty <- function(...) {
  values <- list(...)
  for (value in values) {
    if (!is.null(value) && nzchar(value)) {
      return(value)
    }
  }
  NULL
}

required_path_error <- function(var_name, env_name, local_file) {
  stop(
    paste0(
      "Missing required path variable '", var_name, "'. ",
      "Set env var ", env_name, " or create local override file ", local_file, "."
    )
  )
}

setup_this_file <- get0("ofile", envir = parent.frame(), mode = "character", inherits = TRUE)
setup_script_dir <- if (!is.null(setup_this_file) && nzchar(setup_this_file)) {
  dirname(normalizePath(setup_this_file, winslash = "/", mustWork = FALSE))
} else {
  normalizePath("production/00_Library", winslash = "/", mustWork = FALSE)
}

.setup_local_file <- file.path(setup_script_dir, "setup_dirs.local.R")

# Keep any values already present in the global environment.
home_dir <- get0("home_dir", envir = .GlobalEnv, inherits = FALSE)
data_dir <- get0("data_dir", envir = .GlobalEnv, inherits = FALSE)
FIA_dir <- get0("FIA_dir", envir = .GlobalEnv, inherits = FALSE)
tmp_dir <- get0("tmp_dir", envir = .GlobalEnv, inherits = FALSE)

# Load local overrides when available.
if (file.exists(.setup_local_file)) {
  source(.setup_local_file, local = FALSE)
}

home_dir <- coalesce_non_empty(
  Sys.getenv("TREEMAP_HOME_DIR", unset = ""),
  get0("home_dir", envir = .GlobalEnv, inherits = FALSE),
  home_dir
)

FIA_dir <- coalesce_non_empty(
  Sys.getenv("TREEMAP_FIA_DIR", unset = ""),
  get0("FIA_dir", envir = .GlobalEnv, inherits = FALSE),
  FIA_dir
)

data_dir <- coalesce_non_empty(
  Sys.getenv("TREEMAP_DATA_DIR", unset = ""),
  get0("data_dir", envir = .GlobalEnv, inherits = FALSE),
  data_dir
)

tmp_dir <- coalesce_non_empty(
  Sys.getenv("TREEMAP_TMP_DIR", unset = ""),
  get0("tmp_dir", envir = .GlobalEnv, inherits = FALSE),
  tmp_dir,
  file.path(tempdir(), "treemap_tmp")
)

if (is.null(home_dir)) {
  required_path_error("home_dir", "TREEMAP_HOME_DIR", .setup_local_file)
}

if (is.null(FIA_dir)) {
  required_path_error("FIA_dir", "TREEMAP_FIA_DIR", .setup_local_file)
}

home_dir <- normalize_dir_path(home_dir)
FIA_dir <- normalize_dir_path(FIA_dir)
tmp_dir <- normalize_dir_path(tmp_dir)

if (is.null(data_dir)) {
  data_dir <- paste0(home_dir, "01_Data/")
} else {
  data_dir <- normalize_dir_path(data_dir)
}

if (!dir.exists(tmp_dir)) {
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
}

# Export in global environment for legacy scripts that source this file.
home_dir <<- home_dir
FIA_dir <<- FIA_dir
tmp_dir <<- tmp_dir
data_dir <<- data_dir

message(paste0("Using home_dir: ", home_dir))
message(paste0("Using data_dir: ", data_dir))
message(paste0("Using FIA_dir: ", FIA_dir))
message(paste0("Using tmp_dir: ", tmp_dir))
