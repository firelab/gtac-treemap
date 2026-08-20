# Wrapper: benchmark run for 02_create_LF_Disturbance_inputs.R
# Purpose: run disturbance prep with optional config overrides and record
#          benchmark logs without changing production script logic.

# -----------------------------
# User settings
# -----------------------------

base_script_path <- "production/02_Target_Data_Prep/02_create_LF_Disturbance_inputs.R"
base_config_path <- "production/02_Target_Data_Prep/00_config.R"
bench_lib_path <- "production/00_Library/benchmarkLib.R"

# Optional overrides applied to a temporary config appended at runtime.
# Set values to NULL to leave config values unchanged.
benchmark_overrides <- list(
  zones_to_run = c(1),
  ncores = 6,
  break.up = 5,
  overwrite_target_layers = FALSE,
  visualize_tiles = FALSE,
  export_intermediate_dist_rasters = FALSE,
  visualize_dist_rasters = FALSE
)

# Optional: explicit output paths to hash/log after run.
# Leave empty to skip hash logging.
benchmark_output_paths <- character(0)

benchmark_run_root <- file.path(tempdir(), "treemap_benchmarks", "lf_disturbance")

# -----------------------------
# Helpers
# -----------------------------

format_r_value <- function(x) {
  paste(capture.output(dput(x)), collapse = "")
}

build_temp_config <- function(base_config_path, overrides, temp_dir) {
  config_lines <- readLines(base_config_path, warn = FALSE)

  override_lines <- c(
    "",
    "# ---- benchmark wrapper overrides ----"
  )

  if (length(overrides) > 0) {
    for (nm in names(overrides)) {
      val <- overrides[[nm]]
      if (!is.null(val)) {
        override_lines <- c(override_lines, sprintf("%s <- %s", nm, format_r_value(val)))
      }
    }
  }

  out_path <- file.path(temp_dir, "00_config_benchmark_override.R")
  writeLines(c(config_lines, override_lines), out_path, useBytes = TRUE)
  out_path
}

build_temp_script <- function(base_script_path, temp_config_path, temp_dir) {
  script_lines <- readLines(base_script_path, warn = FALSE)

  config_idx <- grep("^config_path\\s*<-", script_lines)
  if (length(config_idx) < 1) {
    stop("Could not find config_path assignment in disturbance script.")
  }

  script_lines[config_idx[1]] <- sprintf('config_path <- "%s"', gsub("\\\\", "/", temp_config_path))

  out_path <- file.path(temp_dir, "02_create_LF_Disturbance_inputs_benchmark_runner.R")
  writeLines(script_lines, out_path, useBytes = TRUE)
  out_path
}

safe_git_sha <- function() {
  out <- tryCatch(
    system("git rev-parse --short HEAD", intern = TRUE),
    error = function(e) character(0)
  )
  if (length(out) < 1) return(NA_character_)
  trimws(out[[1]])
}

# -----------------------------
# Run benchmark
# -----------------------------

source(bench_lib_path)

run_tmp_dir <- file.path(tempdir(), paste0("lf_dist_bench_", format(Sys.time(), "%Y%m%d_%H%M%S")))
dir.create(run_tmp_dir, recursive = TRUE, showWarnings = FALSE)

temp_config_path <- build_temp_config(base_config_path, benchmark_overrides, run_tmp_dir)
temp_script_path <- build_temp_script(base_script_path, temp_config_path, run_tmp_dir)

bench_ctx <- tm_bench_init(
  run_root = benchmark_run_root,
  script_name = base_script_path,
  metadata = list(
    git_sha = safe_git_sha(),
    temp_config_path = temp_config_path,
    temp_script_path = temp_script_path,
    zones_override = if (is.null(benchmark_overrides$zones_to_run)) "NULL" else paste(benchmark_overrides$zones_to_run, collapse = ","),
    ncores_override = if (is.null(benchmark_overrides$ncores)) "NULL" else as.character(benchmark_overrides$ncores),
    break_up_override = if (is.null(benchmark_overrides$break.up)) "NULL" else as.character(benchmark_overrides$break.up)
  )
)

run_status <- "ok"
run_notes <- ""

tryCatch({
  tm_bench_time_stage(bench_ctx, "full_script_run", {
    source(temp_script_path)
  })

  if (length(benchmark_output_paths) > 0) {
    tm_bench_time_stage(bench_ctx, "log_output_hashes", {
      tm_bench_log_hashes(bench_ctx, benchmark_output_paths, label = "disturbance_outputs")
      tm_bench_log_file_stats(bench_ctx, benchmark_output_paths)
    })
  }
}, error = function(e) {
  run_status <<- "error"
  run_notes <<- conditionMessage(e)
  message(sprintf("Benchmark wrapper error: %s", run_notes))
}, finally = {
  tm_bench_finalize(bench_ctx, status = run_status, notes = run_notes)

  message("Benchmark complete.")
  message(sprintf("Run dir: %s", bench_ctx$run_dir))
  message(sprintf("Stage log: %s", bench_ctx$stage_log_path))
  message(sprintf("Summary: %s", file.path(bench_ctx$run_dir, "run_summary.csv")))
})
