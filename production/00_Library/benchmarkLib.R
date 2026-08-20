# Benchmark utility helpers for TreeMap production scripts.
# Designed for lightweight, repeatable stage timing and output validation.

#' Create Benchmark Context
#'
#' Initializes a benchmark run directory and returns a context list used by
#' helper functions below.
#'
#' @param run_root Root directory where benchmark runs are created.
#' @param script_name Script being benchmarked.
#' @param run_id Optional run id. If NULL, an id is generated from timestamp.
#' @param metadata Optional named list of run metadata.
#'
#' @return Named list with benchmark paths and metadata.
#' @export
tm_bench_init <- function(run_root,
                          script_name,
                          run_id = NULL,
                          metadata = list()) {

  if (is.null(run_id) || !nzchar(run_id)) {
    run_id <- format(Sys.time(), "%Y%m%d_%H%M%S")
  }

  run_dir <- file.path(run_root, run_id)
  dir.create(run_dir, recursive = TRUE, showWarnings = FALSE)

  stage_log_path <- file.path(run_dir, "stage_timing.csv")
  output_hash_path <- file.path(run_dir, "output_hashes.csv")
  metadata_path <- file.path(run_dir, "run_metadata.csv")

  ctx <- list(
    run_id = run_id,
    run_root = run_root,
    run_dir = run_dir,
    script_name = script_name,
    started_at = as.character(Sys.time()),
    stage_log_path = stage_log_path,
    output_hash_path = output_hash_path,
    metadata_path = metadata_path,
    metadata = metadata
  )

  tm_bench_write_metadata(ctx)
  ctx
}

#' Write Benchmark Metadata
#'
#' Writes run metadata to CSV, one key/value pair per row.
#'
#' @param ctx Benchmark context from tm_bench_init().
#'
#' @return Invisible TRUE.
#' @export
tm_bench_write_metadata <- function(ctx) {

  rows <- data.frame(
    key = c("run_id", "script_name", "started_at", names(ctx$metadata)),
    value = c(ctx$run_id, ctx$script_name, ctx$started_at, unlist(ctx$metadata, use.names = FALSE)),
    stringsAsFactors = FALSE
  )

  utils::write.csv(rows, ctx$metadata_path, row.names = FALSE)
  invisible(TRUE)
}

#' Time and Log a Stage
#'
#' Evaluates an expression, records elapsed/user/system time, and appends a row
#' to stage_timing.csv.
#'
#' @param ctx Benchmark context from tm_bench_init().
#' @param stage_name Stage label.
#' @param expr Expression to evaluate.
#' @param extra Optional named list of extra columns to include in the log row.
#'
#' @return Result of expr.
#' @export
tm_bench_time_stage <- function(ctx, stage_name, expr, extra = list()) {

  started <- Sys.time()
  timing <- system.time({
    result <- eval.parent(substitute(expr))
  })
  ended <- Sys.time()

  row <- data.frame(
    run_id = ctx$run_id,
    stage = stage_name,
    started_at = as.character(started),
    ended_at = as.character(ended),
    elapsed_sec = as.numeric(timing[["elapsed"]]),
    user_sec = as.numeric(timing[["user.self"]]),
    system_sec = as.numeric(timing[["sys.self"]]),
    stringsAsFactors = FALSE
  )

  if (length(extra) > 0) {
    for (nm in names(extra)) {
      row[[nm]] <- as.character(extra[[nm]])
    }
  }

  tm_bench_append_row(ctx$stage_log_path, row)
  result
}

#' Log Output Hashes
#'
#' Computes md5 hashes for files and writes/append to output_hashes.csv.
#'
#' @param ctx Benchmark context from tm_bench_init().
#' @param paths Character vector of file paths.
#' @param label Optional label for the hash batch.
#'
#' @return Data frame of hashes.
#' @export
tm_bench_log_hashes <- function(ctx, paths, label = "outputs") {

  existing <- file.exists(paths)
  if (!all(existing)) {
    missing_paths <- paste(paths[!existing], collapse = ", ")
    stop(glue::glue("Missing files for hash logging: {missing_paths}"))
  }

  md5 <- unname(tools::md5sum(paths))
  rows <- data.frame(
    run_id = ctx$run_id,
    label = label,
    path = paths,
    md5 = md5,
    logged_at = as.character(Sys.time()),
    stringsAsFactors = FALSE
  )

  tm_bench_append_rows(ctx$output_hash_path, rows)
  rows
}

#' Log File Sizes
#'
#' Appends file size and modification times for a set of files.
#'
#' @param ctx Benchmark context from tm_bench_init().
#' @param paths Character vector of file paths.
#' @param log_name CSV file name under run_dir.
#'
#' @return Data frame of file statistics.
#' @export
tm_bench_log_file_stats <- function(ctx, paths, log_name = "output_file_stats.csv") {

  finfo <- file.info(paths)
  rows <- data.frame(
    run_id = ctx$run_id,
    path = paths,
    exists = !is.na(finfo$size),
    size_bytes = ifelse(is.na(finfo$size), NA, finfo$size),
    mtime = as.character(finfo$mtime),
    logged_at = as.character(Sys.time()),
    stringsAsFactors = FALSE
  )

  tm_bench_append_rows(file.path(ctx$run_dir, log_name), rows)
  rows
}

#' Finalize Benchmark Run
#'
#' Writes a one-line summary row for run completion.
#'
#' @param ctx Benchmark context from tm_bench_init().
#' @param status Status string (for example "ok" or "error").
#' @param notes Optional free-text notes.
#'
#' @return Invisible TRUE.
#' @export
tm_bench_finalize <- function(ctx, status = "ok", notes = "") {

  row <- data.frame(
    run_id = ctx$run_id,
    script_name = ctx$script_name,
    started_at = ctx$started_at,
    ended_at = as.character(Sys.time()),
    status = status,
    notes = notes,
    stringsAsFactors = FALSE
  )

  tm_bench_append_row(file.path(ctx$run_dir, "run_summary.csv"), row)
  invisible(TRUE)
}

# Internal helpers -----------------------------------------------------------

tm_bench_append_row <- function(path, row) {
  tm_bench_append_rows(path, row)
}

tm_bench_append_rows <- function(path, rows) {

  if (!file.exists(path)) {
    utils::write.csv(rows, path, row.names = FALSE)
    return(invisible(TRUE))
  }

  existing <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)

  all_cols <- union(names(existing), names(rows))
  existing <- tm_bench_align_cols(existing, all_cols)
  rows <- tm_bench_align_cols(rows, all_cols)

  merged <- rbind(existing, rows)
  utils::write.csv(merged, path, row.names = FALSE)
  invisible(TRUE)
}

tm_bench_align_cols <- function(df, all_cols) {
  missing_cols <- setdiff(all_cols, names(df))
  if (length(missing_cols) > 0) {
    for (nm in missing_cols) {
      df[[nm]] <- NA_character_
    }
  }
  df[, all_cols, drop = FALSE]
}
