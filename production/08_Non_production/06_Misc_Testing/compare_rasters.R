# compare_rasters.R
#
# Utility helpers for comparing raster outputs across runs, refactors, and
# alternate processing branches.

#' Resolve a raster input that is either a file path or SpatRaster object.
#'
#' @param x Character file path or terra::SpatRaster.
#' @param label Human-readable name used in error messages.
#' @return terra::SpatRaster
resolve_raster_input <- function(x, label = "raster") {
	if (inherits(x, "SpatRaster")) {
		return(x)
	}

	if (is.character(x) && length(x) == 1) {
		if (!file.exists(x)) {
			stop(paste0(label, " path does not exist: ", x))
		}
		return(terra::rast(x))
	}

	stop(paste0(label, " must be a file path or terra::SpatRaster object."))
}

#' Emit a timestamped status message for long-running comparisons.
#'
#' @param msg Message text.
status_message <- function(msg) {
	cat(paste0("[", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "] ", msg, "\n"))
}

#' Compare two rasters and report whether they are identical.
#'
#' Identity criteria:
#' 1) Matching geometry (extent, resolution, CRS, row/col dimensions)
#' 2) Matching layer names (optional)
#' 3) Matching NA pattern
#' 4) Matching values within tolerance
#'
#' @param raster_a Character path or terra::SpatRaster.
#' @param raster_b Character path or terra::SpatRaster.
#' @param tolerance Numeric tolerance for value differences (default 0).
#' @param check_layer_names Logical; if TRUE, layer names must match.
#' @param verbose Logical; if TRUE, print a human-readable summary.
#' @return A named list with class "raster_compare_result".
compare_two_rasters <- function(
		raster_a,
		raster_b,
		tolerance = 0,
		check_layer_names = TRUE,
		verbose = TRUE,
		progress_label = NULL,
		show_progress = FALSE
) {
	if (!is.numeric(tolerance) || length(tolerance) != 1 || tolerance < 0) {
		stop("tolerance must be a single non-negative numeric value.")
	}

	prefix <- ""
	if (!is.null(progress_label) && nzchar(progress_label)) {
		prefix <- paste0("[", progress_label, "] ")
	}

	if (isTRUE(show_progress)) {
		status_message(paste0(prefix, "Loading raster_a"))
	}
	r1 <- resolve_raster_input(raster_a, label = "raster_a")

	if (isTRUE(show_progress)) {
		status_message(paste0(prefix, "Loading raster_b"))
	}
	r2 <- resolve_raster_input(raster_b, label = "raster_b")

	if (isTRUE(show_progress)) {
		status_message(paste0(prefix, "Checking geometry"))
	}

	geom_identical <- isTRUE(
		terra::compareGeom(
			r1,
			r2,
			lyrs = TRUE,
			crs = TRUE,
			ext = TRUE,
			rowcol = TRUE,
			res = TRUE,
			stopOnError = FALSE
		)
	)

	layer_names_identical <- identical(names(r1), names(r2))

	na_mismatch_count <- NA_real_
	max_abs_diff <- NA_real_
	cells_exceeding_tolerance <- NA_real_
	value_identical <- FALSE

	if (geom_identical) {
		if (isTRUE(show_progress)) {
			status_message(paste0(prefix, "Computing NA mismatch count"))
		}
		na_mismatch <- terra::ifel(is.na(r1) != is.na(r2), 1, 0)
		na_mismatch_count <- terra::global(na_mismatch, "sum", na.rm = TRUE)[1, 1]

		if (isTRUE(show_progress)) {
			status_message(paste0(prefix, "Computing max absolute difference"))
		}
		abs_diff <- abs(r1 - r2)
		max_abs_diff <- terra::global(abs_diff, "max", na.rm = TRUE)[1, 1]

		if (is.infinite(max_abs_diff)) {
			# Happens when all comparable values are NA; treat numeric diff as 0.
			max_abs_diff <- 0
		}

		if (isTRUE(show_progress)) {
			status_message(paste0(prefix, "Counting cells exceeding tolerance"))
		}
		cells_exceeding_tolerance <- terra::global(abs_diff > tolerance, "sum", na.rm = TRUE)[1, 1]

		value_identical <- (
			isTRUE(na_mismatch_count == 0) &&
				isTRUE(cells_exceeding_tolerance == 0)
		)
	} else if (isTRUE(show_progress)) {
		status_message(paste0(prefix, "Geometry mismatch detected; skipping value checks"))
	}

	overall_identical <- (
		geom_identical &&
			(!check_layer_names || layer_names_identical) &&
			value_identical
	)

	result <- list(
		identical = overall_identical,
		geometry_identical = geom_identical,
		layer_names_identical = layer_names_identical,
		value_identical = value_identical,
		tolerance = tolerance,
		na_mismatch_count = na_mismatch_count,
		max_abs_diff = max_abs_diff,
		cells_exceeding_tolerance = cells_exceeding_tolerance,
		layer_names_a = names(r1),
		layer_names_b = names(r2)
	)
	class(result) <- "raster_compare_result"

	if (isTRUE(show_progress)) {
		status_message(
			paste0(
				prefix,
				"Pair complete: identical=", result$identical,
				", geometry_identical=", result$geometry_identical,
				", value_identical=", result$value_identical
			)
		)
	}

	if (isTRUE(verbose)) {
		print(result)
	}

	return(result)
}

#' Print method for compare_two_rasters() output.
#'
#' @param x Object of class "raster_compare_result".
#' @param ... Unused.
print.raster_compare_result <- function(x, ...) {
	cat("Raster Comparison Result\n")
	cat(paste0("- identical: ", x$identical, "\n"))
	cat(paste0("- geometry_identical: ", x$geometry_identical, "\n"))
	cat(paste0("- layer_names_identical: ", x$layer_names_identical, "\n"))
	cat(paste0("- value_identical: ", x$value_identical, "\n"))

	if (!is.na(x$na_mismatch_count)) {
		cat(paste0("- na_mismatch_count: ", x$na_mismatch_count, "\n"))
	}
	if (!is.na(x$max_abs_diff)) {
		cat(paste0("- max_abs_diff: ", x$max_abs_diff, "\n"))
	}
	if (!is.na(x$cells_exceeding_tolerance)) {
		cat(paste0("- cells_exceeding_tolerance: ", x$cells_exceeding_tolerance, "\n"))
	}

	invisible(x)
}

#' Coerce an input collection into a list for list-based comparisons.
#'
#' @param x List, vector, single path, or single SpatRaster.
#' @param label Human-readable object name used for error messages.
#' @return A list of raster inputs.
coerce_raster_collection <- function(x, label) {
	if (inherits(x, "SpatRaster")) {
		return(list(x))
	}

	if (is.list(x)) {
		return(x)
	}

	if (is.atomic(x)) {
		return(as.list(x))
	}

	stop(paste0(label, " must be a list/vector of raster paths or SpatRaster objects."))
}

#' Compare two raster collections pairwise and return a rollup summary.
#'
#' @param rasters_a Vector/list of raster paths or SpatRaster objects.
#' @param rasters_b Vector/list of raster paths or SpatRaster objects.
#' @param tolerance Numeric tolerance for value differences.
#' @param check_layer_names Logical; if TRUE, layer names must match.
#' @param match_by_names Logical; if TRUE, pair by names instead of index.
#' @param error_on_missing Logical; when matching by names, stop if names differ.
#' @param verbose Logical; if TRUE, print a human-readable summary.
#' @return A named list with class "raster_list_compare_result".
compare_raster_lists <- function(
		rasters_a,
		rasters_b,
		tolerance = 0,
		check_layer_names = TRUE,
		match_by_names = FALSE,
		error_on_missing = FALSE,
		verbose = TRUE
) {
	a_list <- coerce_raster_collection(rasters_a, "rasters_a")
	b_list <- coerce_raster_collection(rasters_b, "rasters_b")

	if (length(a_list) == 0 || length(b_list) == 0) {
		stop("Both rasters_a and rasters_b must contain at least one raster.")
	}

	input_count_a <- length(a_list)
	input_count_b <- length(b_list)

	if (match_by_names) {
		a_names <- names(a_list)
		b_names <- names(b_list)

		if (is.null(a_names) || is.null(b_names) || any(a_names == "") || any(b_names == "")) {
			stop("match_by_names = TRUE requires non-empty names on both raster collections.")
		}

		missing_in_b <- setdiff(a_names, b_names)
		missing_in_a <- setdiff(b_names, a_names)
		shared_names <- intersect(a_names, b_names)

		if (error_on_missing && (length(missing_in_b) > 0 || length(missing_in_a) > 0)) {
			stop(
				paste0(
					"Raster collection names do not match. ",
					"Missing in rasters_b: [", paste(missing_in_b, collapse = ", "), "]. ",
					"Missing in rasters_a: [", paste(missing_in_a, collapse = ", "), "]."
				)
			)
		}

		if (length(shared_names) == 0) {
			stop("No matching raster names were found between rasters_a and rasters_b.")
		}

		a_list <- a_list[shared_names]
		b_list <- b_list[shared_names]
		pair_labels <- shared_names
	} else {
		missing_in_b <- character(0)
		missing_in_a <- character(0)
		if (length(a_list) != length(b_list)) {
			stop("When match_by_names = FALSE, raster collections must have the same length.")
		}

		pair_labels <- as.character(seq_len(length(a_list)))
	}

	n_pairs <- length(a_list)
	pair_rows <- vector("list", n_pairs)
	pair_details <- vector("list", n_pairs)

	if (isTRUE(verbose)) {
		cat("Preparing raster list comparison\n")
		cat(paste0("- input_rasters_a: ", input_count_a, "\n"))
		cat(paste0("- input_rasters_b: ", input_count_b, "\n"))
		cat(paste0("- comparable_pairs: ", n_pairs, "\n"))

		if (match_by_names) {
			cat(paste0("- matching_layers: ", paste(pair_labels, collapse = ", "), "\n"))
			if (length(missing_in_b) > 0) {
				cat(paste0("- layers_missing_in_rasters_b: ", paste(missing_in_b, collapse = ", "), "\n"))
			}
			if (length(missing_in_a) > 0) {
				cat(paste0("- layers_missing_in_rasters_a: ", paste(missing_in_a, collapse = ", "), "\n"))
			}
		}
	}

	for (i in seq_len(n_pairs)) {
		pair_label <- pair_labels[[i]]

		if (isTRUE(verbose)) {
			status_message(paste0("Starting pair ", i, "/", n_pairs, ": ", pair_label))
		}

		pair_start <- Sys.time()

		cmp <- compare_two_rasters(
			raster_a = a_list[[i]],
			raster_b = b_list[[i]],
			tolerance = tolerance,
			check_layer_names = check_layer_names,
			verbose = FALSE,
			progress_label = paste0(i, "/", n_pairs, " ", pair_label),
			show_progress = verbose
		)

		pair_rows[[i]] <- data.frame(
			pair_id = i,
			pair_label = pair_label,
			identical = cmp$identical,
			geometry_identical = cmp$geometry_identical,
			layer_names_identical = cmp$layer_names_identical,
			value_identical = cmp$value_identical,
			na_mismatch_count = cmp$na_mismatch_count,
			max_abs_diff = cmp$max_abs_diff,
			cells_exceeding_tolerance = cmp$cells_exceeding_tolerance,
			stringsAsFactors = FALSE
		)

		pair_details[[i]] <- cmp

		if (isTRUE(verbose)) {
			elapsed <- round(as.numeric(difftime(Sys.time(), pair_start, units = "secs")), 2)
			status_message(
				paste0(
					"Finished pair ", i, "/", n_pairs,
					" (", pair_label, ") in ", elapsed, " seconds",
					"; identical=", cmp$identical
				)
			)
		}
	}

	pair_summary <- do.call(rbind, pair_rows)
	no_missing <- (length(missing_in_b) == 0 && length(missing_in_a) == 0)
	overall_identical <- all(pair_summary$identical) && no_missing

	result <- list(
		identical = overall_identical,
		total_pairs = n_pairs,
		identical_pairs = sum(pair_summary$identical),
		non_identical_pairs = sum(!pair_summary$identical),
		missing_in_rasters_b = missing_in_b,
		missing_in_rasters_a = missing_in_a,
		tolerance = tolerance,
		check_layer_names = check_layer_names,
		match_by_names = match_by_names,
		error_on_missing = error_on_missing,
		pair_summary = pair_summary,
		pair_details = pair_details
	)
	class(result) <- "raster_list_compare_result"

	if (isTRUE(verbose)) {
		print(result)
		if (result$identical) {
			cat("Status: comparison completed successfully; all comparable raster pairs are identical and no layers are missing.\n")
		} else {
			cat("Status: comparison completed with differences; review missing layers and failed pairs in pair_summary.\n")
		}
	}

	return(result)
}

#' Print method for compare_raster_lists() output.
#'
#' @param x Object of class "raster_list_compare_result".
#' @param ... Unused.
print.raster_list_compare_result <- function(x, ...) {
	cat("Raster List Comparison Result\n")
	cat(paste0("- identical: ", x$identical, "\n"))
	cat(paste0("- total_pairs: ", x$total_pairs, "\n"))
	cat(paste0("- identical_pairs: ", x$identical_pairs, "\n"))
	cat(paste0("- non_identical_pairs: ", x$non_identical_pairs, "\n"))

	if (length(x$missing_in_rasters_b) > 0) {
		cat(paste0("- missing_in_rasters_b: ", paste(x$missing_in_rasters_b, collapse = ", "), "\n"))
	}
	if (length(x$missing_in_rasters_a) > 0) {
		cat(paste0("- missing_in_rasters_a: ", paste(x$missing_in_rasters_a, collapse = ", "), "\n"))
	}

	if (x$non_identical_pairs > 0) {
		failed_labels <- x$pair_summary$pair_label[!x$pair_summary$identical]
		cat(paste0("- failed_pairs: ", paste(failed_labels, collapse = ", "), "\n"))
	}

	invisible(x)
}