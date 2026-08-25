# Shared lineage helpers for writing GeoTIFF metadata tags.

extract_metag_kv <- function(raster_obj) {
  raster_in <- if (is.character(raster_obj)) terra::rast(raster_obj) else raster_obj
  tag_df <- tryCatch(terra::metags(raster_in), error = function(e) NULL)

  if (is.null(tag_df) || nrow(tag_df) == 0) {
    return(character(0))
  }

  tag_df <- tag_df[!is.na(tag_df$name) & nzchar(tag_df$name), , drop = FALSE]
  paste0(tag_df$name, "=", tag_df$value)
}

normalize_kv_pairs <- function(kv_pairs) {
  if (length(kv_pairs) == 0) {
    return(character(0))
  }

  keys <- sub("=.*$", "", kv_pairs)
  keep_idx <- !duplicated(keys, fromLast = TRUE)
  kv_pairs[keep_idx]
}

kv_to_named_vector <- function(kv_pairs) {
  if (length(kv_pairs) == 0) {
    return(stats::setNames(character(0), character(0)))
  }

  kv_pairs <- normalize_kv_pairs(kv_pairs)

  keys <- sub("=.*$", "", kv_pairs)
  vals <- sub("^[^=]*=", "", kv_pairs)
  stats::setNames(vals, keys)
}

validate_raster_metadata_tags <- function(raster_path,
                                          expected_kv) {
  actual_map <- kv_to_named_vector(extract_metag_kv(raster_path))
  expected_map <- kv_to_named_vector(expected_kv)

  missing_or_mismatched <- names(expected_map)[vapply(names(expected_map), function(key) {
    !key %in% names(actual_map) || !identical(actual_map[[key]], expected_map[[key]])
  }, logical(1))]

  if (length(missing_or_mismatched) > 0) {
    details <- paste(vapply(missing_or_mismatched, function(key) {
      actual_val <- if (key %in% names(actual_map)) actual_map[[key]] else "<missing>"
      glue::glue("{key}: expected '{expected_map[[key]]}', found '{actual_val}'")
    }, character(1)), collapse = "; ")

    stop(glue::glue("Metadata verification failed for {raster_path}. {details}"))
  }

  invisible(TRUE)
}

persist_raster_metadata_tags <- function(raster_path,
                                         metadata_kv,
                                         replace_tm_tags = TRUE) {
  existing_kv <- extract_metag_kv(raster_path)

  if (isTRUE(replace_tm_tags)) {
    existing_kv <- existing_kv[!grepl("^TM_", existing_kv)]
  }

  final_kv <- normalize_kv_pairs(c(existing_kv, metadata_kv))
  metadata_kv <- normalize_kv_pairs(metadata_kv)
  tmp_raster_path <- glue::glue("{raster_path}.tmp_meta.tif")

  if (file.exists(tmp_raster_path)) {
    file.remove(tmp_raster_path)
  }

  tryCatch({
    gdalUtilities::gdal_translate(
      src_dataset = raster_path,
      dst_dataset = tmp_raster_path,
      of = "GTiff",
      mo = final_kv,
      q = TRUE
    )

    if (file.exists(raster_path)) {
      file.remove(raster_path)
    }

    renamed_ok <- file.rename(tmp_raster_path, raster_path)
    if (!isTRUE(renamed_ok)) {
      stop(glue::glue("Failed to rename temp file to final path: {raster_path}"))
    }

    validate_raster_metadata_tags(raster_path, metadata_kv)

    final_kv
  }, error = function(e) {
    if (file.exists(tmp_raster_path)) {
      file.remove(tmp_raster_path)
    }
    stop(e)
  })
}

build_common_tm_lineage_tags <- function(stage,
                                         script_name,
                                         year_input,
                                         study_area,
                                         zone_input,
                                         inherited_tags = character(0),
                                         extra_tags = character(0)) {
  base_tags <- c(
    glue::glue("TM_STAGE={stage}"),
    glue::glue("TM_SCRIPT={script_name}"),
    glue::glue("TM_YEAR={year_input}"),
    glue::glue("TM_STUDY_AREA={study_area}"),
    glue::glue("TM_ZONE={zone_input}")
  )

  normalize_kv_pairs(c(inherited_tags, base_tags, extra_tags))
}

write_raster_with_lineage <- function(raster_obj,
                                      out_path,
                                      datatype,
                                      lineage_tags,
                                      overwrite = TRUE) {
  terra::writeRaster(raster_obj, out_path, datatype = datatype, overwrite = overwrite)

  # Persist lineage using GDAL metadata rewrite because terra::metags<- does not
  # reliably survive a reopen on this stack. Fail fast if tags do not round-trip.
  persist_raster_metadata_tags(out_path, normalize_kv_pairs(lineage_tags), replace_tm_tags = TRUE)
}
