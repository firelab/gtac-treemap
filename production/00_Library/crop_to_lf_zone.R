## Standardized functions to crop a raster to a specified LF zone
# Using the LF zone vector data stored in the TreeMap repository

source("production/00_Library/load_zones_and_prjs.R")

#' Crop a raster to a Landfire zone
#'
#' @examples
#' \dontrun{
#' source("production/00_Library/crop_to_lf_zone.R")
#'
#' zones <- load_zones(study_area = "CONUS")$lf_zones
#' zone_num <- zones$ZONE_NUM[[1]]
#'
#' example_raster <- terra::rast(
#'   ext = terra::ext(zones),
#'   nrows = 100,
#'   ncols = 100,
#'   crs = terra::crs(zones)
#' )
#' terra::values(example_raster) <- seq_len(terra::ncell(example_raster))
#'
#' cropped <- crop_to_lf_zone(example_raster, zone_num, zones)
#' cropped_and_masked <- crop_to_lf_zone(
#'   example_raster,
#'   zone_num,
#'   zones,
#'   mask = TRUE
#' )
#'
#' cropped
#' cropped_and_masked
#' }
crop_to_lf_zone <- function(raster, zone_num, lf_zones, mask = FALSE) {
    
    # load lf_zones data
    if (missing(lf_zones)) {
        lf_zones <- load_zones(study_area = "CONUS")$lf_zones
    }

    # subset to specified LF zone
    lf_zone_single <- lf_zones[lf_zones$ZONE_NUM == zone_num, ]

    # Crop the raster to the specified LF zone
    cropped_raster <- terra::crop(raster, lf_zone_single, mask = mask)

  return(cropped_raster)
}
