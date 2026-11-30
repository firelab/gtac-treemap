# Shared functions for loading projection information for a given version of Landfire

# Zone data are stored in the repo at data/vector
# Zone metadata are stored in the repo at data/tabular
# Projection data are stored in the repo at data/prj 

get_repo_root = function() {
  # Get the root directory of the repository
  repo_root <- here::here()
  return(repo_root)
}

check_study_area = function(study_area) {
  # Check that study area is valid
  if (!study_area %in% c("CONUS", "AK", "HI")) {
    stop("Invalid study area. Choose 'CONUS', 'AK', or 'HI'.")
  }
}

check_crs_version = function(crs_version) {
  # Check that CRS version is valid.
  if (!crs_version %in% c("tm16", 200, 220, 230, 240, 2024)) {
    stop("Invalid crs_version. Choose from 'tm16', 200, 220, 230, 240, or 2024.")
  }
}

load_zones = function(study_area = "CONUS") {

    # Check that study area is valid
    check_study_area(study_area)
    
    # Get the root directory of the repository
    repo_root <- get_repo_root()

    # path to zone metadata - in local TreeMap repo; relative to repo root
    zone_metadata_path <- glue::glue('{repo_root}/data/tabular/LF_zones_all_byStudyArea.csv')
    zone_metadata_rds_path <- glue::glue('{repo_root}/data/tabular/LF_zones_all_byStudyArea.rds')

    # set path to landfire vector data - in local TreeMap repo; relative to repo root
    lf_zones_path_CONUS <- glue::glue('{repo_root}/data/vector/conus_mapzones.gpkg')
    lf_zones_path_AK <- glue::glue('{repo_root}/data/vector/alaska_mapzones.gpkg')
    lf_zones_path_HI <- glue::glue('{repo_root}/data/vector/hawaii_mapzones.gpkg')

    # load zone data and metadata
    lf_zones_path <- switch(study_area,
                            "CONUS" = lf_zones_path_CONUS,
                            "AK" = lf_zones_path_AK,
                            "HI" = lf_zones_path_HI
                            )

    lf_zones <- sf::st_read(lf_zones_path, quiet = TRUE)
    zone_metadata = readr::read_csv(zone_metadata_path, show_col_types = FALSE)

    return(list(
      lf_zones = lf_zones,
      zone_metadata = zone_metadata,
      lf_zones_path = lf_zones_path,
      zone_metadata_path = zone_metadata_path,
      zone_metadata_rds_path = zone_metadata_rds_path
    ))

}


load_crs = function(study_area = "CONUS", crs_version = 240) {
  
  repo_root <- get_repo_root()

  # Check that study area and CRS version are valid.
  check_study_area(study_area)
  check_crs_version(crs_version)

  # Define paths to CRS files based on the repository structure
  #----------------------------------------------------#
  
  conus_crs_path <- switch(
    as.character(crs_version),
    "tm16" = glue::glue("{repo_root}/data/prj/TreeMap2016_crs.prj"),
    "200" = glue::glue("{repo_root}/data/prj/LF_200_crs.prj"),
    "220" = glue::glue("{repo_root}/data/prj/LF_220_crs.prj"),
    "230" = glue::glue("{repo_root}/data/prj/LF_230_crs.prj"),
    "240" = glue::glue("{repo_root}/data/prj/LF_240_crs.prj"),
    "2024" = glue::glue("{repo_root}/data/prj/LF_2024_crs.prj")
  )

  crs_path <- switch(
    study_area,
    "CONUS" = conus_crs_path,
    "AK" = glue::glue("{repo_root}/data/vector/alaska_mapzones.gpkg"),
    "HI" = glue::glue("{repo_root}/data/vector/hawaii_mapzones.gpkg")
  )

  if (study_area == "CONUS") {
    crs_wkt <- paste(readLines(crs_path, warn = FALSE), collapse = "\n")
    return(terra::crs(crs_wkt))
  }

  return(terra::crs(terra::vect(crs_path)))

}