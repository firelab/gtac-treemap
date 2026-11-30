#' Create environment variables to facilitate target data preparation
### This function ) sets up commonly used inputs for the preparation of target data -- at the project level

# Written by Lila Leatherman (lila.leatherman@usda.gov)
# Last updated: 8/13/26

#' @param zone_input Number; Landfire zone currently being worked on
#'
#' @return Environment variables for target data preparation
#' @export
#'
#' @examples 
targetDataZonalInputs <- function(zone_input,
                                  aoi_name = NA,
                                  aoi_path = NA,
                                  zone_metadata = NULL,
                                  zone_metadata_rds_path = NULL, 
                                  target_dir_mask = NULL, 
                                  tmp_dir = NULL  
                                  ) {

  zone_metadata <- resolve_required_input(
    value = zone_metadata,
    arg_name = "zone_metadata",
    caller_name = "targetDataZonalInputs"
  )

  zone_metadata_rds_path <- resolve_required_input(
    value = zone_metadata_rds_path,
    arg_name = "zone_metadata_rds_path",
    caller_name = "targetDataZonalInputs"
  )

  target_dir_mask <- resolve_required_input(
    value = target_dir_mask,
    arg_name = "target_dir_mask",
    caller_name = "targetDataZonalInputs"
  )

  tmp_dir <- resolve_required_input(
    value = tmp_dir,
    arg_name = "tmp_dir",
    caller_name = "targetDataZonalInputs"
  )

  zone = zone_input

  ##################################################################
  # CREATE ZONE-SPECIFIC VARIABLES AND PATHS
  ##################################################################
  
  # Prep zone
  #-----------------------------------------#
  
  zone_num <- as.numeric(zone)
  
  # Set zone identifiers 
  zone_ids <- build_zone_ids(zone_num)
  cur_zone <- zone_ids$cur_zone
  cur_zone_zero <- zone_ids$cur_zone_zero
  
  # Load zone metadata
  #----------------------------------------#

  LF_zone_metadata <- zone_metadata
  validate_required_columns(
    LF_zone_metadata,
    c("ZONE_NUM", "STUDY_AREA"),
    "zone metadata"
  )
  
  # identify which geographic area zone is in 
  study_area <- LF_zone_metadata %>%
    dplyr::filter(ZONE_NUM == zone_num) %>%
    dplyr::select(STUDY_AREA) %>%
    toString()
  
  # Update dirs with zone
  # -----------------------------------------#
  
  # Set folder paths
  target_dir_mask_z <<- glue::glue('{target_dir_mask}/{cur_zone_zero}/')
  
  # Directory where EVT_GP remap table will be located
  evt_gp_remap_table_path <<- target_dir_mask_z
  
  # set aoi_name field if it doesn't already exist via aoi subset
  if(is.na(aoi_name)) {
    aoi_name <- ""
  }

  ensure_tmp_dir(tmp_dir = tmp_dir, subdirs = "lf", clear = TRUE)
  
  
  # Create all directories
  # ----------------------------------#
  
  if(!file.exists(target_dir_mask_z)) {
    dir.create(target_dir_mask_z, recursive = TRUE)
  }
  
  # Make RDS of input parameters used
  #---------------------------------------------------------#
  #save(list = ls(), file = glue::glue('{target_dir_z}/params/{cur_zone_zero}_env.RDS'))

}
