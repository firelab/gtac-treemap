### This function ( library?) sets up commonly used inputs for the preparation of target data -- at the project level

# Function currently handles variables and implementation; refactor to separate these later (see refactor plan.md )

#' Create environment variables to facilitate target data preparation
#'
#' @param year_input Number; year of model data prep
#' @param study_area String; options: "CONUS", "AK", "HI
#' @param project_name Name that will be assigned to output folders and files; default is'`year_input`_Production' 
#' @param start_year Number; default value = 1999
#' @param end_year Number; default value = `year_input`
#' @param home_dir String; path to TreeMap home directory
#' @param data_dir String; path to TreeMap data directory

#'
#' @return Environment variables for target data preparation
#' @export
#'
#' @examples 

targetDataProjectInputs <- function(year_input,
                                    study_area,
                                    project_name = NULL,
                                    target_data_version = NULL,
                                    start_year = 1999,
                                    end_year = year_input,
                                    home_dir = NULL,
                                    data_dir = NULL
                                    ) {

  project_name <- resolve_required_input(
    value = project_name,
    arg_name = "project_name",
    caller_name = "targetDataProjectInputs",
    default = glue::glue('{year_input}_Production')
  )

  target_data_version <- resolve_required_input(
    value = target_data_version,
    arg_name = "target_data_version",
    caller_name = "targetDataProjectInputs",
    default = glue::glue('v{year_input}')
  )

  home_dir <- resolve_required_input(
    value = home_dir,
    arg_name = "home_dir",
    caller_name = "targetDataProjectInputs"
  )

  data_dir <- resolve_required_input(
    value = data_dir,
    arg_name = "data_dir",
    caller_name = "targetDataProjectInputs",
    default = glue::glue('{home_dir}/01_Data/')
  )
   
  year <- year_input
  
  # # default crs for output products - for CONUS
  # #options include: "lcms_crs", "lf200_crs", "lf220_crs", "lf230_crs", "tm16_crs"
  #default_crs_name <- "lf240_crs"
  
  #project name
  project_name <<- project_name 
  
  # target data version
  target_data_version <<- target_data_version
  
  # set year range
  start_year <<- start_year
  end_year <<- end_year
  
  ###################################################################
   
  #-----------------------------------------------------#
  
  # set landfire version
  
  # VEG
  LFveg_yearDict <- list("2016" = 200,
                         "2020" = 220,
                         "2022" = 230,
                         "2023" = 240,
                         "2024" = 2024)
  
  LF_year <- as.character(year)
  LF_version <<- LFveg_yearDict[[as.character(LF_year)]]
  
  # set current modeling year (for years since disturbance)
  model_year <<- as.integer(year_input)
  
  # Create abbreviations that will be used in making paths
  year_short <- substr(year, 3, 4)
  
  # Data Inputs - less likely to change
  #---------------------------------------------------------#
  
  #build year list
  year_list <<- seq(start_year, end_year, 1)
  
  # path to zone metadata
  # relative to home_dir
  zone_metadata_path <<- glue::glue('{data_dir}02_Landfire/metadata/LF_zones_all_byStudyArea.csv')
  zone_metadata_rds_path <<- glue::glue('{data_dir}02_Landfire/metadata/LF_zones_all_byStudyArea.rds')
  
  # set path to landfire vector data
  lf_zones_path_CONUS <- glue::glue('{data_dir}/02_Landfire/LF_zones/Landfire_zones/refreshGeoAreas_041210.shp')
  lf_zones_path_AK <- glue::glue('{data_dir}/02_Landfire/LF_zones/Landfire_zones/alaska_mapzones.shp')
  lf_zones_path_HI <- glue::glue('{data_dir}/02_Landfire/LF_zones/Landfire_zones/hawaii_mapzones.shp')
  
  ###################################################################################

  
  # Function to set paths to landfire rasters and zones based on year and study area
  lf_version_pather = function(year = year,
                                LF_version = LF_version,
                                study_area = study_area,
                                data_dir = NULL) {

    data_dir <- resolve_required_input(
      value = data_dir,
      arg_name = "data_dir",
      caller_name = "lf_version_pather"
    )

    # The following paths are the same for all years
    # --------------------------------------------------------------------
    # base directories
    lf_dist_dir <<- glue::glue('{data_dir}02_Landfire/Annual_Disturbance/')
    lf_veg_dir <<- glue::glue("{data_dir}/02_Landfire/LF_{LF_version}/Vegetation/")
    lf_topo_dir <<- glue::glue("{data_dir}/02_Landfire/LF_220/Topo/")
    lcms_dir <- glue::glue('{data_dir}05_LCMS/01_Threshold_Testing/01_Raw/02_Raw_Probabilities/')

    # topo layer directories 
    elev_path <<- glue::glue('{lf_topo_dir}/Elev/LF2020_Elev_220_CONUS/Tif/LC20_Elev_220.tif')
    slopeP_path <<- glue::glue('{lf_topo_dir}/SlpP/LF2020_SlpP_220_CONUS/Tif/LC20_SlpP_220.tif')
    slopeD_path <<- glue::glue('{lf_topo_dir}/SlpD/LF2020_SlpD_220_CONUS/Tif/LC20_SlpD_220.tif')
    asp_path <<- glue::glue('{lf_topo_dir}/Asp/LF2020_Asp_220_CONUS/Tif/LC20_Asp_220.tif')

    # The following paths are specific to the year 
    if(year < 2024 & year >= 2020)  {
      evc_path <<- glue::glue("{lf_veg_dir}/EVC/LF{year}_EVC_{LF_version}_{study_area}/Tif/LC{year_short}_EVC_{LF_version}.tif")
      evh_path <<- glue::glue("{lf_veg_dir}/EVH/LF{year}_EVH_{LF_version}_{study_area}/Tif/LC{year_short}_EVH_{LF_version}.tif")
      evt_path <<- glue::glue("{lf_veg_dir}/EVT/LF{year}_EVT_{LF_version}_{study_area}/Tif/LC{year_short}_EVT_{LF_version}.tif")
    }        

    else if(year >= 2024) {
      # example path: "\\afssxgtacnas104\TreeMap\01_Data\02_Landfire\LF_2024\Vegetation\LF2024_EVC_CONUS\Tif\LF2024_EVC_CONUS.tif"
      evc_path <<- glue::glue("{lf_veg_dir}LF{year}_EVC_{study_area}/Tif/LF{year}_EVC_{study_area}.tif")   
      evh_path <<- glue::glue("{lf_veg_dir}LF{year}_EVH_{study_area}/Tif/LF{year}_EVH_{study_area}.tif")
      evt_path <<- glue::glue("{lf_veg_dir}LF{year}_EVT_{study_area}/Tif/LF{year}_EVT_{study_area}.tif")                 
      }

                                }
  
  # Run pather
  #--------------------------------------------------------#
  lf_version_pather(year = year,
                    LF_version = LF_version,
                    study_area = study_area,
                    data_dir = data_dir)

  # Load CRS
  #----------------------------------------------------#
  
  default_crs_name = glue::glue('lf{LF_version}_crs')
  
  # load lcms projections
  lcms_crs <- terra::crs(glue::glue("{data_dir}05_LCMS/00_Supporting/lcms_crs_albers.prj"))
  # load treemap projections
  tm16_crs <- terra::crs(glue::glue("{data_dir}01_TreeMap2016_RDA/04_CRS/TreeMap2016_crs.prj"))
  lf200_crs <- terra::crs(glue::glue("{home_dir}/01_Data/02_Landfire/LF_200/CRS/LF_200_crs.prj"))
  lf220_crs <- terra::crs(glue::glue("{home_dir}/01_Data/02_Landfire/LF_220/CRS/LF_220_crs.prj"))
  lf230_crs <- terra::crs(glue::glue("{home_dir}/01_Data/02_Landfire/LF_230/CRS/LF_230_crs.prj"))
  lf240_crs <- terra::crs(glue::glue("{home_dir}/01_Data/02_Landfire/LF_240/CRS/LF_240_crs.prj"))
  lf2024_crs <- terra::crs(glue::glue("{home_dir}/01_Data/02_Landfire/LF_2024/CRS/LF_2024_crs.prj"))
  ak_crs <- terra::crs(glue::glue("{home_dir}/01_Data/02_Landfire/LF_zones/Landfire_zones/alaska_mapzones.prj"))
  hi_crs <- terra::crs(glue::glue("{home_dir}/01_Data/02_Landfire/LF_zones/Landfire_zones/hawaii_mapzones.prj"))
  default_crs <- eval(parse(text = default_crs_name))
  
  
  #########################################################################
  
  #set paths to zones and projection, based on map area
  if(study_area == "CONUS") {
    lf_zones_path <<- lf_zones_path_CONUS
    output_crs <<- default_crs
    file_pattern <<- "US"
  } else if(study_area == "AK") {
    lf_zones_path <<- lf_zones_path_AK
    output_crs <<- ak_crs
    file_pattern <<- study_area
  } else if(study_area == "HI") {
    lf_zones_path <<- lf_zones_path_HI
    output_crs <<- hi_crs
    file_pattern <<- study_area
  } else {message("enter a valid field for 'study_area'. Options are: 'CONUS', 'HI', 'AK'")}
  
  # Build full path to zonal EVT GP reclassifications
  zonal_evt_gp_reclass_path <<- glue::glue("{home_dir}/{zonal_evt_gp_reclass_path_base}")
  
  # Export data directories
  #----------------------------------------------------#
  
  # where version-specific inputs and outputs will live
  project_dir <<- glue::glue('{home_dir}/03_Outputs/07_Projects/{year}/{project_name}/')

  # Define and export target output directories.
  target_output_dirs <- list(
    target_dir = glue::glue("{home_dir}/03_Outputs/05_Target_Rasters/{target_data_version}/"),
    target_dir_mask = glue::glue("{home_dir}/03_Outputs/05_Target_Rasters/{target_data_version}/masked/"),
    target_dir_eval = glue::glue("{home_dir}/03_Outputs/05_Target_Rasters/{target_data_version}/eval/"),
    target_dir_layer_comparison = glue::glue("{home_dir}/03_Outputs/05_Target_Rasters/{target_data_version}/eval/Value_Comparison_X_table_Target_Layers/target_layer_vectors/"),
    target_dir_layer_pixel_counts = glue::glue("{home_dir}/03_Outputs/05_Target_Rasters/{target_data_version}/eval/layer_pixel_counts/"),
    target_dir_vrts = glue::glue("{home_dir}/03_Outputs/05_Target_Rasters/v{year_input}/national_vrts/"), 
    target_dir_vrt_tifs = glue::glue("{home_dir}/03_Outputs/05_Target_Rasters/v{year_input}/national_tifs/")

  )

  list2env(target_output_dirs, envir = environment())
  list2env(target_output_dirs, envir = .GlobalEnv)
  
  # Build vars dependent on on target output dirs:
  dependent_output_dirs <- list(
    evt_gp_remap_table_path = target_dir_mask,
    target_dir_layer_comparison_plots = glue::glue("{target_dir_layer_comparison}/plots/")
  )
  list2env(dependent_output_dirs, envir = environment())
  list2env(dependent_output_dirs, envir = .GlobalEnv)


  # Make RDS of input parameters used
  #---------------------------------------------------------#
  
  # Export to scripts folder for easy access
  # over-writes by default
  #save(list = ls(), file = glue::glue('{this.path::this.dir()}/params/{target_data_version}_target_data_inputs.RDS'))
  
  # Create all directories
  # ----------------------------------#

  for (dir_path in unname(target_output_dirs)) {
    if (!file.exists(dir_path)) {
      dir.create(dir_path, recursive = TRUE)
    }
  }
  
  # Do a gut-check print of all paths and variables
  message("Target Data Project Inputs:")
  message(glue::glue("zones to run: {zones_to_run}"))
  message(glue::glue("home_dir: {home_dir}"))
  message(glue::glue("data_dir: {data_dir}"))
  message(glue::glue("project_dir: {project_dir}"))
  message(glue::glue("target_dir: {target_dir}"))
  message(glue::glue("target_dir_mask: {target_dir_mask}"))
  message(glue::glue("year: {year}"))
  message(glue::glue("study_area: {study_area}"))
  message(glue::glue("LF_version: {LF_version}"))
  message(glue::glue("evc_path: {evc_path}"))
  message(glue::glue("evh_path: {evh_path}"))
  message(glue::glue("evt_path: {evt_path}"))
  message(glue::glue("zonal_evt_gp_reclass_path: {zonal_evt_gp_reclass_path}"))
  message(glue::glue("overwrite target layers: {overwrite_target_layers}"))

}
