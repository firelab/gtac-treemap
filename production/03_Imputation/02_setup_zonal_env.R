### This script is used to set inputs for all steps in the imputation process
## To ensure that all scripts refer to the same input and output products

# Written by: Lila Leatherman (lila.leatherman@usda.gov)

# Last updated: 8/12/26

##################################################################
# CREATE ZONE-SPECIFIC VARIABLES AND PATHS
##################################################################

# Prep zone
#-----------------------------------------#
# zone to run
zone_ids <- build_zone_ids(zone_input)
zone_num <- zone_ids$zone_num
zone <- zone_num
cur_zone <- zone_ids$cur_zone
cur_zone_zero <- zone_ids$cur_zone_zero
rm(zone_ids)

# Load zone metadata
#----------------------------------------#

# Prefer RDS for stable production reads; build from CSV only as fallback.
if (file.exists(zone_metadata_rds_path)) {
  LF_zone_metadata <- readRDS(zone_metadata_rds_path)
} else {
  LF_zone_metadata <- read_resilient_csv(zone_metadata_path)
  saveRDS(LF_zone_metadata, zone_metadata_rds_path)
  message(glue::glue("Created zone metadata RDS fallback at {zone_metadata_rds_path}"))
}

# helpful check to ensure that zone metadata has the required columns
required_zone_cols <- c("ZONE_NUM", "STUDY_AREA")
validate_required_columns(LF_zone_metadata, required_zone_cols, "zone metadata")

# identify which geographic area zone is in
study_area_matches <- LF_zone_metadata %>%
  dplyr::filter(ZONE_NUM == zone_num) %>%
  dplyr::pull(STUDY_AREA)

if (length(study_area_matches) != 1L || is.na(study_area_matches[[1]])) {
  stop(glue::glue(
    "Expected exactly one zone metadata row for zone {zone_num}; found {length(study_area_matches)}."
  ))
}

study_area <- as.character(study_area_matches[[1]])
rm(study_area_matches)

# conditionally set path to zones and projection, based on map area
if(study_area == "CONUS") {
  zones_path = lf_zones_path_CONUS
  zone_output_crs = default_crs
  file_pattern = "US"
} else if(study_area == "AK") {
  zones_path = lf_zones_path_AK
  zone_output_crs = ak_crs
  file_pattern = study_area
} else if(study_area == "HI") {
  zones_path = lf_zones_path_HI
  zone_output_crs = hi_crs
  file_pattern = study_area
} else {
  stop(glue::glue(
    "Unsupported STUDY_AREA '{study_area}' for zone {zone_num}; expected CONUS, AK, or HI."
  ))
}


# Update names and dirs with zone
# -----------------------------------------#

output_name <- glue::glue("{cur_zone_zero}_{output_name}")  
xtable_path_source = glue::glue("{xtable_dir}/x_table_{zone_num}.csv")
target_dir = glue::glue("{target_dir}/{cur_zone_zero}")
raw_outputs_dir = glue::glue("{raw_outputs_dir}/{cur_zone_zero}/")
params_dir <- glue::glue("{raw_outputs_dir}/params/")
assembled_dir = glue::glue("{assembled_dir}/{cur_zone_zero}")
eval_dir <- glue::glue("{eval_dir}{cur_zone_zero}")
tile_dir <- glue::glue("{raw_outputs_dir}raster/tiles/")

# Model artifacts now live under year/project folders.
model_year <- substr(model_version, 1, 4)
if (!grepl("^[0-9]{4}$", model_year)) {
  stop(glue::glue("model_version must start with a 4-digit year, got: {model_version}"))
}

model_project_dir <- glue::glue("{home_dir}03_Outputs/07_Projects/{model_year}/{model_version}")
model_source_dir <- glue::glue("{model_project_dir}/01_Raw_model_outputs/{cur_zone_zero}/model")
model_output_dir <- glue::glue("{project_dir}/01_Raw_model_outputs/{cur_zone_zero}/model")
evt_gp_remap_table_path = glue::glue("{evt_gp_remap_table_dir}/{cur_zone_zero}/evt_gp_remap_table.csv")
params_dir = glue::glue("{raw_outputs_dir}/params/")


# Model inputs / outputs
#----------------------------------#

# build default model path
if(is.na(model_path)) {
  model_name <- glue::glue("{cur_zone_zero}_{model_version_name}_yai_treelist_bin")
  model_dir <- if (isTRUE(model_exists_for_reuse)) {
    model_source_dir
  } else {
    model_output_dir
  }
  model_path <- glue::glue("{model_dir}/{model_name}.RDS")
}
  
# X/Y tables describe this project's reference-table state, even when the
# fitted model is loaded from an older project. Never write them beside a
# reused source model.
project_xytable_dir <- glue::glue("{project_dir}/01_Raw_model_outputs/{cur_zone_zero}/xytables")
xtable_path_model <- glue::glue("{project_xytable_dir}/{output_name}_Xdf_bin.csv")
ytable_path_model <- glue::glue("{project_xytable_dir}/{output_name}_Ydf_bin.csv")

# Create all directories
# ----------------------------------#

# output dir
if (!file.exists(raw_outputs_dir)) {
  dir.create(raw_outputs_dir, recursive = TRUE)
}

#create output directory
if(!file.exists(glue('{raw_outputs_dir}/xytables/'))){
  dir.create(glue('{raw_outputs_dir}/xytables/'))
}

#create output directory
if(!file.exists(glue('{raw_outputs_dir}/model'))){
  dir.create(glue('{raw_outputs_dir}/model'))
}

#create output directory
if(!file.exists(glue('{raw_outputs_dir}/model_eval'))){
  dir.create(glue('{raw_outputs_dir}/model_eval'))
}

#create output directory
if(!file.exists(glue('{raw_outputs_dir}/params'))){
  dir.create(glue('{raw_outputs_dir}/params'))
}

# tile_dir
if(!file.exists(tile_dir)){
  dir.create(tile_dir, recursive = TRUE)
}

# assembled_dir
if(!file.exists(assembled_dir)){
  dir.create(assembled_dir, recursive = TRUE)
}

# create assembled dir if necessary
if(!file.exists(glue::glue('{assembled_dir}/01_Imputation/'))){
  dir.create(glue::glue('{assembled_dir}/01_Imputation/'), recursive = TRUE)
}

# create assembled dir if necessary
if(!file.exists(glue::glue('{assembled_dir}/02_Assembled_vars/'))){
  dir.create(glue::glue('{assembled_dir}/02_Assembled_vars/'), recursive = TRUE)
}

# yai-model evaluation outputs
if(!file.exists(glue::glue('{eval_dir}/00_Model_Evaluation'))) {
  dir.create(glue::glue('{eval_dir}/00_Model_Evaluation'), recursive = TRUE)
}

# Target Layer COmparison Outputs
if(!file.exists(glue::glue('{eval_dir}/01_Target_Layer_Comparison'))) {
  dir.create(glue::glue('{eval_dir}/01_Target_Layer_Comparison'), recursive = TRUE)
}

# OOB outputs
if(!file.exists(glue::glue('{eval_dir}/02_OOB_Manual_Evaluation/figs/'))) {
  dir.create(glue::glue('{eval_dir}/02_OOB_Manual_Evaluation/figs/'), recursive = TRUE)
}

# CV outputs
if(!file.exists(glue::glue('{eval_dir}/03_Cross_Validation/figs/'))) {
  dir.create(glue::glue('{eval_dir}/03_Cross_Validation/figs/'), recursive = TRUE)
}

# Evaluation reports
if(!file.exists(glue::glue('{eval_dir}/04_Eval_Reports'))) {
  dir.create(glue::glue('{eval_dir}/04_Eval_Reports'), recursive = TRUE)
}


# Set up temp directory
#----------------------------------#

ensure_tmp_dir(tmp_dir = tmp_dir, subdirs = "rows")

#remove unused memory
gc()


# # write out params used as table
#------------------------------------------------#
# make params into data frame
params_out <- data.frame(
  project_name,
  output_name,
  cur_zone_zero,
  aoi_name,
  target_data_version,
  ref_data_version,
  model_version,
  model_path,
  xtable_path_source,
  target_dir,
  zone_output_crs
  ) %>%
    bind_rows() %>%
    t() %>%
    data.frame() %>%
    rownames_to_column() %>%
    rename(value = ".",
           param = "rowname") %>%
    select(param, value)

# write out
write.csv(params_out, 
          glue::glue('{params_dir}/{output_name}_paramsTable.csv'))

rm(params_out)

# Make RDS of input parameters used
#---------------------------------------------------------#
saved_zonal_env_objects <- setdiff(ls(), saved_env_exclusions)

save(list = saved_zonal_env_objects, file = glue::glue('{params_dir}/{output_name}_env.RDS'))




