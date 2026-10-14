# Zonal TreeMap Cross-Validation
# Written by Lila Leatherman (lila.leatherman@usda.gov)

# Last updated: 8/15/2024


# In this script: 
# Performs k-fold cross-validation on yaImpute model
# Returns confusion matrices for categorical response vars
# Returns scatterplots for continuous attribues
# ### REQUIRES CURRENT RAT FOR COMPLETE ACCURACY OF CONTINUOUS ATTRIBUTES

###########################################################################
# Set inputs
###########################################################################

# Specific inputs
#-----------------------------------------------------#

# remove any CNs with EVT_GPs that are < thresh of total
evt_pct_thresh <- .3

# choose number of folds
k = 10

# fixed seed ensures the same observations are assigned to folds across runs
cv_seed <- 123

# Set FALSE only to replay CV artifacts created by the historical single-stream
# RNG implementation. Future production runs should retain the TRUE default.
if (!exists("cv_use_per_fold_seeds", inherits = FALSE)) {
  cv_use_per_fold_seeds <- TRUE
}

# list variables to evaluate
eval_vars_cat <- c("evc", "evh", "evt_gp", "disturb_code", "disturb_code_bin", "disturb_year")
#eval_vars_cat <- c(yvars, "disturb_code", "evt_gp")

eval_vars_cont <- attributevars

eval_vars_cat_cont <- c(eval_vars_cat, eval_vars_cont)

# Set inputs manually - if running standalone
#-----------------------------------------------------#

standalone <- "N"
cur_zone_zero_standalone <- "z01"
year_standalone <- 2020
project_name_standalone <- glue::glue("{year_standalone}_Production_newXtable")


#####################################################################
# Load data
####################################################################

# Set inputs manually - if running standalone
#-----------------------------------------------------#

if(standalone == 'Y') {
  
  # assign main variables
  cur_zone_zero <- cur_zone_zero_standalone
  year <- year_standalone
  
  this_proj <- this.path::this.proj()
  this_dir <- this.path::this.dir()
  
  ## load treemap library
  lib_path = glue::glue('{this_proj}/production/00_Library/treeMapLib.R')
  source(lib_path)
  
  #load settings for zone
  zone_settings <- glue::glue("{home_dir}/03_Outputs/07_Projects/{project_name_standalone}/01_Raw_model_outputs/{cur_zone_zero}/params/{cur_zone_zero}_{project_name_standalone}_env.RDS")
  
  load(zone_settings)
  
  # load library again in case functions have been updated since initial creation of RDS
  source(lib_path)
}

message("Loading data for cross-validation")

# Load imputation model
# ---------------------------------------------------------- #


# load model
yai <- readr::read_rds(model_path)


# Load the exported model X and Y tables
# ---------------------------------------------------------- #

# Hash the exact serialized tables before parsing or filtering them.
cv_input_file_hashes <- tm_file_hashes(c(
  x_table = xtable_path_model,
  y_table = ytable_path_model,
  model = model_path
))

# load exported model X table
model_xtable <- read.csv(xtable_path_model)

# load Y_df 
Y_df <- read.csv(ytable_path_model)  

if (!identical(as.character(model_xtable$tm_id), as.character(Y_df$tm_id))) {
  stop("Cross-validation X and Y tables do not have identical ordered tm_id values.")
}

if (anyDuplicated(model_xtable$tm_id) || anyNA(model_xtable$tm_id)) {
  stop("Cross-validation tm_id values must be present and unique.")
}

cv_prefilter_crosswalk <- data.frame(
  CN = as.character(model_xtable$CN),
  tm_id = as.character(model_xtable$tm_id),
  stringsAsFactors = FALSE
)

# Identify Groups that comprise less than the threshold pct of total
gps_to_drop <- model_xtable %>%
  group_by(evt_gp_remap) %>%
  summarize(n = n(),
            total = nrow(model_xtable),
            pct = 100 * (n/total)) %>%
  filter(pct < evt_pct_thresh) %>%
  select(evt_gp_remap) %>% 
  mutate(evt_gp_remap = as.integer(evt_gp_remap)) %>%
  as.list()

# remove EVT-GPs from the model X/Y tables and drop levels
model_xtable %<>% filter(evt_gp_remap %notin% gps_to_drop) %>%
  droplevels()

Y_df %<>% filter(evt_gp_remap %notin% gps_to_drop) %>%
  droplevels()

if (!identical(as.character(model_xtable$tm_id), as.character(Y_df$tm_id))) {
  stop("Filtered cross-validation X and Y tables do not have identical ordered tm_id values.")
}

cv_ordered_crosswalk <- data.frame(
  CN = as.character(model_xtable$CN),
  tm_id = as.character(model_xtable$tm_id),
  stringsAsFactors = FALSE
)

# apply row names - must be treemap id
# important to do this AFTER all other data frame processing
row.names(model_xtable) <- model_xtable$tm_id
row.names(Y_df) <- Y_df$tm_id


# Load and prep Raster Attribute Table
#-----------------------------------------------------------------#

message("Importing raster attribute table...")
# Using function in 00_Library/load_RAT.R
rat <- load_RAT(rat_path, 
                CN_column = "PLT_CN", 
                ID_column = "TM_ID")

# Join RAT and the exported model X table into rat_x
#-----------------------------------------------------------#

model_xtable %<>%
  dplyr::rename("TM_ID" = tm_id)

# join RAT with X df using CN - because TM_ID varies between versions of TreeMap
# joining by TM_ID will cause an error if joining with an older RAT
rat_x <- rat %>%
  select(-TM_ID) %>%
  right_join(model_xtable, by = "CN")

# Prefer the configured capitalization, then try the all-uppercase field name.
# Naming this vector with the configured names makes select() restore those names
# (for example, SDISUM is selected and renamed to SDIsum for downstream evaluation).
eval_var_columns <- vapply(eval_vars_cat_cont, function(var_name) {
  candidates <- c(var_name, toupper(var_name))
  match_index <- match(TRUE, candidates %in% names(rat_x))
  if (is.na(match_index)) NA_character_ else candidates[[match_index]]
}, character(1), USE.NAMES = FALSE)

missing_eval_vars <- eval_vars_cat_cont[is.na(eval_var_columns)]
if (length(missing_eval_vars) > 0) {
  stop(
    "Cross-validation variables were not found using their configured or uppercase names: ",
    paste(missing_eval_vars, collapse = ", ")
  )
}

names(eval_var_columns) <- eval_vars_cat_cont

rat_x %<>%
  select(CN, TM_ID, all_of(eval_var_columns)) %>%
  # filter to plots with values
  #filter(!is.na(BALIVE)) %>%
  arrange(TM_ID)


######################################################################
# Run cross-validation
######################################################################


# Set up and run CV model
#-------------------------------------------------#
message(glue::glue("running {k}-fold cross-validation"))

# make folds
set.seed(cv_seed)
folds <- caret::createMultiFolds(y = row.names(model_xtable), k = k, times = 1)

# Each fold gets an independent, recorded seed so it can be replayed alone.
fold_seeds <- stats::setNames(cv_seed + seq_along(folds), names(folds))
all_row_indices <- seq_len(nrow(model_xtable))
fold_membership <- lapply(seq_along(folds), function(i) {
  training_indices <- as.integer(folds[[i]])
  assessment_indices <- setdiff(all_row_indices, training_indices)

  list(
    fold_name = names(folds)[i],
    seed = unname(fold_seeds[i]),
    training_indices = training_indices,
    training_tm_id = cv_ordered_crosswalk$tm_id[training_indices],
    assessment_indices = assessment_indices,
    assessment_tm_id = cv_ordered_crosswalk$tm_id[assessment_indices]
  )
})
names(fold_membership) <- names(folds)

cv_design_path <- file.path(
  eval_dir,
  "03_Cross_Validation",
  glue::glue("{output_name}_CV_design.RDS")
)

cv_design <- list(
  schema_version = "1.0.0",
  artifact_type = "TreeMap cross-validation design",
  status = "initialized",
  created_at_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
  zone = cur_zone_zero,
  output_name = output_name,
  git = tm_git_provenance(),
  files = cv_input_file_hashes,
  prefilter_ordered_cn_tm_id_crosswalk = cv_prefilter_crosswalk,
  ordered_cn_tm_id_crosswalk = cv_ordered_crosswalk,
  dropped_tm_id = setdiff(cv_prefilter_crosswalk$tm_id, cv_ordered_crosswalk$tm_id),
  filtering = list(evt_pct_thresh = evt_pct_thresh, evt_groups_dropped = gps_to_drop),
  folds = list(
    k = k,
    times = 1L,
    generation_seed = cv_seed,
    seed_strategy = if (isTRUE(cv_use_per_fold_seeds)) {
      "independent_per_fold"
    } else {
      "legacy_single_stream"
    },
    per_fold_seeds_applied = isTRUE(cv_use_per_fold_seeds),
    membership = fold_membership
  ),
  runtime = tm_runtime_provenance(c("yaImpute", "randomForest", "caret", "dplyr", "readr"))
)

tm_write_provenance(cv_design, cv_design_path)

cv <- data.frame()

for (i in seq_along(folds)) {
  # for testing
  #i = 1
  print(glue::glue("working on fold {i}"))
  
  # get the subset / fold of obs to include
  fold <- unlist(folds[i])
  
  # subset input data frames
  X_fold <- model_xtable[fold,]
  Y_fold <- Y_df[fold,]
  
  # fit the model
  if (isTRUE(cv_use_per_fold_seeds)) {
    set.seed(fold_seeds[i])
  }
  yai_fold <- yaImpute::yai(X_fold, Y_fold,
                            method = "randomForest",
                            ntree = 250)
  
  # get imputed ids for each id
  yai_out <- yaImpute::foruse(yai_fold, kth = 1)
  
  # rename fields
  yai_out %<>%
    data.frame() %>%
    mutate(ref_id = as.numeric(row.names(yai_out)),
           pred_id = as.numeric(use), 
           fold = i) %>%
    select(ref_id, pred_id, dist, fold) %>%
    data.frame()
  
  # bind to data frame
  cv <- rbind(cv, yai_out)
  
  gc()
  
}

# add id to help with restructuring data
cv$cv_id = row.names(cv)


# get values of attributes 
#--------------------------------------------------------------#

# get predicted attributes
cv_att_pred <- 
  left_join(cv, rat_x,
            by = c("pred_id" = "TM_ID")) %>%
  mutate(dataset = "pred")

cv_att_ref <- 
  left_join(cv, rat_x,
            by = c("ref_id" = "TM_ID")) %>%
  mutate(dataset = "ref") 


# join predicted and reference
p_r <- bind_rows(cv_att_pred, cv_att_ref) %>%
  select(-c(CN)) %>%
  # pivot longer
  pivot_longer(!c(cv_id, ref_id, pred_id, dist, fold, dataset), 
               names_to = "var", values_to = "value") %>%
  mutate(var = factor(var),
         value = round(value, round_dig)) %>%
  arrange(cv_id) 

# #########################################################
# Perform evaluation on results of cross-validation
############################################################

message("performing evaluation for cross-validation")

# Make confusion matrices for each categorical var
#-----------------------------------------------#

# make a container to hold output confustion matrices
cms <- NULL

# loop over variables named at teh top of the script
for (i in eval_vars_cat) {
  
  var_in <- i
  
  print(glue::glue("working on {var_in}"))
  
  # subset to var of interest
  # and transform as necessary 
  d <- 
    p_r %>%
    dplyr::filter(var == var_in) %>%
    select(-c(pred_id, dist, fold, var)) %>%
    pivot_wider(id_cols = cv_id, 
                names_from = dataset, 
                values_from = value) %>%
    dplyr::select(pred, ref)
  
  # get confusion matrices
  cm <- eval_cm_function(d, NA)
  
  # prep outputs
  cm <- list(cm)
  names(cm) <- var_in
  
  if (is.null(cms)) {
    cms <- cm
  } else {
    cms <- c(cms, cm)
  }
  
}

#inspect
cms

# save cms as RDS
write_rds(cms, file = 
            glue::glue('{eval_dir}/03_Cross_Validation/{output_name}_CMs_CV.RDS'))

cv_result_path <- glue::glue(
  '{eval_dir}/03_Cross_Validation/{output_name}_CMs_CV.RDS'
)
cv_design$status <- "completed"
cv_design$completed_at_utc <- format(Sys.time(), tz = "UTC", usetz = TRUE)
cv_design$result_files <- tm_file_hashes(c(confusion_matrices = cv_result_path))
cv_design$fold_model_random_state_after <- tm_rng_state()
tm_write_provenance(cv_design, cv_design_path)

gc()

# Plot continuous variables
# ---------------------------------------------------#

print("working on continuous variables")

# set parameters for continuous var plotting
dodge <- position_dodge(width = 0.6)
text_size <- 4 # 5 for indvidual plots 3 for all plots in grid
percent_x_textPos <- 0.50 # 0.4 for individual plots
percent_y_textPos1 <- 0.99 # 0.96 for individual plots
percent_y_textPos2 <- 0.78 # 0.96 for individual plots
textBoxFill_ratioX <- 0.25
textBoxFill_ratioY <- 0.04
alpha <- 0.05
export_width <- 7 # in inches
export_height <- 4.5 # in inches

for (i in eval_vars_cont) {
  
  # for testing
  #i = 1
  #var_in <- eval_vars_cont[i]
  
  var_in <- i
  
  # Violin plots
  #------------------#
  
  p <- 
    p_r %>%
    filter(var == var_in) %>%
    select(-c(ref_id, pred_id)) %>%
    drop_na() %>%
    ggplot(aes(x = dataset, y = value, fill = dataset))+
    geom_violin(position = dodge)+
    geom_boxplot(width=.1, outlier.shape=NA, position = dodge) + 
    labs(title = glue::glue('{year_input} {cur_zone_zero}: Variation in {var_in} by dataset')) + 
    xlab(var_in) + 
    theme_bw()
  
  print(p)
  
  gc()
  
  # Scatterplots
  #-------------------#
  
  # prep dataset
  p_r2 <- 
    p_r %>%
    filter(var == var_in) %>%
    select(-c(ref_id, pred_id, var)) %>%
    pivot_wider(id_cols = cv_id, 
                names_from = dataset, 
                values_from = value) %>%
    drop_na()
  
  # build an LM
  lm <- lm(pred ~ ref, data = p_r2)
  
  # inspect LM
  # lm$coefficients
  # sum <- summary(lm)
  # sum$r.squared
  
  
  # Parsing the information saved in the model to create the equation to be added to the scatterplot as an expression # https://r-graphics.org/recipe-scatter-fitlines-text
  eqn <- sprintf(
    "italic(y) == %.3g + %.3g * italic(x) * ',' * ~~ italic(r)^2 ~ '=' ~ %.2g * ',' ~~ RMSE ~ '=' ~  %.3g * ',' ~~ MAE ~ '=' ~  %.4g",
    coef(lm)[1],
    coef(lm)[2],
    summary(lm)$r.squared,  # r-squared 
    sqrt(mean(lm$residuals^2)), # https://www.statology.org/extract-rmse-from-lm-in-r/
    mae(na.omit(p_r2$pred), predict(lm))
  )
  
  #eqn
  
  p2 <- p_r2 %>%
    ggplot(aes(x = ref, y = pred)) + 
    geom_abline(intercept = 0, color = "red", linewidth = 1, linetype = 2) + 
    geom_point(alpha = alpha) +
    geom_smooth(method = "lm", formula = y~x) +
    labs() + 
    theme_bw() + 
    ggtitle(glue::glue("{year_input} {cur_zone_zero}: CV predicted vs. ref for {var_in}")) + 
    annotate(geom="text",
             x = (max(p_r2$ref)/2),
             y = (percent_y_textPos1*max(p_r2$pred, na.rm = TRUE)),
             label = as.character(eqn),
             parse = TRUE,
             color = "purple",
             size = text_size) 
  
  print(p2)
  
  # save
  ggsave(glue::glue('{eval_dir}/03_Cross_Validation/figs/{year_input}_{cur_zone_zero}_CV_{var_in}_violin.png'),
         plot = p,
         width = export_width, 
         height = export_height)    
  
  # save
  ggsave(glue::glue('{eval_dir}/03_Cross_Validation/figs/{year_input}_{cur_zone_zero}_CV_{var_in}_scatter.png'),
         plot = p2,
         width = export_width, 
         height = export_height) 
  
  gc()
}

message("done with cross-validation!")

#remove unused objects
rm(yai, yai_fold, Y_fold, X_fold, cm, cms, cv, cv_att_pred, cv_att_ref, folds, lm, p, p_r, p_r2, p2, gps_to_drop) # evt_metadata
