# Script
# Purpose: visualize distribution of target layer values and compare to x-table values

# Authors: 
# Scott Zimmer (scott.zimmer@usda.gov)
# Lila Leatherman (lila.leatherman@usda.gov)

# Inputs:
# - vectors of random samples from target layers, produced by 06_eval_random_samples_of_target_layer_values.R
# - x table

# Outputs:
# - density plots comparing distributions of target layer values and x-table values

#=============================================================================S
# Set up
#----------------------------------------------------#
source("production/02_Target_Data_Prep/00_config.R")
source("production/00_Library/treeMapLib.R")
source("production/02_Target_Data_Prep/targetDataProjectInputs.R")

targetDataProjectInputs(year_input = year_input,
                        study_area = study_area,
                        project_name = project_name, 
                        target_data_version = target_data_version,
                        start_year = 1999,
                        home_dir = home_dir,
                        data_dir = data_dir)

########################################################

# Variable specification for loading sampled target vectors and matching
# x-table columns used in comparison plots.
plot_specs <- data.frame(
  sample_name = c("dc", "dy", "easting", "elevation", "evc", "evh", "northing", "prcp", "slope", "srad", "swe", "tmax", "tmin", "vp", "vpd"),
  xtable_col = c("disturb_code", "disturb_year", "EASTING", "ELEV", "canopy_cover", "canopy_height", "NORTHING", "prcp", "SLOPE", "srad", "swe", "tmax", "tmin", "vp", "vpd"),
  x_label = c("Disturbance Code", "Disturbance Year", "Easting", "Elevation", "EVC", "EVH", "Northing", "Precipitation", "Slope", "Solar Radiation", "Snow Water Equivalent", "Maximum Temperature", "Minimum Temperature", "Vapor Pressure", "Vapor Pressure Deficit"),
  stringsAsFactors = FALSE
)

read_combined_sample_vector <- function(sample_name) {
  sample_paths <- list.files(
    target_dir_layer_comparison,
    recursive = TRUE,
    pattern = paste0("^", sample_name, "\\.rds$"),
    full.names = TRUE
  )

  if (length(sample_paths) == 0) {
    available_samples <- list.files(
      target_dir_layer_comparison,
      recursive = TRUE,
      pattern = "\\.rds$",
      full.names = FALSE
    )

    available_msg <- if (length(available_samples) > 0) {
      paste(head(available_samples, 10), collapse = ", ")
    } else {
      "No .rds files found"
    }

    stop(glue::glue(
      "No sample vectors found for '{sample_name}' under {target_dir_layer_comparison}. Available samples: {available_msg}"
    ))
  }

  unlist(lapply(sample_paths, readRDS), use.names = FALSE)
}

make_density_plot <- function(target_vec, xtable_vec, x_label) {
  if (length(target_vec) == 0 || length(xtable_vec) == 0) {
    stop("Both target_vec and xtable_vec must have at least one value.")
  }

  # Repeat x-table values to target length.
  xtable_vec <- rep(xtable_vec, length.out = length(target_vec))

  plot_df <- data.frame(
    `Target Layer` = target_vec,
    `X-Table` = xtable_vec
  )

  xtable_min <- annotation_custom(
    grid::textGrob(
      label = paste0("X-Table Min = ", round(min(xtable_vec, na.rm = TRUE), 4)),
      x = grid::unit(0.65, "npc"),
      y = grid::unit(0.95, "npc"),
      hjust = 0,
      gp = grid::gpar(cex = 1)
    )
  )

  target_min <- annotation_custom(
    grid::textGrob(
      label = paste0("Target Min = ", round(min(target_vec, na.rm = TRUE), 4)),
      x = grid::unit(0.65, "npc"),
      y = grid::unit(0.9, "npc"),
      hjust = 0,
      gp = grid::gpar(cex = 1)
    )
  )

  xtable_max <- annotation_custom(
    grid::textGrob(
      label = paste0("X-Table Max = ", round(max(xtable_vec, na.rm = TRUE), 4)),
      x = grid::unit(0.65, "npc"),
      y = grid::unit(0.85, "npc"),
      hjust = 0,
      gp = grid::gpar(cex = 1)
    )
  )

  target_max <- annotation_custom(
    grid::textGrob(
      label = paste0("Target Max = ", round(max(target_vec, na.rm = TRUE), 4)),
      x = grid::unit(0.65, "npc"),
      y = grid::unit(0.8, "npc"),
      hjust = 0,
      gp = grid::gpar(cex = 1)
    )
  )

  plot_df %>%
    tidyr::pivot_longer(everything(), values_to = "Value", names_to = "Variable") %>%
    ggplot2::ggplot() +
    ggplot2::geom_density(ggplot2::aes(group = Variable, x = Value, color = Variable), alpha = 0.2, fill = "grey75") +
    ggplot2::theme_bw(base_size = 16) +
    ggplot2::labs(x = x_label, y = "Density") +
    xtable_min +
    target_min +
    xtable_max +
    target_max
}

# Load and preprocess x-table.
xtable_path <- glue::glue("{home_dir}{xtable_path_base}")
xtable <- read.csv(xtable_path)

xtable %<>%
  dplyr::mutate(radians = (pi / 180) * ASPECT,
                NORTHING = cos(radians),
                EASTING = sin(radians)) %>%
  dplyr::mutate(SLOPE = atan(SLOPE / 100) * 180 / pi)

# Address no-aspect issue by setting easting and northing to 0 where slope and aspect are both 0.
xtable$EASTING[xtable$SLOPE == 0 & xtable$ASPECT == 0] <- 0
xtable$NORTHING[xtable$SLOPE == 0 & xtable$ASPECT == 0] <- 0

# Build and save one density plot per variable.
for (i in seq_len(nrow(plot_specs))) {
  sample_name <- plot_specs$sample_name[[i]]
  xtable_col <- plot_specs$xtable_col[[i]]
  x_label <- plot_specs$x_label[[i]]

  if (!xtable_col %in% names(xtable)) {
    stop(glue::glue("Column '{xtable_col}' not found in x-table."))
  }

  target_vec <- read_combined_sample_vector(sample_name)
  xtable_vec <- xtable[[xtable_col]]

  density_plot <- make_density_plot(target_vec = target_vec,
                                    xtable_vec = xtable_vec,
                                    x_label = x_label)

  out_path <- file.path(target_dir_layer_comparison_plots, paste0(sample_name, ".jpg"))
  ggplot2::ggsave(out_path, plot = density_plot, width = 10, height = 6, dpi = 800)

  message(glue::glue("Saved plot: {out_path}"))
}
