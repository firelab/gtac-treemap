library(tidyverse)

options(scipen = 100)

x_table_path <- "//afssxgtacnas104/TreeMap/03_Outputs/06_Reference_Data/v2024/02_X_table_CONUS/X_Table2024.csv"
donor_rat_path <- "//afssxgtacnas104/TreeMap/03_Outputs/06_Reference_Data/v2020/03_Raster_attributes/TM2020_RAT_tmid_contValues.csv"
output_path <- "//afssxgtacnas104/TreeMap/03_Outputs/06_Reference_Data/v2024/03_Raster_attributes/TM2024_RAT_tmid.csv"

ids <- read.csv(x_table_path, colClasses = c(PLT_CN = "character")) |>
  dplyr::select(PLT_CN, TM_ID) |>
  dplyr::distinct()

rat <- read.csv(donor_rat_path, colClasses = c(PLT_CN = "character")) |>
  dplyr::select(-dplyr::any_of(c("TM_ID", "Count")))

stopifnot(!anyDuplicated(ids$PLT_CN))
stopifnot(!anyDuplicated(rat$PLT_CN))

out <- dplyr::left_join(ids, rat, by = "PLT_CN")

# Standardize names while preserving the canonical mixed-case SDIsum attribute.
names(out) <- toupper(names(out))
if (anyDuplicated(names(out))) {
  stop("Uppercasing produced duplicate RAT column names: ",
       paste(unique(names(out)[duplicated(names(out))]), collapse = ", "))
}
names(out)[names(out) == "SDISUM"] <- "SDIsum"

message("Final column names: ", paste(names(out), collapse = ", "))

message("Rows without matching donor attributes: ", sum(!ids$PLT_CN %in% rat$PLT_CN))

output_dir <- dirname(output_path)
if (!dir.exists(output_dir)) {
  dir_created <- dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir_created && !dir.exists(output_dir)) {
    stop("Unable to create output directory: ", output_dir)
  }
}

write.csv(out, output_path, row.names = FALSE, na = "")

message("Output written to: ", output_path)