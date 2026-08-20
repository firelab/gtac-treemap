# Known Bugs and Fixes

This document tracks known bugs, gotchas, tricky edge cases, and their corresponding fixes across the GTAC Treemap repository to retain knowledge across sessions.

## 2026-08-20 - Lineage `TM_*` GeoTIFF Tags Not Persisting After Write

- Symptoms:
	- `04_eval_check_target_layer_lineage_metadata.R` reports widespread missing lineage metadata, often one issue per raster across many zones.
	- Minimal repro shows `terra::metags(rr) <- c("TM_STAGE=...", ...)` appears to succeed in-session, but reopening the file only returns default tags like `AREA_OR_POINT`.
- Root cause:
	- In `production/00_Library/lineageLib.R`, `write_raster_with_lineage()` wrote rasters with `terra::writeRaster()` and then assigned tags through `terra::metags<-`.
	- On this installed `terra`/GDAL stack, that metadata assignment does not reliably persist to the GeoTIFF on disk.
- Fix implemented:
	- Added `persist_raster_metadata_tags()` in `production/00_Library/lineageLib.R`.
	- Switched lineage writes to rewrite metadata through `gdalUtilities::gdal_translate(..., mo = ...)` and atomically replace the raster.
	- Updated `production/02_Target_Data_Prep/04a_repair_target_layer_lineage_metadata.R` to reuse the same helper for backfill repairs.
- Follow-up:
	- Existing rasters written before this fix still need the repair script rerun to backfill `TM_*` tags.

## 2026-08-20 - `target_dir_layer_comparison_plots` Missing During Target Data Eval Setup

- Symptoms:
	- Running `07_eval_plot_target_layer_and_xtable_value_histograms.R` fails with:
		- `object 'target_dir_layer_comparison_plots' not found`
	- Setup messages print successfully from `targetDataProjectInputs()`, but plotting fails when `ggsave()` builds output path.
- Root cause:
	- In `production/02_Target_Data_Prep/targetDataProjectInputs.R`, `target_dir_layer_comparison_plots` was defined inside `target_output_dirs <- list(...)` using another list element name (`target_dir_layer_comparison`) in a glue expression.
	- This pattern is brittle because values inside a single `list(...)` call should not rely on sibling entries for resolution.
- Fix implemented:
	- Create vars after target data list 
		- `target_dir_layer_comparison_plots`
	- For future dependent paths, there's now a section that computes them after the target layer list

## 2026-08-13 - Target Data Prep CSV Read Failures on UNC Metadata Paths

- Symptoms:
	- Warning from `read.table`/`read.csv`: `invalid input found on input connection` while reading `//afssxgtacnas104/TreeMap/01_Data/02_Landfire/metadata/LF_zones_all_byStudyArea.csv`.
	- Failures surfaced in `02_Target_Data_Prep` runs when zone metadata or zonal reclass tables were read directly from CSV.
- Root cause:
	- UNC-hosted CSV files can include encoding artifacts or embedded NUL bytes, and base CSV readers fail intermittently on those inputs.
	- Re-reading fragile CSV sources for each zonal script increases exposure to parser failures.
- Fix implemented:
	- In `production/00_Library/treemapLib.R`:
		- Expanded `read_resilient_csv()` retry sequence to include `data.table::fread` fallbacks.
		- Added `read_csv_with_rds_cache()` to prefer cached `.rds` and rebuild from resilient CSV read when needed.
		- Added `convert_csv_to_rds_safe()` to explicitly force one-time CSV -> RDS conversion.
	- In `production/02_Target_Data_Prep/targetDataProjectInputs.R`:
		- Added `zone_metadata_rds_path` next to `zone_metadata_path`.
	- In `production/02_Target_Data_Prep/targetDataZonalInputs.R`:
		- Switched zone metadata loading to `read_csv_with_rds_cache()` with required-column validation.
	- In `production/02_Target_Data_Prep/01_crop_and_mask_LF_data_by_zone.R`:
		- Switched zonal reclass CSV read to `read_resilient_csv()`.
- Follow-up:
	- For known-problem CSVs on shared storage, run `convert_csv_to_rds_safe(...)` once and point downstream scripts to the RDS-first loader.

## 2026-08-13 - Recursive Promise Error in `targetDataProjectInputs()` (`{data_dir}` glue evaluation)

- Symptoms:
	- Error during target-data setup: `Failed to evaluate glue component {data_dir}`.
	- Nested cause: `promise already under evaluation: recursive default argument reference or earlier problems?`
- Root cause:
	- Self-referential default arguments in `production/02_Target_Data_Prep/targetDataProjectInputs.R`:
		- `home_dir = home_dir`
		- `data_dir = data_dir`
	- When `data_dir` is first forced by `glue::glue("{data_dir}...")`, R attempts to evaluate the default promise that references itself.
	- The nested helper had the same risk pattern (`lf_version_pather(..., data_dir = data_dir)`).
- Fix implemented:
	- Updated function defaults to non-recursive `NULL` values.
	- Added explicit fallback resolution in `targetDataProjectInputs()`:
		- `arg` -> existing global (`get0`) -> computed `"{home_dir}/01_Data/"` for `data_dir`.
	- Added validation error when `home_dir` cannot be resolved.
	- Updated nested helper to `lf_version_pather(..., data_dir = NULL)` with explicit resolution and validation.
- Follow-up:
	- Prefer this pattern for future helpers instead of self-referential defaults.
	- Keep call sites explicit when possible (`home_dir = home_dir`, `data_dir = data_dir`) to reduce ambiguity.

## 2026-08-12 - Zonal Setup Fails Reading LF Zone Metadata CSV on UNC Path

- Symptoms:
	- `read.table(...): invalid input found on input connection` when loading `LF_zones_all_byStudyArea.csv` from a network path like `//afssxgtacnas104/TreeMap/...`.
	- Failure occurs in zonal environment setup before zone-specific paths are created.
- Root cause:
	- The metadata CSV on shared storage can contain encoding/NUL-byte artifacts (commonly from spreadsheet re-exports), which causes base `read.csv`/`read.table` to fail on first read.
- Fix implemented:
	- In `production/00_Library/treeMapLib.R`:
		- Added reusable `read_resilient_csv()` (encoding/NUL-aware retry reader).
		- Added reusable `validate_required_columns()` schema guard.
	- In `production/03_Imputation/01_setup_project_env.R`:
		- Added `zone_metadata_rds_path` and preflight creation of `LF_zones_all_byStudyArea.rds` from CSV when missing.
		- Updated required input checks to require the RDS path for downstream stability.
	- In `production/03_Imputation/02_setup_zonal_env.R`:
		- Switched to RDS-first loading (`readRDS`) with CSV fallback through `read_resilient_csv()` and auto-save to RDS.
		- Kept explicit required-column validation for `ZONE_NUM` and `STUDY_AREA`.
	- Data migration:
		- Created `//afssxgtacnas104/TreeMap//01_Data/02_Landfire/metadata/LF_zones_all_byStudyArea.rds` (81 rows) alongside the source CSV.

## 2026-05-15 - Zonal Mosaic Fails on Corrupt TIFF + INT2S Overflow Warning

- Symptoms:
	- `TIFFFetchDirectory` / `TIFFReadDirectory` errors for a zonal imputation TIFF (example: `z37_2023_Production_final_Imputation.tif`).
	- `[vrt] vrt did not use 1 of the 66 files` during mosaic build.
	- `[writeRaster] detected values outside of the limits of datatype INT2S` when exporting mosaic.
	- `dir.create(... already exists)` warning on reruns.
- Root cause:
	- At least one zonal TIFF was unreadable/corrupt on disk.
	- Mosaic export used `INT2S`, but imputation IDs exceeded signed 16-bit range.
	- Output directory creation did not suppress existing-directory warnings.
- Fix implemented:
	- In `production/03_Imputation/05_mosaic_zonal_imputation_rasters_and_build_raster_attribute_table.R`:
		- Added pre-validation of raster readability and skipped unreadable files with messages.
		- Switched mosaic output datatype to `INT4S`.
		- Set `dir.create(..., showWarnings = FALSE)` for idempotent reruns.
		- Added explicit checks for zero inputs / zero valid inputs.
- Follow-up:
	- Recreate any skipped zonal TIFF(s) from `03_Imputation` assembly outputs before final production delivery if full-zone coverage is required.

## 2026-08-12 - Agent Script Runs Fail Because `Rscript` Is Not on PATH

- Symptoms:
	- Terminal returns `Rscript : The term 'Rscript' is not recognized as the name of a cmdlet...` during automated script execution.
	- `Get-Command Rscript` fails even when R is installed.
- Root cause:
	- R is installed, but `Rscript.exe` is not available on the active shell `PATH` for the agent execution context.
	- In PowerShell, calling `r --version` can also invoke history alias behavior instead of an R executable.
- Fix implemented:
	- Detect executable location explicitly (example discovered path: `C:\Program Files\R\R-4.6.0\bin\x64\Rscript.exe`).
	- Run agent-generated scripts with full executable path, e.g.:
		- `& "C:\Program Files\R\R-4.6.0\bin\x64\Rscript.exe" temp_script.R`
	- Avoid relying on `Rscript`/`r` PATH resolution in automation unless PATH is verified first.
- Follow-up:
	- Optional environment hardening: add the chosen R `bin\x64` directory to user/system `PATH` for consistent non-interactive runs.
