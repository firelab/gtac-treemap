# Known Bugs and Fixes

This document tracks known bugs, gotchas, tricky edge cases, and their corresponding fixes across the GTAC Treemap repository to retain knowledge across sessions.

## 2026-11-30 - Shared Zone and CRS Loaders Were Not Fully Integrated and Could Not Load CRS Resources

- Symptoms:
	- Target-data project setup still duplicated repository zone-path and CRS-selection logic instead of using the shared loaders.
	- Imputation project/zonal setup still loaded zone metadata and selected legacy NAS shapefiles independently.
	- Zonal report generation directly reopened the zone path saved in parameter files, allowing old zone geometry to persist into new reports.
	- `load_crs()` referenced an undefined `LF_version` value when selecting the CONUS projection.
	- Passing projection-file or GeoPackage paths directly to `terra::crs()` produced `[rast] empty srs` for the repository resources.
- Root cause:
	- The new helper functions had not yet replaced all primary production setup and reporting blocks and treated resource paths as CRS objects.
- Fix implemented:
	- `targetDataProjectInputs()` now obtains the selected zone path, metadata paths, and output CRS from `load_zones()` and `load_crs()`.
	- Target-data zonal setup now reuses the metadata object returned by `load_zones()` rather than independently reading the CSV/RDS cache.
	- Imputation project setup now obtains all study-area zone paths and metadata from `load_zones()`; zonal setup resolves the current study area's boundary object and path through the same loader.
	- Imputation zonal setup retains a centralized-loader fallback for saved project environments created before the in-memory metadata object was added.
	- Zonal reports now call `load_zones()` so current repository geometry is used even when an older parameter file contains a legacy `zones_path`.
	- `load_crs()` now validates both inputs, selects projection files from `crs_version`, reads CONUS WKT text explicitly, and extracts Alaska/Hawaii CRS values from loaded vector datasets.
	- `load_zones()` now returns its selected resource paths and points the RDS metadata path to the repository's `data/tabular` resource.
- Verification:
	- All modified primary production R scripts parse successfully with R 4.6.0 and report no editor diagnostics.
	- Repository-backed smoke tests passed for all three study-area zone resources and CRS branches.
	- A temporary-directory integration test confirmed that target project setup exports the shared resource paths and a non-empty output CRS.

## 2026-10-14 - Installing the R `pandoc` Package Did Not Provide Pandoc to `rmarkdown`

- Symptoms:
	- Report rendering failed with `pandoc version 2.8 or higher is required and was not found`.
	- Running `install.packages("pandoc")` reported that the package was in use and would not be installed.
- Root cause:
	- `rmarkdown` requires the external Pandoc executable; installing or updating the R package named `pandoc` does not satisfy that requirement.
	- Neither Pandoc nor Quarto was available on `PATH`, and no bundled RStudio Pandoc executable was present in the standard installation locations.
- Fix implemented:
	- Installed the official Pandoc 3.12.1 portable Windows release under `%LOCALAPPDATA%\Pandoc\pandoc-3.12.1` and added that directory to the user `PATH`.
	- The portable release was used because the existing `winget` package record was stale and its MSI upgrade exited with code 1602 after cancellation.
	- Verified in a fresh R process that `rmarkdown::pandoc_available("2.8")` returned `TRUE` and `rmarkdown::pandoc_version()` returned `3.12.1`.
- Follow-up:
	- Restart VS Code, terminals, and active R sessions after changing `PATH` so they inherit the new environment.
	- Prefer an existing RStudio/Quarto-bundled Pandoc when available; otherwise install the official Pandoc executable rather than the similarly named R package.

## 2026-10-13 - Cross-Validation Failed Because RAT Uppercased `SDIsum`

- Symptoms:
	- Imputation and target-layer comparison completed, but cross-validation failed in `all_of(eval_vars_cat_cont)` because `SDIsum` did not exist.
	- The failure appeared only after the expensive imputation stages had run.
- Root cause:
	- The 2024 RAT builder converted every column name to uppercase, changing the canonical `SDIsum` attribute to `SDISUM`.
	- `load_RAT()` did not restore the canonical spelling, while `attributevars` and downstream evaluation/assembly scripts strictly requested `SDIsum`.
- Fix implemented:
	- `load_RAT()` now normalizes `SDISUM` to `SDIsum` and rejects ambiguous RATs containing both spellings.
	- The RAT builder now preserves `SDIsum` as an explicit exception after standardizing other column names and rejects case-induced duplicate names.
	- Cross-validation and zonal report generation resolve each configured evaluation variable by first trying its canonical spelling and then its uppercase spelling, renaming selected columns back to the configured names for downstream code.
- Recovery:
	- Retain completed imputation outputs. Rerun cross-validation and subsequent report/attribute stages against the existing RAT; rebuilding the model or imputation raster is not required.

## 2026-10-12 - Transient NAS Outage Stopped Imputation and Masked the Original Error

- Symptoms:
	- Imputation completed tiles 1-30, then tile 31 failed with `[writeRaster] path does not exist`.
	- The runner subsequently failed in `file(file, ifelse(append, "a", "w"))` while trying to write its timing report.
	- Parallel workers could remain alive after the tile failure.
- Root cause:
	- The UNC output directory became temporarily unavailable during the long-running tile loop.
	- The timing report used the same unavailable project share and was written outside the runner's pipeline error handler, masking the original Terra condition.
	- Cluster shutdown only occurred on the normal success path.
- Fix implemented:
	- Tile runs now preserve readable existing outputs and keep the manifest's complete expected tile set, allowing an interrupted run to resume only missing tiles.
	- The runner recognizes a manifest with missing tiles and preserves that zone's completed model and X/Y artifacts, while later unstarted zones still build normally.
	- Tile writes use the canonical `tile_dir`, retry bounded transient failures, write to a temporary file, validate it, and rename it atomically.
	- Parallel workers are stopped and the foreach backend is reset on success or failure.
	- Timing-report failures are reported as secondary diagnostics and no longer replace the original pipeline error.
- Recovery:
	- Rerun the normal pipeline after the share is available. Readable tiles 1-30 are preserved and processing resumes with tile 31.

## 2026-10-06 - Imputation Passed `"all"` as a Literal Zone

- Symptoms:
	- Zonal setup did not create `zone_output_crs`, and model preparation failed while projecting coordinates.
	- Timing reports warned that `NAs` were introduced while coercing the zone identifier to an integer.
- Root cause:
	- The imputation runner iterated directly over `zones_list <- "all"` instead of expanding the sentinel to numeric zone IDs.
	- The metadata lookup returned no row for zone `"all"`, so none of the CONUS, Alaska, or Hawaii CRS branches ran.
- Fix implemented:
	- The runner now resolves and validates `zones_list` before entering the zone loop.
	- Zonal setup now canonicalizes zone IDs, requires exactly one metadata match, and rejects unsupported study areas explicitly.
	- The runner now verifies that `zone_output_crs` and the other zone-derived objects exist before model preparation.
- Verification:
	- The edited runner and zonal setup scripts parse successfully and report no editor diagnostics.

## 2026-10-06 - RAT Join Could Not Write to a New Version Directory

- Symptoms:
	- `06_join_rat_to_xtable.r` failed in `write.csv()` with `cannot open the connection` and `No such file or directory`.
	- The configured `v2024/03_Raster_attributes` output directory did not yet exist.
- Root cause:
	- `write.csv()` creates the output file but does not create missing parent directories.
- Fix implemented:
	- The RAT join script now recursively creates the output directory before writing.
	- If directory creation fails, the script stops with a clear error naming the directory.

## 2026-10-05 - Pipeline Had No Setup-Aware Dry-Run Validation

- Symptoms:
	- Operators could not validate a selected run plan, required packages, script syntax, saved parameters, and stage inputs without starting model or raster computation.
	- Saved project/zonal environments could contain stale runner toggles and replace the controls selected at the top of the runner when loaded into the global environment.
- Root cause:
	- The runner had no separate preflight path and serialized broad global environments that included runner-owned state.
- Fix implemented:
	- Added `dry_run` to `production/03_Imputation/00_pipeline_runner.R`.
	- Dry runs execute the lightweight project and zonal environment setup stages, then validate scripts, packages, parameters, input schemas, and planned producer/consumer dependencies.
	- Dry runs do not execute model preparation, imputation, raster assembly, evaluation, report rendering, or attribute assembly, and do not write a timing report.
	- Runner-owned stage/report controls are restored after environment loads and excluded from newly saved environments so stale serialized controls cannot alter the current plan.
	- Added explicit preflight failures for known incompatible plans, including a CSV RAT with `OOB_manual` and the currently inverted standalone condition in attribute assembly.
- Verification:
	- All modified R files parse with R 4.6.0 and report no editor diagnostics.
	- A data-backed zone 66 dry run rebuilt the project/zonal parameter environments and passed preflight without executing computational stages.

## 2026-10-05 - CV Reports Could Not Run Without Rerunning Cross-Validation

- Symptoms:
	- Setting `run_eval_cv <- FALSE` removed `CV` from the shared evaluation-type list.
	- The report-generation loop used that same filtered list, so it could not render a report from an existing CV confusion-matrix artifact.
- Root cause:
	- Evaluation execution and report selection were coupled through one destructively filtered `eval_type_list`.
	- The report script's hard-coded standalone setting could also replace pipeline state when sourced by the runner.
- Fix implemented:
	- Added `run_report_cv` as an independent runner setting.
	- Preserved the configured evaluation allowlist and derived separate `evaluation_type_list` and `report_type_list` objects.
	- CV report generation now reads existing CV artifacts without sourcing or rerunning the cross-validation script when `run_eval_cv <- FALSE` and `run_report_cv <- TRUE`.
	- Report execution now selects pipeline mode automatically when the runner supplies `eval_type_in`.
- Verification:
	- Parse the modified runner, configuration, and report scripts with the production R installation.
	- For a data-backed report-only run, confirm the existing `_CMs_CV.RDS` and `_CV_design.RDS` hashes and timestamps do not change while the CV report is regenerated.

## 2026-10-02 - Reused Model Runs Could Overwrite the Source Project's X/Y Tables

- Symptoms:
	- A newer project configured to reuse an older model resolved `model_path`, `xtable_path_model`, and `ytable_path_model` into the older model-producing project.
	- If model preparation ran, newly assembled reference tables could replace the older project's X/Y CSVs and change `tm_id` assignments used by historical evaluations.
- Root cause:
	- Zonal setup treated the model file and model-input tables as one artifact set rooted at `model_project_dir`.
	- The build script combined table preparation, model fitting, and all three writes, so it could not safely prepare new-project tables independently of the reused model.
- Fix implemented:
	- Reused `model_path` remains in the source model project and is read-only.
	- X/Y output paths now always resolve under the active project's zonal `xytables` directory.
	- In reuse mode, the model preparation stage creates only the active project's X/Y tables and provenance; it does not fit, evaluate, or write the model.
	- Existing complete active-project X/Y pairs are preserved. Incomplete pairs, old-project table paths, missing reused models, and silent overwrites stop the run.
	- New model builds are restricted to unused model/X/Y paths inside the active project unless an explicit overwrite escape hatch is enabled.
- Verification:
	- All modified R scripts parse with R 4.6.0.
	- Policy tests confirmed new-project table preparation, preservation of complete table pairs, rejection of incomplete pairs, and rejection of X/Y paths beside the reused source model.

## 2026-10-02 - Model Runs Did Not Preserve Inputs, Fold Design, or Runtime Provenance

- Symptoms:
	- Cross-validation raw confusion matrices could differ between otherwise similar project reruns, but saved artifacts did not establish whether X/Y table drift, row order, fold membership, RNG state, code, or package versions caused the difference.
	- Individual CV folds could not be replayed independently because only one seed was set before fold generation and no fold membership or per-fold seeds were saved.
- Root cause:
	- Imputation model builds saved the model and exported X/Y tables without a provenance sidecar.
	- CV saved only derived evaluation artifacts; its input hashes, ordered identifiers, fold design, and runtime were transient.
- Fix implemented:
	- Added shared provenance helpers that capture the Git commit SHA and dirty state, SHA-256 file hashes, R and package versions, RNG state, and R session information.
	- New model builds write an adjacent `_provenance.RDS` sidecar containing input/output hashes, the ordered `CN`/`tm_id` crosswalk, model settings, and model seed/RNG state.
	- CV now validates ordered X/Y `tm_id` identity and writes a `_CV_design.RDS` artifact containing pre/post-filter crosswalks, dropped IDs, complete fold membership, and a deterministic seed for each fold.
	- The CV design is updated after successful evaluation with the raw confusion-matrix artifact hash and completion time.
- Verification:
	- All changed R scripts parse with R 4.6.0.
	- A helper smoke test verified Git SHA capture, SHA-256 file hashing, runtime capture, RDS writing, and RDS round-trip behavior.
	- Replayed `z01` using the archived pre-overwrite X/Y tables from the 2022 production rerun and the historical seed-123 single RNG stream.
	- All six raw confusion matrices (`evc`, `evh`, `evt_gp`, `disturb_code`, `disturb_code_bin`, and `disturb_year`) exactly matched the baseline: 487,548 observations each and zero differing cells.
	- The replay proves X/Y table drift fully explains the prior `z01` raw confusion-matrix differences.
- Follow-up:
	- Per-fold independent seeds are new behavior; do not use them when attempting to reproduce a CV artifact generated by the older single-stream implementation.

## 2026-10-01 - Successful Imputation Runner Failed Because `pipeline_error` Was Removed

- Symptoms:
	- Imputation and evaluation completed and printed the success banner and elapsed time.
	- The runner then failed with `Error in eval(ei, envir) : object 'pipeline_error' not found`.
- Root cause:
	- `00_pipeline_runner.R` initialized `pipeline_error` before its outer `tryCatch()` and checked it after writing the timing report so genuine pipeline errors could be rethrown.
	- The per-zone workspace cleanup removed every object not in an explicit whitelist.
	- Because `pipeline_error` was missing from that whitelist, a successful zone removed the sentinel before the final check evaluated it.
- Fix implemented:
	- Added `pipeline_error` to the per-zone cleanup whitelist so the sentinel remains available through the runner epilogue.
	- Retained the existing error handler and final rethrow behavior so genuine pipeline failures still propagate after timing output is written.
- Verification:
	- Parse the runner with the production R installation.
	- Confirm the cleanup preserves a `NULL` sentinel on the success path and a captured condition on the failure path.
	- The next data-backed run should complete without the missing-object error while still surfacing genuine pipeline errors.

## 2026-10-01 - CV Evaluation Report Failed Because `this_proj` Was Undefined

- Symptoms:
	- `TargetLayerComparison` reports rendered successfully, but CV report generation stopped in the supplemental-figure chunk with:
		- `Failed to evaluate glue component {this_proj}`
		- `object 'this_proj' not found`
	- The failure occurred near 80% completion while knitting `04b_zonal_eval_report_generator_modularPlotting.Rmd`.
- Root cause:
	- The Rmd built a shared repository-local figure staging path from `this_proj`.
	- `this_proj` was only initialized by the standalone branch of the report runner, so normal pipeline renders did not provide it.
	- The shared staging directory could also retain stale PNGs between report types or collide with another render.
- Fix implemented:
	- The report runner now creates a unique local figure staging directory beneath `tmpout_dir` for every render and passes it explicitly as the `figure_stage_dir` R Markdown parameter.
	- CV and `OOB_manual` now use one configuration-driven Rmd chunk that stages and includes only figures for the current evaluation type.
	- The runner removes the staging directory in a `tryCatch(..., finally = ...)` block after success or failure.
	- The runner uses the path returned by `rmarkdown::render()` when copying the completed report and checks that the copy succeeds before deleting the temporary document.
- Verification:
	- Parsed the report runner and all R code extracted from the Rmd successfully with R 4.6.
	- Full data-backed CV and `OOB_manual` renders remain the operational end-to-end verification.

## 2026-10-01 - `rmarkdown` Cannot Find Pandoc in New Production Environment Setup

- Symptoms:
	- R Markdown or scripts that depend on `rmarkdown` fail with:
		- `pandoc version 2.8 or higher is required and was not found`
		- `see the help page ?rmarkdown::pandoc_available`
	- Failure is especially common immediately after configuring a new production environment or installing R/RStudio on a new machine.
	- `pandoc.exe` may exist on disk, but `rmarkdown::pandoc_available("2.8")` still returns `FALSE` in non-RStudio R sessions.
- Root cause:
	- `rmarkdown` does not always auto-detect Pandoc in fresh Windows environments, particularly when code is run outside the RStudio IDE.
	- In this case, RStudio bundled a valid Pandoc installation at:
		- `C:\Program Files\RStudio\resources\app\bin\quarto\bin\tools\pandoc.exe`
	- However, `RSTUDIO_PANDOC` was unset, so standalone R sessions could not resolve that Pandoc location.
- Fix implemented:
	- Set the user environment variable `RSTUDIO_PANDOC` to the RStudio Pandoc tools directory:
		- `C:\Program Files\RStudio\resources\app\bin\quarto\bin\tools`
	- Verified success with:
		- `rmarkdown::pandoc_available("2.8") == TRUE`
		- detected Pandoc version `3.8.3`
- Follow-up:
	- Restart VS Code, any open terminals, and any running R sessions after setting the environment variable so they inherit the updated environment.
	- For one-off recovery inside an already-running R session, use:
		- `Sys.setenv(RSTUDIO_PANDOC = "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools")`
	- Treat this as a standard environment check when provisioning a new production machine.

## 2026-09-29 - Imputation Default Tile Selection Only Ran Tile 1

- Symptoms:
	- `04_run_imputation.R` logs `working on tile 1 of 42!` and then immediately finishes the zone.
	- `05_assemble_imputation_rasters.R` fails with a large pixel-count mismatch such as:
		- `Imputed: 3082426`
		- `Target: 69717604`
- Root cause:
	- In `production/03_Imputation/04_run_imputation.R`, the default tile selector used `seq_along(length(tiles))`.
	- `length(tiles)` is a scalar, so `seq_along(length(tiles))` always returns `1` instead of `1:n_tiles`.
	- As a result, only the first tile was imputed unless `which_tiles` was explicitly set.
- Fix implemented:
	- Replaced the selector with `seq_along(tiles)` so the default path includes every tile.
	- Added validation that stops early if `which_tiles` is empty or contains indices outside `1:n_tiles`.
- Follow-up:
	- Remove any partial tile outputs for affected zones before rerunning so assembly only sees a complete, fresh tile set.
	- Assembly now reads an imputation tile manifest and fails before mosaicking if any expected tile files are missing.

## 2026-08-24 - Lineage Tag Key Collisions Cause False Metadata Verification Failures

- Symptoms:
	- `write_raster_with_lineage()` fails in disturbance output writes with errors like:
		- `TM_SCRIPT: expected '01_crop_and_mask_LF_data_by_zone.R', found '02_create_LF_Disturbance_inputs.R'`
	- Failures occur when inherited mask lineage (`extract_metag_kv(zmask_source)`) is combined with current-script lineage in `build_common_tm_lineage_tags()`.
- Root cause:
	- Lineage tags were assembled as character vectors and deduplicated by full string, not by key.
	- When `inherited_tags` and `base_tags` both contained keys like `TM_SCRIPT` but with different values, both entries remained.
	- `kv_to_named_vector()` then preserved duplicate names, leading to ambiguous key lookup during `validate_raster_metadata_tags()`.
- Fix implemented:
	- In `production/00_Library/lineageLib.R`:
		- Added `normalize_kv_pairs()` to deduplicate metadata by key with deterministic precedence (`fromLast = TRUE`, so later tags override earlier ones).
		- Updated `kv_to_named_vector()` to normalize input before conversion.
		- Updated `persist_raster_metadata_tags()` to normalize both final written tags and expected verification tags.
		- Updated `build_common_tm_lineage_tags()` to normalize merged inherited/base/extra tags.
		- Updated `write_raster_with_lineage()` to normalize `lineage_tags` before persistence.
- Follow-up:
	- This prevents inherited `TM_*` values from overriding current script metadata and stabilizes lineage checks in downstream scripts.

## 2026-08-20 - False `First divergence stage` Report in Disturbance Parity Diagnostic

- Symptoms:
	- `diagnose_disturbance_parity.R` logs `First divergence stage: lf_fire_years` even when summary rows show `lf_fire_years` is identical and divergence occurs later (for example at `disturb_year`/`disturb_code`).
- Root cause:
	- In `production/08_Non_production/06_Misc_Testing/diagnose_disturbance_parity.R`, the first-divergence filter used `!isTRUE(compare_summary$identical)`.
	- `isTRUE()` is scalar, so with a full logical column it returns `FALSE`, causing the filter to include all compared rows and incorrectly pick the first stage.
- Fix implemented:
	- Replaced the filter with row-wise logic:
		- `compare_summary$compared & (is.na(compare_summary$identical) | !compare_summary$identical)`
	- This now correctly identifies the first actually non-identical stage.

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
