# Agent Context: `production`

This document serves as deep-dive contextual memory for AI assistants operating on the GTAC Treemap project, primarily detailing the data flow, architecture, and quirks of the `production` R pipeline.

## Pipeline Overview
The `production` pipeline is responsible for constructing "Treemap," a national spatial surface predicting detailed forest attributes by matching pixel-level environmental variables (targets) to field plot data (references) using statistical imputation. 

The pipeline runs sequentially:

### 1. 00_Library

### 2. 02_Target_Data_Prep

### 3. 01_Reference_Data_Prep

- **Core Scripts**:
  - `01_build_imputation.R`: Initializes the models (using Random Forests/k-NN via packages like `yaImpute`).
  - `02_run_imputation.R`: Runs the models spatially across rasters.
  - `03_assemble_imputation_rasters.R`: Aggregates the predicted tiles into coherent maps.

### 5. 04_Evaluation_zonal
- Conducts automated model assessments.
- `01_target_layer_comparison.R`, `02_oob_evaluation.R`, `03_cross_validation.R`.
- Contains Rmd scripts to autogenerate zonal evaluation reports.

### 6. 05_Assembly
- Finalizes mapping zones into contiguous national outputs.
- Adds categorical descriptive fields to final `.tif` files by generating Raster Attribute Tables (RATs).

### 7. 06_Evaluation_national
- Merges and compares zonal accuracy outputs at annual and national scales.
- Produces aggregate QA tables used for release checks.

### 8. 07_Alternate_Imputations & 08_Non_production
- `07_Alternate_Imputations`: Used for side-by-side comparisons of algorithmic tweaks, such as "ridealong" variables vs standard variables, or analyzing stochastic variance across model iterations.
- `08_Non_production`: For ad-hoc querying, formatting (RDS to Word), investigating specific errors (CV/OOB investigations), and checking edge cases.

### 9. 09_Archived_RMRS_Production_Scripts
- Historical scripts retained for provenance and reference.

## Pre-existing Documentation Note
If you need specifics on historical naming conventions, actual path targets for the HPC or drives, consult files in `production/Documentation/`:
- `Folder Structure - Input Data.md`
- `Folder Structure - Outputs from Imputation.md`
- `Methods.md`