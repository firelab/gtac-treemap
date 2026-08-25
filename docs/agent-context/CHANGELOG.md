# Changelog

All notable methodological changes to the GTAC Treemap project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/). Note that this changelog focuses specifically on **significant methodological changes**, rather than standard bug fixes or minor code adjustments.

## [Unreleased]
### Added
- Initial creation of the Changelog to track methodological shifts and major pipeline updates.

### Changed
- Completed a large production path-reference refactor to align runtime and documentation paths with the reorganized `production/` structure, including migration from legacy `gtac_production_scripts/` references and adoption of updated stage directories (notably `01_Reference_Data_Prep`, `02_Target_Data_Prep`, and `04_Evaluation_zonal`).
- Refactored target-layer preparation in `production/02_Target_Data_Prep/` to strengthen lineage metadata propagation and validation on output rasters.
- Refactored disturbance-layer processing in `production/02_Target_Data_Prep/` to reduce runtime through I/O and parallel-processing workflow improvements while preserving disturbance output parity.
- Refactored `production/03_Imputation/00_pipeline_runner.R` to record step-level execution timing by zone (including skipped/failed states) and export a timestamped run report to each project output directory (`03_Outputs/07_Projects/<year>/<project>/00_Run_Reports/`).
- Updated runner finalization flow so timing reports are written even when the pipeline exits on an error, improving post-failure forensics and reproducibility of run diagnostics.
