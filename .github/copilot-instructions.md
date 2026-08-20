# GTAC Treemap - Overview & Agent Guidance
*Last Updated: 2026-08-20*

This is the centralized agent instruction document for the `gtac-treemap` repository. 

## About this Repository
The `gtac-treemap` repository contains scripts and pipelines used to generate and deliver the "Treemap" geospatial forest layer produced by the Geospatial Technology and Applications Center (GTAC) and Rocky Mountain Research Station (RMRS). It covers data preparation, large-scale spatial imputation, statistical evaluation, and final data delivery tools.

*Note: For now, the agent guidance is focused strictly on the `production` pipeline. Instructions for other folders will be built up over time.*

## Structure Highlight: `production`
The `production` folder uses an R-based machine learning pipeline (likely using *k*-NN or Random Forest frameworks via the `yaImpute` package or similar). It executes sequentially through numerically prefixed folders:
- **00_Library**: Core R functions and reusable libraries.
- **02_Target_Data_Prep**: Geo-processing of predictor variables (LANDFIRE, Daymet climatic data, Disturbance layers).
- **01_Reference_Data_Prep**: Scraping, cleaning, and formatting FIA (Forest Inventory and Analysis) field plot data as training reference sets.
- **03_Imputation**: Execution of the imputation workflows across geographic zones.
- **04_Evaluation_zonal**: Statistical and spatial evaluations (Out-of-Bag stats, cross-validation, plot comparison).
- **05_Assembly**: Mosaicing outputs, building Raster Attribute Tables, and assembling national map products.
- **06_Evaluation_national**: National rollups and annual/zonal accuracy assembly.
- **07_Alternate_Imputations**: Testing iterations (e.g., stochasticity impacts, ridealong fixes).
- **08_Non_production**: Scratch scripts, utilities, and focused exploratory scripts.
- **09_Archived_RMRS_Production_Scripts**: Historical scripts retained for provenance and reference.
- **Documentation**: Includes further details on directory mappings and technical methods.

## Agent Guidelines
1. **geeViz**: When working with geospatial data, utilize the geeViz MCP server. See additional instructions in `docs/geeviz-mcp-instructions.md`.
1. **Tooling Prefixing**: When modifying production logic in `production`, remember these are primarily `R` datasets (`.RDS`, `.RData`) and geospatial raster flows (`.tif`). 
2. **Follow Sequence**: When debugging imputation bugs, agents must track data flow sequentially from `00_Library` → `02_Target_Data_Prep` → `01_Reference_Data_Prep` → `03_Imputation` → `04_Evaluation_zonal` → `05_Assembly` → `06_Evaluation_national`.
3. **Deep Context Location**: For detailed architectural steps, inputs/outputs structure, and exact script purposes, load and read `docs/agent-context/agent-context.md`.
4. **Documentation Sync**: Any changes made to the pipeline should consider updates to `production/Documentation` and inline `.R` script comments.
5. **Changelog Updates**: When you make significant methodological changes or notable refactors, ask the user whether they want a changelog entry. If they say yes, draft a proposed addition for `CHANGELOG.md`. Do not log standard bug fixes, formatting, or minor script adjustments—focus strictly on meaningful modifications to methodology or structure.
6. **Known Bugs Tracker**: Keep a list of known bugs and fixes in `docs/agent-context/known-bugs-and-fixes.md` to retain knowledge across sessions.
7. **Safe Editing**: Never overwrite content blindly. Always read existing content, understand the context, and carefully apply changes.
8. **Recency Tracking**: Whenever you modify this `copilot-instructions.md` file, update the '*Last Updated: [Date]*' line at the top of the file to the current date.

