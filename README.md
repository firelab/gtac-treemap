# gtac-treemap

Repository for TreeMap work performed in collaboration with the USFS Forest Services Information Center Geospatial Office (FSIC-GO, formerly GTAC (Geospatial Technology and Applications Center)), RedCastle Resources, and the Rocky Mountain Research Station (RMRS).

## Overview

TreeMap provides detailed spatial information on forest characteristics including the number of live and dead trees, biomass, and carbon across forested extents of the United States. TreeMap data products use LANDFIRE data as key input layers and are constrained to years when LANDFIRE data is available. 

TreeMap contains 22-band 30 x 30m resolution gridded map images for each year and study area, with each band representing an attribute derived from select Forest Inventory Analysis (FIA) data and one band representing the TreeMap ID (TM_ID). TreeMap products are the output of a Random Forest machine learning algorithm that assigns the most similar FIA plot to each pixel of gridded LANDFIRE input data. The objective is to combine the complementary strengths of detailed-but-spatially-sparse FIA data with less-detailed-but-spatially-comprehensive LANDFIRE data to produce better estimations of forest characteristics at a variety of scales.

## Getting Started for Code Users

This repository contains the processing code, but not the large LANDFIRE, Daymet, FIA, or generated TreeMap data needed to run it. Run scripts from the repository root so their relative paths resolve correctly.

### 1. Configure local paths

TreeMap production scripts require R 4.6.0 or newer. Required R packages are installed and loaded by `production/00_Library/treemapLib.R`.

Provide machine-specific directories either as the environment variables `TREEMAP_HOME_DIR`, `TREEMAP_DATA_DIR`, `TREEMAP_FIA_DIR`, and optionally `TREEMAP_TMP_DIR`, or create the gitignored file `production/00_Library/setup_dirs.local.R`:

```r
home_dir <- "D:/TreeMap"
data_dir <- "D:/TreeMap/01_Data" # optional; defaults to <home_dir>/01_Data
FIA_dir <- "D:/TreeMap/01_Data/04_FIA"
tmp_dir <- "D:/TreeMap/tmp"      # optional
```

Do not put credentials in the local setup file. Before running a pipeline, update its version, study area, zones, and model settings in `production/02_Target_Data_Prep/00_config.R` or `production/03_Imputation/00_config.R`.

### 2. Supply the external input files

Exact year- and study-area-specific paths are constructed by the configuration scripts. At minimum, the production workflow expects the following files under `home_dir`, `data_dir`, and `FIA_dir`:

| Workflow | Files that must already exist |
|---|---|
| Target-data prep | LANDFIRE EVC, EVH, EVT, aspect, elevation, and slope rasters; annual disturbance `.tif` files; the appropriate LANDFIRE zone shapefile and all of its sidecar files; `01_Data/02_Landfire/metadata/LF_zones_all_byStudyArea.csv` (or `.rds`); the configured zonal EVT-group reclass CSV, such as `01_Data/11_EVG/zonal_evt_gp_reclass_LF2024.csv`; Daymet `prcp`, `srad`, `swe`, `tmax`, `tmin`, `vp`, and `vpd` normal rasters; and the CRS `.prj` files referenced by `targetDataProjectInputs.R`. |
| Imputation | Completed zonal target rasters under `03_Outputs/05_Target_Rasters/<target_data_version>/masked/z##/`; `03_Outputs/06_Reference_Data/<ref_data_version>/01_X_tables_by_zone/x_table_<zone>.csv`; `03_Outputs/06_Reference_Data/v<year>/03_Raster_attributes/TM<year>_RAT_tmid.csv`; LANDFIRE zone metadata; and `<FIA_dir>/06_Coordinates/select_TREEMAP2022_2send/select_TREEMAP2022_2send.csv`. Each target zone also needs its generated `evt_gp_remap_table.csv`. |
| Evaluation and assembly | Outputs from the preceding imputation/evaluation stage. These scripts are downstream steps and are not standalone without those generated products. |

The target-data layout and stage-specific requirements are documented in `production/02_Target_Data_Prep/README.md`. Some reference-data preparation scripts still contain legacy drive-specific paths; review those scripts before running them on a new machine.

### 3. Run the pipeline in order

1. Build target rasters with `production/02_Target_Data_Prep/00_pipeline_runner.R`.
2. Set `dry_run <- TRUE` in `production/03_Imputation/00_pipeline_runner.R` and run it once to check paths and inputs.
3. If preflight succeeds, set `dry_run <- FALSE` and run imputation.
4. Run zonal evaluation, assembly, and national evaluation only after their upstream outputs exist.

### Python data-delivery scripts

The scripts under `data_delivery/` are separate from the R production pipeline. They require Python, the source TreeMap TIFF/DBF or attribute TIFFs selected in each script's user-variable section, and any metadata or symbology templates used by that operation. See `data_delivery/README.md` for per-script inputs and packages. `py_requirements.txt` is an environment snapshot and contains a machine-specific GDAL wheel path; install a GDAL build compatible with the local Python version rather than expecting that path to work on another machine.

## Attributes:

| Attribute | Definition | Units |
|-----------|------------|-------|
| `FORTYPCD` | Forest type code (assigned by FIA algorithm) | — |
| `FLDTYPCD` | Forest type code (assigned in field by FIA crew) | — |
| `STDSZCD` | Stand size code (assigned by FIA algorithm) | — |
| `FLDSZCD` | Stand size code (assigned in field by FIA crew) | — |
| `BALIVE` | Live tree basal area | ft²/acre |
| `CANOPYPCT` | Live canopy cover estimated by FVS routine | % |
| `STANDHT` | Height of dominant trees estimated by FVS routine | ft |
| `ALSTK` | All live tree stocking | % |
| `GSSTK` | Growing-stock stocking | % |
| `QMD` | Stand quadratic mean diameter | in |
| `SDIsum` | Sum of stand density index | — |
| `TPA_LIVE` | Number of live trees per acre | trees/acre |
| `TPA_DEAD` | Number of standing dead trees per acre (DIA ≥ 5 in) | trees/acre |
| `VOLCFNET_L` | Live net volume | ft³/acre |
| `VOLCFNET_D` | Standing dead net volume | ft³/acre |
| `VOLBFNET_L` | Live sawlog volume (International ¼-inch log rule) | board-ft/acre |
| `DRYBIO_L` | Aboveground dry live tree biomass | tons/acre |
| `DRYBIO_D` | Aboveground dry standing dead tree biomass | tons/acre |
| `CARBON_L` | Live aboveground carbon | tons/acre |
| `CARBON_D` | Standing dead carbon | tons/acre |
| `CARBON_DWN` | Down dead carbon (diameter > 3 in); estimated by FIA based on forest type, geographic area, and live tree carbon density | tons/acre |
| `TM_ID` | Unique identifier for each assigned FIA plot; corresponds to FIA `PLT_CN` | — |

## Data Access: 

* **TreeMap Data Explorer:** [https://apps.fs.usda.gov/lcms-viewer/treemap.html](https://apps.fs.usda.gov/lcms-viewer/treemap.html) Interactive data exploration and visualization tool for TreeMap data products.
![TreeMap Explorer](./docs/img/treemap_explorer_fortypcd.png)
* **TreeMap Raster Data Gateway:** [https://data.fs.usda.gov/geodata/rastergateway/treemap/](https://data.fs.usda.gov/geodata/rastergateway/treemap/) Data download for CONUS-wide attribute layers. 
![TreeMap Raster Data Gateway](./docs/img/treemap_rdg_gif.gif)

## Methods

Here's a diagram of the basic modeling flow of TreeMap and how it fits into other data products and workflows. The TreeMap model is a Random Forest model that uses LANDFIRE data as input and FIA data as training data to produce the TreeMap output.

[![TreeMap Methods Diagram](./docs/diagrams/modeling_components.svg)](./docs/diagrams/modeling_components.svg)

## Vintages and Versions

The following TreeMap datasets are maintained or produced by this repository:

| Year | Methods Ver | LANDFIRE Ver | FIADB Ver | Extent     | DOI |
|------|-------------|--------------|-----------|------------|-----|
| 2009 | 1.0         | LF2008       | 1.5.1     | Western US | https://doi.org/10.2737/RDS-2018-0003 |
| 2014 | 2.0         | LF2014       | 1.7.0.01  | CONUS      | https://doi.org/10.2737/RDS-2019-0026 |
| 2016 | 2.1         | LF2016       | 1.9       | CONUS      | https://doi.org/10.2737/RDS-2021-0074 |
| 2020 | 2.2         | LF2020       | 1.9.1     | CONUS      | https://doi.org/10.2737/RDS-2025-0031 |
| 2022 | 2.2         | LF2022       | 1.9.1     | CONUS      | https://doi.org/10.2737/RDS-2025-0032 |
| 2023 | 2.2         | LF2023       | 1.9.1     | CONUS      | https://doi.org/10.2737/RDS-2026-0038 |

## Publications and Methodological Notes

* **Methods 1.0 (2009):** Original methodology, only for western US. Riley et al. 2016. Ecosphere. https://doi.org/10.1002/ecs2.1472
* **Methods 2.0 (2014):** Extended to all CONUS, included more source plots, and inclusion of disturbance as a predictor variable. Riley et al. 2021. Nature Scientific Data. https://doi.org/10.1038/s41597-020-00782-x
* **Methods 2.1 (2016):** Includes disturbance as a response variable. Riley et al. 2022. Journal of Forestry. https://doi.org/10.1093/jofore/fvac022
* **Methods 2.2 (2020, 2022, 2023):** Introduces ride-along problem fix, new suite of Daymet climate variables instead of Landfire climate variables. Earth Systems Science Data, in prep.


## Contact: 
* Contact `sm.fs.treemaphelp@usda.gov` with any questions or specific data requests.