# Target data download and preparation scripts

## Information on Landfire (LF) dataset used as target data

> The datasets downloaded and prepared with the scripts in this directory adhere closely to the naming conventions described below.

### Naming convention of [LF datasets](https://www.landfire.gov/LFNameConvention)  

See also the [comparison table of LF datasets](https://www.landfire.gov/data/comparison-table)

Here we reproduce this [table](https://www.landfire.gov/data-downloads/documents/README_LF_FileNames.txt):

Year = Typically the latest year of disturbance events included in the version are what the version is named for. For example, the LF 2024 Update is so named because it includes disturbance events from the year 2024.

For the TreeMap data products, we use the EVT, EVH, EVC, and disturbance datasets. 


Version = LANDFIRE version

| Version | Version_name | Decimal | Number | Description | Archived? |
| --- | --- | --- | --- | --- | --- |
| LF 2001 | - | 1.0.5 | - | base map | Yes - available by request or via USGS ScienceBase |
| LF 2008 | - |1.1.0 | - | update to LF 2001 | Yes - available by request |
| LF 2010 | - | 1.2.0 | - | update to LF 2001 | Yes - available by request |
| LF 2012 | - | 1.3.0 | - | update to LF 2001 | Yes - available by request |
| LF 2014 | - |1.4.0 | - | update to LF 2001 | Yes - available by request |
| LF 2016 Remap | LF 2016 | 2.0.0 | 200 | new base map | No |
| LF 2019 Limited Update | LF 2019L | 2.1.0 | 210 | 1st update to LF 2016 Remap | Yes - available by request |
| LF 2020 Update | LF_2020 | 2.2.0 | 220 | 2nd update to LF 2016 Remap | Yes - available by request |
| LF 2022 Update | LF_2022 | 2.3.0 | 230 | 3rd update to LF 2016 Remap | No |
| LF 2023 Update | LF_2023 | 2.4.0 | 240 | 4th update to LF 2016 Remap | No |
| LF 2024 Update | LF_2024 | 2.5.0 | 250 | 5th update to LF 2016 Remap | No |
| LF 2025 Update | LF_2025 | 2.6.0 | 260 | 6th update to LF 2016 Remap | No |


#### Topography datasets (available year: 2020):

| Year   | Aspect | Elevation | Slope (degrees) | 
| ------------- | ------------- |------------- | ------------- | 
| 2020 | US_Topo_LF\<year>_Asp_220_CONUS | US_Topo_LF\<year>_Elev_220_CONUS  | US_Topo_LF\<year>_SlpD_220_CONUS  | 
<br>

#### Climatic variables
As of TreeMap version 2020, We use Daymet climate variables for TreeMap. We use 30year normals for 1980-2010 for Daymet; these don't need to be recalculated every year. They do need to be re-masked according to the EVT groups and forest mask for the contemporary Landfire data. 

---

## TreeMap Target Layer Production Overview

This section describes the production workflow used in `gtac_production_scripts/01_Target_Data_Prep` to build TreeMap target layers from Landfire, disturbance, and Daymet inputs.

### Purpose

Target-layer prep creates standardized, zone-aligned rasters used downstream by imputation and evaluation workflows. Outputs are written by Landfire zone and then optionally assembled into broader mosaics.

### Stage Order (production sequence)

Run scripts in this order:

1. `01_crop_and_mask_LF_data_by_zone.R`
2. `02_create_LF_Disturbance_inputs.R`
3. `03_crop_resample_Daymet_data_by_zone.R`
4. `04_make_national_vrts_and_tifs.R` (assembly step)

Each stage assumes prior stage outputs are present, especially the zonal forest mask products (`evt_gp.tif`, `evt_gp_remap.tif`) created in stage 1.

### Current Configuration Entry Points

The current target prep scripts are configured at script level and through helper functions:

1. Script-level controls in each stage script typically include:
    - `year_input`
    - `study_area`
    - Optional zone start controls (for example `lf_zone_num_start`)
2. Project-level setup is initialized by `targetDataProjectInputs(...)` in `targetDataProjectInputs.R`.
3. Zone-level setup is initialized by `targetDataZonalInputs(zone_input, ...)` in `targetDataZonalInputs.R`.

The current `targetDataProjectInputs(...)` signature is:

`targetDataProjectInputs(year_input, study_area, project_name = NULL, target_data_version = NULL, start_year = 1999, end_year = year_input, home_dir = NULL, data_dir = NULL)`

Behavior notes:

1. Input precedence follows explicit argument, then same-named global, then computed default (when defined).
2. `project_name` defaults to `{year_input}_Production` and `target_data_version` defaults to `v{year_input}` only when neither explicit arguments nor globals are provided.
3. `home_dir` and `data_dir` can be passed explicitly; otherwise the function resolves existing globals and falls back to `home_dir/01_Data/` for `data_dir`.
4. Paths for Landfire vegetation differ by year family (2020 to 2023 vs 2024+), and this logic is encoded in `targetDataProjectInputs.R`.
5. The disturbance and climate scripts currently include their own local run controls and assume stage-1 zonal masks exist.

### What Each Stage Produces

1. Stage 1 (`01_crop_and_mask_LF_data_by_zone.R`):
     - Crops and masks Landfire vegetation and topo layers by zone.
     - Reclassifies EVC and EVH.
     - Builds EVT group mask and zone-specific EVT remap table.
     - Produces core zonal target rasters: `evc`, `evh`, `evt_gp`, `evt_gp_remap`, `evt_name`, `aspect`, `elevation`, `slope`, `northing`, `easting`.

2. Stage 2 (`02_create_LF_Disturbance_inputs.R`):
     - Builds Landfire disturbance year/code layers by zone.
     - Uses stage-1 mask outputs as zonal mask/reference.
     - Writes zonal disturbance rasters (years and class codes, including binary variants).

3. Stage 3 (`03_crop_resample_Daymet_data_by_zone.R`):
     - Crops/reprojects/resamples Daymet normals to match each zonal mask.
     - Produces zonal climate predictors (for example: `prcp`, `srad`, `swe`, `tmax`, `tmin`, `vp`, `vpd`).

4. Stage 4 (`04_make_national_vrts_and_tifs.R`):
     - Builds broader mosaics/VRTs from zone-level outputs.
     - This step should be kept synchronized with the active zonal output convention (`masked`).

## Required Input Data Structure (assumed conventions)

The scripts assume `home_dir` and `data_dir` resolve to a TreeMap data root with the following structure.

### Core Data Root

```text
<home_dir>/
    01_Data/
        02_Landfire/
            metadata/
                LF_zones_all_byStudyArea.csv
            LF_zones/Landfire_zones/
                refreshGeoAreas_041210.shp
                alaska_mapzones.shp
                hawaii_mapzones.shp
            Annual_Disturbance/
                ... yearly disturbance .tif files ...
            LF_200/
            LF_220/
            LF_230/
            LF_240/
            LF_2024/
        05_LCMS/
            00_Supporting/
            01_Threshold_Testing/
        07_Daymet/
            daymet_north_america_normal/
                prcp_normal_1981to2010.tif
                srad_normal_1981to2010.tif
                swe_normal_1981to2010.tif
                tmax_normal_1981to2010.tif
                tmin_normal_1981to2010.tif
                vp_normal_1981to2010.tif
                vpd_normal_1981to2010.tif
        11_EVG/
            zonal_evt_gp_reclass_LF2024.csv
```

### Landfire Vegetation Path Pattern Assumptions

Path patterns are year/version dependent and are resolved in `targetDataProjectInputs.R`.

1. For years `2020` to `2023`, scripts assume `LF_<version>/Vegetation/<layer>/LF<year>_<layer>_<version>_<study_area>/Tif/...` patterns.
2. For `2024+`, scripts assume `LF_<version>/Vegetation/LF<year>_<layer>_<study_area>/Tif/LF<year>_<layer>_<study_area>.tif` patterns.
3. Topography currently assumes LF 220 topo products (for example `LF_220/Topo/.../LC20_*.tif`).

### Zone Metadata Requirements

`LF_zones_all_byStudyArea.csv` must include, at minimum:

1. `ZONE_NUM`
2. `STUDY_AREA`

These fields are required for zonal lookup and zone-to-study-area mapping.

### Expected Intermediate and Output Structure

Target prep writes outputs under:

```text
<home_dir>/03_Outputs/05_Target_Rasters/v<year>/masked/
    z01/
    z02/
    ...
    zNN/
```

Each zone folder is expected to contain core vegetation/topo, disturbance, and climate layers after stages 1 to 3 complete.

## Runtime and Environment Assumptions

1. Scripts are run from repository context so relative script paths resolve.
2. `terra` can use a writable temp workspace (`tmp_dir`) with adequate disk space.
3. The pipeline may use parallel workers in disturbance processing; available RAM should be sized to zone tile count and `ncores`.
4. Zone processing is restartable by editing zone start controls in stage scripts.
5. Year and study-area settings should be kept consistent across stage scripts for a production run.

## Dependency Notes

1. Stage 2 and stage 3 depend on successful stage 1 outputs.
2. Stage 4 depends on complete zone-level outputs and consistent naming.
3. Changing folder naming conventions or LF filename patterns requires updates in `targetDataProjectInputs.R` and possibly assembly scripts.

## Potential Refactor: High-Level Objectives

The current workflow is functional and production-proven. A refactor should prioritize clarity, maintainability, and rerun ergonomics while preserving scientific behavior and output contracts.

1. Preserve methodological behavior:
    - Keep raster-processing logic and output semantics unchanged in the first pass.
    - Treat current stage outputs and naming as compatibility constraints.
2. Separate configuration from orchestration:
    - Consolidate user-editable run controls (year, study area, optional zones, stage toggles) into a clearer config surface.
    - Reduce inline hardcoded run settings at the top of multiple stage scripts.
3. Clarify setup boundaries:
    - Isolate project-level setup (paths, CRS, versions) from execution side effects.
    - Isolate zonal path/metadata setup from temp-dir cleanup and environment mutation.
4. Keep stage scripts thin and readable:
    - Extract per-zone processing blocks into helper functions where practical.
    - Keep top-level stage scripts focused on orchestration and logging.
5. Improve zone-by-zone rerun support:
    - Maintain current zone-loop behavior and provide a clean path to first-class zone-first orchestration later.
    - Keep national assembly as a distinct non-zonal step.
6. Improve runtime stability for large jobs:
    - Adopt memory-conscious practices (for example avoiding full-raster value pulls and ensuring worker cleanup in parallel steps).
    - Make reruns by zone practical without re-running completed zones.

For details and phased scope, see `target_data_prep_refactor_plan.md` in this folder.
