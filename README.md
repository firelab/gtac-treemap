# gtac-treemap

Repository for TreeMap work performed in collaboration with the USFS Forest Services Information Center Geospatial Office (FSIC-GO, formerly GTAC (Geospatial Technology and Applications Center)), RedCastle Resources, and the Rocky Mountain Research Station (RMRS).

## Overview

TreeMap provides detailed spatial information on forest characteristics including the number of live and dead trees, biomass, and carbon across forested extents of the United States. TreeMap data products use LANDFIRE data as key input layers and are constrained to years when LANDFIRE data is available. 

TreeMap contains 22-band 30 x 30m resolution gridded map images for each year and study area, with each band representing an attribute derived from select Forest Inventory Analysis (FIA) data and one band representing the TreeMap ID (TM_ID). TreeMap products are the output of a Random Forest machine learning algorithm that assigns the most similar FIA plot to each pixel of gridded LANDFIRE input data. The objective is to combine the complementary strengths of detailed-but-spatially-sparse FIA data with less-detailed-but-spatially-comprehensive LANDFIRE data to produce better estimations of forest characteristics at a variety of scales.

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

* **TreeMap Data Explorer:[https://apps.fs.usda.gov/lcms-viewer/treemap.html](https://apps.fs.usda.gov/lcms-viewer/treemap.html) Interactive data exploration and visualization tool for TreeMap data products.
* ![TreeMap Explorer](./docs/img/treemap_explorer_fortypcd.png)
* **TreeMap Raster Data Gateway:** [https://data.fs.usda.gov/geodata/rastergateway/treemap/](https://data.fs.usda.gov/geodata/rastergateway/treemap/) Data download for CONUS-wide attribute layers. 
* ![TreeMap Raster Data Gateway](./docs/img/treemap_rdg_gif.gif)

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