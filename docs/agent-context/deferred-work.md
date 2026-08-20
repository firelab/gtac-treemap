# Deferred Work & Future Priorities

This document tracks technical debt, future enhancements, and deferred tasks across the `gtac-treemap` repository. As new ideas or lower-priority refactors are identified during development, they should be logged here to ensure they are not lost.

## GTAC Production Scripts
- [ ] **Expand Agent Context:** Build out detailed agent instructions and architecture context for other sub-pipelines, including `rmrs_production_scripts`, `data_delivery_scripts`, and `gee_viz_setup_scripts`.
- [ ] **Speed up `02_create_LF_Disturbance_inputs.R` (strict-parity quick wins):** Remove worker-local VRT rebuild race/redundant I/O, enforce cluster shutdown, disable production-loop plotting, optimize tile mask derivation without changing values, and hoist constant remap objects out of `%dopar%`. Validate with exact raster parity checks (`disturb_year.tif`, `disturb_code.tif`) and stage-level timing before/after.

- [ ] **Heavy-duty I/O refactor for disturbance processing:** Replace disk tile roundtrips with extent-manifest processing, add resumable/atomic tile writes, and reduce merge-time directory scanning. See plan: [`docs/agent-context/lf-disturbance-io-refactor-plan.md`](docs/agent-context/lf-disturbance-io-refactor-plan.md).

- [ ] **Zone-by-zone target data prep:** Explore running entire target data prep pipeline as a zone-first mo, maybe this can help save / optimize processing time by not requiring a mask/crop/load multiple times 

- [ ] *Add future R-pipeline optimization tasks here.*

## Data Delivery Scripts
- [ ] *Placeholder for future Python/GC tasks.*

## GEE Asset Setup & Viz
- [ ] *Placeholder for future Earth Engine scripting tasks.*

## Technical Debt & General Maintenance
- [ ] *Placeholder for general repository health, dependency updates, and cleanup tasks.*
