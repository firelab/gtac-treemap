## Plan: Target Prep Refactor Paths

Recommend a conservative refactor first: keep the existing four stage scripts and current behavior, separate user-editable configuration from setup/orchestration, and extract the inline per-zone processing into reusable helpers. This addresses the clearest maintainability problems now without taking on the higher-risk workflow reshape. Design the cleanup so a later iteration can add a first-class zone runner patterned after 03_Imputation.

**Steps**
1. Phase 1: Baseline and boundaries. Confirm the current 01_Target_Data_Prep stage boundaries remain unchanged: stage 1 crop/mask Landfire + topo, stage 2 disturbance, stage 3 Daymet, stage 4 national assembly. Treat output paths, filenames, and raster semantics as compatibility constraints.
2. Phase 1: Extract a target-prep config surface. Create a single user-editable config entrypoint for year_input, study_area, optional zones_list, and stage toggles, while preserving current defaults. Keep this limited to run control and version selection; do not move processing rules into ad hoc script headers.
3. Phase 1: Separate project setup from side effects. Refactor project-level setup so path derivation, version lookup, CRS selection, and output directory definitions are grouped cleanly apart from package bootstrapping and directory creation. Reduce hidden globals where feasible, but allow transitional globals if needed to avoid breaking downstream scripts.
4. Phase 1: Centralize setup fallback logic in shared helpers. Move repeated explicit-arg/global/default resolution and temp-dir preparation into `treeMapLib.R`, then consume those helpers from project and zonal setup functions before extracting worker logic. Status: partially complete via shared `resolve_required_input()` and `ensure_tmp_dir()` helpers; preserve and extend this pattern rather than reintroducing local `get0()` and inline temp-dir blocks.
5. Phase 1: Separate zonal setup from cleanup/mutation. Refactor zonal setup so zone metadata lookup, zone identifiers, and zonal output paths are isolated from temp-dir deletion, .Renviron writes, and other execution-time side effects. If full removal is too disruptive, fence those side effects behind clearly named setup calls.
6. Phase 1: Extract zone worker helpers. In stage 1 especially, move the substantive raster-processing blocks into named helpers: EVC forest mask prep, EVT GP filtering/reclass/remap, topo masking, and northing/easting derivation. Keep the top-level script as a thin driver around shared setup plus a zone loop.
7. Phase 1: Bring stale assembly assumptions back in sync. Review stage 4 against the current masked output convention so the orchestration layer reflects the outputs actually produced by stages 1 to 3.
8. Phase 2: Optional runner alignment, depends on Phase 1. If the cleanup lands well, introduce a thin target-prep runner modeled after 03_Imputation: config script, project setup script, zonal setup script, and stage runners that source only what they need.
9. Phase 3: First-class per-zone execution, depends on Phase 2. Add optional zones_list support and/or single-zone stage entrypoints so users can rerun one zone without editing loop internals. Keep national assembly as a separate non-zonal stage.

**Relevant files**
- `gtac-treemap/gtac_production_scripts/01_Target_Data_Prep/01_crop_and_mask_LF_data_by_zone.R` - primary refactor target; currently mixes run config, shared raster loading, per-zone orchestration, and zone worker logic.
- `gtac-treemap/gtac_production_scripts/01_Target_Data_Prep/02_create_LF_Disturbance_inputs.R` - second-stage zonal pattern; should stay behaviorally compatible with any new config/setup boundary.
- `gtac-treemap/gtac_production_scripts/01_Target_Data_Prep/03_crop_resample_Daymet_data_by_zone.R` - third-stage zonal pattern; candidate for the same config and runner conventions.
- `gtac-treemap/gtac_production_scripts/01_Target_Data_Prep/04_make_national_vrts_and_tifs.R` - assembly stage; needs review because discovery found it still points at an older output convention.
- `gtac-treemap/gtac_production_scripts/01_Target_Data_Prep/targetDataProjectInputs.R` - current project-level setup; now uses shared input-resolution helpers and remains the primary config/setup cleanup target.
- `gtac-treemap/gtac_production_scripts/01_Target_Data_Prep/targetDataZonalInputs.R` - current zonal setup; now uses shared input-resolution and temp-dir helpers, and remains the primary zonal-boundary cleanup target.
- `gtac-treemap/gtac_production_scripts/00_Library/treemapLib.R` - shared library bootstrap and helper source loading; now also the home for shared setup helpers such as argument/global resolution and temp-dir preparation.
- `gtac-treemap/gtac_production_scripts/03_Imputation/00_pipeline_runner.R` - best orchestration reference for a later target-prep runner.
- `gtac-treemap/gtac_production_scripts/03_Imputation/00_config.R` - best reference for a single config surface.
- `gtac-treemap/gtac_production_scripts/03_Imputation/01_setup_project_env.R` - best reference for one-time project setup.
- `gtac-treemap/gtac_production_scripts/03_Imputation/02_setup_zonal_env.R` - best reference for explicit zonal setup.
- `gtac-treemap/gtac_production_scripts/01_Target_Data_Prep/Target_Data_Eval/04_compare_final_target_layers.R` - useful validation pattern after any refactor.

**Verification**
1. Diff the refactored stage-1 outputs for one representative zone against current outputs: file presence, raster names, dimensions, CRS, NA counts, and key value distributions for evc, evh, evt_gp, and evt_gp_remap.
2. Run stage 1 through stage 3 for a single zone and verify downstream scripts still locate evt_gp_remap.tif and other expected masked outputs without path changes.
3. Smoke-test setup helper precedence: explicit arguments to `targetDataProjectInputs()` and `targetDataZonalInputs()` must override globals, and computed defaults must only apply when neither explicit values nor globals are present.
4. Smoke-test zonal setup helper behavior: `targetDataZonalInputs()` must honor the resolved `zone_metadata_rds_path`, and `ensure_tmp_dir()` must recreate required subdirectories after cleanup.
5. Run the existing comparison/validation workflow in `01_Target_Data_Prep/Target_Data_Eval` for at least one zone to detect semantic drift.
6. Smoke-test stage 4 assembly path assumptions after updating output conventions.
7. If Phase 2 or 3 is taken, verify that a limited zones_list run produces the same per-zone outputs as the legacy full-loop path for the same zone.

**Decisions**
- Selected direction: conservative cleanup first.
- Zone-by-zone execution is not required in this iteration, but the design should leave a clean path to it.
- Included scope: config/orchestration cleanup, clearer setup boundaries, helper extraction, and stale assembly-path review.
- Current status: shared setup fallback resolution and temp-dir side-effect fencing have been centralized; remaining work is to further separate pure derivation from execution-time mutation and extract substantive zone worker logic.
- Excluded from first pass: changing raster algorithms, changing target classification rules, changing disturbance methodology, or forcing a full 03_Imputation-style runner immediately.

**Further Considerations**
1. Refactor argument for: the current target-prep code already behaves zonally, so separating config/setup/worker logic should reduce hidden dependencies and make one-zone reruns straightforward later without changing core science.
2. Refactor argument against: the scripts are already functional and produce costly geospatial outputs, so every architectural change increases regression risk; if immediate maintainability pain is low, a documentation-only cleanup may be cheaper.
3. Alternative path: skip structural changes and instead document the existing four-stage contract plus variable responsibilities; this has the lowest risk but will not materially improve testability or future zone-run ergonomics.
4. Alternative path: go straight to a 03_Imputation-style runner; this improves long-term consistency most, but it bundles readability cleanup with execution-model changes and raises migration risk.

**Memory Efficiency**
1. Current workflow profile: each stage (`01`, `02`, `03`) loops all zones independently. This bounds memory per-zone within a stage, but repeats setup and can retain unnecessary objects between zone iterations if cleanup is inconsistent.
2. Current workflow profile: disturbance prep has the largest memory spike risk because tile-level parallel workers each hold cropped stacks and intermediates; memory scales with `ncores` and tile dimensions.
3. Current workflow profile: Daymet prep currently uses full raster value pulls for pixel-count checks, which can force large in-memory vectors and increase RAM pressure.
4. Zone-first profile: running stage 1 to 3 for one zone, then cleaning up and moving to the next zone, provides a tighter upper bound on live objects and temp products.
5. Zone-first profile: memory gains are strongest when zone-boundary cleanup is explicit and deterministic (release objects, stop clusters, remove zone temp artifacts, run `gc()`).
6. Zone-first tradeoff: repeated loading of shared national inputs can increase I/O even when RAM is lower. This is acceptable when memory stability is the priority.

**Recommended Memory Practices**
1. Avoid full `values()` materialization for validation checks; use streaming/stat-summary alternatives where possible.
2. Keep `terra` operations lazy by favoring crop/classify/project/write chains and avoiding matrix/data.frame conversions of full rasters.
3. Tie parallel worker count to memory budget, not CPU alone; make `ncores` configurable per host.
4. Ensure cluster lifecycle is explicit in disturbance processing (`makeCluster` paired with `stopCluster` in all code paths).
5. Keep temp directory behavior implemented in shared helpers, but make zone-level orchestration explicitly own when cleanup and subdirectory preparation occur.
6. Use zone-scoped intermediate outputs and delete them immediately after final zonal products are assembled.

**Current vs Zone-First Decision Guidance**
1. Choose current stage-first loops when throughput and script familiarity are more important than strict RAM ceilings.
2. Choose zone-first orchestration when runs are memory-constrained, prone to worker OOM, or frequently resumed/restarted by zone.
3. Hybrid path: keep existing stage scripts but add an optional zone-first runner that calls them in-zone, preserving backward compatibility.

**Memory-Focused Acceptance Criteria**
1. No stage should require full-raster `values()` pulls for routine checks on production-sized zones.
2. Disturbance parallel step must release workers and temp tile artifacts before starting the next zone.
3. Peak RAM for zone-first runs should be stable across zones of similar size and not increase monotonically over time.
4. Re-running a single zone should not require reprocessing previously completed zones or retaining their intermediates in memory.
