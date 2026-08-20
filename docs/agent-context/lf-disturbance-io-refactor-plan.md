# Heavy-Duty I/O Refactor Plan: `02_create_LF_Disturbance_inputs.R`

## Purpose

This patch plan describes a higher-impact refactor to reduce I/O bottlenecks in:

- `production/02_Target_Data_Prep/02_create_LF_Disturbance_inputs.R`

Primary bottlenecks targeted:

1. Writing tile rasters to disk, then reading them back in workers.
2. Shared temporary directory contention during parallel writes.
3. Repeated filesystem scans to discover outputs.
4. Poor restart behavior after partial failure.

## Scope and Constraints

- Keep disturbance logic unchanged (strict value parity for outputs).
- Keep existing output filenames and locations for final products:
  - `disturb_year.tif`
  - `disturb_code.tif`
- Limit behavioral changes to execution architecture and I/O strategy.

Out of scope for this phase:

- Algorithmic replacement of `terra::app(which.max.hightie)`.
- Scientific-method changes.

## Refactor Strategy

### Phase 1: Replace disk tile generation with extent manifest

Current pattern:

- Build tile raster files with `terra::makeTiles(...)`.
- Workers read tile files from disk.

New pattern:

- Build a per-zone tile manifest (data frame) with `tile_id` and extent bounds (`xmin`, `xmax`, `ymin`, `ymax`).
- Workers read manifest rows and crop directly from worker-local Landfire VRT handle.
- No per-tile source raster files are written.

Patch tasks:

1. Add helper to construct tile manifest from `agg`.
2. Persist manifest to `tmp_dir/lf/tile_manifest_<zone>.csv` for reproducibility.
3. Replace worker input `fn <- tiles[i]` with manifest-row extent reconstruction.
4. Crop source using extent geometry, not tile file.

Expected impact:

- High reduction in read/write I/O operations.
- High reduction in network storage load when `tmp_dir` is remote.

### Phase 2: Add resumable tile processing and atomic tile writes

Current pattern:

- Tile writes can be partially complete with no clear restart state.

New pattern:

- Write to temporary filename first (for example `fire_years_tile{i}.tmp.tif`).
- Atomically rename to final tile filename after success.
- Maintain status table (`tile_status_<zone>.csv`) with `pending|done|failed`.

Patch tasks:

1. Add helper `tile_output_paths(zone_input, tile_id)`.
2. Add helper `write_atomic_raster(r, tmp_path, final_path, ...)`.
3. Add status updates before and after each tile.
4. On rerun, skip `done` tile ids unless `overwrite_target_layers` is `TRUE`.

Expected impact:

- High operational stability and faster reruns after failures.
- Lower repeated I/O on restart.

### Phase 3: Reduce directory contention and scanning

Current pattern:

- All workers write into a shared `tmp_dir/lf` folder.
- Merge step discovers outputs via pattern scans (`list.files(...)`).

New pattern:

- Write tile outputs under structured paths, for example:
  - `tmp_dir/lf/<zone>/fire/`
  - `tmp_dir/lf/<zone>/ind/`
- Merge from manifest-derived explicit file lists.

Patch tasks:

1. Create per-zone subdirectories immediately after `targetDataZonalInputs(...)`.
2. Produce deterministic expected file lists from tile ids.
3. Replace broad `list.files(... pattern = ...)` calls with explicit vectors.

Expected impact:

- Medium reduction in metadata I/O and accidental stale-file pickup.
- Better debuggability by zone.

### Phase 4: Worker initialization hardening and package slimming

Current pattern:

- Workers may attach heavier packages than required.

New pattern:

- Initialize each worker once with:
  - shared VRT open preflight.
  - only required packages (`terra`, `magrittr`, optional `glue`).

Patch tasks:

1. Remove unnecessary package loads from `clusterCall(...)` and `.packages`.
2. Keep fail-fast worker VRT preflight.
3. Keep object export minimal (paths + small reclass matrices only).

Expected impact:

- Medium startup speedup and lower memory footprint.

## Suggested Implementation Order

1. Phase 1 (extent manifest; remove source tile files).
2. Phase 4 (worker slimming while touching worker logic).
3. Phase 2 (resumable and atomic writes).
4. Phase 3 (deterministic merge inputs and path structure).

## Pseudocode Skeleton

```r
# after agg creation
manifest <- build_tile_manifest(lf_zone_r, agg, zone_input)
write.csv(manifest, tile_manifest_path, row.names = FALSE)

# worker preflight
clusterCall(cl, init_worker_vrt, lf_dist_vrt_path)

# foreach over manifest rows
foreach(row_i = seq_len(nrow(manifest)), ...) %dopar% {
  e <- manifest_extent(manifest[row_i, ])
  tile_r <- terra::crop(.lf_dist_worker, e)

  # fire / ind processing unchanged
  # write via atomic temp -> final
  # update tile status
}

# merge from deterministic expected file paths
fire_tiles <- expected_fire_tile_paths(manifest$tile_id)
ind_tiles  <- expected_ind_tile_paths(manifest$tile_id)
```

## Validation Plan

1. Runtime profiling by stage for baseline vs refactor:
   - tile prep
   - worker compute
   - tile write
   - merge
   - final write
2. Strict parity checks per zone:
   - `disturb_year.tif`
   - `disturb_code.tif`
3. Restart test:
   - kill run mid-zone
   - rerun and verify done tiles are skipped and final outputs match baseline.
4. Multi-zone stability test:
   - confirm no cross-zone stale tile contamination.

## Risks and Mitigations

1. Risk: manifest extent off-by-one alignment.
   - Mitigation: verify extent-derived output count and overlap against original tile method on one zone.
2. Risk: rename behavior differs across filesystems.
   - Mitigation: fallback copy+remove when atomic rename fails.
3. Risk: strict parity changes due to subtle mask/window differences.
   - Mitigation: parity tests before rollout; gate release on exact-match checks.

## Deliverables

1. Updated `production/02_Target_Data_Prep/02_create_LF_Disturbance_inputs.R` with manifest-driven processing.
2. New small helper functions in `production/00_Library/treemapLib.R` if needed (manifest and atomic write utilities).
3. Brief operational notes in `production/Documentation` if workflow commands change.
