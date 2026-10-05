# Refactor Validation Plan

## Objective

Validate that the refactored TreeMap workflow preserves historical behavior when run with historical inputs and random-number behavior, while separately proving that intentional new behavior is reproducible.

The validation must distinguish among:

1. **Byte identity**: output files have identical SHA-256 hashes.
2. **R object identity**: deserialized R objects are identical.
3. **Value identity**: tables or rasters contain the same values despite serialization differences.
4. **Semantic identity**: outputs resolve to the same stable plot identity (`CN`) even if project-specific surrogate `tm_id` values differ.

## Recommended Method: Isolated Golden-Master A/B Replay

Run the last known-good pre-refactor code and the current refactor independently against the same immutable inputs. Write each run to a separate disposable output root, then compare outputs at every consequential pipeline stage.

Do not use a mutable historical project directory as the only baseline. The old workflow could write X/Y tables beside a reused model, so baseline artifacts must first be copied to protected, read-only storage.

## 1. Freeze Inputs and Runtime

Create a comparison manifest before either run. Record paths, sizes, and SHA-256 hashes for:

- source reference X table;
- coordinates table;
- EVT remap table;
- reused model RDS;
- archived exported X and Y tables;
- Raster Attribute Table (RAT);
- target rasters;
- relevant configuration and zonal environment artifacts;
- Git commit and tracked working-tree diff;
- R version and RNG kind;
- package versions, especially `yaImpute`, `randomForest`, `caret`, `terra`, `dplyr`, and `readr`;
- GDAL and `terra` versions for raster comparisons.

Copy historical X/Y tables and the reused model into protected baseline storage. Do not point the old workflow at the source project's only copy.

For strict A/B testing, keep these settings identical:

- model parameters;
- seeds and RNG strategy;
- row ordering;
- zone configuration;
- core count;
- R and package versions;
- input file bytes.

Use the historical core count during strict equivalence testing. Test changed parallelism separately after equivalence has been established.

## 2. Create Isolated Runs

Use separate Git worktrees or clean checkouts and separate project output roots.

| Run | Code | Inputs | Output root |
|---|---|---|---|
| Baseline | Last known-good pre-refactor commit | Frozen manifest inputs | Disposable baseline project |
| Candidate | Current refactor | Same frozen manifest inputs | Disposable candidate project |

Neither run may read generated artifacts from the other run. Both should begin without pre-existing generated outputs, except for explicitly frozen read-only inputs.

## 3. Validate Historical Compatibility

This test answers: **Does the refactor reproduce what the old workflow would have produced?**

For cross-validation against historical artifacts:

- use the exact archived X/Y file bytes;
- use the historical model and runtime versions;
- set `cv_use_per_fold_seeds <- FALSE`;
- use the historical seed-123 single RNG stream;
- require identical ordered X/Y `tm_id` values;
- require identical fold membership;
- compare observation-level fold predictions;
- require exact raw confusion matrices.

The new default per-fold seed strategy must not be used for this comparison because it intentionally changes the random-number stream.

### Existing Evidence

The archived `z01` replay used the historical X/Y tables and legacy RNG stream. All six raw confusion matrices matched the baseline exactly:

- `evc`;
- `evh`;
- `evt_gp`;
- `disturb_code`;
- `disturb_code_bin`;
- `disturb_year`.

Each matrix represented 487,548 observations and had zero differing cells. This demonstrates that historical `z01` CV differences were caused by X/Y table drift rather than changed CV calculations.

## 4. Validate New-Mode Reproducibility

This test answers: **Is the new intended workflow reproducible?**

Run the current refactor twice from clean output directories with `cv_use_per_fold_seeds <- TRUE`. Require:

- identical input hashes;
- identical ordered pre-filter and post-filter crosswalks;
- identical dropped IDs;
- identical fold membership;
- identical per-fold seeds;
- identical observation-level predictions;
- identical raw confusion matrices;
- identical canonical raster values.

This run should be compared against another new-mode run, not against an old single-stream CV result.

## 5. Compare Tables and RDS Artifacts

For each corresponding CSV or RDS artifact, compare in this order:

1. File SHA-256.
2. Deserialized object identity with `identical()` where applicable.
3. Object structure, names, classes, dimensions, and attributes.
4. Column names and types.
5. Row count and row order.
6. Ordered `CN`/`tm_id` crosswalk.
7. Exact categorical and integer values.
8. Continuous values using a documented tolerance only where floating-point differences are expected.

Different RDS hashes do not necessarily indicate different R objects. Serialization headers, compression, or attributes can differ while loaded content remains equal.

For continuous values, report:

- absolute tolerance;
- relative tolerance;
- maximum absolute difference;
- root mean square error;
- number and percentage of values outside tolerance.

Do not apply a nonzero tolerance to identifiers, counts, classes, or confusion-matrix cells.

## 6. Compare Cross-Validation Intermediates

Aggregate confusion matrices can hide compensating observation-level differences. Preserve and compare, for every fold:

- fold name and seed;
- training row indices and `tm_id` values;
- assessment row indices and `tm_id` values;
- corresponding stable `CN` values;
- `ref_id`;
- `pred_id`;
- distance;
- fold number;
- raw integer confusion matrices;
- derived statistics.

The candidate `_CV_design.RDS` should be retained as part of the validation evidence. A design with status `initialized` is not a completed result; acceptance requires status `completed` and a recorded result hash.

## 7. Compare Rasters in Layers

For every corresponding raster:

### 7.1 File Layer

- Compare SHA-256 hashes.
- Record file size, compression, tiling, and overview configuration.

A hash mismatch is not automatically a value mismatch.

### 7.2 Geometry and Schema Layer

Require equality for:

- dimensions;
- band count and order;
- extent;
- resolution;
- origin;
- CRS;
- nodata value;
- datatype.

### 7.3 Cell-Value Layer

Compare all cells block by block and report:

- number of valid cells;
- number and percentage of differing cells;
- maximum absolute difference where numeric;
- mismatch locations or a bounded sample;
- equality of the NA mask.

### 7.4 Semantic Plot-Identity Layer

If raw `tm_id` values differ:

1. map each raster's `tm_id` through its own RAT or X table to stable plot `CN`;
2. compare canonical `CN` cell by cell;
3. report raw-ID equality and canonical-plot equality separately.

This distinction is required because `tm_id` may be project-specific while `CN` represents stable plot identity.

### 7.5 Metadata Layer

Compare separately:

- RAT/categories;
- color tables;
- band descriptions;
- metadata domains and lineage tags;
- compression and block layout;
- overviews.

Paths, timestamps, run names, and other expected provenance differences should be reported but not treated as scientific output differences.

## 8. Representative Zone Gate

Validate these zones before starting a full production comparison:

- **`z01`**: known historical X/Y drift and archived replay case.
- **`z13`**: tests raw `tm_id` differences versus canonical `CN` identity.
- **`z35`**: known byte-identical raster case.
- **`z66`**: clean test of active-project X/Y paths and new provenance behavior.

For each zone, run the complete applicable path:

1. project and zonal setup;
2. model reuse or model build;
3. project-local X/Y preparation;
4. imputation;
5. imputation assembly;
6. target-layer comparison;
7. cross-validation;
8. report generation where relevant.

After all four representative zones pass, inventory and compare every production zone. Pair artifacts by stable zone, evaluation type, and artifact type rather than filesystem order or full run-specific filename.

## 9. Safety-Policy Tests

In addition to output comparison, validate the refactor's new safety behavior:

- a reused model is never modified;
- reused-model X/Y tables are written only under the active project;
- an existing complete active-project X/Y pair is preserved;
- an incomplete X/Y pair stops the run;
- a missing reused model stops the run;
- new model artifacts outside the active project are rejected;
- existing new-model artifacts are not overwritten unless the explicit escape hatch is enabled;
- ordered, unique, nonmissing X/Y `tm_id` validation occurs before CV fitting.

Capture pre-run and post-run hashes of the reused model and protected source artifacts to prove that they were not changed.

## 10. Acceptance Criteria

### Historical Compatibility Pass

A representative zone passes historical compatibility when:

- all frozen input hashes match the manifest;
- ordered X/Y identities and fold memberships match;
- observation-level predictions match exactly;
- raw confusion matrices match exactly;
- raster geometry and cell values match exactly, or any raw `tm_id` difference is explicitly classified and accepted under the semantic identity policy;
- no protected source artifact changed.

### New-Mode Reproducibility Pass

A representative zone passes new-mode reproducibility when two clean candidate runs have:

- identical input hashes and runtime settings;
- identical completed CV designs;
- identical observation-level predictions;
- identical raw confusion matrices;
- identical canonical raster cells;
- no unexplained table, schema, or metadata differences.

### Full Production Pass

The refactor is release-ready when:

- all representative zones pass;
- every production zone has a complete artifact pair;
- no comparison errors or missing candidate artifacts remain;
- all exact and tolerance-based checks satisfy their declared criteria;
- every accepted difference is documented with its cause and impact;
- safety-policy tests pass.

## 11. Required Policy Decision

Decide whether raw `tm_id` equality is part of the public output contract.

- If **yes**, a raster with different `tm_id` cells fails even when all cells resolve to the same `CN`.
- If **no**, canonical `CN` equality may qualify as semantic equivalence, but the raw-ID difference must still be reported and downstream consumers must be confirmed to use the matching RAT or lookup table.

The decision should be made before declaring `z13` or similar cases equivalent.

## 12. Known Gaps to Resolve

Before final acceptance:

- complete the `z66` CV run; an initialized design alone is insufficient;
- rerun the project-level comparison after all candidate artifacts exist;
- fix the STATS comparator so list-valued columns do not fail during sorting;
- perform clean active-project X/Y path tests for `z01`, `z13`, and `z35`, not only legacy-environment evaluations;
- enable imputation, assembly, and target-layer comparison for the end-to-end A/B run;
- keep generated comparison reports or a concise tracked validation summary as durable evidence.

## Final Validation Statement

The desired evidence supports the following conclusion:

> With immutable identical inputs and the historical RNG strategy, the old and refactored workflows produce identical observation-level predictions, raw confusion matrices, and accepted raster representations. With the new per-fold RNG strategy, repeated refactored runs are independently reproducible, and the refactor prevents modification of protected reused-model artifacts.
