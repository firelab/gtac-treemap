# Model run provenance

TreeMap imputation model builds and cross-validation runs preserve reproducibility metadata in RDS sidecars. Existing model and evaluation result object formats are unchanged.

## Imputation model builds

Each newly built model writes a sidecar beside the model:

- `<model name>_provenance.RDS`

The sidecar records:

- full Git commit SHA, working-tree dirty status, and tracked-diff SHA-256;
- SHA-256, path, and size for the source X table, coordinates, EVT remap, exported X/Y tables, and model;
- the ordered `CN`/`tm_id` crosswalk;
- X/Y model variables and random-forest arguments;
- configured model seed and RNG states before and after fitting;
- R, platform, RNG, loaded-package, and session versions.

## Reusing an existing model with new reference tables

The reused model and the current project's X/Y tables are separate artifacts:

- `model_path` remains under the older model-producing project and is treated as read-only.
- Newly prepared X/Y tables are written under the active project at `01_Raw_model_outputs/<zone>/xytables`.
- If both active-project tables already exist, they are preserved and model preparation is skipped.
- If only one table exists, the run stops rather than replacing an incomplete pair.
- A reused model is never rebuilt or rewritten by the table-preparation step.

Keep `run_stage_model_build <- TRUE` when the active project does not yet have its X/Y table pair. In reuse mode this stage prepares only the current project's tables; it does not fit a model.

## Cross-validation runs

Each cross-validation run writes:

- `<output name>_CV_design.RDS`

The design artifact is written before fold models run with status `initialized`, then updated to `completed` after confusion matrices are saved. It records:

- full Git and R/package provenance;
- SHA-256 values for the exact serialized X, Y, and model inputs;
- ordered pre-filter and post-filter `CN`/`tm_id` crosswalks and dropped IDs;
- fold-generation settings and seed;
- each fold's training and assessment row indices and `tm_id` values;
- a deterministic seed for every fold model;
- the completed confusion-matrix artifact hash.

The CV script stops before fitting if X and Y do not have identical ordered, unique, nonmissing `tm_id` values.

## Replaying a run

For a strict replay:

1. Check out the recorded Git commit and account for a recorded dirty worktree.
2. Use X and Y files whose SHA-256 values match the sidecar.
3. Restore the recorded R and package versions.
4. Use the saved ordered crosswalk and fold membership rather than regenerating row identity.
5. Set each saved fold seed immediately before fitting its fold model.
6. Compare the raw confusion-matrix tables and the saved result hash.

Independent per-fold seeds were introduced with this tracking. Therefore, CV results created before this change should be replayed with their historical RNG stream when testing whether archived X/Y table drift explains an earlier difference.

For that historical replay only, define `cv_use_per_fold_seeds <- FALSE` before sourcing the CV script. The saved design records `legacy_single_stream`; normal future runs default to `independent_per_fold`.
