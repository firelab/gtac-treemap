# Production Path Migration Summary

Date: 2026-08-18
Scope: Repository path-reference updates after production script reorganization, with priority on `production/` runtime scripts.

## Primary Folder Rename
- Old root: `gtac_production_scripts/`
- New root: `production/`

## Stage Directory Migrations
- `production/01_Target_Data_Prep/` -> `production/02_Target_Data_Prep/`
- `production/02_Reference_Data_Prep/` -> `production/01_Reference_Data_Prep/`
- `gtac_production_scripts/04_Evaluation/` -> `production/04_Evaluation_zonal/`
- `gtac_production_scripts/07_Assembly/` -> `production/05_Assembly/`
- `gtac_production_scripts/06_Alternate_Imputations/` -> `production/07_Alternate_Imputations/`
- `gtac_production_scripts/05_Non_production/` -> `production/08_Non_production/`
- Added in current structure: `production/06_Evaluation_national/`
- Added in current structure: `production/09_Archived_RMRS_Production_Scripts/`

## What Was Updated In This Pass
- Rewrote hardcoded `source()` and path-string references under `production/` from `gtac_production_scripts/...` to `production/...`.
- Updated stale prep-stage references to align with swapped folder numbering (`01_Reference_Data_Prep`, `02_Target_Data_Prep`).
- Updated special-case evaluation references from legacy `04_Evaluation` paths to `04_Evaluation_zonal` where applicable.
- Updated repo guidance/docs references that still pointed to `gtac_production_scripts`, including:
  - `.github/copilot-instructions.md`
  - `.github/agents/r-pipeline-forensics.agent.md`
  - `docs/agent-context/agent-context.md`
  - `docs/agent-context/known-bugs-and-fixes.md`
  - `.gitignore`

## Validation Checks Run
- Searched `production/**/*.{R,Rmd,md,py}` for `gtac_production_scripts/`: no matches remain.
- Searched for stale `production/04_Evaluation/` references: no matches remain.
- Searched repo-wide for `gtac_production_scripts`: remaining references removed in this pass.

## Notes
- This update focused on path-reference migration, not algorithm/method changes.
- Historical archived scripts remain in `production/09_Archived_RMRS_Production_Scripts/` and were not functionally refactored.
