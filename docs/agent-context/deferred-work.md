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

## Source Release v1.0.0 and Production Hardening

### Handoff context

Resume this work after reading:

1. [`docs/agent-context/treemap-2023-retrospective-source-audit.md`](docs/agent-context/treemap-2023-retrospective-source-audit.md)
2. [`docs/agent-context/agent-context.md`](docs/agent-context/agent-context.md)
3. [`docs/agent-context/known-bugs-and-fixes.md`](docs/agent-context/known-bugs-and-fixes.md)
4. [`.github/copilot-instructions.md`](.github/copilot-instructions.md)

Treat the existing modification to [`.vscode/settings.json`](.vscode/settings.json) as unrelated unless explicitly instructed otherwise.

The 2023 retrospective audit established the following decisions:

- Candidate commit `ef7d7f70e8d684c7f7a0e7b8a95c25f03496e25f` is an **archival source snapshot only** for the complete TreeMap 2023 release.
- Do not describe the candidate as the verified exact production source or the best single source baseline for the complete released product.
- Do not create `v1.0.0`, an archival tag, or any other tag on the candidate.
- No tags existed or were created during the audit.
- Reserve `v1.0.0` for the first current, reviewed, reproducible source release unless a separate documented versioning decision establishes another sequence.
- Keep the source-code release distinct from TreeMap methods, dataset, data, and GEE catalog versions.
- Normal releases should use immutable annotated SemVer tags created from reviewed commits on the approved release line.
- Production should require clean, tagged source by default, with a narrowly controlled and documented emergency override.

### Objective

Design and implement a practical release and production-control system for `v1.0.0` and later releases. Cover the production R workflows under [`production`](production) and the delivery Python workflows under [`data_delivery`](data_delivery).

Do not begin by creating a tag. First establish the controls, documentation, dependency locks, provenance records, validation procedures, and release checklist needed to make a future tag defensible.

### Recommended workstreams

#### 1. Source-release identity

- [ ] Add one authoritative root source-release manifest, preferably `VERSION` or an equivalently simple file containing the SemVer source release.
- [ ] Validate the manifest against the current annotated Git tag.
- [ ] Record the exact commit SHA and working-tree state.
- [ ] Distinguish release builds from development, post-tag, detached, and dirty builds.
- [ ] Implement shared R and Python helpers that return the same canonical source identity.
- [ ] Avoid independently editable version values in stage configurations.
- [ ] Fail production preflight when release identity is missing or inconsistent.
- [ ] Define explicit behavior for clean release tags, untagged commits, commits after a tag, dirty trees, detached checkouts, and audited emergency overrides.

#### 2. Dependency reproducibility

##### R

- [ ] Introduce and document `renv` for the production R environment.
- [ ] Capture exact package versions and repositories.
- [ ] Verify restoration on a clean workstation or controlled production node.
- [ ] Record R, platform, GDAL, PROJ, Terra, Pandoc, and other relevant system-library versions.
- [ ] Document how NAS/HPC installation constraints and binary packages are handled.

##### Python

- [ ] Replace the portable but unpinned dependency list with a reviewed lock or hashed-constraints workflow.
- [ ] Retain a human-maintained top-level dependency declaration.
- [ ] Verify reproducible installation in the delivery environment.
- [ ] Record Python, platform, GDAL/rasterio compatibility, Earth Engine tooling, and external-command versions.

Dependency locks do not replace documentation of system-level geospatial dependencies.

#### 3. Production preflight and release gates

- [ ] Require a clean working tree.
- [ ] Require the expected annotated release tag.
- [ ] Verify tag-to-commit and tag-to-version agreement.
- [ ] Verify restored dependency locks and expected R/Python versions.
- [ ] Validate required NAS inputs, writable output destinations, and available disk capacity.
- [ ] Validate the expected zone set, CRS resources, project inputs, and parameter snapshots.
- [ ] Require an explicit overwrite policy.
- [ ] Reject incompatible source-release or commit mixing.
- [ ] Run lightweight smoke tests before expensive production stages.

An emergency override must require an explicit switch, operator and approver identity, incident/change-ticket identifier, reason and scope, exact commit, dirty diff capture, timestamp, and prominent warnings in every provenance record. An emergency build must not be silently labeled as a normal release build.

#### 4. Runtime provenance

- [ ] Extend the existing model and cross-validation provenance helpers instead of creating disconnected implementations.
- [ ] Capture source release, commit SHA, tag, dirty state, and patch/diff hash when overridden.
- [ ] Capture repository remote identity, parameter-file hash, dependency-lock hash, and runtime/package/system versions.
- [ ] Capture input hashes or stable manifests, operator, host, scheduler job identifier, start/end time, and exit state.
- [ ] Capture output hashes and selection decisions.
- [ ] Write compact provenance beside zonal rasters and richer structured sidecars for models, evaluations, assembly, and delivery.

#### 5. Assembly integrity

- [ ] Require machine-readable provenance for every selectable zonal raster.
- [ ] Generate and retain a canonical zone-selection manifest before mosaicking.
- [ ] Include zone, source project, source release, commit, parameter hash, raster hash, evaluation lineage, and override reason.
- [ ] Reject missing, duplicate, or unexpected zones.
- [ ] Reject mixed releases or commits by default; require an audited exception manifest for intentional mixing.
- [ ] Distinguish the selected raster from the raster represented by retained evaluation summaries.
- [ ] Fail on selected-raster/evaluation-lineage mismatches unless explicitly acknowledged and approved.
- [ ] Hash the ordered selection manifest and final mosaic.
- [ ] Preserve distinct identities for intermediate and final mosaics.

#### 6. Scheduler and run records

- [ ] Retain submitted scheduler scripts and expanded parameters.
- [ ] Retain environment/module listings, job and array-task identifiers, standard output/error logs, timestamps, and exit codes.
- [ ] Record source identity, dependency identity, host or execution partition, output manifest, and post-run validation report.
- [ ] Store records beneath the production project and, when appropriate, in a durable release-record location.

Production history must not depend only on mutable directories and filesystem timestamps.

#### 7. Delivery provenance

- [ ] Carry source identity through the national raster, RAT/cache, separated attributes, metadata sidecars, ZIP packages, RDA submission, GEE manifests/assets, and COG derivatives.
- [ ] Distinguish source release, methods version, dataset/data version, delivery/catalog version, and production project.
- [ ] Include assembly-manifest hash, final-product checksum, and provenance status in delivery metadata.
- [ ] Leave unsupported historical values unknown rather than inferring them from timestamps or project names.

#### 8. CI and automated validation

- [ ] Validate version syntax and tag/version agreement on release events.
- [ ] Require an appropriate changelog entry for a release.
- [ ] Validate R and Python lock files.
- [ ] Parse production R scripts and run Python syntax, lint, and focused tests.
- [ ] Test source-identity helpers and example selection manifests.
- [ ] Validate metadata templates and required provenance fields.
- [ ] Detect forbidden absolute workstation paths.
- [ ] Verify documentation references.
- [ ] Keep NAS-backed integration and smoke tests as a separate controlled release gate.

### Documentation to produce or update

- [ ] **Source-versioning policy:** SemVer, immutable tags, release lines, version distinctions, development-build identity, and emergency overrides.
- [ ] **Production-environment specification:** supported R/Python versions, dependency restoration, geospatial/system dependencies, scheduler/storage assumptions, and verification commands.
- [ ] **Production runbook:** preflight, project initialization, pipeline order, monitoring, recovery/resume, assembly, evaluation, delivery, and sign-off.
- [ ] **Release checklist:** candidate creation, approvals, controlled run, checksums, metadata, tag creation/inspection, publication, rollback, and supersession.
- [ ] **Provenance schema:** required fields, definitions, examples, storage locations, compatibility, and migration rules.
- [ ] **Incident and emergency-production procedure:** authorization, evidence capture, labeling, retrospective review, and restrictions on release status.
- [ ] Update production documentation and inline comments whenever pipeline behavior changes.
- [ ] Ask before drafting a changelog entry; reserve changelog updates for meaningful methodological or structural changes.

### Proposed normal release procedure

1. Merge reviewed production changes into the approved release line.
2. Confirm all CI checks pass.
3. Restore and verify locked R and Python environments.
4. Run release preflight against the exact candidate commit.
5. Require a clean working tree.
6. Set and review the source version.
7. Create a release candidate and execute controlled smoke/integration tests.
8. Run production from the reviewed commit without source edits.
9. Retain scheduler records and runtime provenance.
10. Validate all expected zones and evaluations.
11. Generate the canonical assembly-selection manifest.
12. Reject unexplained source or evaluation-lineage mixing.
13. Assemble and checksum the national product.
14. Run national QA and delivery validation.
15. Obtain technical and release-owner approval.
16. Create an annotated SemVer tag on the exact reviewed commit.
17. Inspect the tag before pushing.
18. Push the immutable tag without force.
19. Publish release notes and checksums.
20. Carry source identity into delivery metadata and downstream catalogs.
21. Archive the release record, manifests, logs, locks, and validation reports.

If production must occur before tagging, record the exact clean candidate commit and create the tag only after verifying that the commit did not change. Never tag a reconstructed approximation.

### Recommended first-session deliverables

- [ ] Inspect existing provenance, preflight, parameter, assembly, and delivery implementations.
- [ ] Produce a gap analysis against the requirements above.
- [ ] Propose the root version-manifest format and source-identity API for R and Python.
- [ ] Propose the release-record directory structure and provenance schema.
- [ ] Draft the source-versioning policy, environment specification, production runbook, and release checklist.
- [ ] Identify incremental implementation phases, tests, and migration considerations.
- [ ] Do not create or push `v1.0.0` until the controls are implemented, reviewed, and a release candidate is approved.

### Guardrails

- Do not modify or tag the historical candidate.
- Do not claim a historical working tree was clean without evidence.
- Do not infer historical source versions from timestamps or project names.
- Do not overwrite retained production artifacts.
- Treat NAS/HPC inspection as read-only unless specifically authorized.
- Preserve the distinctions among source, methods, data, dataset, delivery, and catalog versions.
- Prefer centralized provenance/version helpers over duplicated stage-specific values.
- Keep the `v1.0.0` implementation practical and incremental without weakening clean-source, dependency-lock, provenance, assembly-manifest, and release-approval requirements.
