# TreeMap 2023 Retrospective Source-Version Audit

**Audit date:** 2026-12-01  
**Candidate commit:** `ef7d7f70e8d684c7f7a0e7b8a95c25f03496e25f`  
**Candidate branch at audit:** `origin/prod/2023-CONUS-Production-AFS4DE00GGY5K3`  
**Audit clone:** `C:\Users\lleatherman\Documents\GitHub\gtac-treemap-2023-source-audit`  
**Provisional classification:** archival source snapshot only for the complete released product  
**Tag recommendation:** do not tag the candidate

## Executive conclusion

Commit `ef7d7f70e8d684c7f7a0e7b8a95c25f03496e25f` is a strong archival snapshot of the main 2023 production and broad rerun source examined in this audit. It contains the relevant 2023 parameter families and key optimized rerun logic, and its branch context is consistent with the retained production work.

It is **not** the verified exact source for the complete released TreeMap 2023 product. The retained product is a composite artifact chain. National mosaicking continued after the candidate, the selected zone 34 raster was produced after the candidate, and the retained selection-manifest and explicit override implementation arrived in later commits. The exact historical runtime commit and working-tree cleanliness were not recorded. No retained scheduler or job logs were found to close those gaps.

For the complete released product, the candidate is therefore classified as **archival source snapshot only**, not **verified production source** or **retrospective best available snapshot**. It remains the closest audited snapshot of the core May 2026 production/rerun code state, but that narrower observation is not a product-level provenance classification. Later commits contain material assembly logic absent from the candidate, and the evidence does not justify preferring the candidate over those later states as one source baseline for the complete product.

Because any retrospective tag could be mistaken for a coherent source release for the released artifact chain, the audit recommends **no tag on the candidate**, including no `v1.0.0` and no archival tag. The immutable commit SHA, retained remote branch, and this report are sufficient to identify the snapshot without adding a release-like marker.

## Scope and evidence boundaries

The audit correlated:

- Git history and tree contents from a clean detached clone;
- retained parameter snapshots and production-script chronology;
- the final zonal selection manifest and all 67 selected zonal rasters;
- retained zonal evaluation RDS files and their source-project counterparts;
- national mosaic, RAT, delivery, RDA, and COG artifacts on the accessible NAS;
- file timestamps, sizes, and SHA-256 checksums;
- the absence of evidence needed to prove the historical dirty-tree state or exact scheduler execution context.

The accessible NAS root was `\\afssxgtacnas104\TreeMap`. The older `\\166.2.126.25\TreeMap` root was unavailable. Filesystem timestamps establish retained-artifact chronology but do not by themselves prove execution identity or an unmodified chain of custody.

## Provenance classification criteria

| Classification | Required interpretation | Result |
|---|---|---|
| **Verified production source** | Strong evidence identifies the exact source commit and runtime state used for the complete released artifact chain. | **Rejected.** Post-candidate source and artifacts are material; runtime dirty state is unknown; scheduler logs are absent. |
| **Retrospective best available snapshot** | The snapshot is the closest defensible single source baseline for the released product, but exact runtime state or portions of the artifact chain remain unproven. Qualifications must be explicit. | **Rejected for the complete product.** Later source states contain material final-assembly and override logic absent from the candidate, so the candidate is not the best single product-level baseline. |
| **Archival source snapshot only** | The snapshot is historically relevant and strongly connected to part of production, but cannot serve as the best available single baseline for the complete released product. | **Selected.** The candidate is a valuable core production/rerun snapshot, but the released product incorporated material post-candidate work. |

## Evidence matrix

| Evidence | Observation | Supports | Limits / contradiction | Classification effect |
|---|---|---|---|---|
| Candidate identity | `origin/prod/2023-CONUS-Production-AFS4DE00GGY5K3` resolved to `ef7d7f70e8d684c7f7a0e7b8a95c25f03496e25f`; candidate subject is `2023 production inspection and wrap up`. | Candidate is intentionally associated with 2023 production work. | Commit subject is not proof of runtime use. | Supports archival relevance, not exact-source status. |
| Candidate chronology | Author date 2026-05-18 11:54:05 -0600; commit date 2026-05-18 11:58:25 -0600. | Candidate postdates the main optimized rerun parameter updates. | Final mosaic and selected z34 work continued afterward. | Material qualification. |
| Candidate parameter snapshots | Six 2023 parameter RDS snapshots are present. The principal run is `2023_Production`; the broad optimized rerun is `2023_Production_rerun_w2022model_take2_optimized`. | Connects candidate source to retained original and broad-rerun projects. | Modern repository contains ten 2023 snapshots; candidate's control flow also depended on an external desktop RDS not retained in Git. | Supports archival relevance; prevents full reproducibility claim. |
| Main run configuration | Main snapshot uses target/reference `v2023`. | Consistent with original 2023 project lineage. | Does not prove which commit or dirty state ran each zone. | Supporting evidence only. |
| Broad rerun configuration | Take2 optimized rerun uses target `v2023`, reference `v2022`, and the 2022 model family. | Consistent with retained evaluation filenames and embedded RDS metadata for the rerun zones. | Not the source of every final override raster. | Supports partial lineage. |
| Partial rerun zone control | Candidate derives a rerun zone set from an external desktop RDS and omits zones 1-8 and 58 in that control path. | Explains a partial-rerun workflow. | External RDS is not retained; candidate alone cannot recreate the exact zone set. | Reproducibility limitation. |
| Post-candidate mosaicking | `7a09fc717f2a2f9dabccbbe3dd882af6357d2664` (`update mosaicking; re-organize production scripts`) follows the candidate; author date 2026-05-20, commit date 2026-05-22. | Correlates with continued assembly work and the 2026-05-20 mosaic. | Candidate lacks this later mosaicking source. | Rejects verified exact source. |
| Final selection implementation | `3130d7de45ad284838387e2648a7b253e95f252e` (`production updates - assembly and national eval`), dated 2026-06-23, adds the retained selection table and explicit z08/z34/z37 overrides. | Explains the retained manifest and final override policy. | Implementation postdates both candidate and final product timestamps; it may record/finalize a process already performed, but candidate does not contain it. | Rejects candidate as complete product source. |
| Final zonal manifest | `zone_raster_selection_table.csv` has 67 unique expected zones, no missing, unexpected, or duplicate zones; every selected path exists. | Strongly reconstructs final raster selection. | Manifest timestamp is 2026-06-16, after the initial `imputation.tif` timestamp. | Strong artifact lineage, not candidate runtime proof. |
| Zonal selection composition | 64 primary selections plus overrides for z08, z34, and z37. | Complete accounting for the final CONUS zone set. | Composite sources mean no single project/commit should be implied without qualification. | Supports composite-chain conclusion. |
| z08 override | Selected hybrid raster timestamp 2026-05-19; SHA-256 `3D991DD825E9AAF46CC205E984260F1E0F0CA4CDFA1D77606615FB9509B33C96`. | Identifies exact selected z08 bytes. | Retained z08 evaluation summaries are from take2 optimized, not the selected hybrid raster. | Requires evaluation-lineage disclosure. |
| z34 override | Selected dedicated z34 rerun timestamp 2026-06-09; SHA-256 `456938F51EC36530BCCC71960BDAFF9AF054718442B947205B5D9442EB461177`. | Identifies exact selected z34 bytes and proves post-candidate production activity. | Retained z34 evaluation summaries are from take2 optimized, not this dedicated selected raster. | Strongly rejects candidate as complete exact source. |
| z37 override | Selected original-production raster timestamp 2025-07-08; SHA-256 `7940374B807DBE5F4663CF7675F7A732823C68FF3501602104E5814C23A3BA88`. | Selected raster and retained evaluation lineage both point to original production. | Exact runtime Git state remains unknown. | Consistent lineage, but not exact-source proof. |
| All selected zonal bytes | All 67 selected rasters were independently hashed; ordered zone/hash chain SHA-256 is `F43420DB6277259A4C2DB6D62CF3FA8392EF3165BBED6AE83F4BB467F928F0B7`. | Provides a compact integrity identity for the complete selected set. | Chain depends on the documented ordering/serialization recipe. | Strong artifact identity. |
| Evaluation RDS accounting | Final evaluation has 298 RDS files; every file matches exactly one same-named source-project file byte-for-byte: 170 from original production and 128 from take2 optimized. Reproducible ordered chain SHA-256 is `B5697A511C45293FB4D1D4D61F4ADADC344D009839B118BA7D42BD62D6E32451`. | Reconstructs retained evaluation provenance. | Evaluation provenance is not identical to raster-selection provenance for z08 and z34. | Supports composite-chain conclusion. |
| z32 evaluation gap | No retained evaluation RDS exists for z32 in the final project. | Clearly bounds what is retained. | National/final raster accounting is complete, but evaluation coverage is not. | Prevents claim of complete retained evaluation lineage. |
| Evaluation grouping | Zones 1-31 and 33-34 have four take2-optimized evaluation RDS files each; zones 35-66, 98, and 99 have five original-production files each. | Matches the two retained evaluation source projects. | z32 is absent; z08/z34 evaluations do not evaluate the selected override bytes. | Requires explicit caveat. |
| Mosaic and RAT | Exact retained hashes identify the May `imputation.tif`, June `TreeMap2023_CONUS.tif`, and final VAT DBF. | Strong retained-artifact identity. | The May mosaic predates the selected June z34 raster and cannot be assumed to contain it; the exact transformation to the June product is not recorded. | Artifact evidence, not source proof. |
| Delivery package | 22 expected attributes are present with TIF, HTML/XML metadata sidecars, auxiliary XML, and ZIP packages: 132 files. All 22 TIFs were individually hashed. | Complete retained delivery inventory and raster identity. | Delivery was generated after the zonal/mosaic stages and cannot repair missing source provenance. | Supports release-chain reconstruction. |
| RDA package | RDA metadata identifies RDS-2026-0038; copied mosaic/VAT match final size/timestamps; `Data.zip` is retained. | Connects final product to archival delivery. | Later metadata/tree-table updates are derivative work, not proof of original source state. | Supports downstream chronology. |
| COG derivatives | All 22 expected COG attributes are present and dated 2026-10-13. Every COG-directory TIF is byte-identical to its same-named separated-delivery TIF. | Complete later derivative inventory and content verification. | COG-directory population substantially postdates the core release. | Downstream verification only. |
| Historical runtime state | No historical clean-working-tree record was found. | None. | A dirty worktree could have differed from every commit. | Rejects verified exact source. |
| Scheduler evidence | No retained job submission or scheduler logs were found in the accessible inventory. | None. | Exact command, host, environment, timing, and commit cannot be independently reconstructed from scheduler records. | Rejects verified exact source. |

## Correlated chronology

### Original production and evaluation

- The selected z37 raster is from the original `2023_Production` project and is timestamped 2025-07-08.
- Commit `865baed04a843df35bcff691a123c703ed87707a` (`2023 accuracy and prod`) is dated 2026-02-24.
- The retained evidence does not establish that either date corresponds to a clean, exact Git checkout used for all original-production work.

### Optimized reruns and candidate

- `85ff9733f6491e2537e60a22de77392c887328d4` switched the default to optimized imputation on 2026-04-13.
- `a455cee6089f0e4e45e4a81c05d4949d3c11a7ca` added 2023 rerun parameter snapshots on 2026-04-13.
- `8d2ff1697b0b65d6a3e7aa6d9b0bd9d6260d5974` updated those snapshots on 2026-05-11.
- Candidate `ef7d7f70e8d684c7f7a0e7b8a95c25f03496e25f` followed on 2026-05-18.
- The selected z08 hybrid raster is timestamped 2026-05-19.

### Post-candidate assembly and z34

- The retained `imputation.tif` is timestamped 2026-05-20. It predates the selected z34 override and is therefore an intermediate or pre-final mosaic for provenance purposes, not a verified mosaic of all June selections.
- Commit `7a09fc717f2a2f9dabccbbe3dd882af6357d2664` reorganized and updated mosaicking after the candidate.
- The dedicated selected z34 raster is timestamped 2026-06-09, three weeks after the candidate.
- `TreeMap2023_CONUS.tif`, the selection manifest, and final VAT work are dated 2026-06-16.
- Commit `3130d7de45ad284838387e2648a7b253e95f252e`, dated 2026-06-23, retains the explicit final selection/override implementation. Its later commit date means it should be treated as source that records or formalizes the final process, not automatically as proof that the exact committed tree ran on 2026-06-16.

The retained evidence does not establish whether the June final raster was rebuilt directly from the June manifest, patched from an earlier mosaic, or produced through another intermediate. No scheduler log or run report was found to resolve that transformation. The report therefore does not claim that the May `imputation.tif` contains the selected z34 bytes or that the June manifest was an input to that May file.

### Delivery and later derivatives

- The final separated-attribute delivery files span 2026-06-16 through 2026-06-18.
- RDA `Data.zip` is dated 2026-07-27.
- The 22 COG derivatives were generated on 2026-10-13.
- A later RDA tree-table refresh is dated 2026-11-23.

This chronology demonstrates that “TreeMap 2023 production source” is not represented by one provably exact commit. The released chain combines original production, optimized reruns, special-zone overrides, later assembly logic, delivery processing, and still-later derivative packaging.

## Zonal raster accounting

The expected CONUS zone set is 67 zones: 1-10, 12-66, 98, and 99. Zone 11 is not in the expected set.

The final manifest contains exactly 67 unique rows and resolves every selected file. There are no missing, unexpected, or duplicate zones. The composition is:

- 64 primary selected rasters;
- z08 hybrid override;
- z34 dedicated rerun override;
- z37 original-production override.

The manifest SHA-256 is:

`A6A52C27B8EF0083CF73FED286F8CFF6F2FB1377C96AA1E0DC3ED3388E857D6F`

The manifest timestamp is `2026-06-16T16:36:22.8010710Z`. The independently computed ordered zone/hash chain for all selected rasters is:

`F43420DB6277259A4C2DB6D62CF3FA8392EF3165BBED6AE83F4BB467F928F0B7`

The chain is an audit convenience, not a replacement for the 67 individual hashes. It was computed from zones in ascending canonical order, preserving each zone and its selected raster SHA-256 in the ordered input.

## Evaluation evidence and limitations

The final project's 298 retained evaluation RDS files were compared with their named source-project files. Every file matched byte-for-byte:

- 170 files from `2023_Production`;
- 128 files from `2023_Production_rerun_w2022model_take2_optimized`.

The ordered final-evaluation RDS chain SHA-256 is:

`B5697A511C45293FB4D1D4D61F4ADADC344D009839B118BA7D42BD62D6E32451`

The 166 `_STATS.RDS` objects consistently report year 2023 and nonempty run names. Coverage is not complete for the final raster set:

- **z32 gap:** no retained z32 evaluation RDS is present in the final project.
- **z08 mismatch:** the selected raster is the hybrid override, while retained z08 evaluation summaries identify the take2-optimized rerun.
- **z34 mismatch:** the selected raster is the later dedicated z34 rerun, while retained z34 evaluation summaries identify the take2-optimized rerun.
- **z37 alignment:** both selected raster and retained evaluation identify original production.

Accordingly, the retained evaluation package must not be described as an exact evaluation of every selected final raster. It is a composite retained evaluation set with one zone absent and two selected-override/evaluation-lineage mismatches.

## Final and downstream artifact checksums

All timestamps below are UTC filesystem timestamps from the accessible NAS.

| Artifact | Bytes | Timestamp | SHA-256 |
|---|---:|---|---|
| Final selection manifest | 13,717 | 2026-06-16T16:36:22.8010710Z | `A6A52C27B8EF0083CF73FED286F8CFF6F2FB1377C96AA1E0DC3ED3388E857D6F` |
| Retained pre-final `imputation.tif` | 5,257,731,148 | 2026-05-20T16:16:17.2060372Z | `F9BC9B95E3BA415CD9574EF8FBEF3883352C151B8A1C1C17E8890F5ABD36340B` |
| `TreeMap2023_CONUS.tif` | 5,258,231,492 | 2026-06-16T17:06:05.9035151Z | `1F7951E657BF7DC963D9F41EDF6D9DFE3B56505127812081AD9A774EF3642929` |
| Final VAT DBF | 34,508,337 | 2026-06-16T18:06:22.4382296Z | `3F0208E01107C7F44ABF4AFCDA6BCEF4D22420C7845B4908FDC1C95E892E77D3` |
| Retained `TreeMap2023_CONUS.tif.vat_cache.csv` | 13,931,770 | 2026-05-21T17:04:53.2651355Z | `BE3F32DE9E41A0FB60B48E2E145CC48C4BAF2585053E4097C4DACE9840CB4CE7` |
| RDA `Data.zip` | 5,215,458,768 | 2026-07-27T21:28:07.6610687Z | `A9804DFEF452EADC13837F9CB6EF572E1108C46128C8F8B936B568A3567A03E0` |

### Delivery inventory

The final separated-delivery directory contains all 22 expected attributes and 132 files totaling 146,071,161,377 bytes. For every attribute, the retained package includes the TIF, HTML/XML metadata, auxiliary XML, and ZIP package. File timestamps range from `2026-06-16T20:00:39.2113494Z` through `2026-06-18T13:10:43.9856043Z`.

All 22 separated-delivery TIFs were individually SHA-256 hashed. The deterministic inventory-chain SHA-256 is:

`CF703BE3D6B2F5588946217321FA7DB6CC03D7E0829B6BB5AEE79E2CFC771137`

This chain covers the delivery TIFs, not the 110 metadata and ZIP sidecars. Its records are sorted by filename and serialized as `filename|bytes|UTC timestamp in round-trip format|SHA256`, joined with LF and terminated by LF.

### RDA inventory

The retained 2023 RDA tree contains 21 files totaling 11,006,850,346 bytes. The broad directory timestamp range is 2025-06-06 through 2026-11-23 because it includes earlier material and later updates; it should not be presented as one production event. RDA evidence includes identifier RDS-2026-0038 and a copied final mosaic/VAT with matching size and timestamps. `Data.zip` provides the stable package checksum listed above.

### COG inventory

The COG directory contains all 22 expected attributes, totaling 73,029,316,401 bytes. Timestamps range from `2026-10-13T07:59:16.8793577Z` through `2026-10-13T12:57:26.1165262Z`. These are downstream derivatives and do not establish the candidate source state.

All 22 COG-directory TIFs were individually SHA-256 hashed. The deterministic inventory-chain SHA-256, using the same filename/size/timestamp/hash recipe, is:

`815938B7D80394662B60CE643E80EF3C530EEC11C94503F51F734DA52B345727`

Every COG-directory TIF has the same size and SHA-256 as its same-named separated-delivery TIF. The differing inventory-chain hashes reflect their differing filesystem timestamps, not content differences.

## Reproducible audit commands

Run Git commands in the clean detached audit clone. Do not use the active development worktree for historical inspection.

### Git identity and chronology

```powershell
Set-Location 'C:\Users\lleatherman\Documents\GitHub\gtac-treemap-2023-source-audit'
git fetch origin --prune --tags
git show --no-patch --pretty=fuller ef7d7f70e8d684c7f7a0e7b8a95c25f03496e25f
git log --graph --decorate --oneline --date-order -30 origin/prod/2023-CONUS-Production-AFS4DE00GGY5K3
git branch -r --contains ef7d7f70e8d684c7f7a0e7b8a95c25f03496e25f
git merge-base --is-ancestor ef7d7f70e8d684c7f7a0e7b8a95c25f03496e25f origin/main
git status --short
git tag --points-at HEAD
```

### Manifest completeness and overrides

```powershell
$manifest='\\afssxgtacnas104\TreeMap\03_Outputs\07_Projects\2023\2023_Production_rerun_final_zone_imputations\04_Mosaic_assembled_model_outputs\zone_raster_selection_table.csv'
$rows=Import-Csv -LiteralPath $manifest
$expected=@(1..10 + 12..66 + 98 + 99 | ForEach-Object { 'z{0:d2}' -f $_ })
$actual=@($rows.zone | Sort-Object -Unique)
$duplicateZones=@($rows | Group-Object zone | Where-Object Count -gt 1 | ForEach-Object Name)
[pscustomobject]@{
    Rows=$rows.Count
    UniqueZones=$actual.Count
    DuplicateZones=[string]::Join(',',$duplicateZones)
    Missing=[string]::Join(',',@($expected | Where-Object { $_ -notin $actual }))
    Unexpected=[string]::Join(',',@($actual | Where-Object { $_ -notin $expected }))
    MissingFiles=@($rows | Where-Object { -not (Test-Path -LiteralPath $_.selected_file) }).Count
    Primary=@($rows | Where-Object source -eq 'primary').Count
    Overrides=@($rows | Where-Object source -eq 'override').Count
}
$rows | Where-Object source -eq 'override' | ForEach-Object {
    $item=Get-Item -LiteralPath $_.selected_file
    $hash=Get-FileHash -LiteralPath $_.selected_file -Algorithm SHA256
    [pscustomobject]@{Zone=$_.zone; Bytes=$item.Length; UTC=$item.LastWriteTimeUtc; SHA256=$hash.Hash; Path=$item.FullName}
}
Get-FileHash -LiteralPath $manifest -Algorithm SHA256
```

### Deterministic selected-raster chain

The reported selected-raster chain uses ascending numeric zone order and UTF-8 text records of `zone|SHA256`, joined with LF and terminated by LF. Recompute the 67 individual file hashes first; this is intentionally expensive and was already completed during the audit.

```powershell
$rows=Import-Csv -LiteralPath $manifest | Sort-Object {[int]($_.zone -replace '^z','')}
$records=foreach($row in $rows){
    $hash=(Get-FileHash -LiteralPath $row.selected_file -Algorithm SHA256).Hash
    "$($row.zone)|$hash"
}
$bytes=[Text.Encoding]::UTF8.GetBytes(($records -join "`n")+"`n")
$sha=[Security.Cryptography.SHA256]::Create()
try { -join ($sha.ComputeHash($bytes) | ForEach-Object { $_.ToString('X2') }) }
finally { $sha.Dispose() }
```

### Final artifact checksums

```powershell
$root='\\afssxgtacnas104\TreeMap\03_Outputs\07_Projects\2023\2023_Production_rerun_final_zone_imputations\04_Mosaic_assembled_model_outputs'
Get-ChildItem -LiteralPath $root -File -Force |
    Where-Object Name -in @('zone_raster_selection_table.csv','imputation.tif','TreeMap2023_CONUS.tif','TreeMap2023_CONUS.tif.vat.dbf') |
    ForEach-Object {
        $hash=Get-FileHash -LiteralPath $_.FullName -Algorithm SHA256
        [pscustomobject]@{Name=$_.Name; Bytes=$_.Length; UTC=$_.LastWriteTimeUtc; SHA256=$hash.Hash}
    }
```

### Delivery, RDA, and COG inventories

```powershell
$roots=@(
  '\\afssxgtacnas104\TreeMap\08_Data_Delivery\01_Separated_Attribute_Rasters\2023_Production_rerun_final_zone_imputations',
  '\\afssxgtacnas104\TreeMap\08_Data_Delivery\05_RDA\2023',
  '\\afssxgtacnas104\TreeMap\08_Data_Delivery\06_COGs\2023'
)
foreach($root in $roots){
    $files=@(Get-ChildItem -LiteralPath $root -File -Recurse -Force)
    $ordered=@($files | Sort-Object LastWriteTimeUtc)
    [pscustomobject]@{
        Root=$root
        Files=$files.Count
        Bytes=($files | Measure-Object Length -Sum).Sum
        EarliestUTC=$ordered[0].LastWriteTimeUtc
        LatestUTC=$ordered[-1].LastWriteTimeUtc
    }
}
Get-FileHash -LiteralPath '\\afssxgtacnas104\TreeMap\08_Data_Delivery\05_RDA\2023\Data\Data.zip' -Algorithm SHA256
```

The delivery and COG TIF inventory chains can be reproduced with this Windows PowerShell-compatible recipe:

```powershell
function Get-InventoryChain([string]$root,[string]$filter){
    $records=foreach($file in Get-ChildItem -LiteralPath $root -File -Filter $filter -Force | Sort-Object Name){
        $hash=(Get-FileHash -LiteralPath $file.FullName -Algorithm SHA256).Hash
        "$($file.Name)|$($file.Length)|$($file.LastWriteTimeUtc.ToString('o'))|$hash"
    }
    $bytes=[Text.Encoding]::UTF8.GetBytes(($records -join "`n")+"`n")
    $sha=[Security.Cryptography.SHA256]::Create()
    try { -join ($sha.ComputeHash($bytes) | ForEach-Object { $_.ToString('X2') }) }
    finally { $sha.Dispose() }
}
Get-InventoryChain '\\afssxgtacnas104\TreeMap\08_Data_Delivery\01_Separated_Attribute_Rasters\2023_Production_rerun_final_zone_imputations' 'TreeMap2023_CONUS_*.tif'
Get-InventoryChain '\\afssxgtacnas104\TreeMap\08_Data_Delivery\06_COGs\2023' '*.tif'
```

The evaluation-RDS chain uses records sorted by final-project full path and serialized as `final relative path|source project|SHA256`, joined with LF and terminated by LF. Each final file must match exactly one same-named source file by SHA-256:

```powershell
$projectRoot='\\afssxgtacnas104\TreeMap\03_Outputs\07_Projects\2023'
$finalRoot=Join-Path (Join-Path $projectRoot '2023_Production_rerun_final_zone_imputations') '03_Evaluation'
$sourceNames=@('2023_Production','2023_Production_rerun_w2022model_take2_optimized')
$index=@{}
foreach($sourceName in $sourceNames){
    $sourceRoot=Join-Path (Join-Path $projectRoot $sourceName) '03_Evaluation'
    foreach($file in Get-ChildItem -LiteralPath $sourceRoot -File -Filter '*.RDS' -Recurse -Force){
        $key=$file.Name.ToLowerInvariant()
        if(-not $index.ContainsKey($key)){ $index[$key]=@() }
        $index[$key]+=[pscustomobject]@{Project=$sourceName; File=$file}
    }
}
$records=foreach($file in Get-ChildItem -LiteralPath $finalRoot -File -Filter '*.RDS' -Recurse -Force | Sort-Object FullName){
    $hash=(Get-FileHash -LiteralPath $file.FullName -Algorithm SHA256).Hash
    $matches=@($index[$file.Name.ToLowerInvariant()] | Where-Object {
        (Get-FileHash -LiteralPath $_.File.FullName -Algorithm SHA256).Hash -eq $hash
    })
    if($matches.Count -ne 1){ throw "Expected one source match for $($file.FullName); found $($matches.Count)" }
    $relative=$file.FullName.Substring($finalRoot.Length).TrimStart('\')
    "$relative|$($matches[0].Project)|$hash"
}
$bytes=[Text.Encoding]::UTF8.GetBytes(($records -join "`n")+"`n")
$sha=[Security.Cryptography.SHA256]::Create()
try { -join ($sha.ComputeHash($bytes) | ForEach-Object { $_.ToString('X2') }) }
finally { $sha.Dispose() }
```

## Tag recommendation

### Recommendation

1. **Do not create `v1.0.0` at `ef7d7f70e8d684c7f7a0e7b8a95c25f03496e25f`.** The candidate is not the exact source or best single baseline for the complete released product, and a normal SemVer tag would overstate the evidence.
2. **Do not create a non-SemVer archival tag at this time.** The immutable SHA, retained remote branch, and audit report already preserve the archival pointer without adding a tag that could be misread as release provenance.
3. **Do not create or push any tag as part of this audit or its review.** If materially new evidence later identifies a defensible source state, conduct a new review before reconsidering tagging.

No tag was created or pushed during this audit.

## Brief forward path for v1.1.0 planning

Treat the first normal source release as a current, reviewed release rather than a retroactive claim about 2023. Because this audit does not recommend a retrospective `v1.0.0`, reserve `v1.0.0` for the first verified release unless a separate documented version decision establishes another sequence. The same preparation previously discussed for `v1.1.0` still applies: add a root version manifest, capture commit and dirty state in provenance, reject unaudited mixed-source assembly, lock R and Python dependencies, and add lightweight CI consistency checks.

## Required review before final disposition

A second reviewer should verify:

- the candidate and post-candidate commit chronology;
- the 67-zone manifest accounting and all three override hashes;
- the z32 evaluation gap and z08/z34 lineage mismatches;
- the final, RDA, delivery, and COG inventory values;
- the distinction between best available core source and exact complete-product source;
- the no-SemVer-tag recommendation.

Until that review is complete, this report is an audit draft and no retrospective tag should be created.
