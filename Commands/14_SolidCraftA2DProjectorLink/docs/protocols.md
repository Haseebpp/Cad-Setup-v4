# Protocols & Wire Contracts

> Status: design contract (2026-12-23). All claims tagged `[Fact]` were verified directly on `H31-CF04_Master_Assembly.sc` or SolidCraft MCP schemas.

---

## 1. SolidCraft `.sc` Container Format (`solidcraft-container/1`)

`[Fact]` A `.sc` / `.solidcraft` file is a standard ZIP archive containing:
- `container.json` — `{"format":"solidcraft-container/1"}`
- `document.json` — 3D parametric assembly (`appearances`, `assembly`, `components`, `features`, `format`, `links`, `materials`, `name`, `occurrences`, `params`, `units`)
- `drawings/<drawing_id>.json` — 2D drawing definitions (`format: "solidcraft-drawing/30"`), one file per drawing:
  - Top-level: `id`, `name`, `projection` (`"first"|"third"`), `line_group` (`"0.25".."2"`), `units`, `text_height`, `language`, `view_letters`, `sources`, `sheets[]`, `views[]`, `dimensions[]`, `notes[]`, `tables[]`, `revisions`.
- `cache/model.json`, `cache/bodies.bin`, `cache/thumbnail.png`, `blobs/*.records` (ignored by bridge).

---

## 2. Headless CLI Bundle Protocol (`Scripts/Export-ScA2dBundle.ps1`)

- **Transport:** `DotNet_ScA2dBridge.cs` spawns `powershell.exe -NoProfile -NonInteractive -ExecutionPolicy Bypass -File Export-ScA2dBundle.ps1 -InputFile "<path.sc>" [-DrawingId "<id>"]`.
- **Single-Run CLI Script:** Invokes `solidcraft-cli.exe run <temp_script.json> --in "<path.sc>" --results --quiet --json-out <temp_raw.json> --allow-errors` driven by `Config/sc_bundle_recipe.json`:
  1. `file.export_step` (`stamp: true`) → `<stem>.step` (atomic temp replace)
  2. `document.metadata`, `material.list`, `appearance.list`, `assembly.bom`, `component.list`, `parameters.list`
  3. `drawing.list` → for target drawing(s): `drawing.open`, `drawing.inspect`, and `drawing.scene` per sheet → captures exact 2D `paper_mm` anchor coordinates for every `dimension` and `note` group!
- **Output Sidecars (beside `.sc`):** `<stem>.step` and `<stem>.sca2d.json`.
- **Stdout Manifest Contract:** Single compact line prefixed `SCA2D_MANIFEST_JSON:{...}` returning `{ok, sourcePath, stepPath, bundleJsonPath, designHash, solidCraftVersion, drawingCount, sheetCount, viewCount, dimCount, noteCount, bomRowCount, warningCount, warnings, error}`.

---

## 3. `.NET 10` ↔ AutoLISP Bridge Contracts

### `DotNet/DotNet_ScA2dBridge.cs` (`[LispFunction]` Exports)

| Function | Inputs | Returns | Mutating |
|---|---|---|---|
| `CadSetup:ScA2dInspectArchive` | `(scPath)` | `("OK" drawingList matCount compCount)` or `("ERR" msg)` | No |
| `CadSetup:ScA2dReadDrawing` | `(scPath drawingIdOrIdx)` | Nested LISP alist of `meta`, `sheets`, `views`, `dims`, `notes`, `tables`, `revisions` | No |
| `CadSetup:ScA2dReadComponentTree` | `(scPath)` | Grouped `[xN]` pre-order tree list `((path depth name count compName) ...)` | No |
| `CadSetup:ScA2dReadMaterials` | `(scPath [bundleJson])` | Active SolidCraft materials & `#rrggbb` appearances `((name rgbStr count) ...)` | No |
| `CadSetup:ScA2dExportBundle` | `(scPath [drawingId] [scriptPath])` | `("OK" stepPath bundleJsonPath designHash scVer counts...)` or `("ERR" msg)` | Writes sidecars |
| `CadSetup:ScA2dReadSceneAnchors` | `(bundleJsonPath drawingId viewId)` | Exact inverse-scaled 1:1 `model_mm` anchor list for `dimensions` & `notes` | No |
| `CadSetup:ScA2dImportOrReplaceStep` | `(stepPath existingHandleOrNil insPtWcs)` | `("OK" blkHandle blkName fileName syncedStr nestedCnt)` or `("ERR" msg)` | Yes (DWG DB) |
| `CadSetup:ScA2dApplyTreePreview` | `(blkHandle treeRulesList)` | Count of updated 3D preview entities (non-destructive `VIS`/`OPAC`) | Yes (3D preview) |
| `CadSetup:ScA2dResolveTreeSolids` | `(blkHandle treeRulesList viewCode)` | Filtered cloned `Solid3d` handles + `(treePath mode opac rawMatName rgb)` metadata | Yes (Temp clones) |
| `CadSetup:ScA2dBuildTable` | `(tableKind insPtWcs colSpecs rows title styleCfg)` | Created `AcDbTable` handle or `nil` | Yes (DWG DB) |
| `CadSetup:ScA2dReadXrec` / `ScA2dWriteXrec` | `(handle xrecName [typedVals])` | Stored list / `T` or `nil` | No / Yes |
| `CadSetup:ScA2dPickFile` | `(title initialDirOrPath)` | Selected path string or `nil` | No |

### `DotNet/DotNet_ScA2dEngine.cs` (`[LispFunction]` Exports — `10_Auto2DProjector` Parity)

| Function | Inputs | Returns | Mutating |
|---|---|---|---|
| `CadSetup:ScA2dFilterValidSolids` | `(enameList)` | Filtered list of valid ACIS `Solid3d` enames | No |
| `CadSetup:ScA2dSectionSlice` | `(solidDataList planeOrigin planeNormal)` | Cut-boundary `Region` handles tagged with `(treePath rawMatName rgb)` | Yes (DWG DB) |
| `CadSetup:ScA2dColorizeSolprof` | `(solidDataList pvBlk phBlk colorMode refCfg)` | Count of colorized/relayered curves | Yes (DWG DB) |
| `CadSetup:ScA2dBuildElevFill` | `(solidDataList viewDir viewUp fillMode)` | Created `Region`/`Hatch` handles honoring per-node `OPAC` | Yes (DWG DB) |
| `CadSetup:ScA2dTagDebris` / `ScA2dSweepDebris` | `(enameList)` / `()` | `T` / Count of swept `SCA2D_TEMP_DEBRIS` entities & scratch layouts | Yes (DWG DB) |

---

## 4. AutoCAD XRecord & XData Contracts (`SCA2D_*`)

- **`SCA2D_LINK`** (on staged 3D block): `sourceScPath`, `stepPath`, `bundleJsonPath`, `drawingId`, `designHash`, `scVersion`, `syncedTimestamp`.
- **`SCA2D_STAGE_META`** (on staged 3D block & gizmos): `ownerHandle`, `gizmoKind` (`VIEW|SEC|DET|CARD1..5`), `code`, `metaPayload`, `fingerprintHash`.
- **`SCA2D_VIEW_META`** (on each 1:1 built view frame on `SCA2D-VPFRAME`): `ownerHandle`, `viewCode`, `planeMode`, `targetScale`, `origin3d`, `msCenter`, `viewBasisX`, `viewBasisY`.
- **`SCA2D_SYNC_BASE`** (on staged 3D block): Per-row base snapshot hashes for Cards 1–5 enabling 3-way user-edits-win merge on `S2SYNC`.
- **`SCA2D_TEMP_DEBRIS`** (XData/XRecord on temporary clones/scratch blocks): Swept unconditionally by `S2REC` and at start of `S2S`/`S2B`/`S2BR`.
