# Implementation Roadmap (Vertical Slices)

Advance one milestone at a time. Each milestone has concrete exit criteria verified before moving on.

---

## M0 — Skeleton, Risk Spikes & `.NET 10` Bridge/Engine Foundation
- [x] Run two hands-on M0 spikes on `C:\Users\Rakaz\Downloads\H31-CF04_Master_Assembly.sc` to settle [open-questions.md](open-questions.md) **Q15** (`drawing.scene` coordinate origin & view-center transform) and **Q16** (`AcTranslators.exe` STEP nested block naming vs `document.json` component paths).
- [x] Scaffold `Config/*.lsp`, `Config/sc_bundle_recipe.json`, `Schemas/*.lsp`, `Scripts/Export-ScA2dBundle.ps1`, `00_SCA2D_Config.lsp`, and `02_SCA2D_Schema_Translator.lsp`.
- [x] Implement `DotNet/DotNet_ScA2dBridge.cs` (`.sc` ZIP/JSON reader, CLI bundle launcher, STEP import/replace, XRecords, `AcDbTable` builder) and `DotNet/DotNet_ScA2dEngine.cs` (`10_Auto2DProjector`-pattern ACIS filter, planar slice, `SOLPROF` colorizer, ElevFill, debris sweep).
- **Exit Criteria:** `Verify-CadSetup.ps1` passes (both C# modules compile cleanly on `net10.0-windows`); `Export-ScA2dBundle.ps1` exports `H31-CF04_Master_Assembly.sc` producing `.step` + `.sca2d.json` (with `drawing.scene` coords); Q15 and Q16 are closed in `docs/open-questions.md`.

## M1 — Interactive Staging, 2-Way DCL & 5 Live Editable MText Cards (MVP Slice)
- [x] Implement `00_SCA2D_Config.lsp`, `Config/*.lsp`, `Schemas/*.lsp`, and `04_SCA2D_Stage_Cards.lsp` (Unified 5-card True-Color HUD MText Creation, Strict Schema Parser, 2-Column Cluster Layout, 3-Way User-Edits-Win Merge, `SC2D-CARDS-DEMO`, `SC2D-CARDS-VALIDATE`).
- [x] Implement `UI/SolidCraftA2D.dcl` and `12_SCA2D_UI_Controller.lsp` (Drawing Selector for multi-drawing `.sc`, Mode Selector, 2-way DCL ↔ MText sync via `S2D`).
- [x] Implement `03_SCA2D_Decompose_Tree.lsp` (grouped `[xN]` tree builder + raw-material `Db_RealisticLayers` hatch seeder + live non-destructive 3D preview sync via `S2TREE`).
- [x] Implement `05_SCA2D_Stage_Gizmos.lsp` (`10_Auto2DProjector`-pattern copy/move/delete/flip-stable 3D gizmos + 2-way sync with Card 2) and `06_SCA2D_Stage_Commands.lsp` (`S2S`, `S2S-NEW`, `S2SYNC`, `S2TREE`, `S2REC`, `SC2D-STAGE-FLIP-SEC`, `SC2D-STAGE-CLEAR`).
- **Exit Criteria:** Running `S2S` on `H31-CF04_Master_Assembly.sc` opens DCL showing 4 sheets, 7 views, materials, and grouped tree, then stages the 3D block + gizmos + 5 clean MText cards; `S2TREE` hides/ghosts nodes in 3D; `S2D` round-trips manual MText edits; `S2SYNC` preserves manual edits on re-sync.

## M2 — Mathematical & Algorithmic Engine
- [x] Implement `01_SCA2D_Math_Algorithms.lsp`: 3×3 Jacobi PCA, Bilateral Symmetry, Shannon Voxel Entropy / GCI, Component/Material-Transition Weighted 1D KDE, 2D Hashed DBSCAN, Parent-Child View DAG (`toposort` + `dirty-propagate`), Exact `drawing.scene` Anchor Resolver, and 2D Anti-Collision Interval/Force Solver.
- **Exit Criteria:** Headless `accoreconsole.exe` unit tests pass for Jacobi eigenvalues, weighted KDE peaks, DBSCAN clusters, DAG topological order, scene-coord inverse scaling, and 2D collision convergence.

## M3 — Native Projection, Planar Sections, Details & Raw-Material Layers/Hatches
- [x] Implement `07_SCA2D_Projection_Engine.lsp` (`10_Auto2DProjector`-pattern `SOLPROF` + `.NET` colorization, Card 5 per-view filtering & `REF`-mode styling, `OCCLUDED`/`PAINTER` ElevFill honoring `OPAC`, Card 3 raw SolidCraft material layers & directional hatches).
- [x] Implement `08_SCA2D_Section_Detail_Engine.lsp` (`10_Auto2DProjector`-pattern planar ACIS sections `X`/`Y`/`Z`/`2-Point` + `BOX`/`CIRCLE` `XCLIP` details hosted on any parent view via DAG).
- **Exit Criteria:** Building `H31-CF04_Master_Assembly.sc` in both `SC_DRAWING` and `BASELINE` modes produces accurate 1:1 projected views, hidden lines, planar sections with hatches, details, raw material-named layers, and honors Card 5 `OFF`/`REF`/`OPAC`/`VIEWS_HIDE`.

## M4 — Exact Scene Annotations, Native Tables, Canonical Grids & Opt-In Sheets
- [x] Implement `09_SCA2D_Annotation_Tables.lsp` (exact `drawing.scene` native `Dimension`s & `MLeader`s locked as fixed obstacles + saliency auto-dims + 2D Anti-Collision + Card 5-filtered `AcDbTable` BOM & Revision schedules).
- [x] Implement `10_SCA2D_Canonical_Layout.lsp` (`SHEET_ROW` and `10_Auto2DProjector`-parity `ORTHO_ALIGNED` 1:1 Model Space Canonical Grids + `SC2D-STAGE-SET-ORIGIN` + opt-in Paper Space viewport sheets with `"DWG To PDF.pc3"` page setup).
- [x] Implement `11_SCA2D_Builder_Orchestrator.lsp` (fingerprint-cached incremental `S2B` and full clean `S2BR` with live-center preservation, auto locked-layer unlock/relock, and View DAG dirty propagation).
- **Exit Criteria:** End-to-end `S2S` → edit MText cards → `S2B` incremental rebuild test passes on `H31-CF04_Master_Assembly.sc`; toggling `CREATE_2D_SHEETS = T` generates `A3-01`..`A3-04` layouts with titleblock overrides; `S2S-NEW` multi-assembly test passes cleanly.

## M5 — Client Cleaner, Aliases, Docs & Full Regression Suite
- [x] Implement `13_SCA2D_Client_Clean.lsp` (`S2CLEAN` strips staging cards, gizmos, zones, XRecords/XData, and internal prefixes with zero-trace audit).
- [x] Add complete `S2*` alias suite (`S2S`, `S2S-NEW`, `S2S-ADD-SEC`, `S2S-ADD-DET`, `S2S-ADD-VIEW`, `S2S-FLIP-SEC`, `S2S-SET-ORIGIN`, `S2S-CLEAR`, `S2B`, `S2BR`, `S2SYNC`, `S2D`, `S2TREE`, `S2INF`, `S2CLEAN`, `S2REC`, `S2RELOAD`) to `Commands/99_Aliases.lsp`.
- [x] Write `README.md` & `docs/diagnostics-and-hardening.md`, regenerate `docs/COMMANDS.md`, harden `setup/Verify-CadSetup.ps1`, and expand headless `accoreconsole` regression tests in `tests/Run-AcCoreTests.ps1`.
- **Exit Criteria:** `Verify-CadSetup.ps1 -RunAcCore` passes all 8 checks with 0 warnings/errors; `10_Auto2DProjector` and `13_SolidCraftLink` remain completely unaffected.

## M6 — Stability, Speed & Legacy Parity Overhaul (2026-12-26)
- [x] `.NET 10` Engine & Bridge overhaul: single-pass `ScA2dDecomposeSolids`, B-Rep `ScA2dSectionSlice`/`ScA2dColorizeSolprof`/`ScA2dBuildElevFill`/`ScA2dHatchFromRegion`, deadlock-free `RunAcTranslator`, 0 ms sidecar hash cache, `.NET 10` `System.Text.Json` raw CLI parser (zero PS 5.1 2 MB crash), chunked code-300 XRecords, `ScA2dReadCadMaterials`, `ScA2dReadBom`, `ScA2dFormatBundleInfo`.
- [x] Full `SOLPROF` XY transform/flatten, single reusable scratch viewport, named view block packaging (`_SCA2D-<ROLE>`), Phase D2 dual-mode (`SC_RAW | R2L_STUDIO`) R2L relayering & `.NET` Region-to-Hatch on Section & Elevation regions.
- [x] 3D Origin Guard, 3-Level `SCA2D-ZONE` rebuild fences, zero-regen `S2S-SET-ORIGIN`, context-aware DCL-first `S2S`, interactive `S2S-ADD-SEC`/`ADD-DET`/`ADD-VIEW`/`FLIP-SEC`/`CLEAR`/`S2INF`, MaxRects+SA Paper Space sheets with `VPLAYER _Freeze`, and 4-VP `<Base>_3D` presentation sheet.
