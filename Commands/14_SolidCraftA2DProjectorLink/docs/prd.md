# 14_SolidCraftA2DProjectorLink — Product Requirements Document (PRD)

> Status: accepted baseline (2026-12-23).

## 1. Problem

SolidCraft produces rich, structured 3D assemblies (`document.json`) and parametric 2D drawings (`solidcraft-drawing/30`: multi-sheet layouts, base/section/detail views, associative dimensions, leader notes, BOM/revision tables, titleblock overrides, named materials/appearances, and per-view `hide_bodies`), while `10_Auto2DProjector` provides an ergonomic AutoCAD-native 3D staging, MText-card editing, algorithmic discovery, and 1:1 projection workflow — but the two worlds are currently disconnected:
- Importing `.sc` via `13_SolidCraftLink` brings only 3D STEP geometry and passive `.sc.json` metadata; none of SolidCraft's 2D drawing definitions, sheet structures, dimensions, leader notes, or component browser visibility rules drive AutoCAD drafting.
- `10_Auto2DProjector`'s older schema was built around manual RGB color matching and single-assembly staging rather than SolidCraft's named materials, occurrence hierarchies, multi-sheet structures, and parent-child view graphs.

## 2. Core Requirements

### 2.1 Unified SolidCraft-Aligned Bridge Schema
- Parse `.sc` / `.solidcraft` ZIP containers directly in `.NET 10` (`container.json`, `document.json`, `drawings/*.json`) and run a bundled headless `solidcraft-cli.exe` export script for `.step` + live BOM + `drawing.scene` 2D anchor coordinates.
- Translate `solidcraft-drawing/30` into a single canonical Intermediate Representation (IR) that drives **`SC_DRAWING`**, **`BASELINE`**, **`AUTOKDE`**, and **`HYBRID`** modes identically.
- Support **multi-drawing `.sc` files** (drawing selector in DCL) and **multi-assembly DWGs** (`S2S-NEW`, isolated 5-card clusters, unique block prefixes, and independent canonical grid bays).

### 2.2 Staging-First Interface (2-Way DCL ↔ 5 Editable MText Cards + 3D Gizmos)
- Initial Setup DCL (`S2S` / `S2D`) previews sheets/views, raw material→layer/hatch mappings, grouped component tree, and settings, then spawns **5 live editable MText cards** + **3D spatial gizmos** on `SCA2D-STAGE`:
  1. **Card 1 — Drawing & Sheets/Titleblock** (`projection`, `line_group`, `units`, `text_height`, per-sheet paper/scale/titleblock overrides).
  2. **Card 2 — Views, Sections & Details Manifest** (2-way synced with 3D spatial gizmos).
  3. **Card 3 — Raw Material/Appearance → Layer & Hatch** (uses raw sanitized SolidCraft material names as AutoCAD layer names + smart default hatches from `Db_RealisticLayers.lsp`).
  4. **Card 4 — Engine, Math & Annotation Settings** (visuals, canonical grid, opt-in Paper Space sheets, math toggles, dim/note/table sources).
  5. **Card 5 — Component Browser / Tree Outliner** (SolidCraft Browser-style indented tree with `[xN]` instance grouping, `VIS [ON/OFF]`, `MODE [NORMAL/REF/DISABLE]`, `OPAC [0..100]`, `VIEWS_HIDE`, parent→child inheritance, and live non-destructive 3D preview sync via `S2TREE`).
- Full **2-way DCL ↔ MText sync**: re-opening `S2D` reads live MText edits back into the DCL without drift.
- **3-Way User-Edits-Win Merge on `S2SYNC`**: updating from a revised `.sc` file preserves all manual MText/gizmo edits and CAD-added items, inserts new SolidCraft items, updates untouched rows, and flags removed items as `[REMOVED_IN_SC]`.

### 2.3 Native AutoCAD Projection & Mathematical Suite (`10_Auto2DProjector` Parity + Upgrades)
- Strictly follow `10_Auto2DProjector`'s proven CAD techniques (`SOLPROF` + colorize, planar ACIS `Solid3d.GetSection`, `OCCLUDED`/`PAINTER` `Region` elevation fills, `BOX`/`CIRCLE` `XCLIP` details, incremental view fingerprinting, blackboard crash recovery).
- Port the full `10_Auto2DProjector` math suite (3×3 Jacobi PCA, Bilateral Symmetry, Shannon Voxel Entropy/GCI, 2D Hashed DBSCAN, MaxRects + Simulated Annealing + Whitespace Relaxation, Volume-Weighted Dimension Saliency, Non-Crossing Leader Rails) and add 4 SolidCraft-aware upgrades:
  1. Component/Material-Transition Weighted 1D KDE section discovery.
  2. Parent-Child View Dependency Graph (DAG) for topological incremental rebuilds.
  3. Exact `drawing.scene` 2D Anchor Resolver (inverse-scaled to 1:1 Model Space, no geometry snap).
  4. 2D Anti-Collision Interval / Force-Directed Solver for dimensions and leader callouts.

### 2.4 1:1 Canonical Model Space First & Opt-In Paper Space Sheets
- Build (`S2B` / `S2BR`) generates **1:1 Canonical Model Space Grids** first (`SHEET_ROW` grid for `SC_DRAWING`; `ORTHO_ALIGNED` grid for `BASELINE`/`AUTOKDE`) containing native AutoCAD curves, raw-material layers, hatches, native `Dimension`s, `MLeader`s, and `AcDbTable` BOM & Revision schedules.
- Paper Space viewport layouts (`CREATE_2D_SHEETS`) are disabled by default and generated cleanly on demand with ISO/custom titleblocks and `"DWG To PDF.pc3"` page setup.

## 3. Guardrails & Performance
- **Zero Crash Residue:** Blackboard sysvar snapshot/restore + `SCA2D_TEMP_DEBRIS` sweep (`S2REC`, auto-run at start of `S2S`/`S2B`/`S2BR`).
- **Incremental Build Speed:** Per-view fingerprint hashing ensures `S2B` rebuilds only views whose geometry, cards, tree rules, or gizmos actually changed.
- **Clean Client Handoff:** `S2CLEAN` strips staging cards, gizmos, XRecords, and `SCA2D-` internal prefixes leaving clean client DWG deliverables.
- **Static & Build Health:** Must pass all 8 checks of `setup/Verify-CadSetup.ps1` (balanced LISP, zero duplicate `c:*`, alias integrity, zero nested-`defun` leaks, DCL integrity, `COMMANDS.md` sync, `.NET 10` build, and headless `accoreconsole` tests).
