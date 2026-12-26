# Vision

> Status: accepted baseline (2026-12-23).

## Statement

**14_SolidCraftA2DProjectorLink** is a self-contained AutoCAD 2027 drafting automation suite that bridges **SolidCraft's declarative 2D drawing schema (`solidcraft-drawing/30`) and 3D assembly model** directly into an interactive, native AutoCAD staging and 1:1 projection workflow. It unifies SolidCraft-imported multi-sheet drawings, classic Baseline orthographic projections, and Mathematical/Algorithmic view discovery under one clean schema, allowing architectural and joinery drafters to preview, edit layers/hatches/settings/component visibility directly in AutoCAD MText cards and 3D gizmos before building canonical 1:1 Model Space deliverables.

## Core Shape

1. **Direct SolidCraft Archive & CLI Bridge (`.NET 10`)** — Reads `.sc` ZIP archives (`document.json`, `drawings/*.json`) instantaneously via `System.IO.Compression` and exports `.step` + live BOM + `drawing.scene` anchor coordinates via a bundled headless `solidcraft-cli.exe` script.
2. **Staging-First Interactive CAD Interface (2-Way DCL ↔ 5 Editable MText Cards + 3D Gizmos)** — An initial setup DCL previews detected drawings, sheets, views, materials, and the grouped component tree, then converts everything into 5 live editable MText cards (including a SolidCraft Browser-style Component Tree Outliner with live non-destructive 3D visibility/opacity sync) alongside interactive 3D spatial gizmos.
3. **Native AutoCAD Projection & Mathematical Engine** — Executes `10_Auto2DProjector`'s proven native projection pipeline (`SOLPROF`, planar ACIS slicing, occluded/painter `Region` elevation fills, `XCLIP` details) enhanced with SolidCraft-aware mathematical algorithms (Component/Material-Weighted KDE, View Dependency DAG, Exact `drawing.scene` Anchor Resolver, and 2D Anti-Collision Solver).
4. **1:1 Canonical Model Space Deliverables (Opt-In Paper Space Sheets)** — Builds native AutoCAD curves on raw SolidCraft material-named layers, directional hatches, native `Dimension`s, `MLeader`s, and `AcDbTable` BOM/Revision schedules in 1:1 Model Space grids first, with Paper Space viewport layouts generated on demand.

## Non-Goals

- **Not modifying or replacing `10_Auto2DProjector` or `13_SolidCraftLink`:** Both legacy/sibling suites remain untouched and independent.
- **Not a SolidCraft 2D vector-dump importer:** Geometry is always projected natively from imported 3D ACIS solids inside AutoCAD (`SOLPROF` + `DotNet_ScA2dEngine.cs`) so users retain full interactive 3D staging, gizmo editing, and native CAD solid compatibility.
- **Not a multi-segment ACIS solid-boolean unfolding engine:** Section cuts strictly follow `10_Auto2DProjector`'s reliable planar ACIS slicing (`X`/`Y`/`Z`/`2-Point`); multi-segment SolidCraft cuts map cleanly to their primary plane.
- **Not a standalone web or external desktop UI:** All user interaction happens natively inside AutoCAD via DCL, Model Space MText cards, and 3D spatial gizmos.

*(Note: Future write-back from AutoCAD edits back into SolidCraft `.sc` files is tracked as a `deferred` roadmap goal in [open-questions.md](open-questions.md), not a hard non-goal.)*

Decisions and unresolved questions live in [open-questions.md](open-questions.md).
