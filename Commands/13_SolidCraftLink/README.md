# 13_SolidCraftLink — SolidCraft ↔ AutoCAD Live-Link Suite

Dedicated subsystem for importing and live-syncing native SolidCraft designs (`.sc` and `.solidcraft`) into AutoCAD alongside **Auto2DProjector (`A2S` / `A2S-SYNC` / `A2B`)**.

## How It Works (v1)
1. **Pick `.sc` / `.solidcraft` directly in `A2S`** (or `SC-IMPORT` / `SCI`).
2. [`DotNet/DotNet_StepLink.cs`](../../DotNet/DotNet_StepLink.cs) detects `.sc`/`.solidcraft` and calls [`Scripts/Export-SolidCraft.ps1`](Scripts/Export-SolidCraft.ps1) via `solidcraft-cli.exe` in a **single headless run** using [`Config/sc_export_recipe.json`](Config/sc_export_recipe.json).
3. Two sidecar files are written atomically beside your `.sc` file:
   - `<model>.step` — Exact B-rep STEP assembly (with provenance hash).
   - `<model>.sc.json` — Rich extracted metadata (`document.metadata`, `material.list`, `appearance.list`, `assembly.bom`, `component.list`, `parameters.list`, `inspect.section.list`, `view.list`, `note.list`).
4. AutoCAD translates `<model>.step` via `AcTranslators.exe`, imports/replaces the 3D block in-place, keeps `A2D_STEP_LINK` pointing to your original `.sc` file, and stamps `A2D_SC_LINK` pointing to `<model>.sc.json`.
5. On every `A2S`, `A2S-SYNC`, or `SC-SYNC`, `Export-SolidCraft.ps1` always re-exports fresh `.step` + `.sc.json` files (with `--allow-errors` so minor feature warnings never block drafting, while surfacing warnings to the command line).

## Commands
| Command | Alias | Purpose |
| :--- | :--- | :--- |
| `SC-IMPORT` | `SCI` | Pick & import `.sc`/`.solidcraft` (Stage via `A2S` or `BlockOnly`) |
| `SC-SYNC` | `SCS` | Re-export & reload all SolidCraft-linked assemblies in-place |
| `SC-INFO` | `SCINF` | Print extracted materials, appearances/RGBs, BOM, parameters & views from `.sc.json` |
| `SC-EXPORT` | `SCEXP` | Headless export `.sc`/`.solidcraft` → `.step` + `.sc.json` without importing |

## Extending What Gets Extracted
Edit [`Config/sc_export_recipe.json`](Config/sc_export_recipe.json) to add or tweak any command from `solidcraft-cli commands` (e.g., `assembly.mass_properties`, `config.table`, `woodwork.cutlist`, `drawing.list`) — **no C# recompile required**.

## Planned Automation Roadmap (Phase 2+)
- **Exact Material/Appearance → Auto-R2L**: Seed `13_RGBToLayer` directly from SolidCraft material names & RGB swatches instead of color-only CIE Lab matching.
- **BOM & Woodwork Cutlist Tables**: Spawn native AutoCAD tables / MText schedules and auto-populate `07_A2D_Leader_Engine` material/part callouts.
- **Saved Section Planes & Views → Auto-Gizmos**: Spawn `A2D-STAGE` 3D Section Planes (`S01`…) and custom view arrows directly from `.sc.json`.
- **Configurations & Parameter Variants**: Stage multiple size/config variants from one `.sc` file via `--param NAME=EXPR`.
- **Titleblock & Headless 3D Renders**: Sync `document.metadata` fields and embed `solidcraft-cli snapshot` PNGs on `_3D` presentation sheets.
