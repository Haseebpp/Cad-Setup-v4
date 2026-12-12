# Cad-Setup-v4

**Production AutoCAD Drafting, Block Surgery, and 3D-to-2D Engineering Automation Suite**

Built on a 6-layer horizontal architecture combining **AutoLISP / Visual LISP**, **DCL dialogs**, **Excel-synced CSV configs**, and **on-demand `.NET 10` C# plugins**.

---

## Overview

`Cad-Setup-v4` eliminates repetitive CAD friction for architectural, interior, and joinery drafting:
- **Zero-Path-Hardcoding Portable Setup:** Dynamically resolves its root via `Autorun.lsp` and auto-detects installed AutoCAD directories.
- **Database-Driven Layer & Material Standards:** 46 production layers (`Db_Layers.lsp`), realistic material RGB swatches (`Db_RealisticLayers.lsp`), custom hatch patterns (`config/patterns/`), and an automated model-space legend (`BLL`).
- **High-Velocity Drafting Keys & Macros:** Single-key layer memory (`0`–`8`, `-`, `/`), left-hand command aliases (`99_Aliases.lsp`), smart step-out/cascade exit (`UN` / `UNA`), and safe RefEdit/KB saves (`QS`, `SVC`).
- **Hierarchical In-Place Block Editing:** SketchUp-style nested `-REFEDIT` navigation (`IB`), non-RefEdit block editing (`KB`), instant group isolation (`GIS`/`GUN`), and zero-axis block transforms (`RB`, `RBH`, `RBV`).
- **Auto2DProjector V4 (`Commands/10_Auto2DProjector/`):** Full 3D-to-2D projection, interactive 3D staging (`A2S`), live STEP file linking (`DotNet_StepLink`), RGB-to-Layer adaptive hatching (`RGB2LAYER` / `R2L`), ACIS sections, `XCLIP` details, auto-dimensioning, `MLEADER` rails, viewport sheet packing (`A2B`), and client-delivery cleanup (`A2D-CLEAN`).
- **`.NET 10` Native Acceleration (`DotNet/`):** 8 single-file C# plugins compiled automatically when modified and loaded via timestamped `NETLOAD` assemblies (including native WinForms clipboard/editor helpers and `CAD-SETUP-DEBUG` diagnostic sync).

---

## Folder Map

```text
Cad-Setup-v4/
├── Autorun.lsp               # Master AutoCAD APPLOAD / Startup Suite entry point
├── AGENTS.md                 # High-signal context & rules for AI coding agents
├── config/                   # Centralized settings & tracked hatch patterns (.pat)
├── setup/                    # Workstation installer, command index generator & verifier
├── tests/                    # Headless AutoCAD (accoreconsole.exe) integration tests
├── templates/                # Scaffolds for new LISP commands & .NET 10 plugins
├── docs/                     # Architecture, developer guide & auto-generated COMMANDS.md
├── Core/                     # Level 0: Logging, path resolvers, re-entrant Undo
├── Helpers/                  # Level 1: ActiveX, Geometry, Graphics, Layers, Selection, Strings
├── Database/                 # Level 2: Pure data dictionaries (layers, sysvars, presets, blocks)
├── Commands/                 # Level 3: Domain command suites, 03_Blocks/, 10_Auto2DProjector/, 99_Aliases
├── UI/                       # Level 4: Static DCL dialogs & event controllers
└── DotNet/                   # Level 5: .NET 10 single-file C# AutoCAD plugins
```

---

## Quick Start & Installation

### Requirements
- **Full Suite (with `.NET` acceleration, `IB`, `KB`, `SAVEASCOPY`, `STEP` link):** AutoCAD 2027 + `.NET 10 SDK` (or AutoCAD 2025–2026 with `*CadSetup-DotNet-TFM*` set to `"net8.0-windows"` in `config/settings.local.lsp`).
- **AutoLISP-Only Mode:** AutoCAD 2020–2027 (full LISP/Visual LISP support).

### Workstation Setup
1. Clone this repository to a permanent folder.
2. Run the PowerShell installer to register AutoCAD Support Paths (including `UI\` and `config\patterns\`) and Trusted Locations:
   ```powershell
   powershell -ExecutionPolicy Bypass -File .\setup\Install-CadSetup.ps1 -SetAcadDir
   ```
   *(Pass `-DryRun` first to preview registry changes.)*
3. Open AutoCAD -> run `APPLOAD` -> **Startup Suite** -> **Contents...** -> Add `Autorun.lsp` from the repo root.
4. *(Optional)* Enable the custom `MBUTTONORBIT` system variable (`Shift+MiddleClick` pan/orbit toggle) from an elevated PowerShell prompt:
   ```powershell
   .\setup\Register-MButtonOrbit.ps1
   ```
5. In AutoCAD, run `LOAD-LAYERS` (`RL`) and `LOAD-STYLES` (`LST`) in any drawing to populate the 46 standard layers, text styles, and dimstyles.

---

## Key Command Highlights

| Category | Commands / Aliases | Description |
| :--- | :--- | :--- |
| **System & Reload** | `RCS`, `DNB`, `DOTNET-STATUS`, `CAD-SETTINGS` | Reload LISP/DotNet suites, build C# plugins, open interactive settings DCL |
| **Workflow Keys** | `0`–`8`, `-`, `/`, `1M`, `GL`, `BL` | Temporary layer-switching drafting keys, structural grids, joinery block palette |
| **Standards** | `RL` (`LOAD-LAYERS`), `LST`, `BLL`, `RSV` | Sync 46 layers & styles from `Database/`, draw model-space legend, apply sysvars |
| **Block Surgery** | `BIP`, `DB`, `GB`, `UB`, `RB`/`RH`/`RV`, `IB`, `KB`, `GIS`/`GUN` | Instant in-place blocks, unique blocks, hinge transforms, nested RefEdit/KB editing |
| **Session & Save** | `UN`, `UNA`, `QS`, `SVC` (`SAVEASCOPY`) | Step-out / cascade close editors & isolations; RefEdit-safe QSAVE & Save-a-Copy |
| **Geometry & Poly** | `2PL` (`ANY2PL`), `DS` (`DYNSTRETCH`), `WRAP`, `TESS`, `TC`, `BBOX` | Convert curves/regions/hatches to LWPOLYLINE, dynamic stretch, shrinkwrap |
| **Auto2DProjector** | `A2D`, `A2D-AUTO`, `A2S`, `A2B`, `A2BR`, `A2CFG`, `R2L`, `A2D-CLEAN` | 3D-to-2D dashboard, interactive staging, live STEP sync, RGB-to-Layer, client clean |

---

## Verification & Documentation

- **Health Check:** `powershell -ExecutionPolicy Bypass -File .\setup\Verify-CadSetup.ps1 -RunAcCore` (verifies LISP syntax, duplicate commands, alias targets, nested `defun` localization, required resources, `docs/COMMANDS.md` drift, `.NET` builds, and headless `accoreconsole.exe` integration tests).
- **Full Command Reference:** [docs/COMMANDS.md](docs/COMMANDS.md) *(auto-generated via `setup/Generate-CommandIndex.ps1`)*
- **Architecture:** [docs/ARCHITECTURE.md](docs/ARCHITECTURE.md)
- **Developer Guide:** [docs/DEVELOPER-GUIDE.md](docs/DEVELOPER-GUIDE.md)
- **AI Agent Context:** [AGENTS.md](AGENTS.md)
- **Auto2DProjector Suite:** [Commands/10_Auto2DProjector/README.md](Commands/10_Auto2DProjector/README.md)
