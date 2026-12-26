# AGENTS.md — AI Context Guide for Cad-Setup-v4

High-signal architecture, conventions, and CAD gotchas for AI agents working in this repository.

## 1. Repository Purpose & Stack
**Cad-Setup-v4** is an all-in-one AutoCAD architectural/joinery drafting automation suite written in:
- **AutoLISP / Visual LISP (`*.lsp`)**: 62 active runtime modules across 6 tiers (`334` commands).
- **DCL (`*.dcl`)**: 5 static dialog definitions (`UI/` and `Commands/10_Auto2DProjector/UI/`).
- **C# .NET 10 (`DotNet/DotNet_*.cs`)**: 8 single-file AutoCAD managed plugins compiled on demand via `dotnet build` (no `.csproj`).
- **CSV (`Commands/10_Auto2DProjector/Config/*.csv`)**: Excel-editable configuration tables for Auto2DProjector.
- **PowerShell 5.1 (`setup/*.ps1`, `tests/*.ps1`)**: Workstation installer, `MBUTTONORBIT` registry setup, command index generator, static/build verifier, and headless `accoreconsole.exe` integration tests.

Target environment: **AutoCAD 2027 (.NET 10, `net10.0-windows`)** on Windows for the full suite; **AutoCAD 2020–2027** for pure-AutoLISP commands (or AutoCAD 2025–2026 via `*CadSetup-DotNet-TFM*` set to `"net8.0-windows"` in `Autorun.lsp`).

## 2. Entry Point & Execution Order
[`Autorun.lsp`](Autorun.lsp) is added to AutoCAD's `APPLOAD` Startup Suite. On drawing open (or hot reload via `RCS` / `RELOAD-COMMAND-SUITES`):
1. Discovers repo root dynamically via `(findfile "Autorun.lsp")`.
2. Initializes runtime configuration defaults (`*CadSetup-DotNet-TFM*`, `*CadSetup-DotNet-AutoBuild*`, `*CadSetup-Ignore-Dirs*`, `*CadSetup-Debug*`, `*CadSetup-SolidCraft-Cli*`).
3. Recursively loads `.lsp` files in **unified alphabetical order** (files and non-ignored subfolders sorted together by name; skips `_Archive`, `Config`, `Logs`, `Patterns`, `UI`, `templates`, `tests`, `bin`, `obj`, and dot-folders) across **6 horizontal layers**:
   - **Level 0 — `Core/`**: `00_Init.lsp` (`CAD-SETUP-DEBUG` synced to `.NET` `CADSETUP_DEBUG`, `CadSetup:ResolveRepoFile`, `CadSetup:ResolveUiPath`), `01_Undo-Manager.lsp` (re-entrant `CadSetup:UndoStart`/`UndoEnd`/`UndoReset`).
   - **Level 1 — `Helpers/`**: `Help_ActiveX.lsp`, `Help_Geometry.lsp`, `Help_Graphics.lsp`, `Help_Layers.lsp`, `Help_Selection.lsp`, `Help_Strings.lsp`.
   - **Level 2 — `Database/`**: Pure data dictionaries only (`Db_Blocks.lsp`, `Db_Layers.lsp`, `Db_Presets.lsp`, `Db_RealisticLayers.lsp`, `Db_SysVars.lsp`).
   - **Level 3 — `Commands/`**:
     - `00_System-Variables.lsp` (auto-applies recommended sysvars on load)
     - `01_Workflow-Keys.lsp` (`0`–`8`, `-`, `/`, `GL`, `LL`/`ML`)
     - `02_Layers.lsp` (`LOAD-LAYERS`/`RL`, `LOAD-STYLES`/`LST`, `BUILD-LAYER-LEGEND`/`BLL`)
     - `03_Blocks/` (`01_Block-InPlace.lsp`, `02_Group-Isolate.lsp`, `03_Block-Isolate-Net.lsp`, `04_Block-Transforms-Palette.lsp`)
     - `04_Layout-Views.lsp`, `05_Selection-Filters.lsp`, `06_Utilities.lsp`, `07_Copy-Utilities.lsp`, `08_Dynamic-Stretch.lsp`, `09_Shrinkwrap.lsp`
     - `10_Auto2DProjector/` (`00_`..`11_`, `12_Stage/12a..12d`, `13_RGBToLayer/13a..13f`, `14_A2D_Stage_Settings_MText.lsp`, `15_A2D_Client_Clean.lsp`)
     - `11_PolyConverter.lsp`, `12_Editor-Macros.lsp`
     - `13_SolidCraftLink/` (SolidCraft `.sc` → `.step` + `.sc.json` live-link)
     - `14_SolidCraftA2DProjectorLink/` (self-contained SolidCraft 2D drawing bridge & staging suite — see [`Commands/14_SolidCraftA2DProjectorLink/AGENTS.md`](Commands/14_SolidCraftA2DProjectorLink/AGENTS.md))
     - `99_Aliases.lsp` (**always loads last**; pure 1-line aliases and overrides only)
   - **Level 4 — `UI/`**: `*-CTRL.lsp` controllers paired with static `.dcl` dialogs.
   - **Level 5 — `DotNet/`**: Compiles changed `DotNet_*.cs` files into `DotNet/bin/<Module>/<yyyymmddhhmmss>/<Module>_<stamp>.dll` and `NETLOAD`s them once per AutoCAD process (tracked via `vl-bb-ref '*CadSetup-DotNet-Loaded*`).

## 3. C# ↔ AutoLISP Bridge (`DotNet/`)
| C# Module | Key `[LispFunction]` / `[CommandMethod]` Exports | Used By |
| :--- | :--- | :--- |
| `DotNet_A2dEngine.cs` | `CadSetup:A2dFilterValidSolids`, `A2dSectionSlice`, `A2dColorizeSolprof`, `A2dBuildElevFill`, `A2dTagTempDebris`, `A2dSweepTempDebris` | `Commands/10_Auto2DProjector/` |
| `DotNet_IsolateBlock.cs` | `CadSetup:NetRefIbEnter`, `NetRefIbBeforeClose`, `NetRefIbAfterOpen`, `NetRefIbPrepareSave`, ... | `Commands/03_Blocks/03_Block-Isolate-Net.lsp`, `12_Editor-Macros.lsp` |
| `DotNet_KbBlockEdit.cs` | `CadSetup:NetKbEnter`, `NetKbSaveOne`, `NetKbSaveAll`, `NetKbDiscardOne`, `NetKbAdd`, `NetKbRemove`, ... | `Commands/03_Blocks/03_Block-Isolate-Net.lsp`, `12_Editor-Macros.lsp` |
| `DotNet_LayerGroup.cs` | `CadSetup:NetAddLayersToGroup` | `Commands/02_Layers.lsp` |
| `DotNet_MButtonOrbit.cs` | `MBUTTONORBIT-STATUS` (hooks `Shift+MiddleClick` pan/orbit via `MBUTTONORBIT`) | Runtime hook |
| `DotNet_SaveCopy.cs` | `SAVEASCOPY` (`SVC` alias) | `Commands/12_Editor-Macros.lsp` |
| `DotNet_StepLink.cs` | `CadSetup:StepPickFile`, `StepFileExists`, `StepReadLink`, `StepImportOrReplace` | `12_Stage/12a_A2D_Stage_Core_Step.lsp` |
| `DotNet_UiHelpers.cs` | `CadSetup:NetGetClipboardText`, `NetSetClipboardText`, `NetEditTextDialog`, `NetSetDebug`, `NetGetDebug` | `Core/00_Init.lsp`, `13_RGBToLayer/13a_R2L_State_IO.lsp` |

## 4. Conventions & Rules
1. **Naming Prefixes:**
   - AutoCAD commands: `c:UPPERCASE` (e.g. `c:BIP`, `c:A2D-STAGE`).
   - Shared helpers: `CadSetup:VerbNoun` (PascalCase).
   - Database globals: `*CadSetup-Noun-Data*`.
   - Auto2DProjector namespaces: `a2d:*`, `stage:*`, `_R2L:*`, `math:*`, `geom:*`, `elev:*`, `dim:*`, `lead:*`, `layout:*`, `sheet:*`, `native:*`, `draft:*`, `util:*`.
2. **Command Safety (Pattern A / B in `templates/Command_Template.lsp`):**
   - Non-trivial commands must localize `*error*`, restore modified sysvars (`cmdecho`, `osmode`, `clayer`, `expert`), and wrap database edits in `CadSetup:UndoStart` / `CadSetup:UndoEnd` (calling `CadSetup:UndoReset` in `*error*`).
   - **Never** wrap `-REFEDIT` (`c:IBH`) or `-PURGE` (`c:PUA`) in `UndoStart`/`UndoEnd`.
3. **Zero Global Leaks from Nested `defun`:**
   - AutoLISP has dynamic scope; any nested `(defun helper ...)` inside another `defun` **must** appear in the outer function's `/ locals` list (except `*error*`).
4. **Database Purity:** `Database/*.lsp` files must contain only `(setq *CadSetup-*-Data* ...)` and read-only accessor functions—no side effects or `(command ...)`.
5. **`.NET 10` Single-File Header:** Every `DotNet/DotNet_*.cs` must keep `#:property TargetFramework=net10.0-windows`, `#:property OutputType=Library`, and `#:property PublishAot=false` at lines 1–3. AutoCAD references come from `DotNet/Directory.Build.props`.
6. **Runtime Folders Untouched:** `Roaming/`, `Temp/`, and `ErrorReports/` are gitignored local AutoCAD runtime directories—do not edit or delete them. Custom hatch patterns (`MARBLE2.pat`, `ENDGRAIN.pat`) live in `Database/patterns/`.

## 5. How to Add New Functionality
- **New LISP Command:** Copy [`templates/Command_Template.lsp`](templates/Command_Template.lsp) into `Commands/` with the next numeric prefix, add short aliases to [`Commands/99_Aliases.lsp`](Commands/99_Aliases.lsp), and test in AutoCAD via `RCS`.
- **New .NET Command/Bridge:** Copy [`templates/DotNet_Template.cs`](templates/DotNet_Template.cs) to `DotNet/DotNet_<Name>.cs` and build/load via `DNB` (`DOTNET-BUILD`) in AutoCAD.
- **Standalone Auto2DProjector:** `Commands/10_Auto2DProjector/` remains self-contained (`a2d:root-dir`, `Config/*.csv`, `UI/Auto2DProjector.dcl`, `A2D-RELOAD`); preserve its XRecord (`A2D_VIEW_META`, `A2D_STAGE_META`) and XData (`A2D_R2L_*`, `A2D_TEMP_DEBRIS`) contracts (`15_A2D_Client_Clean.lsp` strips all of them on `A2D-CLEAN`).

## 6. Automated Verification & Command Index
After adding/renaming any LISP command or `.NET` export, regenerate [`docs/COMMANDS.md`](docs/COMMANDS.md):
```powershell
powershell -ExecutionPolicy Bypass -File .\setup\Generate-CommandIndex.ps1
```
Run the verifier after any LISP, DCL, config, or C# change:
```powershell
powershell -ExecutionPolicy Bypass -File .\setup\Verify-CadSetup.ps1 -RunAcCore
```
(Omit `-RunAcCore` to skip headless `accoreconsole.exe` tests; add `-SkipDotNet` for fast LISP-only checks.)
