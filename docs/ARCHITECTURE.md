# Cad-Setup-v4: Architecture Reference

A modular 6-layer horizontal architecture for AutoCAD AutoLISP, DCL, and `.NET 10` C# production drafting.

---

## 1. Six-Layer Horizontal Hierarchy

`Autorun.lsp` reads centralized settings from `config/settings.lsp` (plus optional `config/settings.local.lsp`) and loads every runtime layer strictly from low to high dependency order:

```mermaid
flowchart TD
    CFG["config/settings.lsp<br/>(+ optional settings.local.lsp)"] --> L0
    subgraph Execution ["Sequential Load Order (Core -> DotNet)"]
        L0["Layer 0: Core/<br/>Init, Path Resolution, Re-entrant Undo"]
        L1["Layer 1: Helpers/<br/>ActiveX, Geometry, Graphics, Layers, Selection, Strings"]
        L2["Layer 2: Database/<br/>Pure Data: Layers, RealisticLayers, SysVars, Presets, Blocks"]
        L3["Layer 3: Commands/<br/>Workflow Keys, Blocks, Utilities, Auto2DProjector, Macros, 99_Aliases"]
        L4["Layer 4: UI/<br/>Static DCL Dialogs & Event Controllers"]
        L5["Layer 5: DotNet/<br/>.NET 10 Single-File C# Plugins (On-Demand Build + NETLOAD)"]
    end
    L0 --> L1 --> L2 --> L3 --> L4 --> L5
```

---

## 2. Startup & Hot-Reload Lifecycle

1. **Root Discovery:** `CadSetup:GetDir` locates `Autorun.lsp` via `(findfile "Autorun.lsp")`—zero hardcoded repository paths.
2. **Configuration Load (`CadSetup:LoadConfig`):** Loads `config/settings.lsp` and gitignored `config/settings.local.lsp` (if present) for `.NET` TFM, auto-build toggle, ignored folders, and debug verbosity.
3. **Unified Alphabetical Recursive Loader (`CadSetup:LoadFolder`):** Merges `*.lsp` files and non-ignored subdirectories into a single case-insensitive alphabetical queue, ensuring:
   - `Commands/03_Blocks/` loads strictly between `02_Layers.lsp` and `04_Layout-Views.lsp`.
   - `Commands/10_Auto2DProjector/` (`00_`..`11_`, `12_Stage/`, `13_RGBToLayer/`, `14_`, `15_`) loads in numeric order.
   - `Commands/99_Aliases.lsp` always loads last.
   - Non-code directories (`_Archive`, `Config`, `Logs`, `UI`, `templates`, `tests`, `bin`, `obj`, `.*`) are always skipped.
4. **On-Demand `.NET 10` Compilation (`CadSetup:LoadDotNet`):**
   - Computes a source stamp (`mtime + size`) per `DotNet/DotNet_*.cs`.
   - If the source changed and `.NET` SDK is installed, runs `dotnet build <file>.cs` (importing `DotNet/Directory.Build.props`, which auto-detects AutoCAD 2028..2025 or honors `CADSETUP_ACAD_DIR`) into a timestamped folder `DotNet/bin/<Module>/<yyyymmddhhmmss>/`.
   - Timestamped assembly names bypass AutoCAD's `NETLOAD` DLL file lock and same-name reload guard.
   - Tracks loaded DLLs on AutoCAD's process blackboard (`*CadSetup-DotNet-Loaded*`) so subsequent drawings skip redundant `NETLOAD`s.
5. **Drawing Standards Initialization:** `00_System-Variables.lsp` applies recommended system variables from `Database/Db_SysVars.lsp` on load. Production layers (`Db_Layers.lsp`) and text/dimension styles (`LOAD-STYLES` / `LST`) are applied cleanly on demand via `LOAD-LAYERS` (`RL`) or workflow keys (`0`–`8`, `-`).

---

## 3. Directory Map & Responsibilities

| Path | Layer / Role | Key Contents |
| :--- | :--- | :--- |
| [`Autorun.lsp`](../Autorun.lsp) | Entry Point | `LOAD-COMMAND-SUITES`, `RCS`, `DOTNET-BUILD` (`DNB`), `DOTNET-REBUILD`, `DOTNET-STATUS` |
| [`AGENTS.md`](../AGENTS.md) | AI Context | High-signal rules, module map, contracts, and CAD gotchas for AI agents |
| `config/` | Configuration & Assets | `settings.lsp`, `settings.local.lsp.example`, `patterns/{MARBLE2,ENDGRAIN}.pat` |
| `setup/` | Install & Verify | `Install-CadSetup.ps1`, `Register-MButtonOrbit.ps1`, `Generate-CommandIndex.ps1`, `Verify-CadSetup.ps1` |
| `tests/` | Headless Tests | `Run-AcCoreTests.ps1` (AutoCAD `accoreconsole.exe` integration smoke tests) |
| `templates/` | Boilerplate | `Command_Template.lsp` (Pattern A/B), `DotNet_Template.cs` |
| `Core/` | Level 0 | `00_Init.lsp` (`CAD-SETUP-DEBUG` + `.NET` sync, repo path resolvers), `01_Undo-Manager.lsp` |
| `Helpers/` | Level 1 | `Help_ActiveX`, `Help_Geometry`, `Help_Graphics`, `Help_Layers`, `Help_Selection`, `Help_Strings` |
| `Database/` | Level 2 (Pure Data) | `Db_Layers` (46 layers), `Db_RealisticLayers`, `Db_SysVars`, `Db_Presets`, `Db_Blocks` |
| `Commands/` | Level 3 | `00_`–`12_` command suites, `03_Blocks/`, `10_Auto2DProjector/`, `99_Aliases.lsp` |
| `UI/` | Level 4 | Static `.dcl` dialogs + `*-CTRL.lsp` controllers (`CAD-SETTINGS`, `BLOCK-PALETTE`, `GRID-GENERATOR`, `LAYER-SELECTOR`) |
| `DotNet/` | Level 5 | `Directory.Build.props` + 8 `DotNet_*.cs` acceleration/native-API plugins (including `DotNet_UiHelpers.cs`) |

---

## 4. Sub-Architecture: `Commands/10_Auto2DProjector/`

`10_Auto2DProjector` is a self-contained modular 3D-to-2D engineering drafting suite (`Config/*.csv`, `UI/Auto2DProjector.dcl`, `c:A2D-RELOAD`):
- **`00_`–`02_`**: CSV-synced config & profiles, vector/PCA/KDE/DBSCAN math, 3D solid decomposition.
- **`03_`–`07_`**: Projection (`SOLPROF` + `DotNet_A2dEngine` acceleration + `03_B1..B3` elevation solid-color fills), ACIS sections, `XCLIP` detail boxes, density-scaled dimensions, non-crossing `MLEADER`s.
- **`08_`–`11_`**: Simulated annealing sheet packer, Model/Paper Space XRecord (`A2D_VIEW_META`) & viewport builder, `A2D-AUTO`/`A2D-STEP` orchestrator, 4-zone DCL UI controller.
- **`12_Stage/` (`12a`–`12d`)**: Interactive 3D staging gizmos (`A2D_STAGE_META`), live STEP link (`DotNet_StepLink`), crash recovery (`A2REC`), and incremental builder (`A2B` / `A2BR`).
- **`13_RGBToLayer/` (`13a`–`13f`)**: RGB-to-Layer sync, adaptive realistic material classifier, live editable MText table, crash-proof region hatch engine (`RGB2LAYER`/`R2L`, `A2R2L`).
- **`14_`–`15_`**: Per-assembly editable settings MText card (`A2CFG`) and complete client-delivery footprint cleaner (`A2D-CLEAN` / `A2CLEAN`, `HATCH2LAYER` / `H2L`).

---

## 5. Sub-Architecture: In-Place Block Editing (`IB`, `KB`, `GIS`)

Three complementary workflows handle nested block editing without losing context:
1. **`IB` (`Commands/03_Blocks/03_Block-Isolate-Net.lsp` + `DotNet_IsolateBlock.cs`)**: SketchUp-style hierarchical `-REFEDIT` navigation stack (`Root -> A -> B -> C`) with `IBH` (hide rest) and `UN`/`UNA` step-out/cascade close.
2. **`KB` (`03_Block-Isolate-Net.lsp` + `DotNet_KbBlockEdit.cs`)**: Non-RefEdit in-place block editor supporting add/remove/base/hide/fade/lock (`UKB`, `DKB`, `KBH`, `KBF`, `KBL`, `KBADD`, `KBREM`, `KBB`).
3. **`GIS` / `GUN` (`02_Group-Isolate.lsp`)**: Fast explode-and-isolate edit session for single static blocks, automatically regrouped via `BIP` on `GUN` or `UN`.
