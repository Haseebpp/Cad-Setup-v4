# Architecture

`14_SolidCraftA2DProjectorLink` uses a **100% self-contained, 6-layer vertical pipeline** bridging SolidCraft `.sc` archives and headless `solidcraft-cli.exe` into AutoCAD 2027 via two single-file `.NET 10` modules and 14 numbered AutoLISP modules, strictly following `10_Auto2DProjector`'s proven native projection and staging techniques.

---

## 1. Module / Layer Map

| Layer | Module / File | Responsibilities | Dependency Rule |
|---|---|---|---|
| **L0 — Data & Schemas** | `Schemas/SCA2D_*.lsp`, `Config/SCA2D_*.lsp`, `Config/sc_bundle_recipe.json` | Pure data schemas for `solidcraft-drawing/30` IR, Cards 1–5 validators, defaults, paper sizes, baseline recipe, CLI recipe. | Zero runtime dependencies; pure data only. |
| **L1 — .NET 10 Bridge & Engine** | `DotNet/DotNet_ScA2dBridge.cs`, `DotNet/DotNet_ScA2dEngine.cs`, `Scripts/Export-ScA2dBundle.ps1` | Direct `.sc` ZIP/JSON parsing, headless CLI bundle export (`.step` + `.sca2d.json` + `drawing.scene`), STEP import/replace, Component Tree live 3D sync & filtering, `AcDbTable` builder, XRecords, ACIS planar slice, `SOLPROF` colorizer, `Region` ElevFill, debris sweep. | AutoCAD 2027 Managed API + `.NET 10` BCL only; zero dependency on `10_` or `13_`. |
| **L2 — Config, Math & Translation** | `00_SCA2D_Config.lsp`, `01_SCA2D_Math_Algorithms.lsp`, `02_SCA2D_Schema_Translator.lsp`, `03_SCA2D_Decompose_Tree.lsp` | Schema/config loader, PCA/Symmetry/GCI/Mat-Weighted KDE/DBSCAN/DAG/Scene-Anchor/Anti-Collision math, `.sc` & Baseline/AutoKDE → IR translation, 3-way `S2SYNC` merge, grouped `[xN]` tree resolver. | Depends only on L0 + L1. |
| **L3 — Interactive Staging & 2-Way UI** | `UI/SolidCraftA2D.dcl`, `04_SCA2D_Stage_Cards.lsp`, `05_SCA2D_Stage_Gizmos.lsp`, `06_SCA2D_Stage_Commands.lsp`, `12_SCA2D_UI_Controller.lsp` | 2-way DCL ↔ 5 editable MText cards, copy/move/flip-stable 3D spatial gizmos, `S2S`/`S2S-NEW`/`S2SYNC`/`S2D`/`S2TREE`/`S2REC`. | Depends on L0–L2. |
| **L4 — Native Projection & Annotation** | `07_SCA2D_Projection_Engine.lsp`, `08_SCA2D_Section_Detail_Engine.lsp`, `09_SCA2D_Annotation_Tables.lsp` | `10_Auto2DProjector`-pattern `SOLPROF`, `REF`-mode styling, ElevFill, raw-material layers/hatches, planar ACIS sections, `BOX`/`CIRCLE` `XCLIP` details, exact scene-coord native Dims/MLeaders, Anti-Collision, `AcDbTable` BOM/Revisions. | Depends on L0–L3. |
| **L5 — Layout, Orchestration & Delivery** | `10_SCA2D_Canonical_Layout.lsp`, `11_SCA2D_Builder_Orchestrator.lsp`, `13_SCA2D_Client_Clean.lsp` | 1:1 Canonical Model Space Grids (`SHEET_ROW` & `ORTHO_ALIGNED`), MaxRects+SA opt-in Paper Space sheets, fingerprint-cached `S2B`/`S2BR`, `S2CLEAN` delivery stripper. | Depends on L0–L4. |

### Core Invariants
1. **Single Unified IR:** `SC_DRAWING`, `BASELINE`, `AUTOKDE`, and `HYBRID` modes all compile to the exact same `SCA2D` Intermediate Representation before staging or building.
2. **MText Cards Are Live Source of Truth:** After initial DCL staging, the 5 MText cards + 3D spatial gizmos hold the authoritative staged state; `S2D` reads them back in 2-way sync, and `S2B` reads them zero-prompt.
3. **3-Way Non-Destructive Sync:** `S2SYNC` never silently overwrites manual card/gizmo edits; per-row base hashes in `SCA2D_SYNC_BASE` guarantee user-edits-win merging.
4. **Blackboard Crash Safety:** Every build snapshots sysvars on the AutoCAD blackboard and tags temporary geometry with `SCA2D_TEMP_DEBRIS` so `S2REC` cleanly recovers even after an uncatchable ACIS exception.

---

## 2. End-to-End Data Flow

```mermaid
flowchart TD
    SC[".sc ZIP Archive\n(document.json + drawings/*.json)"] -->|"Direct .NET ZipFile"| BRIDGE["DotNet_ScA2dBridge.cs"]
    SC -->|"Headless CLI (STEP + BOM + drawing.scene)"| PS["Export-ScA2dBundle.ps1"]
    PS -->|"AcTranslators.exe -> 3D Block"| BRIDGE
    CAD3D["Raw AutoCAD 3D Solids\n(Baseline / AutoKDE)"] --> IR

    BRIDGE --> IR["Unified SCA2D IR\n(02_SCA2D_Schema_Translator.lsp)"]
    IR <-->|"2-Way Sync (S2S / S2D)"| DCL["UI/SolidCraftA2D.dcl"]
    DCL <-->|"5 Editable MText Cards + 3D Gizmos"| STAGE["SCA2D-STAGE\n(Cards 1-4 + Card 5 Grouped Tree Outliner)"]

    STAGE -->|"S2B / S2BR"| MATH["01_SCA2D_Math_Algorithms.lsp\n(DAG, PCA, Mat-KDE, DBSCAN, Scene Coords, Anti-Collision)"]
    MATH --> ENG["DotNet_ScA2dEngine.cs + SOLPROF\n(10_Auto2DProjector Native Techniques)"]
    ENG --> MS["1:1 Canonical Model Space Grid\n(Raw Material Layers, Hatches, Dims, MLeaders, AcDbTables)"]
    MS -->|"Opt-In (CREATE_2D_SHEETS = T)"| PSHEET["Paper Space Viewport Layouts\n(SC Sheet Specs or MaxRects+SA Packed)"]
```

---

## 3. Repository Layout

```text
DotNet/
├── DotNet_ScA2dBridge.cs
└── DotNet_ScA2dEngine.cs

Commands/14_SolidCraftA2DProjectorLink/
├── AGENTS.md / CLAUDE.md / README.md
├── docs/
│   ├── vision.md / prd.md / open-questions.md
│   ├── architecture.md / tech-stack.md / roadmap.md / building.md
│   ├── protocols.md / design-system.md
│   ├── research/landscape.md
│   └── agents/ (domain.md, issue-tracker.md, triage-labels.md)
├── Config/
│   ├── SCA2D_Settings.lsp
│   ├── SCA2D_Layers.lsp
│   ├── SCA2D_PaperSizes.lsp
│   ├── SCA2D_Baseline.lsp
│   └── sc_bundle_recipe.json
├── Schemas/
│   ├── SCA2D_Drawing_Schema.lsp
│   ├── SCA2D_Cards_Schema.lsp
│   ├── SCA2D_MaterialHatch_Schema.lsp
│   └── SCA2D_TreeOutliner_Schema.lsp
├── Scripts/
│   └── Export-ScA2dBundle.ps1
├── UI/
│   └── SolidCraftA2D.dcl
├── Logs/
└── 00_SCA2D_Config.lsp .. 13_SCA2D_Client_Clean.lsp
```
