# Auto2DProjector V4 — Software Architecture & Phased Implementation Plan

> [!IMPORTANT]
> **Phases 1-6 Implemented:** `Auto2DProjector_V3_Native.lsp` has been archived to [Auto2DProjector_V3_Native.lsp.bak](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/_Archive/Auto2DProjector_V3_Native.lsp.bak) and decomposed into 12 numbered AutoLISP modules (`00_`..`11_`), 3 structured CSV configuration tables (`Config/*.csv`), and the static 4-zone DCL dashboard (`UI/Auto2DProjector.dcl`).
> See [README.md](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/README.md) for the complete command and CSV reference.

---

## 1. Settled Design Decisions Summary

| Area | Settled Architectural Decision |
| :--- | :--- |
| **Package Structure** | Self-contained modular suite inside `Commands/10_Auto2DProjector/` (`*.lsp`, `Config/*.csv`, `UI/*.dcl`, `_Archive/`), auto-loaded by `Autorun.lsp` (`RCS`) and portable standalone via `A2D-RELOAD`. |
| **Execution Modes** | **Three-Tier Suite**: (1) `A2D-AUTO` / `AUTO2DNATIVE` headless one-click automation, (2) `A2D` / `AUTO2D` Master 4-Zone DCL Command Center, (3) `A2D-STEP` guided step-by-step runner + 7 standalone toolset commands (`A2D-PROJ`, `A2D-SECT`, `A2D-DET`, `A2D-DIM`, `A2D-LEAD`, `A2D-SHEET`, `A2D-3D`). |
| **Single Source of Truth** | Standardize on **1:1 Model Space 2D Arrangement + Viewport-Based Sheets (`_2D_VP` / `_2D`) + `_3D` Presentation Sheet**. Retire the duplicate Direct-Paper-Space scaled geometry path so standalone tools always create/edit true 1:1 CAD geometry in Model Space. |
| **Layers & Color Mode** | Dedicated CSV-configurable `A2D-*` layers styled to `Cad-Setup-v4` plot standards (so `<Base>_3D` viewports safely `VPLAYER`-freeze `A2D-*` without hiding 3D solids on `R-*` layers), plus a DCL/CSV toggle between **Preserve 3D Solid Colors** and **Strict ByLayer Colors**. |
| **CSV & Dynamic Sync** | Structured `Config/` folder with three Excel-clean tables: `A2D_Settings.csv` (multi-profile columns), `A2D_PaperSizes.csv`, and `A2D_Layers.csv`. Two-way sync with DCL + **Open in Excel**, **Reload CSV**, and **Import/Export Job CSV** buttons. |
| **Interactive Sections** | Support **X** (Cross), **Y** (Longitudinal), **Z** (Horizontal Plan) cuts, direction flip (`+`/`-`), and custom **2-point CAD cuts**. Clickable DCL `image_button` silhouette preview + candidate checklist + 0–100% slider + `Pick Cut in CAD >`. |
| **Popup Detail Boxes** | **Rectangular Box** (default via `XCLIP` rectangular) or **Circular** callouts on **any 2D view** (Front, Top, Right, or Section). Combine auto-DBSCAN candidates with DCL box clicking and `Draw Box in CAD >` (`getpoint`/`getcorner`), per-box magnification scale, 1:1 MS callout frame/tag, and optional detail micro-dims. |
| **Dimension Density** | Continuous **0–100% Density Slider** + quick presets (`Off`, `Overall Only`, `Low`, `Medium`, `High/Shop`, `Ultra`) dynamically scaling `min-gap-mm` and `max-chains`/`max-cyls` in live preview, scope toggles (Primary, Section, Detail, Holes/Radii), and `ARCH-TICK` vs `ISO-ARROW` dimstyles. |
| **Automated Leaders** | New **Smart Multi-Mode `MLEADER` Engine (`A2D-LEAD`)**: calls out Solid Layer/Material (`R-MAT-*` description + auto board thickness `min(dx,dy,dz)`), Nested Block/STEP Part Name, or BOM Balloon `#` (+ optional Parts Schedule Table), deduplicated per view on non-crossing Left/Right rails outside dimensions. |
| **Paper, Scale & Plot** | CSV-driven ISO A0–A4, ANSI, Portrait/Landscape, and Custom sizes; auto-assign `"DWG To PDF.pc3"` + canonical media size on layouts; **Auto-Optimal Scale** vs **Fixed Locked Scale** (`1:10`, etc.); **Built-in Procedural ISO Frame** vs **Custom DWG/Block Titleblock**. |
| **Master DCL UI** | **Wide Single-Screen 4-Zone DCL Dashboard** with dual dynamic vector previews: (1) Interactive Assembly Silhouette for Sections & Detail Boxes, and (2) Live Pure-Math Sheet Layout, Scale, Fill %, Dim Density & Leader Rail Preview with `< Sheet 1/N >` switcher. |

---

## 2. Decomposed Module Architecture (Completed Baseline + Target Seams)

```mermaid
flowchart TD
    CSV["Config/*.csv (Settings, PaperSizes, Layers)"] --> M00["00_A2D_Config.lsp (State & CSV Manager)"]
    M00 --> M01["01_A2D_Math_Utils.lsp (Math, Color, PCA, KDE, DBSCAN)"]
    M01 --> M02["02_A2D_Decompose_Analyze.lsp (3D Clone, Solid Meta & Detectors)"]
    M02 --> M03["03_A2D_Projection_Engine.lsp (Layers, SOLPROF & A2D-PROJ)"]
    M03 --> M04["04_A2D_Section_Engine.lsp (ACIS X/Y/Z/2Pt Cuts & A2D-SECT)"]
    M03 --> M05["05_A2D_Detail_Engine.lsp (Rect/Circ XCLIP Boxes & A2D-DET)"]
    M03 --> M06["06_A2D_Dimension_Engine.lsp (0-100% Density Dims & A2D-DIM)"]
    M03 --> M07["07_A2D_Leader_Engine.lsp (Smart MLeaders, Balloons & A2D-LEAD)"]
    M02 --> M08["08_A2D_Layout_Optimizer.lsp (Pure-Math SA Packing & 1:1 Elev)"]
    M08 --> M09["09_A2D_Sheet_Viewport_Builder.lsp (XRecord, PDF Plot, A2D-SHEET, A2D-3D)"]
    M04 --> M10["10_A2D_Orchestrator.lsp (A2D-AUTO & A2D-STEP Pipeline)"]
    M05 --> M10
    M06 --> M10
    M07 --> M10
    M09 --> M10
    M08 --> M11["11_A2D_UI_Controller.lsp + UI/Auto2DProjector.dcl (Master A2D UI)"]
    M10 --> M11
```

### Decomposed File Inventory in `Commands/10_Auto2DProjector/`

| Module File | Current Status | Deep Interface & Toolset Seam |
| :--- | :--- | :--- |
| [00_A2D_Config.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/00_A2D_Config.lsp) | Active (91 + seam lines) | `*A2D-CFG*`, `a2d:cfg`, `a2d:set-cfg`, `a2d:root-dir`, `c:A2D-RELOAD`. **Phase 2:** Two-way CSV parser/writer & named profile loader. |
| [01_A2D_Math_Utils.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/01_A2D_Math_Utils.lsp) | Active (587 lines) | Vector/matrix algebra, `math:jacobi-3x3`, `math:kde-1d`, `math:dbscan-2d-hashed`, `color:resolve-vla`, `math:eng-scales`. |
| [02_A2D_Decompose_Analyze.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/02_A2D_Decompose_Analyze.lsp) | Active (432 lines) | `geom:clone-and-explode-input`, `geom:extract-step-features`, `algo:analyze-shape`, `algo:detect-sections`, `algo:detect-details`, `algo:detect-cylinders`. **Phase 2/3:** Preserve `(sourceLayer, parentBlock, thickness)` per solid + add Z-axis section detection. |
| [03_A2D_Projection_Engine.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/03_A2D_Projection_Engine.lsp) | Active (740 lines) | `draft:ensure-layers`, `native:run-solprof`, per-color curve matching, `draft:project-wireframe`. **Phase 2/3:** CSV layers, Solid-Color vs ByLayer switch, 6-ortho + Iso view selector, `c:A2D-PROJ`. |
| [04_A2D_Section_Engine.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/04_A2D_Section_Engine.lsp) | Active (200 lines) | `native:build-section-ms-geometry`, `draft:draw-cut-line`. **Phase 3:** Add Z-plane horizontal cuts, arbitrary 2-point angled cuts, flip viewing arrow, 1:1 MS cutlines, `c:A2D-SECT`. |
| [05_A2D_Detail_Engine.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/05_A2D_Detail_Engine.lsp) | Active (125 lines) | `native:xclip-circle`, `ms2d:create-1to1-detail-piece`. **Phase 3:** Add rectangular box `XCLIP` (`native:xclip-rect`), host details on ANY 1:1 view/section, 1:1 MS callout frame/tag, `c:A2D-DET`. |
| [06_A2D_Dimension_Engine.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/06_A2D_Dimension_Engine.lsp) | Active (312 lines) | `dim:cluster-datums`, `dim:annotate-axis-ms`, `dim:annotate-cylinders-ms`. **Phase 4:** 0–100% density mapper, Section & Detail view dims, `ARCH-TICK` vs `ISO-ARROW`, `c:A2D-DIM`. |
| [07_A2D_Leader_Engine.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/07_A2D_Leader_Engine.lsp) | Seam Ready | **Phase 4:** `lead:extract-targets`, `lead:solve-noncrossing-rails`, `lead:place-mleaders-ms`, optional BOM table generator, `c:A2D-LEAD`. |
| [08_A2D_Layout_Optimizer.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/08_A2D_Layout_Optimizer.lsp) | Active (1,066 lines) | Pure-math `layout:optimize-all-sheets` & `ms2d:compute-elev-aligned-layout`. Powers **both** actual sheet generation and < 5 ms real-time DCL live sheet previews. |
| [09_A2D_Sheet_Viewport_Builder.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/09_A2D_Sheet_Viewport_Builder.lsp) | Active (773 lines) | XRecord owner/view metadata, `sheet:create-layout`, `sheet:draw-iso-frame`, `native:create-2d-mview`, `native:create-3d-mview`. **Phase 2/4:** `"DWG To PDF.pc3"` media setup, Custom Titleblock block/DWG, `c:A2D-SHEET`, `c:A2D-3D`. |
| [10_A2D_Orchestrator.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/10_A2D_Orchestrator.lsp) | Active (650 lines) | `a2d:process-single-job`, `c:AUTO2DNATIVE`, `c:A2D-AUTO`. **Phase 2/6:** Unify onto 1:1 MS + `_2D_VP` single source of truth & add `c:A2D-STEP` interactive stage runner. |
| [11_A2D_UI_Controller.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/11_A2D_UI_Controller.lsp) | Seam Ready | **Phase 5:** Loads `UI/Auto2DProjector.dcl`, binds CSV profiles, renders dual dynamic vector previews, dispatches CAD pickers (`done_dialog` loop), `c:A2D` / `c:AUTO2D`. |

---

## 3. Core Technical Specifications for Upcoming Phases

### 3.1 XRecord Metadata Contract (Enabling Standalone Toolsets on Any 1:1 View)
Every 1:1 Model Space view group (Primary View, Section View, Detail Piece) gets a non-plotting bounding frame or anchor block on `A2D-VPFRAME` carrying ExtensionDictionary XRecord `"A2D_VIEW_META"`:
- `DXF 1`: `ownerHandle` (Handle of source 3D Block or `GRP_<handle>` of 3D solids)
- `DXF 2`: `viewId` (`"FRONT"`, `"TOP"`, `"RIGHT"`, `"LEFT"`, `"BACK"`, `"BOTTOM"`, `"ISO"`, `"SEC_A"`, `"DET_A"`)
- `DXF 3`: `planeMode` (`"XZ"`, `"XY"`, `"YZ"`, `"CUSTOM"`)
- `DXF 40`: `targetScale` (intended viewport scale, e.g., `0.1` for `1:10`, so 1:1 MS `DIMSCALE` and `MLEADER` text heights stay exact)
- `DXF 10`: `origin3d` `(cx cy cz)` of the 3D assembly in WCS
- `DXF 11`: `msCenter` `(mx my 0.0)` of the 1:1 projected view in WCS
- `DXF 12 / 13`: `viewBasisX` / `viewBasisY` 3D unit vectors (allows arbitrary 2-point sections and any view orientation to map 2D clicks <-> 3D coordinates identically!)

When you run `A2D-SECT`, `A2D-DET`, `A2D-DIM`, or `A2D-LEAD` standalone and click inside **any** 1:1 view in Model Space, the tool reads `"A2D_VIEW_META"` and immediately knows the 3D source assembly, projection basis, and annotation scale.

---

### 3.2 Structured CSV Configuration (`Commands/10_Auto2DProjector/Config/`)

1. **`Config/A2D_Settings.csv`** — Uniform columns for clean Excel editing:
   ```csv
   Category,Key,Label,Type,Current,Profile_Auto_A1,Profile_Shop_A3,Profile_Joinery_Dense,Min,Max,Options,Description
   Sheet,paper-id,Paper Size,ENUM,ISO_A1_L,ISO_A1_L,ISO_A3_L,ISO_A1_L,,,ISO_A0_L|ISO_A1_L|ISO_A2_L|ISO_A3_L|ISO_A3_P|ISO_A4_L|CUSTOM,Active sheet size from A2D_PaperSizes.csv
   Sheet,scale-mode,Scale Mode,ENUM,AUTO,AUTO,AUTO,FIXED,,,AUTO|FIXED,Auto-fit optimal engineering scale or lock fixed scale
   Sheet,fixed-scale,Locked Scale,STR,1:10,1:10,1:20,1:10,,,1:1|1:2|1:5|1:10|1:20|1:25|1:50|1:100,Used when scale-mode=FIXED
   Sheet,proj-angle,Projection Angle,INT,3,3,3,1,1,3,1|3,3=Third-Angle (ANSI) | 1=First-Angle (ISO)
   Sheet,titleblock-mode,Titleblock Mode,ENUM,PROCEDURAL,PROCEDURAL,PROCEDURAL,CUSTOM_BLOCK,,,PROCEDURAL|CUSTOM_BLOCK,Built-in ISO frame or user block/DWG
   Sheet,titleblock-block,Custom Titleblock Name/Path,STR,,NONE,NONE,A1_TITLEBLOCK,,,,Block name in DWG or .dwg file path
   Views,views-enabled,Primary Views,STR,FRONT|TOP|RIGHT|ISO,FRONT|TOP|RIGHT|ISO,FRONT|TOP|RIGHT,FRONT|TOP|RIGHT|LEFT|ISO,,,,Pipe-separated enabled primary views
   Views,show-hidden,Hidden Lines,BOOL,1,1,1,1,0,1,0|1,Project hidden lines (PH-* -> A2D-HIDDEN)
   Views,color-mode,Entity Color Mode,ENUM,SOLID_COLOR,SOLID_COLOR,SOLID_COLOR,BYLAYER,,,SOLID_COLOR|BYLAYER,Preserve 3D solid RGB/ACI colors or force ByLayer
   Views,enable-3d-sheet,Create 3D Sheet,BOOL,1,1,1,1,0,1,0|1,Generate <Base>_3D layout with live shaded viewports
   Sections,auto-sections,Auto-Detect Sections,BOOL,1,1,1,1,0,1,0|1,Enable KDE + occlusion automatic section detection
   Sections,section-axes,Auto Section Axes,STR,X|Y,X|Y,X|Y,X|Y|Z,,,,Allowed axes for automatic section cuts
   Sections,max-sections,Max Auto Sections,INT,3,3,2,4,0,10,,Maximum automatic section cuts
   Details,auto-details,Auto-Detect Details,BOOL,1,1,1,1,0,1,0|1,Enable DBSCAN micro-feature detail cutouts
   Details,detail-shape,Detail Callout Shape,ENUM,BOX,BOX,BOX,BOX,,,BOX|CIRCLE,Rectangular popup box or circular cutout
   Details,max-details,Max Auto Details,INT,3,3,2,4,0,12,,Maximum automatic detail boxes
   Details,detail-default-mag,Default Detail Magnification,REAL,3.0,3.0,2.5,4.0,1.5,12.0,,Default magnification multiplier for manual popup boxes
   Dims,dim-density,Dimension Density (%),INT,60,60,45,85,0,100,,0=Off | 15=Overall | 35=Low | 60=Med | 85=High | 100=Ultra
   Dims,dim-style-mode,Dimension Style,ENUM,ARCH_TICK,ISO_ARROW,ARCH_TICK,ARCH_TICK,,,ARCH_TICK|ISO_ARROW,Architectural ticks vs ISO arrows
   Dims,dim-scopes,Dimension Scopes,STR,PRIMARY|HOLES,PRIMARY|HOLES,PRIMARY|SECTION|HOLES,PRIMARY|SECTION|DETAIL|HOLES,,,,Views that receive auto-dimensions
   Leaders,enable-leaders,Auto-Generate Leaders,BOOL,1,0,1,1,0,1,0|1,Enable automated MLEADER generation
   Leaders,leader-mode,Leader Content Mode,ENUM,MATERIAL_THK,MATERIAL_THK,MATERIAL_THK,MATERIAL_THK,,,MATERIAL_THK|PART_NAME|BOM_BALLOON,Callout content template
   Leaders,leader-bom-table,Place BOM Schedule Table,BOOL,0,0,0,1,0,1,0|1,Generate parts/material schedule table on sheet
   ```

2. **`Config/A2D_PaperSizes.csv`** — Standard & Custom Media Table:
   - Columns: `PaperID, Label, WidthMM, HeightMM, Orientation, MarginLeft, MarginOther, TBWidth, TBHeight, PlotterName, CanonicalMediaName`
   - Pre-populated with `ISO_A0_L`, `ISO_A1_L`, `ISO_A2_L`, `ISO_A3_L`, `ISO_A3_P`, `ISO_A4_L`, `ISO_A4_P`, `ANSI_D_L`, `CUSTOM` mapped to `"DWG To PDF.pc3"` ISO full-bleed media names.

3. **`Config/A2D_Layers.csv`** — `Cad-Setup-v4` Aligned Dedicated `A2D-*` Layers:
   - Columns: `RoleKey, LayerName, ACI, PlotRGB, Linetype, Lineweight, Plot, FreezeIn3D, Description`
   - Includes `A2D-VISIBLE`, `A2D-HIDDEN`, `A2D-SECTION`, `A2D-HATCH`, `A2D-DETAIL`, `A2D-CUTLINE`, `A2D-DIM`, `A2D-LEDR` (new!), `A2D-ANNO`, `A2D-BORDER`, `A2D-TITLE`, `A2D-VPFRAME`.

---

### 3.3 Master 4-Zone DCL Dashboard (`UI/Auto2DProjector.dcl`)

```
+--------------------------------------------------------------------------------------------------------------------+
| AUTO2DPROJECTOR V4 — COMMAND CENTER   Profile: [ Profile_Joinery_Dense v ] [Save CSV] [Reload CSV] [Open in Excel] |
|                                                                            [Import Job CSV...] [Export Job CSV...] |
+----------------------------+---------------------------------------------------+-----------------------------------+
| 1. SHEET, SCALE & VIEWS    | 2A. INTERACTIVE SECTION & DETAIL PREVIEW          | 3. DIMENSIONS & AUTO-LEADERS      |
|                            | +-----------------------------------------------+ |                                   |
| Paper : [ ISO A1 (841x594)]| |   [Front XZ]   [Top XY]   [Right YZ]          | | Dim Preset : [ High / Shop    v ] |
| Orient: (o) Land  ( ) Port | |                                               | | Density %  : [85] [=========|--]  |
| Scale : (o) Auto  ( ) Lock | |      | A-A               +-----+ DET 1        | | Dim Style  : [ Arch Tick      v ] |
| Fixed : [ 1:10          v ]| |   +--+---------+         | [x] |              | | Scopes:                           |
| Angle : (o) 3rd   ( ) 1st  | |   |  |  Solid  |         +-----+              | |  [x] Primary   [x] Sections       |
| TBlock: [ Procedural    v ]| |   +--+---------+                              | |  [x] Details   [x] Holes / Radii  |
| Custom: [           ] [..] | |      | A-A (X=420)                            | |                                   |
|                            | +-----------------------------------------------+ | Auto-Leaders (A2D-LEAD):          |
| Primary Views:             | Mode: (o) Click Section  ( ) Click Detail Box     |  [x] Enable Automated MLeaders    |
|  [x] Front    [x] Top      | Sections: [A-A: X @ 420mm (ON)        v] [Flip]  |  Mode: [ Material + Thk       v ] |
|  [x] Right    [ ] Left     | Cut Pos%: [50] [======|------] [Pick Cut in CAD>] |  [x] Primary   [x] Sections       |
|  [ ] Back     [ ] Bottom   | Details : [DET A: Box 3:1 on FRONT    v] [Del ]  |  [x] Deduplicate per View         |
|  [x] Isometric             | Mag Scale: [ 3:1 v ] Shape: [Box v] [Draw Box >]  |  [ ] Generate BOM Schedule Table  |
|                            |                                                   |                                   |
| Visual & Color:            | 2B. LIVE SHEET PACKING & DENSITY PREVIEW          | 4. STANDALONE TOOLSET LAUNCHERS   |
|  [x] Show Hidden Lines     | +-----------------------------------------------+ |  [Project Only]  [Cut Section >]  |
|  (o) Preserve Solid Colors | | +-------------------------------------------+ | |  [Popup Detail]  [Re-Dimension ]  |
|  ( ) Strict ByLayer Colors | | |  [TOP]      [ISO]     [SEC A]  [DET A]    | | |  [Auto-Leaders]  [Rebuild Sheet]  |
|                            | | |  ===dims===           ==dims==            | | |                                   |
| 3D Presentation Sheet:     | | |  [FRONT]    [RIGHT]            +--------+ | | +-----------------------------------+
|  [x] Generate <Name>_3D    | | |  ===dims=== ===dims===         | TITLE  | | | | Status: Calc Scale 1:10 | 2 Shts  |
|  Style: [Shaded w/ Edges v]| | +-------------------------------------------+ | |                                   |
|                            | +-----------------------------------------------+ | [ RUN FULL AUTO ] [ STEP-BY-STEP ]|
|                            | [< Prev Sheet]  Sheet 1 of 2 (Fill: 78%) [Next >] |                        [ CANCEL ] |
+----------------------------+---------------------------------------------------+-----------------------------------+
```

**DCL Return-Code Loop (`done_dialog` codes):**
- `1` = Run Full Pipeline with current DCL decisions
- `2` = Run Guided Step-by-Step (`A2D-STEP`) with current DCL decisions
- `4` = Temporarily hide DCL -> `getpoint` / `getpoint` 2-point Section Cut in CAD -> re-open DCL with new cut added to preview
- `5` = Temporarily hide DCL -> `getpoint` / `getcorner` Popup Detail Box in CAD -> re-open DCL with new box added to preview
- `6..11` = Launch individual standalone toolset directly

---

## 4. Phased Implementation Roadmap

### Phase 2: 1:1 Model Space Unification, CSV Engine & PDF/Paper/Layer Foundation
- **Files:** `Config/A2D_Settings.csv`, `Config/A2D_PaperSizes.csv`, `Config/A2D_Layers.csv`, [00_A2D_Config.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/00_A2D_Config.lsp), [02_A2D_Decompose_Analyze.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/02_A2D_Decompose_Analyze.lsp), [03_A2D_Projection_Engine.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/03_A2D_Projection_Engine.lsp), [09_A2D_Sheet_Viewport_Builder.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/09_A2D_Sheet_Viewport_Builder.lsp), [10_A2D_Orchestrator.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/10_A2D_Orchestrator.lsp).
- **Deliverables:**
  1. Seed the 3 structured CSV files and build two-way CSV reader/writer + profile switcher + Excel launcher in `00_A2D_Config.lsp`.
  2. Retire the duplicate Direct-PS `_2D` geometry branch in `10_A2D_Orchestrator.lsp` so **1:1 Model Space + Viewport Layouts (`<Base>_2D` / `_2D_VP`) + `<Base>_3D`** is the single fast unified pipeline (~40% faster execution!).
  3. Add `"A2D_VIEW_META"` XRecord view frames on every 1:1 view and preserve `(sourceLayer, parentBlock, thickness)` metadata on cloned 3D solids.
  4. Implement CSV-driven `A2D-*` layer styling, Solid-Color vs ByLayer mode, ISO/ANSI/Custom paper sizes, Auto vs Fixed scale, `"DWG To PDF.pc3"` page setup, and Custom Titleblock support.

### Phase 3: Interactive Section Engine (`A2D-SECT`) & Popup Detail Boxes (`A2D-DET`)
- **Files:** [03_A2D_Projection_Engine.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/03_A2D_Projection_Engine.lsp), [04_A2D_Section_Engine.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/04_A2D_Section_Engine.lsp), [05_A2D_Detail_Engine.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/05_A2D_Detail_Engine.lsp).
- **Deliverables:**
  1. Extend `algo:detect-sections` and `native:build-section-ms-geometry` with **Z-axis horizontal plan sections**, **arbitrary 2-point angled cuts**, viewing direction flip, and 1:1 Model Space cutlines.
  2. Add rectangular box `XCLIP` (`native:xclip-rect`) alongside circular `XCLIP`, generalize detail creation to work on **any** 1:1 view (Front, Top, Right, Left, Back, Bottom, or Section), and draw the parent callout box + tag in 1:1 Model Space.
  3. Expose standalone commands `c:A2D-PROJ`, `c:A2D-SECT`, and `c:A2D-DET` operating seamlessly via `"A2D_VIEW_META"`.

### Phase 4: Continuous Dimension Density (`A2D-DIM`) & Automated Leader Engine (`A2D-LEAD`)
- **Files:** [06_A2D_Dimension_Engine.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/06_A2D_Dimension_Engine.lsp), [07_A2D_Leader_Engine.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/07_A2D_Leader_Engine.lsp), [09_A2D_Sheet_Viewport_Builder.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/09_A2D_Sheet_Viewport_Builder.lsp).
- **Deliverables:**
  1. Map 0–100% continuous `dim-density` + presets (`Off`..`Ultra`) to `dim-min-gap-mm`, `dim-max-chains`, and `dim-max-cyls`; add auto-dimensioning support for Section Views and Detail Boxes; add `ARCH-TICK` vs `ISO-ARROW` style configuration; expose `c:A2D-DIM` (can re-dimension any clicked 1:1 view cleanly by replacing its prior dims!).
  2. Build `07_A2D_Leader_Engine.lsp` (`c:A2D-LEAD`): target visible solids per 1:1 view, format callouts (`Material/Layer + Thickness` reading `Db_Layers.lsp` descriptions when present, `Nested Block/STEP Part Name`, or `BOM Balloon #`), deduplicate per view, route non-crossing Left/Right `MLEADER` rails outside dimension tiers, and optionally draw a BOM/Parts Schedule Table.
  3. Expose standalone `c:A2D-SHEET` (re-pack & rebuild `_2D` viewports from 1:1 MS) and `c:A2D-3D` (rebuild `_3D` presentation layout).

### Phase 5: Master 4-Zone DCL Command Center & Dual Dynamic Previews (`A2D`)
- **Files:** `UI/Auto2DProjector.dcl`, [11_A2D_UI_Controller.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/11_A2D_UI_Controller.lsp).
- **Deliverables:**
  1. Author static pure-DCL `UI/Auto2DProjector.dcl` implementing the 4-zone wide dashboard.
  2. Build `img_asm_preview` clickable renderer (colored 3D solid silhouettes + live interactive section lines & detail popup boxes + CAD hide-and-pick loop).
  3. Build `img_sheet_preview` dynamic renderer calling `08_A2D_Layout_Optimizer.lsp` in real time to preview paper aspect, titleblock, primary/aux viewports, simulated dim density tiers, leader rails, exact scale, fill %, and `< Sheet 1..N >` pagination.
  4. Wire CSV Profile selector, Save/Reload CSV, Open in Excel, and Import/Export Job CSV buttons.

### Phase 6: Guided Step-by-Step Runner (`A2D-STEP`), Aliases & End-to-End Polish
- **Files:** [10_A2D_Orchestrator.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/10_Auto2DProjector/10_A2D_Orchestrator.lsp), [99_Aliases.lsp](file:///d:/HASEEB/Cad-Setup-v4/Commands/99_Aliases.lsp) (optional ergonomic shortcuts), `Commands/10_Auto2DProjector/README.md`.
- **Deliverables:**
  1. Implement `c:A2D-STEP` interactive stage-by-stage mode (pausing with command-line keyword options `[Accept/Modify/Pick/Skip/Back]` between Project -> Sections -> Detail Boxes -> Dimensions -> Leaders -> Sheet Pack -> 3D Sheet, zooming smoothly to each 1:1 stage in Model Space as it builds!).
  2. Full integration verification, error/undo safety audit (`CadSetup:UndoStart` / `UndoEnd` / `UndoReset` compatibility with standalone fallback), and documentation.
