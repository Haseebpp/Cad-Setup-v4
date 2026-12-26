# Cad-Setup-v4: Command & API Reference

> **Auto-generated** by `setup/Generate-CommandIndex.ps1` (verified automatically by `setup/Verify-CadSetup.ps1`). Do not hand-edit.

## Summary

- **AutoLISP Commands (c:*):** 421 (266 module commands + 155 consolidated aliases in `Commands/99_Aliases.lsp`)
- **.NET AutoCAD Commands ([CommandMethod]):** 2
- **.NET AutoLISP Bridges ([LispFunction]):** 81

---

## 1. AutoLISP Commands by Module

### `Autorun.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `RELOAD-COMMAND-SUITES` | L487 | — |
| `RCS` | L492 | Alias for `RELOAD-COMMAND-SUITES` |
| `LOAD-COMMANDS` | L493 | Alias for `RELOAD-COMMAND-SUITES` |
| `DOTNET-BUILD` | L505 | — |
| `DNB` | L506 | Alias for `DOTNET-BUILD` |
| `DOTNET-REBUILD` | L507 | — |
| `DOTNET-STATUS` | L509 | — |

### `Commands/00_System-Variables.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `APPLY-SYSVARS` | L40 | Command to re-apply recommended system variables on demand |

### `Commands/01_Workflow-Keys.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `HLMODE` | L463 | — |
| `TOGGLE-HLMODE-1-2` | L507 | Rapid toggle between Mode 1 (Lines) and Mode 2 (Xlines) |
| `HL-XLINES` | L523 | Set HLMODE to 2 (Infinite Xlines) and launch HL drafting |
| `HL` | L537 | — |
| `VP` | L677 | — |
| `GRID-GENERATOR-DIALOG` | L1594 | Dialog Controller Bridge: c:GRID-GENERATOR-DIALOG (UI lives in UI/GRID-GENERATOR-CTRL.lsp) |
| `GL` | L1653 | Main Command Entry Point: GL |
| `AD` | L2257 | c:AD - Key [4] Drafting & Annotations Layer Suite (R-ANNO-*) |
| `LL` | L2270 | c:LL - Legacy alias for [4] Drafting & Annotations (R-ANNO-*) |
| `ML` | L2273 | c:ML - Key [5] Materials & Elements Layer Suite (R-MAT-*) |
| `HD` | L2286 | c:HD - Legacy alias for [5] Materials & Elements (R-MAT-*) |
| `L0` | L2301 | — |
| ``` | L2355 | c:` Main Entry Point for Workflow Key '`' / '-' (All R-* Layers) |

### `Commands/02_Layers.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `LOAD-LAYERS` | L162 | Restores all layers from standard database and optionally resets current working layers |
| `LOAD-DEFAULT-CURRENT-LAYERS` | L203 | Enforces default active layers (CLAYER, DIMLAYER, HPLAYER) |
| `TOGGLE-HELP-LINE` | L239 | - If layer is currently CLAYER when turning OFF, automatically switches CLAYER to default layer. |
| `BUILD-LAYER-LEGEND` | L638 | Generates the complete AutoCAD visual specification & material swatch legend table |

### `Commands/03_Blocks/01_Block-InPlace.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `BIP` | L74 | selectable bounding-box corner/center or custom base point (Default = BottomLeft). |
| `DB` | L134 | Zero-prompt Block In-Place at Bottom-Left (Current UCS) |
| `GB` | L169 | Zero-prompt Block In-Place anchored at World Origin (0,0,0) |
| `CUTPASTEBLOCK` | L201 | Minimal raw CUTBASE + PASTEBLOCK macro at a picked base point |
| `DSL` | L371 | via 0.5x Distance Multiplier + optional Top-Right Rotation grip). |
| `UB` | L1114 | If multiple blocks are selected, all instances of the same block definition receive the same update name. |
| `UNIQUEBLOCK` | L1178 | Alias for `UB` |
| `UNIQUE-BLOCK` | L1179 | Alias for `UB` |
| `UBLK` | L1180 | Alias for `UB` |

### `Commands/03_Blocks/02_Group-Isolate.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `GIS` | L162 | Group Isolate - Explode a single static block in place and isolate its contents for editing |
| `GUN` | L205 | Group Unisolate - Regroup the GIS session objects via BlockInPlace at Bottom-Left and unisolate |
| `GROUPISOLATE` | L318 | Alias for `GIS` |
| `GROUP-ISOLATE` | L319 | Alias for `GIS` |
| `GROUPUNISOLATE` | L320 | Alias for `GUN` |
| `GROUP-UNISOLATE` | L321 | Alias for `GUN` |

### `Commands/03_Blocks/03_Block-Isolate-Net.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `IB` | L832 | Isolate Block Ã¢â‚¬â€ Native -REFEDIT-orchestrated SketchUp-style component editor |
| `IB-RESUME` | L858 | Internal idle callback to resume suspended -REFEDIT stack after manual BCLOSE |
| `IBD` | L876 | Discard edits in active IB level and step back 1 level |
| `IBH` | L911 | Toggle SketchUp-style "Hide Rest of Model" during active IB session |
| `IBSTATUS` | L945 | Display current IB nesting stack status |
| `ISOLATEBLOCK` | L964 | Alias for `IB` |
| `ISOLATE-BLOCK` | L965 | Alias for `IB` |
| `REFEDITALL` | L966 | Alias for `IB` |
| `REFEDIT-ALL` | L967 | Alias for `IB` |
| `IB-DISCARD` | L968 | Alias for `IBD` |
| `IB-HIDE` | L969 | Alias for `IBH` |
| `KB` | L1119 | In-Place -REFEDIT-Style Block Editor (Enter, Drill In, or Switch Block) |
| `UKB` | L1168 | Save & redefine top KB block level in-place and step back 1 level |
| `DKB` | L1182 | Discard top KB block level edits (restore original block untouched) and step back 1 level |
| `KBH` | L1196 | Toggle Hide Rest of Model ON/OFF during active KB session (default: OFF) |
| `KBF` | L1208 | Toggle Fade Rest of Model ON/OFF during active KB session (default: ON) |
| `KBL` | L1220 | Toggle Lock Rest of Model ON/OFF during active KB session (default: ON) |
| `KBADD` | L1232 | Pull existing outside objects into the active KB block working set (REFSET Add) |
| `KBREM` | L1245 | Push objects out of the active KB block into parent/drawing (REFSET Remove) |
| `KBB` | L1258 | Pick a new base point for the active KB block (or Reset to original) |
| `KBSTATUS` | L1269 | Display current KB nesting depth, breadcrumb, and visual/lock toggle states |
| `KBBASE` | L1283 | Alias for `KBB` |
| `KB-DISCARD` | L1284 | Alias for `DKB` |
| `KB-HIDE` | L1285 | Alias for `KBH` |
| `KB-FADE` | L1286 | Alias for `KBF` |
| `KB-LOCK` | L1287 | Alias for `KBL` |
| `KB-ADD` | L1288 | Alias for `KBADD` |
| `KB-REM` | L1289 | Alias for `KBREM` |
| `KB-BASE` | L1290 | Alias for `KBB` |

### `Commands/03_Blocks/04_Block-Transforms-Palette.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `RB` | L124 | Command Shortcuts (short aliases RH, RV consolidated in 99_Aliases.lsp) |
| `RBH` | L125 | — |
| `RBV` | L126 | — |
| `EXPLODE-BLOCKS` | L208 | EXPLODE-BLOCKS (XX) : Recursively explode blocks in selection until no blocks remain |
| `EXPLODEBLOCKS` | L324 | Alias for `EXPLODE-BLOCKS` |
| `BLOCK-PALETTE` | L567 | — |

### `Commands/04_Layout-Views.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `TS` | L15 | Toggle Layout between Dark Mode and Presentation White Paper (with Plot Styles) |
| `SHEETSERIES` | L307 | Interactive ISO Sheet Scale Series Generator (A0-A4, Landscape/Portrait) |
| `A0SERIES` | L317 | Generate ISO A0 Scaled Reference Frames Diagonally (1:1 to 1:50, 141mm right TB strip) |
| `A1SERIES` | L320 | Generate ISO A1 Scaled Reference Frames Diagonally (1:1 to 1:50, 100mm right TB strip) |
| `A2SERIES` | L323 | Generate ISO A2 Scaled Reference Frames Diagonally (1:1 to 1:50, 71mm right TB strip) |
| `A3SERIES` | L326 | Generate ISO A3 Scaled Reference Frames Diagonally (1:1 to 1:50, 50mm / 5cm right TB strip) |
| `A4SERIES` | L329 | Generate ISO A4 Scaled Reference Frames Diagonally (1:1 to 1:50, 35mm right TB strip) |
| `VPCLIPRECTANGLE` | L371 | Copy Viewport and Clip with User-Drawn Rectangle |
| `VPCLIPDELETE` | L536 | Delete clipping boundary polygon from viewport(s) via VPCLIP |
| `ZOOMANNO` | L642 | Keyword options: [Current/Window/Object] <Current> |

### `Commands/05_Selection-Filters.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `SD` | L15 | Dimensions: SD = Isolate, SDI = Exclude |
| `SDI` | L16 | — |
| `SL` | L19 | Leaders (Standard & Multileader): SL = Isolate, SLI = Exclude |
| `SLI` | L20 | — |
| `SDL` | L23 | Dimensions & Leaders (Standard & Multileader): SDL = Isolate, SDLI = Exclude |
| `SDLI` | L24 | — |
| `SB` | L27 | Block References: SB = Isolate, SBI = Exclude |
| `SBI` | L28 | — |
| `SHT` | L31 | Hatches: SHT / SH = Isolate, SHTI / SHI = Exclude |
| `SHTI` | L32 | — |
| `SH` | L33 | Alias for `SHT` |
| `SHI` | L34 | Alias for `SHTI` |
| `ST` | L37 | Text (Single-Line & MText): ST = Isolate, STI = Exclude |
| `STI` | L38 | — |
| `SX` | L41 | External References (Xrefs): SX = Isolate, SXI = Exclude |
| `SXI` | L42 | — |
| `SP` | L45 | Polylines (2D/3D & Lightweight): SP = Isolate, SPI = Exclude |
| `SPI` | L46 | — |
| `SLN` | L49 | Lines: SLN = Isolate, SLNI = Exclude |
| `SLNI` | L50 | — |
| `SCIR` | L53 | Circles & Arcs: SCIR = Isolate, SCIRI = Exclude |
| `SCIRI` | L54 | — |
| `SVP` | L57 | Viewports: SVP / SV = Isolate, SVPI / SVI = Exclude |
| `SVPI` | L58 | — |
| `SV` | L59 | Alias for `SVP` |
| `SVI` | L60 | Alias for `SVPI` |
| `STB` | L63 | Tables: STB = Isolate, STBI = Exclude |
| `STBI` | L64 | — |
| `SW` | L67 | Wipeouts: SW = Isolate, SWI = Exclude |
| `SWI` | L68 | — |
| `SR` | L71 | Regions: SR = Isolate, SRI = Exclude |
| `SRI` | L72 | — |
| `SA` | L75 | All Annotations: SA = Isolate, SAI = Exclude |
| `SAI` | L76 | — |
| `SVERT` | L79 | Vertical / Taller Objects (Height > Width): SVERT = Isolate, SVERTI = Exclude |
| `SVERTI` | L80 | — |
| `SHOR` | L83 | Horizontal / Wider Objects (Width > Height): SHOR = Isolate, SHORI = Exclude |
| `SHORI` | L84 | — |
| `SELVP` | L92 | Select all visible Model Space objects inside a Layout viewport boundary (_CP) |

### `Commands/06_Utilities.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `TC` | L16 | Powered by CadSetup:GetTotalCurveLength from Helpers/Help_Geometry.lsp |
| `BBOX` | L41 | Powered by CadSetup:GetBoundingBoxUcs from Helpers/Help_Geometry.lsp |
| `FH` | L181 | Flip Horizontally across World Y-axis through selection bounding center |
| `FV` | L184 | Flip Vertically across World X-axis through selection bounding center |
| `CTRANS` | L193 | Recursively applies transparency across nested blocks and sub-entities |
| `CANNO` | L821 | — |
| `SVCA` | L1312 | — |
| `FL0` | L1630 | Flatten Selected Objects to 2D (Z = 0) |
| `HSCALE` | L1661 | HSC / HSCALE : Multiply Hatch Scale by an Input Factor |
| `HROT` | L1813 | Rotate Selected Hatches (Relative Delta or Absolute Angle) |
| `HBOUND` | L1977 | newly created boundary polylines on completion. |
| `PUA` | L2102 | PUA / QA : Deep Purge & Database Audit |
| `FIXSELECT` | L2132 | Restore Noun/Verb, Additive Selection, and Highlights |
| `FIXBOX` | L2153 | Restore File, Command & Attribute Dialog Boxes |
| `WF` | L2172 | Wipeout Frame Toggle (Cycle: Visible & Printable -> Draft -> Hidden) |
| `WIPEOUTRECTANGLE` | L2208 | WR / WIPEOUTRECTANGLE : Interactively draw a rectangle and convert to wipeout |
| `LOAD-STYLES` | L2292 | LOAD-STYLES / LST : Loads production text and dimension styles on demand |
| `TESSELLATE` | L2431 | Non-mutating extraction, atomic undo, locked-layer guard, property & 2D/3D preservation. |

### `Commands/07_Copy-Utilities.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `CIP` | L27 | Duplicate In-Place -> Bring to Front -> Keep Duplicates Selected |
| `COPYSEG` | L464 | COPYSEG / CS : Duplicate Single Polyline Segment or Line with Live Drag Placement |

### `Commands/08_Dynamic-Stretch.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `DYNSTRETCH` | L1157 | — |
| `DYNAMICSTRETCH` | L1480 | Alias for `DYNSTRETCH` |

### `Commands/09_Shrinkwrap.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `SHRINKWRAPVIS` | L1641 | — |

### `Commands/10_Auto2DProjector/00_A2D_Config.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `A2D-RELOAD` | L974 | Standalone hot-reload command for Auto2DProjector modules + LISP configs |

### `Commands/10_Auto2DProjector/03_A2D_Projection_Engine.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `A2D-PROJ` | L1950 | Projects selected 3D block(s)/solid(s) into 1:1 Model Space views with "A2D_VIEW_META" frames. |

### `Commands/10_Auto2DProjector/04_A2D_Section_Engine.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `A2D-SECT` | L360 | Lets user pick any 1:1 view (or 3D solid), define X/Y/Z/2-Point cut + Flip, and place 1:1 Section View. |

### `Commands/10_Auto2DProjector/05_A2D_Detail_Engine.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `A2D-DET` | L371 | Lets user draw a rectangular popup box directly over ANY 1:1 view or section in Model Space! |

### `Commands/10_Auto2DProjector/06_A2D_Dimension_Engine.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `A2D-DIM` | L509 | and regenerate that view's dimensions in place! |

### `Commands/10_Auto2DProjector/07_A2D_Leader_Engine.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `A2D-LEAD` | L342 | Generates or clears smart non-crossing MLeaders (+ BOM Table) on any 1:1 view(s). |

### `Commands/10_Auto2DProjector/09_A2D_Sheet_Viewport_Builder.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `A2D-SHEET` | L2173 | onto fresh Paper Space layouts using the active CSV Paper Size & Scale settings! |
| `A2D-3D` | L2305 | Rebuilds <Base>_3D presentation layout for selected 3D block(s)/solid(s). |

### `Commands/10_Auto2DProjector/10_A2D_Orchestrator.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `AUTO2DNATIVE` | L928 | — |
| `A2D-AUTO` | L929 | — |
| `A2D-STEP` | L933 | Walks through each drafting stage with live command-line options & Model Space previews. |

### `Commands/10_Auto2DProjector/11_A2D_UI_Controller.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `A2D` | L370 | Main Interactive Master 4-Zone DCL Command Center: C:A2D / C:AUTO2D |
| `AUTO2D` | L944 | Alias for `A2D` |

### `Commands/10_Auto2DProjector/12_Stage/12c_A2D_Stage_Commands.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `A2D-RECOVER` | L168 | — |
| `A2REC` | L173 | Alias for `A2D-RECOVER` |
| `A2D-STAGE` | L183 | — |
| `A2S` | L291 | Alias for `A2D-STAGE` |
| `A2D-STAGE-NEW` | L297 | — |
| `A2S-NEW` | L333 | Alias for `A2D-STAGE-NEW` |
| `A2D-STAGE-SYNC` | L339 | — |
| `A2S-SYNC` | L408 | Alias for `A2D-STAGE-SYNC` |
| `A2D-STAGE-ADD-SEC` | L414 | — |
| `A2S-ADD-SEC` | L577 | Alias for `A2D-STAGE-ADD-SEC` |
| `A2D-STAGE-ADD-DET` | L584 | — |
| `A2S-ADD-DET` | L677 | Alias for `A2D-STAGE-ADD-DET` |
| `A2D-STAGE-FLIP-SEC` | L683 | — |
| `A2S-FLIP-SEC` | L746 | Alias for `A2D-STAGE-FLIP-SEC` |
| `A2D-STAGE-ADD-VIEW` | L752 | — |
| `A2S-ADD-VIEW` | L831 | Alias for `A2D-STAGE-ADD-VIEW` |
| `A2D-STAGE-CLEAR` | L837 | — |
| `A2S-CLEAR` | L916 | Alias for `A2D-STAGE-CLEAR` |

### `Commands/10_Auto2DProjector/12_Stage/12d_A2D_Stage_Builder.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `A2D-BUILD` | L2761 | — |
| `A2B` | L2762 | — |
| `A2D-UPDATE` | L2763 | — |
| `A2D-REBUILD` | L2764 | — |
| `A2BR` | L2765 | — |
| `A2D-STAGE-SET-ORIGIN` | L2836 | — |
| `A2S-SET-ORIGIN` | L3173 | Alias for `A2D-STAGE-SET-ORIGIN` |

### `Commands/10_Auto2DProjector/12_Stage/12e_A2D_Master_Cache.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `A2D-CACHE-INFO` | L1199 | — |
| `A2INFO` | L1245 | Alias for `A2D-CACHE-INFO` |
| `A2D-CACHE-EXPORT` | L1247 | — |
| `A2CACHE-JSON` | L1260 | Alias for `A2D-CACHE-EXPORT` |

### `Commands/10_Auto2DProjector/12_Stage/12f_A2D_Dismantle.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `A2D-DISMANTLE` | L1926 | — |
| `A2DIS` | L1994 | Alias for `A2D-DISMANTLE` |
| `A2D-COMP-GIZMOS` | L1996 | — |
| `A2DIS-GIZ` | L2096 | Alias for `A2D-COMP-GIZMOS` |
| `A2D-DISMANTLE-CARD` | L2098 | — |
| `A2DIS-CARD` | L2155 | Alias for `A2D-DISMANTLE-CARD` |

### `Commands/10_Auto2DProjector/13_RGBToLayer/13f_R2L_Hooks_Commands.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `A2D-STAGE-R2L` | L1049 | — |
| `A2S-R2L` | L1219 | Alias for `A2D-STAGE-R2L` |
| `RGB2LAYER` | L1225 | — |
| `R2L` | L1864 | Alias for `RGB2LAYER` |

### `Commands/10_Auto2DProjector/14_A2D_Stage_Settings_MText.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `A2D-STAGE-CFG` | L689 | — |
| `A2S-CFG` | L793 | Alias for `A2D-STAGE-CFG` |

### `Commands/10_Auto2DProjector/15_A2D_Client_Clean.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `A2D-CLEAN` | L469 | — |
| `A2CLEAN` | L884 | Alias for `A2D-CLEAN` |
| `A2D-CLIENT-CLEAN` | L885 | Alias for `A2D-CLEAN` |
| `HATCH2LAYER` | L893 | — |
| `H2L` | L957 | Alias for `HATCH2LAYER` |

### `Commands/11_PolyConverter.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `ANY2PL` | L753 | XCLIP (clipped INSERT/XREF -> clip polyline). |

### `Commands/12_Editor-Macros.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `ROR` | L22 | Rotate by Reference angle |
| `SCR` | L44 | Scale by Reference length |
| `BF` | L66 | Draw Order - Bring to absolute Front |
| `BB` | L85 | Draw Order - Send to absolute Back |
| `ME` | L104 | Mirror and erase source objects |
| `BR1` | L129 | Split curve at a single pick point |
| `FF` | L150 | Fillet with Radius 0 (clean sharp corner join) |
| `CC` | L169 | Chamfer with 0x0 distances |
| `JJ` | L189 | Batch convert & join lines/arcs to 2D Polyline |
| `PC` | L210 | Batch force Close polyline contours |
| `PO` | L229 | Batch force Open polyline contours |
| `AC` | L248 | Continue tangent arc from last curve or [Select/Undo] (DIMCONTINUE-style) |
| `SS` | L436 | Select Similar (if objects selected) or restore Previous selection |
| `IS` | L448 | — |
| `HO` | L455 | — |
| `UN` | L781 | Smart Step-Out Unisolate |
| `UNA` | L784 | Smart Cascade Unisolate All |
| `DD` | L791 | Smart Dim: DIMCONTINUE (1 dim selected, sets style), QDIM (other selection), or modern DIM (none) |
| `QS` | L936 | Quick Save (suspended -REFEDIT safe) |
| `SVC` | L937 | Save incremental copy without changing active drawing |
| `SMARTMATCH` | L1309 | SMARTMATCH (Q) -> Dynamic Match Properties macro |

### `Commands/13_SolidCraftLink/01_SC_Commands.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `SC-IMPORT` | L16 | — |
| `SC-SYNC` | L96 | — |
| `SC-INFO` | L174 | — |
| `SC-EXPORT` | L236 | — |

### `Commands/14_SolidCraftA2DProjectorLink/00_SCA2D_Config.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `SC2D-RELOAD` | L498 | — |

### `Commands/14_SolidCraftA2DProjectorLink/02_SCA2D_Schema_Translator.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `SC2D-INSPECT-SC` | L322 | — |

### `Commands/14_SolidCraftA2DProjectorLink/04_SCA2D_Stage_Cards.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `SC2D-CARDS-DEMO` | L1239 | — |
| `SC2D-CARDS-VALIDATE` | L1309 | Parses, validates & re-beautifies all staged SCA2D MText cards (preserving SC_LINK!) |

### `Commands/14_SolidCraftA2DProjectorLink/05_SCA2D_Stage_Gizmos.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `SC2D-ZONE-TOGGLE` | L1117 | Toggle 3-Level SCA2D-ZONE visibility on/off (Command: SC2D-ZONE-TOGGLE, Alias: S2Z) |

### `Commands/14_SolidCraftA2DProjectorLink/06_SCA2D_Stage_Commands.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `SC2D-RECOVER` | L102 | — |
| `SC2D-STAGE` | L542 | — |
| `SC2D-STAGE-NEW` | L543 | — |
| `SC2D-SYNC` | L551 | — |
| `SC2D-STAGE-ADD-SEC` | L690 | — |
| `SC2D-STAGE-ADD-DET` | L754 | — |
| `SC2D-STAGE-ADD-VIEW` | L802 | — |
| `SC2D-STAGE-FLIP-SEC` | L847 | — |
| `SC2D-STAGE-SET-ORIGIN` | L911 | Option [2DGridOnly]: Shifts only the 2D Canonical Grid & Dock in-place without moving 3D model. |
| `SC2D-TREE` | L1139 | — |
| `SC2D-STAGE-CLEAR` | L1156 | — |
| `SC2D-INFO` | L1189 | Diagnostic Inspector Command: SC2D-INFO (Alias: S2INF) |

### `Commands/14_SolidCraftA2DProjectorLink/07_SCA2D_Projection_Engine.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `SC2D-PROJ` | L1892 | Standalone 1:1 Native Projection Command (SC2D-PROJ) |

### `Commands/14_SolidCraftA2DProjectorLink/08_SCA2D_Section_Detail_Engine.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `SC2D-SECT` | L555 | — |
| `SC2D-DET` | L605 | — |

### `Commands/14_SolidCraftA2DProjectorLink/09_SCA2D_Annotation_Tables.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `SC2D-DIM` | L638 | — |
| `SC2D-LEAD` | L662 | — |
| `SC2D-BOM` | L688 | — |

### `Commands/14_SolidCraftA2DProjectorLink/10_SCA2D_Canonical_Layout.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `SC2D-SHEET` | L895 | — |

### `Commands/14_SolidCraftA2DProjectorLink/11_SCA2D_Builder_Orchestrator.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `SC2D-BUILD` | L970 | — |
| `SC2D-REBUILD` | L971 | — |

### `Commands/14_SolidCraftA2DProjectorLink/12_SCA2D_Material_Mapper.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `SC2D-MAT` | L1001 | — |

### `Commands/14_SolidCraftA2DProjectorLink/12_SCA2D_UI_Controller.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `SC2D` | L501 | — |

### `Commands/14_SolidCraftA2DProjectorLink/13_SCA2D_Client_Clean.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `SC2D-CLEAN` | L388 | — |
| `SC2D-CLIENT-CLEAN` | L398 | Alias for `SC2D-CLEAN` |
| `SC2D-H2L` | L476 | — |

### `Core/00_Init.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `CAD-SETUP-DEBUG` | L29 | Command to toggle diagnostic verbosity across AutoLISP and .NET modules |
| `CS-DEBUG` | L38 | Alias for `CAD-SETUP-DEBUG` |

### `UI/CAD-SETTINGS-CTRL.lsp`

| Command | Line | Description |
| :--- | ---: | :--- |
| `CAD-SETTINGS` | L9 | — |

---

## 2. Consolidated Aliases & Overrides (`Commands/99_Aliases.lsp`)

| Alias | Line | Action / Target |
| :--- | ---: | :--- |
| `W` | L13 | Draw 2D Polyline (ergonomic left-hand) |
| `P` | L14 | Draw 2D Polyline |
| `L` | L15 | Draw Line segments |
| `R` | L16 | Draw Rectangle |
| `CI` | L17 | Draw Circle |
| `A` | L18 | Draw 3-Point Arc |
| `H` | L19 | Open Hatch Ribbon / Fill boundaries |
| `HG` | L20 | Generate associative polyline boundaries for hatches (HBOUND) |
| `WI` | L21 | Create polygonal mask/wipeout |
| `BO` | L22 | Create region/polyline boundary |
| `D` | L25 | Measure linear distance & angle |
| `T` | L26 | Dynamic real-time quick measure |
| `AA` | L27 | Calculate area and perimeter |
| `V` | L30 | Move objects |
| `MP` | L31 | Move previously selected set |
| `C` | L32 | Copy objects |
| `CP` | L33 | Copy previously selected set |
| `CS` | L34 | Copy polyline segment with live drag (COPYSEG) |
| `CPYSEG` | L35 | Copy polyline segment with live drag (COPYSEG) |
| `CPY` | L36 | Copy polyline segment with live drag (COPYSEG) |
| `COPY-SEG` | L37 | Copy polyline segment with live drag (COPYSEG) |
| `CPY-SEG` | L38 | Copy polyline segment with live drag (COPYSEG) |
| `RR` | L39 | Rotate objects around a basepoint |
| `HR` | L40 | Rotate hatch patterns in selection (HROT) |
| `HROTATE` | L41 | Rotate hatch patterns in selection (HROT) |
| `SC` | L42 | Scale objects uniformly |
| `HSC` | L43 | Multiply hatch scale of selected hatches (HSCALE) |
| `AL` | L45 | Align 2D/3D objects with source/target points |
| `AR` | L46 | Modern Associative Array Ribbon |
| `AR1` | L47 | Force legacy non-associative array |
| `AR2` | L48 | Force modern associative ribbon array |
| `VO` | L49 | Paste clipboard to original coordinates |
| `VB` | L50 | Paste clipboard as an anonymous block |
| `S` | L53 | Stretch crossing-window selection |
| `DS` | L54 | Multi-boundary dynamic stretch (DYNSTRETCH) |
| `DSTRETCH` | L55 | Multi-boundary dynamic stretch (DYNSTRETCH) |
| `WRAP` | L56 | Visual concave-hull & corridor-snap shrinkwrap |
| `O` | L57 | Offset curves by parallel distance |
| `TR` | L58 | Trim geometry to cutting edges |
| `EX` | L59 | Extend geometry to boundary edges |
| `F` | L60 | Round/fillet corners |
| `F0` | L61 | Alias for FF (zero-radius fillet) |
| `CH` | L62 | Bevel/chamfer edges |
| `CH0` | L63 | Alias for CC (zero-distance chamfer) |
| `J` | L64 | Join collinear/coincident entities |
| `X` | L65 | Break compound object into primitives |
| `E` | L66 | Delete selected objects |
| `OK` | L67 | Clean duplicate/overlapping lines |
| `BR` | L68 | Break entity between 2 pick points |
| `QSL` | L71 | Quick Select filter dialog |
| `VS` | L72 | Select visible Model Space objects in Viewport (SELVP) |
| `Q` | L75 | Smart Match Properties (reverse 1+, Last, Nested/Xref, Layer-only) |
| `LI` | L76 | Isolate layers of selected entities |
| `LU` | L77 | Restore layers hidden by LAYISO |
| `LO` | L78 | Turn off layer of picked object |
| `LON` | L79 | Turn ON all layers in drawing |
| `LF` | L80 | Freeze layer of picked object |
| `LTH` | L81 | Thaw ALL frozen layers |
| `LLK` | L82 | Lock layer of picked object |
| `LUK` | L83 | Unlock layer of picked object |
| `LM` | L84 | Match layer of selected object to target |
| `LC` | L85 | Set picked object's layer to Current |
| `LCC` | L86 | Move selected entities to current working layer |
| `LW` | L87 | Interactive Layer Walk diagnostic dialog |
| `LMR` | L88 | Merge all items on layer into target layer |
| `LD` | L89 | Force-purge layer and all nested entities |
| `B` | L92 | Open Block Definition creation dialog |
| `I` | L93 | Launch Modern Block Insertion palette |
| `G` | L94 | Quick Block In-Place at World Origin (GB) |
| `CPB` | L95 | Cut with base point and paste as block at same point (CUTPASTEBLOCK) |
| `BL` | L96 | Joinery Block Palette |
| `8` | L97 | Workflow Key 8: Joinery Block Palette |
| `RH` | L98 | Flip block horizontally in place (RBH) |
| `RV` | L99 | Flip block vertically in place (RBV) |
| `XX` | L100 | Recursively explode selected blocks until none remain |
| `ZE` | L103 | Zoom Extents (fits all geometry to screen) |
| `ZW` | L104 | Zoom to user-defined rectangle Window |
| `ZP` | L105 | Zoom to Previous viewport state |
| `ZS` | L106 | Zoom to selected Object bounds |
| `REG` | L107 | Regenerate active viewport display cache |
| `REA` | L108 | Regenerate all viewports and model tabs |
| `VR` | L109 | Copy Viewport & Clip with Rectangle (VPCLIPRECTANGLE) |
| `VD` | L110 | Delete viewport clipping boundary (VPCLIPDELETE) |
| `SHS` | L111 | Interactive ISO Sheet Scale Series Generator (SHEETSERIES) |
| `ZA` | L112 | Dynamic Annotative Scale from Zoom (ZOOMANNO) |
| `ZANNO` | L113 | Dynamic Annotative Scale from Zoom (ZOOMANNO) |
| `DA` | L116 | Aligned dimension (follows curve angle) |
| `DDD` | L117 | Alias for DD (Smart Dim) |
| `DQ` | L118 | Quick Dimension (QDIM) |
| `QD` | L119 | Quick Dimension (QDIM) |
| `DR` | L120 | Radial dimension for arcs and circles |
| `DDI` | L121 | Diameter dimension for circles |
| `DAN` | L122 | Angular dimension between two vectors |
| `DC` | L123 | Chain-continue from previous dimension extension line |
| `DE` | L124 | Edit dimension text / orientation |
| `TE` | L125 | Edit MText, DText, or Dimension string |
| `CA` | L126 | Advanced Annotative Scale Manager (CANNO) |
| `VSCA` | L127 | Sync annotative scales of objects inside selected viewport(s) (SVCA) |
| `CL` | L130 | Close current active drawing window |
| `0` | L133 | Workflow Key 0: Layer 0 & ByLayer Normalizer |
| `BY0` | L134 | Mnemonic alias for Layer 0 & ByLayer Normalizer |
| `1` | L135 | Workflow Key 1: Help Line & Guide Points |
| `1M` | L136 | Switch Help Line Mode (0=Points, 1=Lines, 2=Xlines) |
| `HLM` | L137 | Switch Help Line Mode |
| `1X` | L138 | Toggle Help Line Mode between 1 (Lines) and 2 (Xlines) |
| `1XX` | L139 | Set HLMODE=2 (Infinite Xlines) & launch HL |
| `2` | L140 | Workflow Key 2: Viewport Boundary |
| `3` | L141 | Workflow Key 3: Structural Grid Generator |
| `GLS` | L142 | Single Structural Grid Line |
| `GL1` | L143 | Single Structural Grid Line |
| `4` | L144 | Workflow Key 4: Drafting & Annotations Suite (R-ANNO-*) |
| `5` | L145 | Workflow Key 5: Materials & Elements Suite (R-MAT-*) |
| `-` | L146 | R-Layer Selector |
| `R-` | L147 | R-Layer Selector |
| `RLAY` | L148 | R-Layer Selector |
| `/` | L149 | Toggle 01-HELP-LINE layer ON/OFF |
| `THL` | L150 | Toggle 01-HELP-LINE layer ON/OFF |
| `RL` | L151 | Load/Sync standard layers from database |
| `RELOAD-LAYERS` | L152 | Load/Sync standard layers from database |
| `DCL` | L153 | Apply default CLAYER/DIMLAYER/HPLAYER/HPCOLOR |
| `DEFAULT-LAYERS` | L154 | Apply default CLAYER/DIMLAYER/HPLAYER/HPCOLOR |
| `BLL` | L155 | Draw model-space layer legend |
| `LAYER-LEGEND` | L156 | Draw model-space layer legend |
| `RSV` | L157 | Re-apply recommended system variables |
| `WR` | L158 | Draw rectangle and convert to wipeout |
| `QA` | L159 | Deep purge and audit |
| `LST` | L160 | Load standard text & dim styles |
| `TESS` | L161 | Tessellate curves/polylines to faceted polylines |
| `2PL` | L162 | Universal entity-to-LWPOLYLINE converter (ANY2PL) |
| `CADSETTINGS` | L163 | Open CAD-SETTINGS dialog |
| `SCI` | L166 | Import SolidCraft .sc/.solidcraft (Stage or BlockOnly) |
| `SCS` | L167 | Re-export & sync all SolidCraft-linked assemblies |
| `SCINF` | L168 | Inspect extracted SolidCraft materials, BOM & metadata |
| `SCEXP` | L169 | Headless export .sc/.solidcraft -> .step + .sc.json |
| `S2S` | L172 | Context-aware Setup DCL -> Stage/Update 3D model, gizmos & 5 MText cards |
| `S2S-NEW` | L173 | Stage additional .sc or 3D CAD assembly side-by-side |
| `S2S-ADD-SEC` | L174 | Add interactive 3D section plane gizmo & sync Card 2 |
| `S2S-ADD-DET` | L175 | Embed 3D detail callout gizmo on parent section/view & sync Card 2 |
| `S2S-ADD-VIEW` | L176 | Add oriented 3D view arrow gizmo & sync Card 2 |
| `S2S-FLIP-SEC` | L177 | Flip 3D section plane 180 deg around local Y & re-snap child details |
| `S2S-SET-ORIGIN` | L178 | Legacy A2S in-place origin & 2D grid shift (zero regen) |
| `S2O` | L179 | Short alias for SC2D-STAGE-SET-ORIGIN |
| `S2Z` | L180 | Toggle 3-level SCA2D-ZONE boxes visibility ON/OFF |
| `S2S-CLEAR` | L181 | Clear staging gizmos, 5 cards & zone boxes [All/Select] |
| `S2B` | L182 | Zero-prompt incremental DAG build from 5 MText cards & gizmos |
| `S2BR` | L183 | Full clean rebuild bypassing view fingerprint cache |
| `S2SYNC` | L184 | Cached re-export .sc & 3-way user-edits-win merge into 5 cards |
| `S2D` | L185 | Re-open 2-way DCL synced with live 5 MText cards |
| `S2M` | L186 | Interactive Material, Layer & Hatch Mapper (manual + auto + slider + pick) |
| `S2H2L` | L187 | Collect explicit color-8 section hatches onto layer "Hatch" (legacy H2L) |
| `S2TREE` | L188 | Apply Card 5 Component Browser VIS/OPAC live to 3D preview |
| `S2INF` | L189 | Inspect staged assembly link, cache status, cards & gizmos |
| `S2CLEAN` | L190 | Zero-trace client-delivery cleaner (strips SCA2D artifacts & XRecords) |
| `S2REC` | L191 | Blackboard sysvar & SCA2D_TEMP_DEBRIS crash recovery |
| `S2RELOAD` | L192 | Hot-reload 14_SolidCraftA2DProjectorLink modules & schemas |

---

## 3. .NET AutoCAD Commands (`[CommandMethod]`)

| Command | Source Module | Line |
| :--- | :--- | ---: |
| `MBUTTONORBIT-STATUS` | `DotNet/DotNet_MButtonOrbit.cs` | L209 |
| `SAVEASCOPY` | `DotNet/DotNet_SaveCopy.cs` | L40 |

## 4. .NET AutoLISP Bridges (`[LispFunction]`)

| LISP Function | Source Module | Line |
| :--- | :--- | ---: |
| `CadSetup:A2dFilterValidSolids` | `DotNet/DotNet_A2dEngine.cs` | L73 |
| `CadSetup:A2dSectionSlice` | `DotNet/DotNet_A2dEngine.cs` | L110 |
| `CadSetup:A2dColorizeSolprof` | `DotNet/DotNet_A2dEngine.cs` | L269 |
| `CadSetup:A2dBuildElevFill` | `DotNet/DotNet_A2dEngine.cs` | L415 |
| `CadSetup:A2dTagTempDebris` | `DotNet/DotNet_A2dEngine.cs` | L624 |
| `CadSetup:A2dSweepTempDebris` | `DotNet/DotNet_A2dEngine.cs` | L651 |
| `CadSetup:A2dHatchFromRegion` | `DotNet/DotNet_A2dEngine.cs` | L764 |
| `CadSetup:A2dInspectBlockChildren` | `DotNet/DotNet_A2dEngine.cs` | L2187 |
| `CadSetup:A2dHashBlockDef` | `DotNet/DotNet_A2dEngine.cs` | L2289 |
| `CadSetup:NetRefIbEnter` | `DotNet/DotNet_IsolateBlock.cs` | L2508 |
| `CadSetup:NetRefIbBeforeClose` | `DotNet/DotNet_IsolateBlock.cs` | L2517 |
| `CadSetup:NetRefIbResolvePending` | `DotNet/DotNet_IsolateBlock.cs` | L2526 |
| `CadSetup:NetRefIbAfterOpen` | `DotNet/DotNet_IsolateBlock.cs` | L2533 |
| `CadSetup:NetIbPromptState` | `DotNet/DotNet_IsolateBlock.cs` | L2577 |
| `CadSetup:NetRefIbAfterCloseOne` | `DotNet/DotNet_IsolateBlock.cs` | L2587 |
| `CadSetup:NetRefIbAfterDiscard` | `DotNet/DotNet_IsolateBlock.cs` | L2594 |
| `CadSetup:NetRefIbResumeBedit` | `DotNet/DotNet_IsolateBlock.cs` | L2601 |
| `CadSetup:NetRefIbPrepareExitAll` | `DotNet/DotNet_IsolateBlock.cs` | L2608 |
| `CadSetup:NetRefIbFinishBeditExitAll` | `DotNet/DotNet_IsolateBlock.cs` | L2618 |
| `CadSetup:NetRefIbPrepareSave` | `DotNet/DotNet_IsolateBlock.cs` | L2627 |
| `CadSetup:NetRefIbAfterSaveCmd` | `DotNet/DotNet_IsolateBlock.cs` | L2653 |
| `CadSetup:NetRefIbToggleHideRest` | `DotNet/DotNet_IsolateBlock.cs` | L2660 |
| `CadSetup:NetRefIbIsHideRest` | `DotNet/DotNet_IsolateBlock.cs` | L2668 |
| `CadSetup:NetRefIbGetWorkSetSs` | `DotNet/DotNet_IsolateBlock.cs` | L2678 |
| `CadSetup:NetRefIbHasStack` | `DotNet/DotNet_IsolateBlock.cs` | L2687 |
| `CadSetup:NetRefIbStatus` | `DotNet/DotNet_IsolateBlock.cs` | L2697 |
| `CadSetup:NetKbEnter` | `DotNet/DotNet_KbBlockEdit.cs` | L1989 |
| `CadSetup:NetKbSaveOne` | `DotNet/DotNet_KbBlockEdit.cs` | L2007 |
| `CadSetup:NetKbDiscardOne` | `DotNet/DotNet_KbBlockEdit.cs` | L2010 |
| `CadSetup:NetKbAdd` | `DotNet/DotNet_KbBlockEdit.cs` | L2013 |
| `CadSetup:NetKbRemove` | `DotNet/DotNet_KbBlockEdit.cs` | L2016 |
| `CadSetup:NetKbSetBase` | `DotNet/DotNet_KbBlockEdit.cs` | L2019 |
| `CadSetup:NetKbToggleHide` | `DotNet/DotNet_KbBlockEdit.cs` | L2022 |
| `CadSetup:NetKbToggleFade` | `DotNet/DotNet_KbBlockEdit.cs` | L2025 |
| `CadSetup:NetKbToggleLock` | `DotNet/DotNet_KbBlockEdit.cs` | L2028 |
| `CadSetup:NetKbSaveAll` | `DotNet/DotNet_KbBlockEdit.cs` | L2031 |
| `CadSetup:NetKbHasStack` | `DotNet/DotNet_KbBlockEdit.cs` | L2066 |
| `CadSetup:NetKbStatus` | `DotNet/DotNet_KbBlockEdit.cs` | L2078 |
| `CadSetup:NetAddLayersToGroup` | `DotNet/DotNet_LayerGroup.cs` | L37 |
| `CadSetup:ScA2dSetCliPath` | `DotNet/DotNet_ScA2dBridge.cs` | L90 |
| `CadSetup:ScA2dSetScriptPath` | `DotNet/DotNet_ScA2dBridge.cs` | L98 |
| `CadSetup:ScA2dPickFile` | `DotNet/DotNet_ScA2dBridge.cs` | L109 |
| `CadSetup:ScA2dInspectArchive` | `DotNet/DotNet_ScA2dBridge.cs` | L157 |
| `CadSetup:ScA2dReadDrawing` | `DotNet/DotNet_ScA2dBridge.cs` | L248 |
| `CadSetup:ScA2dReadComponentTree` | `DotNet/DotNet_ScA2dBridge.cs` | L576 |
| `CadSetup:ScA2dReadMaterials` | `DotNet/DotNet_ScA2dBridge.cs` | L715 |
| `CadSetup:ScA2dReadCadMaterials` | `DotNet/DotNet_ScA2dBridge.cs` | L866 |
| `CadSetup:ScA2dReadBom` | `DotNet/DotNet_ScA2dBridge.cs` | L1016 |
| `CadSetup:ScA2dFormatBundleInfo` | `DotNet/DotNet_ScA2dBridge.cs` | L1087 |
| `CadSetup:ScA2dExportBundle` | `DotNet/DotNet_ScA2dBridge.cs` | L1160 |
| `CadSetup:ScA2dReadSceneAnchors` | `DotNet/DotNet_ScA2dBridge.cs` | L1696 |
| `CadSetup:ScA2dReadSheetNotes` | `DotNet/DotNet_ScA2dBridge.cs` | L1949 |
| `CadSetup:ScA2dImportOrReplaceStep` | `DotNet/DotNet_ScA2dBridge.cs` | L2052 |
| `CadSetup:ScA2dApplyTreePreview` | `DotNet/DotNet_ScA2dBridge.cs` | L2113 |
| `CadSetup:ScA2dBuildTable` | `DotNet/DotNet_ScA2dBridge.cs` | L2249 |
| `CadSetup:ScA2dReadXrec` | `DotNet/DotNet_ScA2dBridge.cs` | L2338 |
| `CadSetup:ScA2dWriteXrec` | `DotNet/DotNet_ScA2dBridge.cs` | L2383 |
| `CadSetup:ScA2dFilterValidSolids` | `DotNet/DotNet_ScA2dEngine.cs` | L71 |
| `CadSetup:ScA2dDecomposeSolids` | `DotNet/DotNet_ScA2dEngine.cs` | L129 |
| `CadSetup:ScA2dSectionSlice` | `DotNet/DotNet_ScA2dEngine.cs` | L375 |
| `CadSetup:ScA2dColorizeSolprof` | `DotNet/DotNet_ScA2dEngine.cs` | L529 |
| `CadSetup:ScA2dBuildElevFill` | `DotNet/DotNet_ScA2dEngine.cs` | L673 |
| `CadSetup:ScA2dHatchFromRegion` | `DotNet/DotNet_ScA2dEngine.cs` | L870 |
| `CadSetup:ScA2dTagDebris` | `DotNet/DotNet_ScA2dEngine.cs` | L1047 |
| `CadSetup:ScA2dSweepDebris` | `DotNet/DotNet_ScA2dEngine.cs` | L1074 |
| `CadSetup:ScSetCliPath` | `DotNet/DotNet_SolidCraftLink.cs` | L73 |
| `CadSetup:ScSetScriptPath` | `DotNet/DotNet_SolidCraftLink.cs` | L87 |
| `CadSetup:ScPickFile` | `DotNet/DotNet_SolidCraftLink.cs` | L104 |
| `CadSetup:ScExport` | `DotNet/DotNet_SolidCraftLink.cs` | L159 |
| `CadSetup:ScReadLink` | `DotNet/DotNet_SolidCraftLink.cs` | L291 |
| `CadSetup:ScWriteLink` | `DotNet/DotNet_SolidCraftLink.cs` | L343 |
| `CadSetup:ScFormatInfo` | `DotNet/DotNet_SolidCraftLink.cs` | L396 |
| `CadSetup:StepPickFile` | `DotNet/DotNet_StepLink.cs` | L83 |
| `CadSetup:StepFileExists` | `DotNet/DotNet_StepLink.cs` | L143 |
| `CadSetup:StepReadLink` | `DotNet/DotNet_StepLink.cs` | L159 |
| `CadSetup:StepImportOrReplace` | `DotNet/DotNet_StepLink.cs` | L220 |
| `CadSetup:NetSetDebug` | `DotNet/DotNet_UiHelpers.cs` | L79 |
| `CadSetup:NetGetDebug` | `DotNet/DotNet_UiHelpers.cs` | L103 |
| `CadSetup:NetGetClipboardText` | `DotNet/DotNet_UiHelpers.cs` | L113 |
| `CadSetup:NetSetClipboardText` | `DotNet/DotNet_UiHelpers.cs` | L133 |
| `CadSetup:NetEditTextDialog` | `DotNet/DotNet_UiHelpers.cs` | L169 |
