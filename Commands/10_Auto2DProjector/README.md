# Auto2DProjector V4 - Modular Software Suite

A complete, pure-native AutoCAD 3D-to-2D/3D engineering drafting system featuring a **4-Zone Interactive DCL Dashboard** with dual live previews, **Excel-editable CSV configuration** with two-way sync, **1:1 Model Space single-source-of-truth** views, and **7 standalone CAD toolsets**.

## Commands Reference

| Command | Role | Description |
| :--- | :--- | :--- |
| **`A2D`** / **`AUTO2D`** | Master DCL Dashboard | Opens the 4-zone interactive UI with live assembly preview, live sheet-packing/density preview, CSV profile switcher, and CAD pickers (`Config/A2D_Settings.csv`). |
| **`A2D-AUTO`** / **`AUTO2DNATIVE`** | Dedicated Full Automation | Runs the adaptive math & automation pipeline using `Config/A2D_Settings.csv`: PickFirst/Auto-All selection, 3D solid clustering, PCA/GCI complexity adaptation, bilateral symmetry view rules, multi-plane DBSCAN details, optimal paper selection, and CSV research telemetry (`Logs/a2d-auto_telemetry.csv`). |
| **`A2D-STEP`** | Guided Step-by-Step | Walks stage-by-stage (Views -> Sections -> Details -> Dimensions -> Leaders -> Sheets) with interactive post-step `AddSection` / `AddDetailBox` / `RebuildSheets`. |
| **`A2D-PROJ`** | Projection Toolset | Projects selected 3D block(s)/solid(s) into 1:1 Model Space views (`Front`, `Top`, `Right`, `Left`, `Back`, `Bottom`, `Iso`, `AllPrimary`) tagged with `A2D_VIEW_META`. |
| **`A2D-SECT`** | Section Cut Toolset | Click any 1:1 view (or 3D solid) to cut `AxisX`, `AxisY`, `PlanZ`, or angled `2Points` ACIS sections with `Flip` and 1:1 ANSI31 hatch. |
| **`A2D-DET`** | Popup Detail Box Toolset | Draw a rectangular box (`BOX`) or circle (`CIRCLE`) over **any** 1:1 view or section to extract a magnified 1:1 `XCLIP` detail piece with callout tag. |
| **`A2D-DIM`** | Dimension Density Toolset | Click any 1:1 view (or `Enter` for all) and set continuous `0-100%` density (or `Off`..`Ultra` preset) to regenerate dimensions cleanly in place. |
| **`A2D-LEAD`** | Smart Auto-Leader Toolset | Generates deduplicated, non-crossing Left/Right `MLEADER` rails (`Material + Thickness`, `Nested Part Name`, `BOM Balloon #`) or a BOM Schedule Table. |
| **`A2D-SHEET`** | Sheet Packer Toolset | Packs all 1:1 Model Space views (including manual `A2D-SECT` / `A2D-DET` additions) onto `<Base>_2D` viewport layouts using active CSV paper/scale. |
| **`A2D-3D`** | 3D Presentation Toolset | Rebuilds `<Base>_3D` with 4 live hardware-shaded 3D viewports (`Shaded with edges`, `Conceptual`, `Trimetric`, `X-Ray`). |
| **`A2S`** / **`A2S-NEW`** / **`A2S-SYNC`** / **`A2B`** / **`A2BR`** | Interactive 3D Staging & Live STEP Link | `A2D-STAGE` (`A2S`) opens the native STEP/3D CAD picker on fresh drawings (Cancel falls back to Model Space selection) and stages elevation arrows, section planes, CFG & R2L cards; re-running `A2S` replaces a linked STEP block in-place (redefining matching top/nested blocks drawing-wide while preserving gizmos, CFG & R2L, and renaming owned `_2D`/`_3D` tabs on filename change). `A2S-NEW` imports an additional STEP assembly; `A2S-SYNC` reloads all linked STEP files zero-dialog; `A2B` (`A2D-BUILD`) incrementally updates 2D views & sheets; `A2BR` (`A2D-REBUILD`) bypasses cache for full clean regeneration. |
| **`A2S-CFG`** | Assembly Settings Card | `A2D-STAGE-CFG` (`A2S-CFG`) creates or resets a staged assembly's editable Assembly Drawing Settings MText from `Config/A2D_Settings.csv` (per-assembly `A2B` overrides for 2D visuals, sheet/scale, 3D presentation, and spacing). |
| **`A2S-R2L`** / **`R2L`** | RGB-to-Layer Sync | `A2D-STAGE-R2L` (`A2S-R2L`) adds or replaces a staged assembly's editable RGB-to-Layer MText (`[ R2L SETTINGS ]` + 12-col table); `RGB2LAYER` (`R2L`) runs the standalone tool with adjustable Hatch Scale Multiplier, Hatch Transparency, Hatch Color, and Entity Props. |
| **`A2D-RECOVER`** / **`A2REC`** | Crash & Debris Recovery | Restores true pre-build sysvars from the blackboard, restores locked layers, flushes config stacks, and sweeps any leaked `_A2D_TEMP_WORK` / `A2D_TEMP_DEBRIS` / `PV-*` / `PH-*` / `_A2D_SCRATCH_*` debris (also runs automatically at the start of `A2S` / `A2B` / `A2BR`). |
| **`A2D-CLEAN`** / **`A2CLEAN`** | Client Delivery Cleaner | Strips staging gizmos, XRecords, XData, and `A2D-` prefixes, clears sensitive `DWGPROPS`, purges/audits, and leaves clean client deliverables (`15_A2D_Client_Clean.lsp`). |
| **`HATCH2LAYER`** / **`H2L`** | Hatch Collector | Standalone utility to collect all explicit color-8 hatches onto layer `Hatch` (`15_A2D_Client_Clean.lsp`). |
| **`A2D-RELOAD`** | Hot Reloader | Recursively reloads all `00_`..`15_` modules (including `12_Stage/` and `13_RGBToLayer/`) and CSV files (`Config/*.csv`) without restarting AutoCAD. |

## CSV Configuration Files (`Config/`)

- **`Config/A2D_Settings.csv`**: Unified configuration & profile table for all commands (`A2D`, `A2D-AUTO`, `A2S`/`A2B`, etc.) with named profiles (`Current`, `Profile_Auto_Balanced`, `Profile_Shop_Dense`, `Profile_Research_Lab`). Editable in Excel and synced two-way via DCL (`Save CSV`, `Reload CSV`, `Open in Excel`, `Import/Export CSV`), and reloaded live on every `A2D-AUTO`/`A2S`/`A2B` run.
- **`Config/A2D_PaperSizes.csv`**: ISO A0-A4 (Landscape/Portrait), ANSI D, and `CUSTOM` dimensions, margins, titleblock box, and `"DWG To PDF.pc3"` canonical media names.
- **`Config/A2D_Layers.csv`**: Dedicated `A2D-*` layer styles (`A2D-VISIBLE`..`A2D-VPFRAME`) with `FreezeIn3D` control so `<Base>_3D` viewports freeze 2D outputs cleanly without hiding 3D solids.
