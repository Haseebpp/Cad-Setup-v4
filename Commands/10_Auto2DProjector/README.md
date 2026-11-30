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
| **`A2S`** / **`A2B`** | Interactive 3D Staging & Build | `A2D-STAGE` (`A2S`) places 3D elevation arrows, section planes, and two stacked editable MText cards on `A2D-STAGE` (Assembly Drawing Settings + RGB-to-Layer Table); `A2D-BUILD` (`A2B`) incrementally builds/updates 2D views using both cards zero-prompt. |
| **`A2CFG`** | Assembly Settings Card | `A2D-CFG` (`A2CFG`) creates or resets a staged assembly's editable Assembly Drawing Settings MText from `Config/A2D_Settings.csv` (per-assembly `A2B` overrides for 2D visuals, sheet/scale, 3D presentation, and spacing). |
| **`A2R2L`** / **`R2L`** | RGB-to-Layer Sync | `A2D-R2L` (`A2R2L`) adds or replaces a staged assembly's editable RGB-to-Layer MText (`[ R2L SETTINGS ]` + 12-col table); `RGB2LAYER` (`R2L`) runs the standalone tool with adjustable Hatch Scale Multiplier, Hatch Transparency, Hatch Color, and Entity Props. |
| **`A2D-RELOAD`** | Hot Reloader | Reloads all `00_`..`14_` modules and CSV files (`Config/*.csv`) without restarting AutoCAD. |

## CSV Configuration Files (`Config/`)

- **`Config/A2D_Settings.csv`**: Unified configuration & profile table for all commands (`A2D`, `A2D-AUTO`, `A2S`/`A2B`, etc.) with named profiles (`Current`, `Profile_Auto_Balanced`, `Profile_Shop_Dense`, `Profile_Research_Lab`). Editable in Excel and synced two-way via DCL (`Save CSV`, `Reload CSV`, `Open in Excel`, `Import/Export CSV`), and reloaded live on every `A2D-AUTO`/`A2S`/`A2B` run.
- **`Config/A2D_PaperSizes.csv`**: ISO A0-A4 (Landscape/Portrait), ANSI D, and `CUSTOM` dimensions, margins, titleblock box, and `"DWG To PDF.pc3"` canonical media names.
- **`Config/A2D_Layers.csv`**: Dedicated `A2D-*` layer styles (`A2D-VISIBLE`..`A2D-VPFRAME`) with `FreezeIn3D` control so `<Base>_3D` viewports freeze 2D outputs cleanly without hiding 3D solids.
