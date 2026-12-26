# 14_SolidCraftA2DProjectorLink (`S2S` → `S2B`)

**100% self-contained SolidCraft (`.sc` / `.solidcraft`) & Direct STEP (`.step` / `.stp`) ↔ AutoCAD 2D Architectural/Joinery Projection Suite.**

Combines SolidCraft's multi-sheet drawings, materials, grouped `[xN]` component tree, exact `drawing.scene` annotations, and BOM with `10_Auto2DProjector`'s industrial native ACIS/B-Rep projection engine, 3D spatial gizmos, dual-mode R2L material/hatch engine, 3-level `SCA2D-ZONE` fences, and zero-trace client delivery.

---

## Quick Start Workflow

1. **Stage (`S2S`)**: Opens the 2-way Setup DCL (`SolidCraftA2D.dcl`).
   - Pick a `.sc` / `.solidcraft` archive, a direct `.step` / `.stp` file, or click **Select 3D CAD...** for any existing AutoCAD 3D block.
   - Re-running `S2S` on a drawing with an already-staged assembly pre-populates the DCL and updates/replaces **in-place** (no duplicates at `(0,0,0)`). Use `S2S-NEW` to stage additional assemblies side-by-side.
   - Spawns properly oriented **3D spatial gizmos** (`SCA2D-STAGE`), locks the **3D Origin Guard** (`SCA2D_STAGE_ORIGIN`), draws the **3-Level `SCA2D-ZONE` boxes**, and spawns **5 live editable MText cards** (2-column HUD cluster).
2. **Customize in CAD**:
   - Double-click any of the 5 MText cards to edit settings, sheet scales, materials/hatches, or component tree `VIS`/`MODE`/`OPAC`/`VIEWS_HIDE`.
   - Move, copy, rotate, or scale 3D gizmos — or use `S2S-ADD-SEC`, `S2S-ADD-DET`, `S2S-ADD-VIEW`, `S2S-FLIP-SEC`, `S2TREE`, or `S2D`.
3. **Build (`S2B` / `S2BR`)**:
   - `S2B` runs an incremental View-DAG build (only dirty views & their dependent child details rebuild; unchanged views skip in 0 ms!).
   - Clean-before-rebuild operates **strictly inside Level-2 `GRID_2D` (`SCA2D-ZONE`)** — drag any 2D view copy outside the box and `S2B`/`S2BR` will never touch or overwrite it.
   - Produces named role-separated 1:1 blocks (`_SCA2D-VISIBLE`, `_SCA2D-HIDDEN`, `_SCA2D-REF`, `_SCA2D-ELEVATION`, `_SCA2D-SECTION`), runs **Phase D2 Card 3 R2L relayering & native `.NET` B-Rep Region-to-Hatch**, places exact `drawing.scene` & anti-collision auto-dimensions, 1:1 View Titles, Section Cutlines, Detail Callouts, and Card 5-filtered real-QTY BOM & Revision `AcDbTable`s.
4. **Sync (`S2SYNC`)**: Cached re-export from `.sc` + **3-Way User-Edits-Win Merge** preserving manual card edits and card positions.
5. **Client Delivery (`S2CLEAN`)**: Zero-trace strip of all staging gizmos, 5 cards, zones, `SCA2D_*` XRecords/XData, and `SCA2D` block/layer prefixes.

---

## Command & Alias Reference

| Alias | Full Command | Purpose |
| :--- | :--- | :--- |
| **`S2S`** | `SC2D-STAGE` | Context-aware Setup DCL: stage new `.sc`/`.step`/3D CAD or update existing in-place |
| **`S2S-NEW`** | `SC2D-STAGE-NEW` | Stage an additional assembly at a picked insertion point |
| **`S2B`** | `SC2D-BUILD` | Zero-prompt incremental View-DAG 2D build + Card 3 R2L hatch + BOM |
| **`S2BR`** | `SC2D-REBUILD` | Full clean rebuild (bypasses view fingerprint cache inside `GRID_2D`) |
| **`S2SYNC`** | `SC2D-SYNC` | Hash-cached `.sc`/`.step` reload + 3-way user-edits-win card merge |
| **`S2D`** | `SC2D` | Re-open 2-way DCL synced with all 5 live MText cards (updates in-place) |
| **`S2TREE`** | `SC2D-TREE` | Apply Card 5 `VIS`/`OPAC` live to 3D staged block preview |
| **`S2S-ADD-SEC`** | `SC2D-STAGE-ADD-SEC` | Add interactive 3D section plane gizmo (`AxisX`/`AxisY`/`PlanZ`/`2Point`) & sync Card 2 |
| **`S2S-ADD-DET`** | `SC2D-STAGE-ADD-DET` | Embed 3D detail callout gizmo onto parent section/view plane & sync Card 2 |
| **`S2S-ADD-VIEW`** | `SC2D-STAGE-ADD-VIEW` | Add oriented 3D view arrow gizmo (`Front`/`Back`/`Left`/`Right`/`Top`/`Bottom`/`Iso`) |
| **`S2S-FLIP-SEC`** | `SC2D-STAGE-FLIP-SEC` | Flip 3D section plane 180° around its local Y axis & re-snap child details |
| **`S2S-SET-ORIGIN`** | `SC2D-STAGE-SET-ORIGIN` | Zero-regen 2D Grid Origin shift (translates views without `SOLPROF`) or 3D Anchor update |
| **`S2S-CLEAR`** | `SC2D-STAGE-CLEAR` | Clear staging gizmos, 5 cards & zone boxes (`[All/Select]`) |
| **`S2INF`** | `SC2D-INFO` | Diagnostic report: linked file, bundle cache freshness, cards, gizmos, origin & zone status |
| **`S2CLEAN`** | `SC2D-CLEAN` | Zero-trace client-delivery cleaner (`SC2D-CLIENT-CLEAN`) |
| **`S2REC`** | `SC2D-RECOVER` | Crash recovery: sweeps `_SCA2D_TEMP_WORK`/`SCA2D_TEMP_DEBRIS`/`_SCA2D_SCRATCH*` & restores sysvars |
| **`S2RELOAD`** | `SC2D-RELOAD` | Hot-reload all 14 LISP modules, configs & schemas without restarting AutoCAD |
| — | `SC2D-SHEET` | Build opt-in Paper Space 2D sheets (MaxRects+SA) & 4-VP `<Base>_3D` sheet from live 1:1 frames |
| — | `SC2D-PROJ` / `SC2D-SECT` / `SC2D-DET` | Standalone 1:1 projection, planar ACIS section & multi-block `XCLIP` detail tools |
| — | `SC2D-DIM` / `SC2D-LEAD` / `SC2D-BOM` | Standalone styled auto-dimensions, `MLeader` callout & Card 5-filtered BOM table |
| — | `SC2D-CARDS-VALIDATE` / `SC2D-INSPECT-SC` | Validate/re-beautify 5 cards in-place / inspect a `.sc` archive without CLI export |

---

## 5 Live MText Cards (`SCA2D-STAGE`)

1. **Card 1 (`CARD1`) — Drawing & Sheets / Titleblock**: `SOURCE_MODE` (`SC_DRAWING` | `BASELINE` | `AUTOKDE` | `HYBRID`), `PROJECTION` (`FIRST` | `THIRD`), `GRID_MODE` (`SHEET_ROW` | `ORTHO_ALIGNED`), per-sheet paper/scale/titleblock overrides.
2. **Card 2 (`CARD2`) — Views, Sections & Details Manifest**: 2-way synced with 3D gizmos (copy-stable handle-age ordering, per-view `SCALE`, `STYLE`, `HIDDEN`, `ELEV_FILL`, `ACTIVE`, `PARENT`).
3. **Card 3 (`CARD3`) — Material / Appearance → Layer & Hatch**: Dual-mode `LAYER_NAMING`:
   - `SC_RAW` (default): raw sanitized SolidCraft material names + smart `Db_RealisticLayers.lsp` hatches.
   - `R2L_STUDIO`: studio `R-MAT-*` layers matched via perceptual color distance.
   - Powered by native `.NET` `CadSetup:ScA2dHatchFromRegion` for **both Section & Elevation regions**, `ANSI31`/`ANSI37` auto-align, custom `.pat` (`MARBLE2`/`ENDGRAIN`), lossless RGB revert (`SCA2D_R2L_ORIG_RGB`), and signature caching (`SCA2D_R2L_SYNC_SIG`).
4. **Card 4 (`CARD4`) — Engine, Math & Annotation Settings**: `SOLPROF` visuals, opt-in Paper Space 2D (`CREATE_2D_SHEETS = nil`) & 3D (`CREATE_3D_SHEET = nil`) sheets, PCA/Symmetry/Material-KDE/DBSCAN/SA/Anti-Collision toggles, `DIM_SOURCE`/`DIM_STYLE`/`NOTE_SOURCE`, native BOM/Rev tables.
5. **Card 5 (`CARD5`) — Component Browser / Tree Outliner**: Grouped `[xN]` hierarchy with cascading `VIS`, `MODE` (`NORMAL`/`REF`/`DISABLE`), `OPAC`, `VIEWS_HIDE`, and `MAT_OVR`.

---

## Telemetry & Diagnostics

- Every `S2B` / `S2BR` build appends timing & statistics (`Timestamp,Event,Assembly,Views,ElapsedMs,Status,Detail`) to `Logs/sca2d_telemetry.csv`.
- Full forensic record of every crash, slow bottleneck, bug, and architectural hardening fix is documented in [docs/diagnostics-and-hardening.md](docs/diagnostics-and-hardening.md).
