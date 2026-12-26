# Open Questions & Decision Log

Status values: **open**, **answered**, **deferred**.

---

## Settled Architectural Decisions

## Q1. 2D Geometry Projection Engine
- **Status:** answered (2026-12-23)
- **Decision:** **AutoCAD Native Engine Only** (`SOLPROF` + `DotNet_ScA2dEngine.cs` operating on imported 3D STEP/CAD solids), driven by SolidCraft's translated 2D drawing & metadata schema.
- **Rejected alternatives:** SolidCraft-only vector DXF/scene dump; Hybrid dual-engine.
- **Consequence:** Preserves interactive 3D staging, gizmo editing, raw AutoCAD solid compatibility, and native hatch/layer control.

## Q2. Self-Containment vs Reuse of `10_Auto2DProjector` & `13_SolidCraftLink`
- **Status:** answered (2026-12-23)
- **Decision:** **100% Self-Contained** inside `Commands/14_SolidCraftA2DProjectorLink/` + dedicated `DotNet/DotNet_ScA2dBridge.cs` & `DotNet/DotNet_ScA2dEngine.cs`. Zero runtime dependency on `10_Auto2DProjector` or `13_SolidCraftLink`.
- **Consequence:** Sibling suites stay untouched; `14_` owns its own CLI export script, schemas, configs, namespace (`sca2d:*`), and XRecords (`SCA2D_*`).

## Q3. Underlying CAD Methods & Behind-the-Scenes Techniques
- **Status:** answered (2026-12-23)
- **Decision:** **Strictly follow `10_Auto2DProjector`** for all underlying CAD techniques (planar ACIS `Solid3d.GetSection` slicing, `SOLPROF` + colorization, `OCCLUDED`/`PAINTER` `Region` elevation fills, `BOX`/`CIRCLE` `XCLIP` details, copy/move/flip-stable gizmos, fingerprint caching, and blackboard crash recovery).
- **Rejected alternatives:** Multi-segment ACIS solid-boolean unfolding for `offset`/`half`/`aligned` sections.
- **Consequence:** Multi-segment SolidCraft sections map cleanly onto their primary planar cut and are noted in Card 2, maximizing reliability in AutoCAD ACIS.

## Q4. Staged Editable MText Card Architecture
- **Status:** answered (2026-12-23)
- **Decision:** **5 Modular Schema-Driven MText Cards** on `SCA2D-STAGE`: (1) Drawing & Sheets/Titleblock, (2) Views/Sections/Details Manifest, (3) Material/Appearance → Layer & Hatch, (4) Engine, Math & Annotation Settings, and (5) **Component Browser / Tree Outliner** (SolidCraft Browser-style).
- **Consequence:** Clean separation of concerns; editable directly inside AutoCAD without huge monolithic cards.

## Q5. Component Tree Outliner (Card 5) — Repeated Instances & 3D Preview
- **Status:** answered (2026-12-23)
- **Decision:** **Grouped Instances (`[xN]`) + Live Non-Destructive 3D Visual Sync**. Identical repeated parts collapse to one row (e.g., `Hanging_Wire [x80]`) with per-instance expansion when a view hides a specific instance; `S2TREE`/`S2B` also applies `VIS`/`OPAC` live to the 3D staged preview.
- **Consequence:** Keeps Card 5 compact on real assemblies while giving immediate 3D visual confirmation before Build.

## Q6. Build Output — Model Space vs Paper Space
- **Status:** answered (2026-12-23)
- **Decision:** **1:1 Canonical Model Space First (Sheets Opt-In)** — Build always generates 1:1 canonical grids, mapped layers/hatches, native `Dimension`s, `MLeader`s, and `AcDbTable` BOM/Revision tables in Model Space; Paper Space viewport layouts remain off (`CREATE_2D_SHEETS = nil`) until toggled on in Card 4.
- **Consequence:** Fast drafting iteration in Model Space; Paper Space layouts are created only when ready for sheet plotting.

## Q7. Mathematical & Algorithmic Capabilities
- **Status:** answered (2026-12-23)
- **Decision:** **Full Port of `10_Auto2DProjector` Math Suite + 4 SolidCraft-Aware Upgrades**: (1) Component/Material-Transition Weighted KDE sections, (2) 2D Anti-Collision Interval/Force Solver, (3) Parent-Child View Dependency Graph (DAG), (4) Exact `drawing.scene` 2D Anchor Resolver.
- **Consequence:** Unifies algorithmic discovery and SolidCraft drawing translation cleanly under `01_SCA2D_Math_Algorithms.lsp`.

## Q8. SolidCraft Dimension & Leader Anchor Resolution
- **Status:** answered (2026-12-23)
- **Decision:** **Exact `drawing.scene` Coordinates Only (No Geometry Snap)** — Export `drawing.scene` per sheet during `Export-ScA2dBundle.ps1`, inverse-scale `paper_mm` coords by `1 / viewScale` into 1:1 Model Space mm relative to each view center, and place native AutoCAD `Dimension` and `MLeader` entities directly.
- **Rejected alternatives:** Vertex-snapping onto `SOLPROF` linework; STEP bbox + `last_good` heuristics.
- **Consequence:** Fast, deterministic, zero mis-snapping risk despite STEP dropping SolidCraft's internal `F277:link:...` edge hashes.

## Q9. `S2SYNC` Conflict & Merge Strategy
- **Status:** answered (2026-12-23)
- **Decision:** **3-Way User-Edits-Win Merge** using per-row base snapshot hashes stored in `SCA2D_SYNC_BASE` XRecord. Manual MText/gizmo edits and CAD-added items are always preserved; untouched rows update from `.sc`; newly added `.sc` items append; removed `.sc` items are flagged `[REMOVED_IN_SC]`.
- **Consequence:** Safe iterative sync loop between SolidCraft and AutoCAD without losing drafting customizations.

## Q10. Material Layer Naming Convention (Card 3)
- **Status:** answered (2026-12-23)
- **Decision:** **Raw SolidCraft Material Names as Layers** (sanitized only for AutoCAD's illegal layer characters), borrowing smart default hatch patterns from `Db_RealisticLayers.lsp`, with `SCA2D-*` reserved strictly for staging, gizmos, frames, and drafting roles (`SCA2D-HIDDEN`, `SCA2D-DIM`, `SCA2D-LEDR`, etc.).
- **Consequence:** Layer names in AutoCAD match SolidCraft BOM & material schedules 1-to-1.

## Q11. DCL ↔ MText Round-Tripping
- **Status:** answered (2026-12-23)
- **Decision:** **Full 2-Way Sync (`DCL ↔ MText`)** — `S2D` parses live edits from all 5 MText cards back into the DCL and writes updates cleanly back to the cards.
- **Consequence:** Users can switch freely between GUI editing and direct MText editing without sync drift.

## Q12. Multi-Assembly & Multi-Drawing Support
- **Status:** answered (2026-12-23)
- **Decision:** **Full Multi-Assembly (`S2S-NEW`) + Drawing Selector in DCL** when a `.sc` contains multiple `drawings/*.json`. Each staged assembly owns its own 5-card cluster, gizmos, unique block prefix, and canonical grid bay.
- **Consequence:** Complex multi-assembly architectural DWGs are first-class citizens.

## Q13. `.NET 10` / AutoLISP Split, Namespace & Issue Tracker
- **Status:** answered (2026-12-23)
- **Decision:** Split `DotNet/DotNet_ScA2dBridge.cs` + `DotNet/DotNet_ScA2dEngine.cs`; AutoLISP namespace `sca2d:*`; commands `SC2D-*` with aliases `S2S`, `S2S-NEW`, `S2B`, `S2BR`, `S2SYNC`, `S2D`, `S2TREE`, `S2CLEAN`, `S2REC`, `S2RELOAD`; project-scoped `init-project-docs` inside `Commands/14_SolidCraftA2DProjectorLink/`; local `.scratch/` markdown issue tracker.

## Q17. Unified MText Card Engine Architecture (Advancing `10_Auto2DProjector`)
- **Status:** answered (2026-12-23)
- **Decision:** Replaced `10_Auto2DProjector`'s two separate hardcoded formatters (`14_A2D_Stage_Settings_MText.lsp` + `13b_R2L_Parser_Formatter.lsp`) with a single declarative, multi-block engine in `04_SCA2D_Stage_Cards.lsp` supporting KV-only, Table-only, Mixed KV+Table, and Tree Outliner cards with 5 distinct True-Color `\c<BGR>;` HUD themes, independent per-block Consolas `\pxt` tab rulers (`0.88` / `0.86` AutoCAD 2027 calibration), 2-column measured-bbox cluster layout (`Cards 1-4` Col 1 | `Card 5` Col 2), pure-LISP `SCA2D_CARD_META` XRecords, and deterministic per-row 3-way merge (`sca2d:card-merge-3way-rows`).
- **Consequence:** All 5 cards can be spawned, double-click edited, strictly validated, and re-beautified live in AutoCAD immediately via `SC2D-CARDS-DEMO` and `SC2D-CARDS-VALIDATE` even before the `.NET 10` bridge is built.

## Q18. M4 Canonical Grids, Incremental DAG Build, Anti-Collision & BOM Filtering
- **Status:** answered (2026-12-23)
- **Decision:** (1) Dual-mode 1:1 Canonical Grids (`ORTHO_ALIGNED` preserving `10_Auto2DProjector`'s datum-aligned layout + `SC2D-STAGE-SET-ORIGIN`, plus `SHEET_ROW` horizontal bands with schedule docks for `SC_DRAWING`); (2) Full `10_Auto2DProjector` incremental parity (live-center preservation on manual MOVE, auto locked-layer unlock/relock, per-view fingerprint caching) advanced with View DAG dirty propagation; (3) Lock SolidCraft `drawing.scene` exact coordinates as fixed obstacles for 2D Anti-Collision routing of auto-annotations; (4) Card 5-filtered native `AcDbTable` BOM schedules excluding `MODE=DISABLE` and `VIS=OFF` context nodes.
- **Consequence:** Preserves every drafting optimization from `10_Auto2DProjector` while eliminating BOM pollution and protecting SolidCraft's engineered dimension coordinates.

---

## Deferred Decisions

## Q14. Two-Way Write-Back from AutoCAD to SolidCraft `.sc`
- **Status:** deferred (2026-12-23)
- **Decision:** Deferred to post-v1 roadmap. v1 is strictly one-way SolidCraft → AutoCAD (with 3-way merge preserving AutoCAD edits on `S2SYNC`).
- **Consequence:** Keeps `.sc` source files read-only and safe from accidental corruption during v1 development.

---

## Open Questions & Technical Spikes (Settled in M0)

## Q15. `drawing.scene` Coordinate Origin & View-Center Transform Verification
- **Status:** answered (2026-12-23)
- **Decision:** `[Fact]` Verified via headless `solidcraft-cli.exe` on `H31-CF04_Master_Assembly.sc`: `drawing.scene` outputs `{size_mm: [420.0, 297.0], groups: [...]}` in **sheet bottom-left mm** coordinates (`kind`: `view`, `dimension`, `note`, `drawing_border`, `title_block`, etc.). `dimension` and `note` groups provide exact arrowhead triangle `fill` tip vertices, leader/extension `stroke` lines, and `text` origins. Transforming any sheet point $(x_s, y_s)$ to 1:1 AutoCAD Model Space relative to view sheet center $(v_{cx}, v_{cy})$, scale $s$, and MS view center $(m_x, m_y)$ is strictly: $x_{\text{ms}} = m_x + (x_s - v_{cx}) / s$, $y_{\text{ms}} = m_y + (y_s - v_{cy}) / s$. Implemented in `Export-ScA2dBundle.ps1` + `CadSetup:ScA2dReadSceneAnchors`.

## Q16. STEP Occurrence-to-Block Name Mapping Fidelity
- **Status:** answered (2026-12-23)
- **Decision:** `[Fact]` Verified on `H31-CF04_Master_Assembly.sc`'s `document.json`: contains `components[]` (48 entries: `{id, name}`) and `occurrences[]` (186 entries: `{id, name: "<CompName>:<Idx>", component, parent}`). Grouping identical siblings by `(parent, component)` produces compact `[xN]` tree rows in `CadSetup:ScA2dReadComponentTree`, matching `AcTranslators.exe`'s nested STEP `BlockTableRecord` names cleanly in `CadSetup:ScA2dApplyTreePreview`.

---

## Overhaul & Hardening Decisions (2026-12-26)

## Q19. `S2S` Entry UX & Re-Staging Behavior (Decision A1)
- **Status:** answered (2026-12-26)
- **Decision:** **Always open `S2S` Setup DCL first**, made context-aware: on 0 staged assemblies, stage new; on 1 staged assembly, pre-populate DCL and update/replace in-place (never duplicate at `(0,0,0)`); on >1 staged assemblies, prompt `[Replace existing/New assembly]`. Use `S2S-NEW` to always add an additional assembly.

## Q20. Dual-Mode Card 3 Layer Naming & Full R2L Engine (Decision A2)
- **Status:** answered (2026-12-26)
- **Decision:** Add `LAYER_NAMING = SC_RAW | R2L_STUDIO` toggle to Card 3 & DCL (default `SC_RAW` raw sanitized SolidCraft material names + smart `Db_RealisticLayers.lsp` hatches; switchable to `R2L_STUDIO` studio `R-MAT-*` layers). Implement full Phase D2 R2L post-pass inside `S2B` with native `.NET` `CadSetup:ScA2dHatchFromRegion` for **both Section & Elevation regions**, `ANSI31`/`ANSI37` auto-align, custom `.pat`, lossless RGB revert, and `SCA2D_R2L_SYNC_SIG` caching.

## Q21. 5 MText Cards + Legacy Stage Superpowers (Decision A3)
- **Status:** answered (2026-12-26)
- **Decision:** Keep all 5 modular MText cards (fixing red-text `wcmatch`, Card 5 indent, empty-cell parsing, KV clobbering, in-place position preservation, and key-safe 3-way merge) and add full `10_Auto2DProjector` staging superpowers: 2-way gizmo ↔ Card 2 sync, `S2S-ADD-SEC`, `S2S-ADD-DET`, `S2S-ADD-VIEW`, `S2S-FLIP-SEC`, `S2S-CLEAR [All/Select]`, `S2INF`, 3D Origin Guard (`SCA2D_STAGE_ORIGIN`), 3-Level `SCA2D-ZONE` boxes (protecting outside user copies from rebuilds), and zero-regen `S2S-SET-ORIGIN`.

## Q22. `drawing.scene` Speed, Caching & Opt-In Sheets (Decision A4)
- **Status:** answered (2026-12-26)
- **Decision:** Hash/mtime cache `.sc` sidecars (0 ms skip when unchanged), parse raw CLI JSON in `.NET 10` `System.Text.Json` (eliminating PS 5.1's 2 MB crash), export `drawing.scene` only for the target drawing when `SOURCE_MODE` is `SC_DRAWING`/`HYBRID` and `DIM_SOURCE`/`NOTE_SOURCE` includes SC, and keep Paper Space sheets opt-in (`CREATE_2D_SHEETS = nil`) while upgrading them to MaxRects+SA packing, active-tab `MVIEW`, `VPLAYER _Freeze`, and 4-VP `<Base>_3D` shaded sheet.

## Q23. Legacy-Parity Hatch Pipeline, Multi-RGB Compact Card 3 & Interactive `S2M` Mapper
- **Status:** answered (2026-12-26)
- **Decision:**
  1. **CTB ACI-First Layer Color (`LAYER_COLOR_MODE = ACI | RGB`, default `ACI`):** Material layers always use clean ACI colors for studio CTB plotting by default (never clobbered by raw STEP RGB), while RGBs act strictly as match keys.
  2. **Compact 8-Column Card 3 with Comma-Separated Multi-RGBs:** `LAYER_NAME | ACI | RGB | HATCH | H_SCALE | H_ANGLE | TRANSP | ACTION`, allowing multiple comma-separated RGB triplets (`88,54,32, 124,74,40`) mapped to a single target layer (each RGB rendered in its own dark-canvas readable TrueColor swatch in MText; parser also accepts `;` and `|` and legacy 9-col DWGs). Layer `Ltype`/`Lwt`/`Plot`/`Lock`/`Desc` inherit cleanly from `Config/SCA2D_UserMaterials.lsp`, `Database/Db_Layers.lsp`, `Database/Db_RealisticLayers.lsp`, and `SCA2D_CARD3_PROPS` XRecord.
  3. **Exact Legacy `A2S->A2B` Hatch Defaults & Pure-ActiveX Engine:** `HATCH_SCALE_MULT = 0.2`, `HATCH_TRANSP = 50`, `HATCH_COLOR = 8`, `ENTITY_PROPS = BYBLOCK`, `AUTO_ALIGN_ANSI31 = ON`, `NONE -> SOLID` on section cuts, zero `entmod` on `AcDbHatch`, full 8-level color resolution, pre-validated `.pat` (`Database/patterns/MARBLE2.pat`, `ENDGRAIN.pat`), and `SC2D-H2L` (`S2H2L`) parity.
  4. **Decoupled Zero-`SOLPROF` Phase D2:** Card 3 is decoupled from `scbuild:view-fingerprint` so material/hatch edits in Card 3 or `S2M` re-layer & re-hatch all live views in-place (`<0.5s`) without re-running `SOLPROF`.
  5. **Interactive Custom Material Mapper (`SC2D-MAT` / `S2M`) + Persistent User Library (`Config/SCA2D_UserMaterials.lsp`):** Accessible both inside `S2S`/`S2D` and standalone anytime via `S2M`, featuring per-row `Keep Name` toggle, studio preset + existing drawing layer picker, lossless CIE Lab RGB tolerance slider (`0..60`), manual drawing object/RGB/layer/ACI picking (`nentsel`), `Merge Into...` & `Split RGBs`, `Auto-Fill 3D+2D`, Clipboard/Notepad import-export, and live **"Apply to Card 3 & Update 2D Now"**.
- **Consequence:** `S2S -> S2B` achieves 100% parity with legacy `A2S -> A2B` + `13_RGBToLayer` while surpassing it with persistent custom user material rules, multi-RGB single-layer MText mapping, and live interactive picking/clustering.
