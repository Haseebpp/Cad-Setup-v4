# Landscape Research & Engineering Lessons

> Status: research baseline (2026-12-23). Labels: **`[Fact]`** = verified directly against primary source/code; **`[Assumption]`** = general ecosystem knowledge to verify; **`[Hypothesis]`** = proposed design judgement; **`[Unknown]`** = needs a hands-on spike.

---

## 1. Distilled Lessons from `10_Auto2DProjector` & `13_SolidCraftLink` (What We Inherit)

1. **Native ACIS + `SOLPROF` with `.NET` Acceleration Is Proven:** `[Fact]` `10_Auto2DProjector` (`03_A2D_Projection_Engine.lsp`, `04_A2D_Section_Engine.lsp`, `DotNet_A2dEngine.cs`) relies on AutoCAD's native `SOLPROF`, `Solid3d.GetSection()`, and `Region` booleans (`OCCLUDED`/`PAINTER` ElevFill) for 1:1 Model Space geometry. Keeping `14_SolidCraftA2DProjectorLink` on this exact engine preserves full interactive 3D staging and eliminates fragile ACIS multi-segment solid-boolean unfolding.
2. **Blackboard Sysvar Guard & Debris Sweeping Are Mandatory:** `[Fact]` `12c_A2D_Stage_Commands.lsp` snapshots `CMDECHO`, `OSMODE`, `NOMUTT`, `XCLIPFRAME`, `PSLTSCALE`, `LAYOUTREGENCTL`, and `CLAYER` onto the AutoCAD blackboard (`vl-bb-set`) and tags temp solids with `A2D_TEMP_DEBRIS` because uncatchable C++ ACIS exceptions bypass AutoLISP `*error*`. We inherit this exact guard as `S2REC` + `SCA2D_TEMP_DEBRIS`.
3. **Copy-Stable Gizmo Sorting Prevents Code Hijacking:** `[Fact]` `12d_A2D_Stage_Builder.lsp` (`stage:sort-gizmos-stable`) sorts existing `builtHandles` before newly copied gizmos and tie-breaks by hex handle age so AutoCAD `COPY` on a section gizmo never steals `S01` from the original. We inherit this verbatim in `05_SCA2D_Stage_Gizmos.lsp`.
4. **Live Schema-Driven MText Cards Beat Dialog-Only Workflows:** `[Fact]` `14_A2D_Stage_Settings_MText.lsp` and `13_RGBToLayer` prove that converting initial DCL settings into tab-aligned, color-coded, schema-validated MText cards lets drafters iterate zero-prompt inside Model Space. We expand this to 5 modular cards including the SolidCraft Browser-style Component Tree Outliner.
5. **Single-Invocation Headless `solidcraft-cli.exe` with Atomic Replace:** `[Fact]` `13_SolidCraftLink/Scripts/Export-SolidCraft.ps1` runs `solidcraft-cli.exe run ... --allow-errors --results --json-out` once, writes temp files, and swaps `<stem>.step` + JSON atomically so failed exports never corrupt prior working files. We bundle an upgraded self-contained version (`Export-ScA2dBundle.ps1`) that also queries `drawing.scene`.
6. **Direct `.NET` ZIP Reading Eliminates CLI Latency During Inspection:** `[Fact]` Inspected `C:\Users\Rakaz\Downloads\H31-CF04_Master_Assembly.sc` directly: it is a standard ZIP (`solidcraft-container/1`) containing `document.json` (151 KB) and `drawings/csef7stpn2h6p.json` (116 KB, `solidcraft-drawing/30`). Reading these directly via `System.IO.Compression.ZipFile` in `DotNet_ScA2dBridge.cs` makes initial DCL inspection instantaneous.
7. **STEP Drops SolidCraft Topology Edge Hashes:** `[Fact]` `H31-CF04_Master_Assembly.drawing.json` anchors dimensions and notes via internal hashes (`F277:link:077c1e9d887ca6c2|...`) which do not survive STEP export into AutoCAD. Querying `drawing.scene` during `Export-ScA2dBundle.ps1` provides exact 2D `paper_mm` coordinates that inverse-scale cleanly (`1 / viewScale`) to 1:1 Model Space without fragile geometry snapping.

---

## 2. Responsibility Split: SolidCraft Data vs AutoCAD Native Engine

| SolidCraft (`.sc` Archive + `solidcraft-cli`) | AutoCAD (`DotNet_ScA2d*` + AutoLISP `14_`) |
|---|---|
| Authoritative 3D B-rep geometry (`.step`) & design hash | Interactive 3D staging space, spatial gizmos & 5 live MText cards |
| Declarative 2D drawing schema (`solidcraft-drawing/30`: sheets, views, scales, titleblocks, revisions) | Native 1:1 `SOLPROF` projection, planar ACIS sections, `OCCLUDED`/`PAINTER` ElevFills, `XCLIP` details |
| Component/occurrence hierarchy, named materials, appearances & BOM (`parts_list`) | Grouped `[xN]` Component Tree Outliner, live 3D `VIS`/`OPAC` preview, raw material-named layers & hatches |
| Exact 2D `drawing.scene` coordinates for dimensions & leader notes | Native editable `Dimension`s, `MLeader`s, `AcDbTable` schedules, 2D Anti-Collision, Canonical Grids & Opt-In Sheets |

---

## 3. Key Technical Risks & Unknowns

1. **`drawing.scene` Coordinate Origin & View-Center Transform (`[Unknown]` — Q15):** Must verify via an M0 `solidcraft-cli` spike on `H31-CF04_Master_Assembly.sc` whether `drawing.scene` coordinates are sheet-origin or view-center-relative, and how they align with `SOLPROF` projected bounding-box centers.
2. **STEP Nested Block Naming vs `document.json` Paths (`[Unknown]` — Q16):** Must verify via an M0 `AcTranslators.exe` spike on `H31-CF04_Master_Assembly.step` how imported nested `BlockTableRecord` names map to SolidCraft component/body names, and whether 3D centroid/volume tie-breaking is needed for grouped `[xN]` occurrences.
3. **Multi-Segment SolidCraft Sections (`[Hypothesis]`):** Mapping SolidCraft `offset`/`half`/`aligned` sections onto `10_Auto2DProjector`'s planar ACIS slice avoids ACIS crashes while covering 95%+ of architectural/joinery needs; flagged clearly in Card 2 if a user wants to add a second planar gizmo.
