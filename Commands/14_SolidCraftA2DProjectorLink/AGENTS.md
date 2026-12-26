# 14_SolidCraftA2DProjectorLink: instructions for agents

14_SolidCraftA2DProjectorLink: a 100% self-contained SolidCraft ↔ AutoCAD 2D drafting automation suite translating `solidcraft-drawing/30` + `document.json` + `drawing.scene` into an interactive 3D staging interface (2-way DCL ↔ 5 live editable MText cards including a SolidCraft Browser-style Component Tree Outliner) and native AutoCAD 1:1 Canonical Model Space projection (`SOLPROF` + `.NET 10` ACIS engine).
**Current phase: Production Hardened (M0–M6 Complete — All 8 `Verify-CadSetup.ps1 -RunAcCore` Gates & 40 Headless AutoCAD Tests Passing).** Follow [docs/roadmap.md](docs/roadmap.md) and [docs/diagnostics-and-hardening.md](docs/diagnostics-and-hardening.md), keeping all tests and `Verify-CadSetup.ps1` gates green.

## Working discipline
- Challenge assumptions; ask one focused question at a time when a consequential decision is needed.
- Label significant claims in research/design docs as `[Fact]`, `[Assumption]`, `[Hypothesis]`, or `[Unknown]`. Never claim work or tests ran unless they actually did.
- Record settled and open decisions in [docs/open-questions.md](docs/open-questions.md).
- Build in small, independently verifiable vertical slices. Prefer deterministic code/scripts over AI whenever deterministic code solves the problem cleanly.
- Never add `Co-Authored-By:` AI attribution trailers to git commits.

## Hard rules
- **100% Self-Contained Boundary:** Zero runtime dependency on `Commands/10_Auto2DProjector/` or `Commands/13_SolidCraftLink/`. All schemas, configs, CLI scripts, UI DCLs, and `.NET 10` modules (`DotNet_ScA2dBridge.cs`, `DotNet_ScA2dEngine.cs`) belong exclusively to this suite under the `sca2d:*` / `SCA2D_*` / `SC2D-*` namespaces.
- **Strict Adherence to `10_Auto2DProjector` Underlying Techniques:** All behind-the-scenes CAD methods — native `SOLPROF` + `.NET` curve colorization, planar ACIS `Solid3d.GetSection` slicing (`X`/`Y`/`Z`/`2-Point`), `OCCLUDED`/`PAINTER` 2D `Region` elevation fills, `BOX`/`CIRCLE` `XCLIP` details, copy/move/flip-stable 3D gizmos, incremental view fingerprinting, and blackboard sysvar + `SCA2D_TEMP_DEBRIS` crash recovery — must strictly follow `10_Auto2DProjector`'s proven patterns.
- **Exact `drawing.scene` Coordinates (No Geometry Snap):** SolidCraft dimension and leader note anchors are resolved strictly via inverse-scaled (`1 / viewScale`) `drawing.scene` coordinates relative to each view center; never attempt fuzzy snapping to `SOLPROF` vertices.
- **1:1 Canonical Model Space First:** Build always produces 1:1 native Model Space geometry, raw SolidCraft material-named layers, hatches, native `Dimension`s, `MLeader`s, and `AcDbTable` BOM/Revision schedules first. Paper Space viewport layouts remain opt-in (`CREATE_2D_SHEETS = nil` by default).
- **Zero Global Leaks & Command Safety:** Every nested `(defun ...)` in AutoLISP must be localized in the outer function's `/ locals` list (except `*error*`). Non-trivial commands must localize `*error*`, snapshot/restore sysvars via blackboard, and wrap database edits in `CadSetup:UndoStart`/`UndoEnd` (`UndoReset` in `*error*`).
- **`.NET 10` Single-File Headers:** `DotNet/DotNet_ScA2dBridge.cs` and `DotNet/DotNet_ScA2dEngine.cs` must retain `#:property TargetFramework=net10.0-windows`, `#:property OutputType=Library`, and `#:property PublishAot=false` at lines 1–3.
- **Repo Verification Gate:** After any LISP, DCL, C#, or alias change, regenerate `docs/COMMANDS.md` via `setup/Generate-CommandIndex.ps1` and pass `setup/Verify-CadSetup.ps1`.

## Doc router
| Area | Read first |
|---|---|
| Building, running & testing | [docs/building.md](docs/building.md) |
| Vision & scope | [docs/vision.md](docs/vision.md), [docs/prd.md](docs/prd.md) |
| Decisions & open questions | [docs/open-questions.md](docs/open-questions.md) |
| Architecture | [docs/architecture.md](docs/architecture.md) |
| Tech stack | [docs/tech-stack.md](docs/tech-stack.md) |
| Vertical-slice roadmap | [docs/roadmap.md](docs/roadmap.md) |
| Crash, speed & bug hardening record | [docs/diagnostics-and-hardening.md](docs/diagnostics-and-hardening.md) |
| Protocols & wire contracts | [docs/protocols.md](docs/protocols.md) |
| UI & MText card design system | [docs/design-system.md](docs/design-system.md) |
| Research & distilled lessons | [docs/research/landscape.md](docs/research/landscape.md) |

## Agent skills

### Issue tracker

Local markdown files in `.scratch/` (gitignored). See [docs/agents/issue-tracker.md](docs/agents/issue-tracker.md).

### Triage labels

Default five canonical roles (`needs-triage`, `needs-info`, `ready-for-agent`, `ready-for-human`, `wontfix`). See [docs/agents/triage-labels.md](docs/agents/triage-labels.md).

### Domain docs

Use the existing `docs/` router above and [docs/open-questions.md](docs/open-questions.md) as the decision log; do not create `GLOSSARY.md` or `docs/adr/`. See [docs/agents/domain.md](docs/agents/domain.md).
