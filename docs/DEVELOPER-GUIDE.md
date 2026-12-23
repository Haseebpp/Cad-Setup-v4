# Cad-Setup-v4: Developer & Contributor Guide

A practical handbook for extending, debugging, and verifying `Cad-Setup-v4`.

---

## 1. Quick Start & Hot Reloading

You do not need to restart AutoCAD while editing `.lsp` or `.cs` files:

1. Edit any file under `Core/`, `Helpers/`, `Database/`, `Commands/`, `UI/`, or `DotNet/`.
2. In AutoCAD, run:
   - `RCS` (or `RELOAD-COMMAND-SUITES`) to reload all 6 layers (and auto-rebuild any modified `DotNet_*.cs`).
   - `A2D-RELOAD` to reload only `Commands/10_Auto2DProjector/` modules and CSV configs.
   - `DNB` (`DOTNET-BUILD`) or `DOTNET-REBUILD` to compile and `NETLOAD` `.NET` modules; `DOTNET-STATUS` to inspect build/load state.
   - `CAD-SETUP-DEBUG` (`CS-DEBUG`) to toggle verbose startup/load logging.

Before committing, run the repository verifier from PowerShell:

```powershell
powershell -ExecutionPolicy Bypass -File .\setup\Verify-CadSetup.ps1
```

---

## 2. Naming Conventions & Code Style

| Element | Convention | Example | Notes |
| :--- | :--- | :--- | :--- |
| **AutoCAD Commands** | `c:UPPERCASE` | `c:BIP`, `c:A2D-STAGE` | Global command registration |
| **Shared Helpers** | `CadSetup:VerbNoun` | `CadSetup:JoinStrings`, `CadSetup:EnsureLayerFromDb` | Namespaced PascalCase |
| **Database Globals** | `*CadSetup-Noun-Data*` | `*CadSetup-Layers-Data*`, `*CadSetup-SysVars-Data*` | Pure data lists only |
| **A2D Internals** | `a2d:*`, `stage:*`, `_R2L:*` | `a2d:cfg`, `stage:run-build` | Scoped to `10_Auto2DProjector` |
| **Command Aliases** | 1–3 chars (1-line `defun`) | `c:V`, `c:RL`, `c:SVC` | Consolidated in [`Commands/99_Aliases.lsp`](../Commands/99_Aliases.lsp) |

### AutoLISP Hygiene Rules
- **Localize every variable AND every nested `defun`:** Because AutoLISP is dynamically scoped, any `(defun helper ...)` defined inside another `defun` **must** be listed in the parent's `/ locals` list (except `*error*`). `Verify-CadSetup.ps1` enforces this automatically.
- **No business logic in `99_Aliases.lsp`:** Keep `99_Aliases.lsp` strictly for 1-line aliases and native command overrides; multi-step macros belong in [`Commands/12_Editor-Macros.lsp`](../Commands/12_Editor-Macros.lsp) or domain modules.
- **No side effects in `Database/`:** Keep `Database/*.lsp` pure data + read-only getters.

---

## 3. Adding a New AutoLISP Command

1. Copy [`templates/Command_Template.lsp`](../templates/Command_Template.lsp) into `Commands/` using the next sequential prefix (or inside an existing domain subfolder).
2. Choose **Pattern A (Batch/Data)** or **Pattern B (Interactive Pause Loop)**:
   - Both patterns localize `*error*`, save/restore `cmdecho` (and `clayer`/`osmode` if changed), and wrap mutations in `CadSetup:UndoStart` / `CadSetup:UndoEnd` with `CadSetup:UndoReset` inside `*error*`.
   - **Exception:** Never wrap `-REFEDIT` (`refedit`/`refclose`) or `-PURGE` commands in `UndoStart`/`UndoEnd`.
3. Add short ergonomic aliases in [`Commands/99_Aliases.lsp`](../Commands/99_Aliases.lsp).
4. Run `RCS` in AutoCAD and `.\setup\Verify-CadSetup.ps1 -SkipDotNet` in PowerShell.

---

## 4. Adding a New `.NET 10` C# Plugin

1. Copy [`templates/DotNet_Template.cs`](../templates/DotNet_Template.cs) to `DotNet/DotNet_<YourModule>.cs`.
2. **Keep the `#:property` directives at the very top of the file:**
   ```csharp
   #:property TargetFramework=net10.0-windows
   #:property OutputType=Library
   #:property PublishAot=false
   ```
   [`DotNet/Directory.Build.props`](../DotNet/Directory.Build.props) automatically supplies `accoremgd.dll`, `acdbmgd.dll`, `acmgd.dll`, and `acdbmgdbrep.dll` (detecting AutoCAD 2028..2025 or using `CADSETUP_ACAD_DIR`).
3. Expose either `[CommandMethod("CADSETUP", "CMD-NAME", CommandFlags.Modal)]` or `[LispFunction("CadSetup:MyFunc")]`.
4. Run `DNB` (`DOTNET-BUILD`) in AutoCAD to compile and `NETLOAD` the new timestamped DLL without restarting AutoCAD.

---

## 5. Adding or Editing DCL Dialogs

1. Place static `.dcl` files in `UI/` and controllers in `UI/<NAME>-CTRL.lsp`.
2. Resolve the DCL path via `(CadSetup:ResolveUiPath "MY-DIALOG.dcl")` (never hardcode drive letters or `d:\...` paths).
3. Unload dialogs cleanly in both normal exit and `*error*` handlers (`unload_dialog`).

---

## 6. Runtime Configuration

Runtime defaults (`*CadSetup-DotNet-TFM*`, `*CadSetup-DotNet-AutoBuild*`, `*CadSetup-Ignore-Dirs*`, `*CadSetup-Debug*`, `*CadSetup-SolidCraft-Cli*`) are defined directly in [`Autorun.lsp`](../Autorun.lsp) using `(if (not (boundp ...)))`, so any global can be overridden before `Autorun.lsp` loads or toggled at runtime (e.g., `CAD-SETUP-DEBUG`).
