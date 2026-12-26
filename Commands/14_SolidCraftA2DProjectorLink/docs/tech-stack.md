# Tech Stack

> Status: baseline selection (2026-12-23).

---

## 1. Core Stack

| Purpose | Tool / Library | Notes |
|---|---|---|
| AutoCAD Runtime | AutoCAD 2027 (`.NET 10`, `net10.0-windows`) | `[Fact]` Verified from `Autorun.lsp` (`*CadSetup-DotNet-TFM* = "net10.0-windows"`). |
| Native CAD Bridge & ACIS Engine | C# `.NET 10` single-file builds (`DotNet/DotNet_ScA2dBridge.cs`, `DotNet/DotNet_ScA2dEngine.cs`) | `[Fact]` Auto-built on demand by `Autorun.lsp` via `dotnet build` using `DotNet/Directory.Build.props` (no `.csproj`). Uses `System.IO.Compression.ZipFile`, `System.Text.Json`, `System.Windows.Forms`, and AutoCAD Managed API (`AcMgd`, `AcDbMgd`, `AcCoreMgd`). |
| Orchestration, Schemas, Math & Staging | AutoLISP / Visual LISP (`*.lsp`) | `[Fact]` Loaded automatically in unified alphabetical order by `Autorun.lsp`; `Config/`, `Schemas/`, `UI/`, `Logs/` are ignored during recursive load and loaded on demand by `00_SCA2D_Config.lsp`. |
| Interactive Setup UI | Static DCL (`UI/SolidCraftA2D.dcl`) + 5 Live Model Space `MText` Cards | `[Fact]` Proven pattern in `Commands/10_Auto2DProjector/` (`UI/Auto2DProjector.dcl` + `14_A2D_Stage_Settings_MText.lsp` + `13_RGBToLayer`). |
| Headless SolidCraft Exporter | PowerShell 5.1 (`Scripts/Export-ScA2dBundle.ps1`) + `solidcraft-cli.exe` | `[Fact]` Windows PowerShell 5.1 standard in `Cad-Setup-v4`; drives `solidcraft-cli.exe run` with `--allow-errors --results --json-out` in a single headless invocation. |
| STEP Translation | AutoCAD `AcTranslators.exe` | `[Fact]` Native AutoCAD STEP-to-DWG translation invoked from `.NET` (proven in `DotNet_StepLink.cs`). |
| Hatch & Material Defaults | `Database/Db_RealisticLayers.lsp` + `Database/patterns/` (`MARBLE2.pat`, `ENDGRAIN.pat`) | `[Fact]` Shared read-only repo database in `Cad-Setup-v4` Level 2 (Database layer). |
| Automated Verification | `setup/Verify-CadSetup.ps1` + `setup/Generate-CommandIndex.ps1` + `accoreconsole.exe` | `[Fact]` Verified in `setup/Verify-CadSetup.ps1` (8-stage static, build, and headless AutoCAD verifier). |

### Safety Lints & Quality Gates
- **Balanced LISP Syntax & Zero Global Leaks:** Verified by `Verify-CadSetup.ps1` Checks 1 and 4 (every nested `defun` must be localized in the outer function's `/ locals` list except `*error*`).
- **Command & Alias Integrity:** Verified by `Verify-CadSetup.ps1` Checks 2, 3, and 6 (zero duplicate `c:*` commands, all `Commands/99_Aliases.lsp` targets resolve, `docs/COMMANDS.md` matches `Generate-CommandIndex.ps1`).
- **`.NET 10` Build Smoke Test:** Verified by `Verify-CadSetup.ps1` Check 7 (`dotnet build` compiles every `DotNet/DotNet_*.cs` cleanly with zero errors).
- **Headless AutoCAD Integration Tests:** Verified by `Verify-CadSetup.ps1 -RunAcCore` Check 8 (`tests/Run-AcCoreTests.ps1`).
