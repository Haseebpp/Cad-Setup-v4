# Building and Running

## Prerequisites

- **AutoCAD 2027 (Windows):** Required for `.NET 10` (`net10.0-windows`) full suite execution (`[Fact]` verified in `Autorun.lsp`).
- **.NET 10 SDK:** Required for on-demand single-file compilation of `DotNet/DotNet_ScA2dBridge.cs` and `DotNet/DotNet_ScA2dEngine.cs` — verify with `dotnet --version`.
- **SolidCraft CLI (`solidcraft-cli.exe`):** Required for `.sc` → `.step` + `.sca2d.json` + `drawing.scene` headless export (auto-detected in `Program Files\SolidCraft\`, `PATH`, or via `*CadSetup-SolidCraft-Cli*`).
- **Windows PowerShell 5.1:** Standard Windows shell used by `setup/*.ps1` and `Scripts/Export-ScA2dBundle.ps1`.

---

## Build, Run & Test

From the `Cad-Setup-v4` repository root (`d:\HASEEB\Cad-Setup-v4`):

```powershell
# 1. Regenerate command index after adding/renaming any LISP command or .NET export
powershell -ExecutionPolicy Bypass -File .\setup\Generate-CommandIndex.ps1

# 2. Fast LISP-only static verification (syntax, duplicate commands, aliases, nested defuns)
powershell -ExecutionPolicy Bypass -File .\setup\Verify-CadSetup.ps1 -SkipDotNet

# 3. Full static + .NET 10 single-file build verification
powershell -ExecutionPolicy Bypass -File .\setup\Verify-CadSetup.ps1

# 4. Full verification including headless AutoCAD accoreconsole.exe tests
powershell -ExecutionPolicy Bypass -File .\setup\Verify-CadSetup.ps1 -RunAcCore

# 5. Standalone SolidCraft bundle export smoke test (available from M0 onward)
powershell -NoProfile -ExecutionPolicy Bypass -File .\Commands\14_SolidCraftA2DProjectorLink\Scripts\Export-ScA2dBundle.ps1 -InputFile "C:\Users\Rakaz\Downloads\H31-CF04_Master_Assembly.sc"
```

### Hot-Reloading Inside AutoCAD
- `RCS` — Reload all `Cad-Setup-v4` LISP layers and auto-compile modified `DotNet/DotNet_*.cs` modules.
- `DNB` (`DOTNET-BUILD`) — Compile & `NETLOAD` changed `.NET 10` modules only.
- `S2RELOAD` (`SC2D-RELOAD`) — Hot-reload only `Commands/14_SolidCraftA2DProjectorLink/` modules, schemas, and configs without reloading the full suite (available from M0 onward).
