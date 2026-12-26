<#
.SYNOPSIS
    Static & compilation health verifier for Cad-Setup-v4.

.DESCRIPTION
    Runs automated verification checks without modifying any repository files:
      1. AutoLISP syntax check (balanced parentheses, strings, block comments)
      2. Duplicate c:* AutoCAD command check
      3. Alias integrity check (all c:* calls in Commands\99_Aliases.lsp resolve)
      4. Nested defun localization check (no accidental global-leaking nested defuns)
      5. Resource integrity check (DCLs, Databases, .pat files)
      6. Command index drift check (docs\COMMANDS.md matches Generate-CommandIndex.ps1)
      7. .NET 10 single-file build smoke test for all DotNet\DotNet_*.cs modules
      8. (Optional, -RunAcCore) Headless AutoCAD accoreconsole.exe integration tests

.PARAMETER SkipDotNet
    Skip Check 7 (.NET build smoke test) for ultra-fast LISP-only verification.

.PARAMETER RunAcCore
    Also run Check 8 (tests\Run-AcCoreTests.ps1 using headless accoreconsole.exe).

.EXAMPLE
    powershell -ExecutionPolicy Bypass -File .\setup\Verify-CadSetup.ps1

.EXAMPLE
    powershell -ExecutionPolicy Bypass -File .\setup\Verify-CadSetup.ps1 -RunAcCore
#>
[CmdletBinding()]
param(
    [switch]$SkipDotNet,
    [switch]$RunAcCore
)

$ErrorActionPreference = 'Stop'
$repoRoot = Split-Path -Parent $PSScriptRoot
$failures = 0

function Fail([string]$msg) {
    $script:failures++
    Write-Host "  [FAIL] $msg" -ForegroundColor Red
}
function Pass([string]$msg) {
    Write-Host "  [PASS] $msg" -ForegroundColor Green
}

# Collect active LISP files (same exclusion rules as Autorun.lsp)
$lspFiles = Get-ChildItem -Path $repoRoot -Recurse -Filter '*.lsp' | Where-Object {
    $rel = $_.FullName.Substring($repoRoot.Length + 1)
    $rel -notmatch '^(Roaming|Temp|ErrorReports|templates|tests|docs)\\' -and
    $rel -notmatch '\\(_Archive|Config|Schemas|Logs|Patterns|UI|templates|tests|bin|obj)\\'
} | Sort-Object FullName

# ----------------------------------------------------------------------------
# CHECK 1: AutoLISP Syntax (Parens, Strings, ;| ... |; Block Comments)
# ----------------------------------------------------------------------------
Write-Host "`n[1/8] Checking AutoLISP syntax across $($lspFiles.Count) file(s)..." -ForegroundColor Cyan
$syntaxErrors = 0
foreach ($f in $lspFiles) {
    $rel = $f.FullName.Substring($repoRoot.Length + 1)
    $text = [System.IO.File]::ReadAllText($f.FullName)
    $depth = 0
    $inStr = $false
    $esc = $false
    $inLineCmt = $false
    $blkDepth = 0
    $line = 1
    $bad = $false
    $len = $text.Length
    for ($i = 0; $i -lt $len; $i++) {
        $ch = $text[$i]
        if ($ch -eq "`n") { $line++ }
        $next = if ($i + 1 -lt $len) { $text[$i + 1] } else { [char]0 }
        if ($inLineCmt) {
            if ($ch -eq "`n") { $inLineCmt = $false }
            continue
        }
        if ($blkDepth -gt 0) {
            if ($ch -eq '|' -and $next -eq ';') { $blkDepth--; $i++; continue }
            if ($ch -eq ';' -and $next -eq '|') { $blkDepth++; $i++; continue }
            continue
        }
        if ($inStr) {
            if ($esc) { $esc = $false; continue }
            if ($ch -eq '\') { $esc = $true; continue }
            if ($ch -eq '"') { $inStr = $false }
            continue
        }
        if ($ch -eq ';' -and $next -eq '|') { $blkDepth++; $i++; continue }
        if ($ch -eq ';') { $inLineCmt = $true; continue }
        if ($ch -eq '"') { $inStr = $true; continue }
        if ($ch -eq '(') { $depth++ }
        elseif ($ch -eq ')') {
            $depth--
            if ($depth -lt 0) {
                Fail "$rel`:$line has unmatched closing ')'"
                $syntaxErrors++
                $bad = $true
                break
            }
        }
    }
    if (-not $bad) {
        if ($inStr) { Fail "$rel has unclosed string literal"; $syntaxErrors++ }
        elseif ($blkDepth -ne 0) { Fail "$rel has unclosed ;|...|; block comment"; $syntaxErrors++ }
        elseif ($depth -ne 0) { Fail "$rel has unbalanced parentheses (remaining depth: $depth)"; $syntaxErrors++ }
    }
}
if ($syntaxErrors -eq 0) { Pass "All $($lspFiles.Count) LISP file(s) have balanced syntax." }

# ----------------------------------------------------------------------------
# CHECK 2: Duplicate c:* Commands
# ----------------------------------------------------------------------------
Write-Host "`n[2/8] Checking for duplicate c:* AutoCAD commands..." -ForegroundColor Cyan
$cmdMap = @{}
$dupCmdCount = 0
foreach ($f in $lspFiles) {
    $rel = $f.FullName.Substring($repoRoot.Length + 1)
    $lines = Get-Content $f.FullName
    for ($i = 0; $i -lt $lines.Count; $i++) {
        if ($lines[$i] -match '^\s*\(defun\s+c:([^\s\(\)]+)') {
            $cmd = $Matches[1].ToUpperInvariant()
            $loc = "$rel`:$($i + 1)"
            if ($cmdMap.ContainsKey($cmd)) {
                Fail "Duplicate command c:$cmd -> $($cmdMap[$cmd]) AND $loc"
                $dupCmdCount++
            } else {
                $cmdMap[$cmd] = $loc
            }
        }
    }
}
if ($dupCmdCount -eq 0) { Pass "$($cmdMap.Count) unique LISP c:* command(s) with 0 duplicates." }

# ----------------------------------------------------------------------------
# CHECK 3: Alias Integrity (Commands\99_Aliases.lsp)
# ----------------------------------------------------------------------------
Write-Host "`n[3/8] Checking alias targets in Commands\99_Aliases.lsp..." -ForegroundColor Cyan
$aliasFile = Join-Path $repoRoot 'Commands\99_Aliases.lsp'
$brokenAliases = 0
if (-not (Test-Path $aliasFile)) {
    Fail "Missing Commands\99_Aliases.lsp"
} else {
    $aliasLines = Get-Content $aliasFile
    for ($i = 0; $i -lt $aliasLines.Count; $i++) {
        $line = $aliasLines[$i]
        if ($line -match '^\s*;') { continue }
        $codeOnly = ($line -split ';')[0]
        $matches = [regex]::Matches($codeOnly, '\(c:([^\s\(\)]+)')
        foreach ($m in $matches) {
            $target = $m.Groups[1].Value.ToUpperInvariant()
            # Skip the defun declaration itself
            if ($codeOnly -match "^\s*\(defun\s+c:$([regex]::Escape($target))(\s|\()" -and $m.Index -lt 15) {
                continue
            }
            if (-not $cmdMap.ContainsKey($target)) {
                Fail "Commands\99_Aliases.lsp`:$($i + 1) calls undefined (c:$target)"
                $brokenAliases++
            }
        }
    }
    if ($brokenAliases -eq 0) { Pass "All alias targets in Commands\99_Aliases.lsp resolve cleanly." }
}

# ----------------------------------------------------------------------------
# CHECK 4: Nested Defun Localization (Zero Accidental Global Leaks)
# ----------------------------------------------------------------------------
Write-Host "`n[4/8] Checking nested defun localization..." -ForegroundColor Cyan
$leakCount = 0
foreach ($f in $lspFiles) {
    $rel = $f.FullName.Substring($repoRoot.Length + 1)
    $lines = Get-Content $f.FullName
    $curOuter = ''
    $outerLocals = @()
    for ($i = 0; $i -lt $lines.Count; $i++) {
        $ln = $lines[$i]
        if ($ln -match '^\(defun\s+([^\s\(\)]+)\s*\(') {
            $curOuter = $Matches[1]
            # Collect balanced parameter list starting at the '(' after defun name
            $sigText = ''
            $pDepth = 0
            $started = $false
            for ($j = $i; $j -lt $lines.Count; $j++) {
                $curLine = ($lines[$j] -split ';')[0]
                for ($k = 0; $k -lt $curLine.Length; $k++) {
                    $c = $curLine[$k]
                    if ($c -eq '(') {
                        $pDepth++
                        if ($pDepth -eq 2 -and -not $started) { $started = $true; continue }
                    } elseif ($c -eq ')') {
                        if ($started -and $pDepth -eq 2) { $started = $false; $j = $lines.Count; break }
                        $pDepth--
                    }
                    if ($started) { $sigText += $c }
                }
                $sigText += ' '
            }
            $outerLocals = @($sigText.ToUpperInvariant() -split '\s+' | Where-Object { $_ -and $_ -ne '/' })
        } elseif ($ln -match '^\s+\(defun\s+([^\s\(\)]+)') {
            $inner = $Matches[1]
            if ($inner -ne '*error*' -and ($outerLocals -notcontains $inner.ToUpperInvariant())) {
                Fail "$rel`:$($i + 1) nested '$inner' inside '$curOuter' is not localized"
                $leakCount++
            }
        }
    }
}
if ($leakCount -eq 0) { Pass "All nested defuns are properly localized." }

# ----------------------------------------------------------------------------
# CHECK 5: Resource Integrity (Patterns, Databases, DCL Dialogs)
# ----------------------------------------------------------------------------
Write-Host "`n[5/8] Checking required pattern, database, and UI resources..." -ForegroundColor Cyan
$requiredPaths = @(
    'Autorun.lsp',
    'Database\patterns\MARBLE2.pat',
    'Database\patterns\ENDGRAIN.pat',
    'Database\Db_Blocks.lsp',
    'Database\Db_Layers.lsp',
    'Database\Db_Presets.lsp',
    'Database\Db_RealisticLayers.lsp',
    'Database\Db_SysVars.lsp',
    'UI\BLOCK-PALETTE.dcl',
    'UI\CAD-SETTINGS.dcl',
    'UI\GRID-GENERATOR.dcl',
    'UI\UNIFIED-LAYER-SELECTOR.dcl',
    'Commands\10_Auto2DProjector\Config\A2D_Layers.lsp',
    'Commands\10_Auto2DProjector\Config\A2D_PaperSizes.lsp',
    'Commands\10_Auto2DProjector\Config\A2D_Settings.lsp',
    'Commands\10_Auto2DProjector\Config\A2D_Stage.lsp',
    'Commands\10_Auto2DProjector\Schemas\A2D_MasterCache_Schema.lsp',
    'Commands\10_Auto2DProjector\Schemas\A2D_R2L_Schema.lsp',
    'Commands\10_Auto2DProjector\Schemas\A2D_Settings_Schema.lsp',
    'Commands\10_Auto2DProjector\Schemas\A2D_StageCard_Schema.lsp',
    'Commands\10_Auto2DProjector\UI\Auto2DProjector.dcl',
    'Commands\14_SolidCraftA2DProjectorLink\Config\SCA2D_Baseline.lsp',
    'Commands\14_SolidCraftA2DProjectorLink\Config\SCA2D_Layers.lsp',
    'Commands\14_SolidCraftA2DProjectorLink\Config\SCA2D_PaperSizes.lsp',
    'Commands\14_SolidCraftA2DProjectorLink\Config\SCA2D_Settings.lsp',
    'Commands\14_SolidCraftA2DProjectorLink\Config\SCA2D_UserMaterials.lsp',
    'Commands\14_SolidCraftA2DProjectorLink\Config\sc_bundle_recipe.json',
    'Commands\14_SolidCraftA2DProjectorLink\Schemas\SCA2D_Cards_Schema.lsp',
    'Commands\14_SolidCraftA2DProjectorLink\Schemas\SCA2D_Drawing_Schema.lsp',
    'Commands\14_SolidCraftA2DProjectorLink\Schemas\SCA2D_MaterialHatch_Schema.lsp',
    'Commands\14_SolidCraftA2DProjectorLink\Schemas\SCA2D_TreeOutliner_Schema.lsp',
    'Commands\14_SolidCraftA2DProjectorLink\Scripts\Export-ScA2dBundle.ps1',
    'Commands\14_SolidCraftA2DProjectorLink\UI\SCA2D_MaterialMapper.dcl',
    'Commands\14_SolidCraftA2DProjectorLink\UI\SolidCraftA2D.dcl'
)
$missingRes = 0
foreach ($rp in $requiredPaths) {
    if (-not (Test-Path (Join-Path $repoRoot $rp))) {
        Fail "Missing required resource: $rp"
        $missingRes++
    }
}
# Also validate PowerShell AST syntax for Export-ScA2dBundle.ps1
$scExportPs1 = Join-Path $repoRoot 'Commands\14_SolidCraftA2DProjectorLink\Scripts\Export-ScA2dBundle.ps1'
if (Test-Path $scExportPs1) {
    $psParseErrs = $null
    [void][System.Management.Automation.Language.Parser]::ParseFile($scExportPs1, [ref]$null, [ref]$psParseErrs)
    if ($psParseErrs -and $psParseErrs.Count -gt 0) {
        Fail "Export-ScA2dBundle.ps1 has $($psParseErrs.Count) PowerShell syntax error(s): $($psParseErrs[0].Message)"
        $missingRes++
    }
}
if ($missingRes -eq 0) { Pass "All $($requiredPaths.Count) required resources & scripts are present and valid." }

# ----------------------------------------------------------------------------
# CHECK 6: Command Index Drift Check (docs\COMMANDS.md)
# ----------------------------------------------------------------------------
Write-Host "`n[6/8] Checking docs\COMMANDS.md freshness..." -ForegroundColor Cyan
$genScript = Join-Path $PSScriptRoot 'Generate-CommandIndex.ps1'
if (-not (Test-Path $genScript)) {
    Fail "Missing setup\Generate-CommandIndex.ps1"
} else {
    $genOut = & $genScript -Check 2>&1
    if ($LASTEXITCODE -ne 0) {
        Fail "docs\COMMANDS.md is out of date. Run .\setup\Generate-CommandIndex.ps1"
    } else {
        Pass "docs\COMMANDS.md matches active LISP & .NET commands."
    }
}

# ----------------------------------------------------------------------------
# CHECK 7: .NET 10 Single-File Build Smoke Test
# ----------------------------------------------------------------------------
Write-Host "`n[7/8] Checking .NET single-file plugin builds..." -ForegroundColor Cyan
if ($SkipDotNet) {
    Write-Host "  [SKIP] Skipped via -SkipDotNet." -ForegroundColor Yellow
} else {
    $dotnetCmd = Get-Command dotnet -ErrorAction SilentlyContinue
    if (-not $dotnetCmd) {
        Write-Host "  [SKIP] dotnet SDK not installed on this machine." -ForegroundColor Yellow
    } else {
        $dnDir = Join-Path $repoRoot 'DotNet'
        $csFiles = Get-ChildItem $dnDir -Filter 'DotNet_*.cs' | Sort-Object Name
        $tmpOut = Join-Path $env:TEMP ("CadSetupVerify_" + [guid]::NewGuid().ToString('N').Substring(0, 8))
        Push-Location $dnDir
        try {
            $dnFails = 0
            foreach ($cs in $csFiles) {
                $mod = $cs.BaseName
                $out = Join-Path $tmpOut $mod
                $buildOut = & dotnet build $cs.FullName --nologo -c Release -o $out `
                    -p:AssemblyName="${mod}_verify" -p:TargetFramework=net10.0-windows `
                    -p:OutputType=Library -p:PublishAot=false -p:UseAppHost=false 2>&1
                if ($LASTEXITCODE -ne 0) {
                    Fail "dotnet build failed for DotNet\$($cs.Name)"
                    $buildOut | Select-Object -First 15 | ForEach-Object { Write-Host "    $_" }
                    $dnFails++
                }
            }
            if ($dnFails -eq 0) { Pass "All $($csFiles.Count) .NET module(s) compiled cleanly." }
        } finally {
            Pop-Location
            if (Test-Path $tmpOut) { Remove-Item $tmpOut -Recurse -Force -ErrorAction SilentlyContinue }
        }
    }
}

# ----------------------------------------------------------------------------
# CHECK 8: Headless AutoCAD Integration Tests (Optional: -RunAcCore)
# ----------------------------------------------------------------------------
Write-Host "`n[8/8] Headless AutoCAD integration tests (accoreconsole.exe)..." -ForegroundColor Cyan
if (-not $RunAcCore) {
    Write-Host "  [SKIP] Pass -RunAcCore to run live accoreconsole.exe tests." -ForegroundColor Yellow
} else {
    $acTestScript = Join-Path $repoRoot 'tests\Run-AcCoreTests.ps1'
    if (-not (Test-Path $acTestScript)) {
        Fail "Missing tests\Run-AcCoreTests.ps1"
    } else {
        & $acTestScript
        if ($LASTEXITCODE -ne 0) {
            Fail "Headless AutoCAD integration tests failed."
        } else {
            Pass "Headless AutoCAD integration tests passed."
        }
    }
}

Write-Host ""
if ($failures -gt 0) {
    Write-Host "VERIFICATION FAILED: $failures issue(s) found." -ForegroundColor Red
    exit 1
} else {
    Write-Host "VERIFICATION PASSED: All checks clean." -ForegroundColor Green
    exit 0
}
