<#
.SYNOPSIS
    Headless AutoCAD (accoreconsole.exe) smoke and integration test runner for Cad-Setup-v4.

.DESCRIPTION
    Launches AutoCAD's headless Core Console on a blank in-memory drawing, loads
    Autorun.lsp (skipping GUI-only .NET assemblies that require full acad.exe),
    and executes real AutoLISP tests verifying:
      1. Zero LISP load errors across Core, Helpers, Database, Commands, UI
      2. Shared Helpers (Help_Strings, Help_Geometry)
      3. APPLY-SYSVARS runs cleanly
      4. LOAD-LAYERS populates standard production layers from Database\Db_Layers.lsp
      5. ANY2PL converts a CIRCLE entity into a closed LWPOLYLINE cleanly
      6. A2D-RELOAD reloads Auto2DProjector modules & CSV configs with 0 errors

.PARAMETER AcadDir
    Optional explicit AutoCAD installation folder containing accoreconsole.exe.

.EXAMPLE
    powershell -ExecutionPolicy Bypass -File .\tests\Run-AcCoreTests.ps1
#>
[CmdletBinding()]
param(
    [string]$AcadDir
)

$ErrorActionPreference = 'Stop'
$repoRoot = Split-Path -Parent $PSScriptRoot

function Resolve-AcCoreConsole([string]$explicitDir) {
    $candidates = @()
    if (-not [string]::IsNullOrWhiteSpace($explicitDir)) { $candidates += $explicitDir }
    if (-not [string]::IsNullOrWhiteSpace($env:CADSETUP_ACAD_DIR)) { $candidates += $env:CADSETUP_ACAD_DIR }
    $autodeskRoot = Join-Path $env:ProgramFiles 'Autodesk'
    if (Test-Path $autodeskRoot) {
        Get-ChildItem $autodeskRoot -Directory -Filter 'AutoCAD 20*' -ErrorAction SilentlyContinue |
            Sort-Object Name -Descending |
            ForEach-Object { $candidates += $_.FullName }
    }
    foreach ($dir in $candidates) {
        $exe = Join-Path $dir 'accoreconsole.exe'
        if (Test-Path $exe) { return $exe }
    }
    return $null
}

$acCore = Resolve-AcCoreConsole $AcadDir
if (-not $acCore) {
    Write-Host "[SKIP] accoreconsole.exe not found on this machine." -ForegroundColor Yellow
    exit 0
}

Write-Host "=== Cad-Setup-v4 Headless AutoCAD Tests (accoreconsole) ===" -ForegroundColor Cyan
Write-Host "Console : $acCore"

$tmpDir  = Join-Path $env:TEMP ("CadSetupAcCore_" + [guid]::NewGuid().ToString('N').Substring(0, 8))
New-Item -ItemType Directory -Path $tmpDir -Force | Out-Null
$scrPath = Join-Path $tmpDir 'run_tests.scr'
$lspPath = Join-Path $tmpDir 'test_harness.lsp'

$repoForward = $repoRoot.Replace('\', '/')
$lspForward  = $lspPath.Replace('\', '/')

# Write headless LISP test harness
$harnessCode = @"
(setq *CadSetup-Test-Fails* 0)

(defun test:assert (label condVal)
  (if condVal
    (princ (strcat "\n[TEST PASS] " label))
    (progn
      (setq *CadSetup-Test-Fails* (1+ *CadSetup-Test-Fails*))
      (princ (strcat "\n[TEST FAIL] " label))
    )
  )
)

;; Trust repo paths inside headless session and skip GUI-only .NET assemblies
(setvar "SECURELOAD" 0)
(setvar "CMDECHO" 0)
(setq *CadSetup-Skip-DotNet* T)

;; 1. Load Autorun.lsp and re-run LOAD-COMMAND-SUITES to inspect counts directly
(load "$repoForward/Autorun.lsp")
(setq loadRes (LOAD-COMMAND-SUITES))
(test:assert "LOAD-COMMAND-SUITES returned valid counts (>50 files)" (and (listp loadRes) (> (car loadRes) 50)))
(test:assert "LOAD-COMMAND-SUITES had 0 LISP errors" (= (cadr loadRes) 0))

;; 2. Shared Helpers sanity
(test:assert "Help_Strings CadSetup:JoinStrings works"
  (= (CadSetup:JoinStrings "," '("A" "B" "C")) "A,B,C"))
(test:assert "Help_Geometry CadSetup:VecCross works"
  (equal (CadSetup:VecCross '(1.0 0.0 0.0) '(0.0 1.0 0.0)) '(0.0 0.0 1.0)))

;; 3. APPLY-SYSVARS test
(setq svRes (vl-catch-all-apply 'c:APPLY-SYSVARS nil))
(test:assert "APPLY-SYSVARS completed without error" (not (vl-catch-all-error-p svRes)))

;; 4. Layer database & default current layers test (non-interactive core of LOAD-LAYERS + LOAD-DEFAULT-CURRENT-LAYERS)
(setq llCount (vl-catch-all-apply 'CadSetup:LoadAllLayers nil))
(test:assert "CadSetup:LoadAllLayers created/synced >= 46 production layers"
  (and (not (vl-catch-all-error-p llCount)) (numberp llCount) (>= llCount 46)))
(setq dclRes (vl-catch-all-apply 'c:LOAD-DEFAULT-CURRENT-LAYERS nil))
(test:assert "LOAD-DEFAULT-CURRENT-LAYERS completed without error" (not (vl-catch-all-error-p dclRes)))
(test:assert "Standard layer R-ANNO-VISB created" (not (null (tblsearch "LAYER" "R-ANNO-VISB"))))
(test:assert "Standard layer R-MAT-WALL created" (not (null (tblsearch "LAYER" "R-MAT-WALL"))))
(test:assert "Standard layer 01-HELP-LINE created" (not (null (tblsearch "LAYER" "01-HELP-LINE"))))

;; 5. ANY2PL test: create a CIRCLE via entmake, convert via _A2P-ConvertCircle -> LWPOLYLINE
(entmake '((0 . "CIRCLE") (8 . "0") (10 100.0 100.0 0.0) (40 . 25.0)))
(setq cirEnt (entlast))
(setq convRes (vl-catch-all-apply '_A2P-ConvertCircle (list cirEnt nil "SOURCE")))
(test:assert "ANY2PL _A2P-ConvertCircle succeeded"
  (and (not (vl-catch-all-error-p convRes)) (not (null convRes))))
(test:assert "Converted entity is LWPOLYLINE"
  (= (cdr (assoc 0 (entget convRes))) "LWPOLYLINE"))

;; 6. A2D-RELOAD test (recursive Auto2DProjector reload including 12_Stage & 13_RGBToLayer + CSVs)
(setq a2dRes (vl-catch-all-apply 'a2d:load-dir-recursive (list (a2d:root-dir))))
(test:assert "Auto2DProjector recursive load returned 0 errors"
  (and (not (vl-catch-all-error-p a2dRes)) (> (car a2dRes) 20) (= (cadr a2dRes) 0)))
(test:assert "Auto2DProjector CSV config loaded paper-id"
  (and (fboundp 'a2d:cfg) (stringp (a2d:cfg 'paper-id))))

(princ (strcat "\n[TEST SUMMARY] FAILURES=" (itoa *CadSetup-Test-Fails*) "\n"))
(princ)
"@

# accoreconsole exits automatically after the script completes (no _QUIT prompt needed)
$scrCode = "(load `"$lspForward`")`r`n"

$utf8NoBom = New-Object System.Text.UTF8Encoding($false)
[System.IO.File]::WriteAllText($lspPath, $harnessCode, $utf8NoBom)
[System.IO.File]::WriteAllText($scrPath, $scrCode, $utf8NoBom)

Push-Location $repoRoot
try {
    $psi = New-Object System.Diagnostics.ProcessStartInfo
    $psi.FileName = $acCore
    $psi.Arguments = "/s `"$scrPath`" /l en-US"
    $psi.WorkingDirectory = $repoRoot
    $psi.UseShellExecute = $false
    $psi.RedirectStandardOutput = $true
    $psi.RedirectStandardError = $true
    $psi.CreateNoWindow = $true

    $proc = New-Object System.Diagnostics.Process
    $proc.StartInfo = $psi
    $null = $proc.Start()

    $stdoutTask = $proc.StandardOutput.ReadToEndAsync()
    $stderrTask = $proc.StandardError.ReadToEndAsync()

    $finished = $proc.WaitForExit(60000)
    if (-not $finished) {
        try { $proc.Kill() } catch {}
    }

    $cleanOut = ($stdoutTask.Result -replace "`0", "")
    $cleanErr = ($stderrTask.Result -replace "`0", "")
    $lines = $cleanOut -split "`r?`n"

    if (-not $finished) {
        Write-Host "[FAIL] accoreconsole.exe timed out after 60s. Last output:" -ForegroundColor Red
        $lines | Where-Object { $_.Trim() -ne '' } | Select-Object -Last 40 | ForEach-Object { Write-Host "  $_" }
        exit 1
    }

    $passCount = 0
    $failCount = 0
    foreach ($ln in $lines) {
        if ($ln -match '\[TEST PASS\]') {
            $passCount++
            Write-Host "  $($ln.Trim())" -ForegroundColor Green
        } elseif ($ln -match '\[TEST FAIL\]|\[CadSetup ERR\]|\[A2D ERR\]') {
            $failCount++
            Write-Host "  $($ln.Trim())" -ForegroundColor Red
        }
    }

    $sawSummary = ($cleanOut -match '\[TEST SUMMARY\] FAILURES=0')
    if (-not $sawSummary -or $failCount -gt 0 -or $passCount -eq 0) {
        Write-Host "`n[FAIL] Headless AutoCAD test suite failed (Pass=$passCount, Fail=$failCount, SummaryOK=$sawSummary)." -ForegroundColor Red
        Write-Host "Last accoreconsole output:" -ForegroundColor Yellow
        $lines | Where-Object { $_.Trim() -ne '' } | Select-Object -Last 60 | ForEach-Object { Write-Host "  $_" }
        exit 1
    }

    Write-Host "`n[PASS] All $passCount headless AutoCAD integration test(s) passed." -ForegroundColor Green
    exit 0
} finally {
    Pop-Location
    if (Test-Path $tmpDir) { Remove-Item $tmpDir -Recurse -Force -ErrorAction SilentlyContinue }
}
