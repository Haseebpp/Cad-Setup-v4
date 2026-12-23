<#
.SYNOPSIS
    Configures AutoCAD Support Paths, Trusted Locations, and optional environment
    variables for Cad-Setup-v4 on the current Windows workstation.

.DESCRIPTION
    Idempotently appends this repository's root, UI\, and Database\patterns\
    folders to each installed AutoCAD user profile's Support File Search Path
    (ACAD), and adds the repo root and DotNet\bin\... to Trusted Locations
    (TRUSTEDPATHS) in HKCU.

    Does NOT modify Roaming/, Temp/, or HKLM (use Register-MButtonOrbit.ps1
    from an elevated prompt for HKLM MBUTTONORBIT registration).

.PARAMETER SetAcadDir
    Also sets the user-level CADSETUP_ACAD_DIR environment variable to the
    detected AutoCAD installation folder (or -AcadDir if supplied).

.PARAMETER AcadDir
    Optional explicit AutoCAD installation path (e.g., "C:\Program Files\Autodesk\AutoCAD 2027").

.PARAMETER DryRun
    Preview changes without modifying the registry or environment variables.

.EXAMPLE
    .\setup\Install-CadSetup.ps1 -DryRun

.EXAMPLE
    .\setup\Install-CadSetup.ps1 -SetAcadDir
#>
[CmdletBinding(SupportsShouldProcess = $true)]
param(
    [switch]$SetAcadDir,
    [string]$AcadDir,
    [switch]$DryRun
)

$ErrorActionPreference = 'Stop'

$repoRoot = Split-Path -Parent $PSScriptRoot
$uiDir    = Join-Path $repoRoot 'UI'
$patDir   = Join-Path $repoRoot 'Database\patterns'
$dnBin    = Join-Path $repoRoot 'DotNet\bin\...'
$autorun  = Join-Path $repoRoot 'Autorun.lsp'

function Merge-SemicolonPath {
    param([string]$Current, [string[]]$ToAdd)
    $parts = @()
    if (-not [string]::IsNullOrWhiteSpace($Current)) {
        $parts = @($Current -split ';' | Where-Object { -not [string]::IsNullOrWhiteSpace($_) })
    }
    $added = @()
    foreach ($item in $ToAdd) {
        $norm = $item.TrimEnd('\')
        $exists = $parts | Where-Object { $_.TrimEnd('\').ToUpperInvariant() -eq $norm.ToUpperInvariant() }
        if (-not $exists) {
            $parts += $item
            $added += $item
        }
    }
    return [PSCustomObject]@{
        Value = ($parts -join ';')
        Added = $added
    }
}

Write-Host "=== Cad-Setup-v4 Workstation Installer ===" -ForegroundColor Cyan
Write-Host "Repo Root : $repoRoot"

# 1. Detect installed AutoCAD directory
if ([string]::IsNullOrWhiteSpace($AcadDir)) {
    $autodeskRoot = Join-Path $env:ProgramFiles 'Autodesk'
    if (Test-Path $autodeskRoot) {
        $detected = Get-ChildItem $autodeskRoot -Directory -Filter 'AutoCAD 20*' -ErrorAction SilentlyContinue |
            Sort-Object Name -Descending |
            Where-Object { Test-Path (Join-Path $_.FullName 'accoremgd.dll') } |
            Select-Object -First 1
        if ($detected) { $AcadDir = $detected.FullName }
    }
}
Write-Host "AutoCAD   : $(if ($AcadDir) { $AcadDir } else { '<not detected automatically>' })"

# 2. Update HKCU AutoCAD profile General keys
$hkcuRoot = 'HKCU:\Software\Autodesk\AutoCAD'
$generalKeys = @()
if (Test-Path $hkcuRoot) {
    $generalKeys = Get-ChildItem $hkcuRoot -Recurse -ErrorAction SilentlyContinue |
        Where-Object { $_.PSPath -match '\\Profiles\\[^\\]+\\General$' }
}

if (-not $generalKeys) {
    Write-Warning "No HKCU AutoCAD profile General keys found under $hkcuRoot. Launch AutoCAD at least once, or add Support/Trusted paths manually via OPTIONS."
} else {
    foreach ($gKey in $generalKeys) {
        $props = Get-ItemProperty -Path $gKey.PSPath -ErrorAction SilentlyContinue
        $curAcad = if ($props.ACAD) { [string]$props.ACAD } else { '' }
        $curTrust = if ($props.TRUSTEDPATHS) { [string]$props.TRUSTEDPATHS } else { '' }

        $newAcad  = Merge-SemicolonPath -Current $curAcad  -ToAdd @($repoRoot, $uiDir, $patDir)
        $newTrust = Merge-SemicolonPath -Current $curTrust -ToAdd @($repoRoot, $dnBin)

        Write-Host "`nProfile Key: $($gKey.Name)" -ForegroundColor Yellow
        if ($newAcad.Added.Count -gt 0) {
            Write-Host "  + ACAD         : $($newAcad.Added -join '; ')"
            if (-not $DryRun -and $PSCmdlet.ShouldProcess($gKey.PSPath, 'Update ACAD Support Paths')) {
                Set-ItemProperty -Path $gKey.PSPath -Name 'ACAD' -Value $newAcad.Value
            }
        } else {
            Write-Host "  = ACAD         : already configured"
        }

        if ($newTrust.Added.Count -gt 0) {
            Write-Host "  + TRUSTEDPATHS : $($newTrust.Added -join '; ')"
            if (-not $DryRun -and $PSCmdlet.ShouldProcess($gKey.PSPath, 'Update TRUSTEDPATHS')) {
                Set-ItemProperty -Path $gKey.PSPath -Name 'TRUSTEDPATHS' -Value $newTrust.Value
            }
        } else {
            Write-Host "  = TRUSTEDPATHS : already configured"
        }
    }
}

# 3. Optional CADSETUP_ACAD_DIR user env var
if ($SetAcadDir -and $AcadDir) {
    Write-Host "`nEnvironment: CADSETUP_ACAD_DIR = $AcadDir"
    if (-not $DryRun -and $PSCmdlet.ShouldProcess('HKCU Environment', "Set CADSETUP_ACAD_DIR=$AcadDir")) {
        [Environment]::SetEnvironmentVariable('CADSETUP_ACAD_DIR', $AcadDir, 'User')
    }
}

Write-Host "`n=== Next Steps ===" -ForegroundColor Cyan
Write-Host "1. Open AutoCAD -> run APPLOAD -> Startup Suite (Contents...) -> Add:"
Write-Host "     $autorun"
Write-Host "2. (Optional) Register MBUTTONORBIT sysvar from an elevated PowerShell prompt:"
Write-Host "     .\setup\Register-MButtonOrbit.ps1"
Write-Host "3. Verify repo health anytime with:"
Write-Host "     .\setup\Verify-CadSetup.ps1"
