<#
.SYNOPSIS
    Headless SolidCraft (.sc / .solidcraft) exporter for Cad-Setup-v4 & Auto2DProjector.

.DESCRIPTION
    Runs solidcraft-cli.exe in a single headless invocation against a SolidCraft design file
    to export:
      1. <stem>.step    - Exact B-rep STEP assembly right beside the source .sc/.solidcraft file.
      2. <stem>.sc.json - Rich structured metadata bundle (document metadata, materials,
                          appearances/RGBs, BOM, component tree, parameters, saved sections,
                          saved views, 3D notes, and design hash) driven by Config\sc_export_recipe.json.

    Uses atomic temp-file replacement so a failed run never overwrites a previously working
    .step or .sc.json file. Prints a single compact JSON manifest line prefixed with
    SC_MANIFEST_JSON: on stdout for DotNet_SolidCraftLink.cs / DotNet_StepLink.cs.

.EXAMPLE
    powershell -NoProfile -ExecutionPolicy Bypass -File .\Commands\13_SolidCraftLink\Scripts\Export-SolidCraft.ps1 -InputFile "C:\Projects\Cabinet.sc"
#>
[CmdletBinding()]
param(
    [Parameter(Mandatory = $true)]
    [string]$InputFile,

    [string]$SolidCraftCli = '',

    [string]$RecipePath = '',

    [string]$StepOut = '',

    [string]$JsonOut = '',

    [int]$TimeoutSeconds = 600,

    [switch]$Strict
)

$ErrorActionPreference = 'Stop'

function Write-ManifestAndExit {
    param(
        [hashtable]$Manifest,
        [int]$ExitCode
    )
    $json = $Manifest | ConvertTo-Json -Depth 10 -Compress
    [Console]::Out.WriteLine("SC_MANIFEST_JSON:$json")
    exit $ExitCode
}

function Resolve-SolidCraftCliPath {
    param([string]$ExplicitPath)

    $candidates = New-Object System.Collections.Generic.List[string]
    if (-not [string]::IsNullOrWhiteSpace($ExplicitPath)) {
        $candidates.Add($ExplicitPath.Trim().Trim('"'))
    }
    if (-not [string]::IsNullOrWhiteSpace($env:CADSETUP_SOLIDCRAFT_CLI)) {
        $candidates.Add($env:CADSETUP_SOLIDCRAFT_CLI.Trim().Trim('"'))
    }
    if (-not [string]::IsNullOrWhiteSpace($env:SOLIDCRAFT_CLI)) {
        $candidates.Add($env:SOLIDCRAFT_CLI.Trim().Trim('"'))
    }

    $pf = [Environment]::GetFolderPath('ProgramFiles')
    if (-not [string]::IsNullOrWhiteSpace($pf)) {
        $candidates.Add((Join-Path $pf 'SolidCraft\solidcraft-cli.exe'))
    }
    $pf86 = [Environment]::GetFolderPath('ProgramFilesX86')
    if (-not [string]::IsNullOrWhiteSpace($pf86)) {
        $candidates.Add((Join-Path $pf86 'SolidCraft\solidcraft-cli.exe'))
    }
    $localApp = [Environment]::GetFolderPath('LocalApplicationData')
    if (-not [string]::IsNullOrWhiteSpace($localApp)) {
        $candidates.Add((Join-Path $localApp 'Programs\SolidCraft\solidcraft-cli.exe'))
    }

    foreach ($cand in $candidates) {
        if (-not [string]::IsNullOrWhiteSpace($cand) -and (Test-Path -LiteralPath $cand -PathType Leaf)) {
            return (Resolve-Path -LiteralPath $cand).Path
        }
    }

    $cmd = Get-Command 'solidcraft-cli.exe' -ErrorAction SilentlyContinue
    if ($null -eq $cmd) {
        $cmd = Get-Command 'solidcraft-cli' -ErrorAction SilentlyContinue
    }
    if ($null -ne $cmd -and -not [string]::IsNullOrWhiteSpace($cmd.Source)) {
        return $cmd.Source
    }

    return $null
}

function Get-DefaultRecipe {
    return [pscustomobject]@{
        version     = 1
        allowErrors = $true
        stepExport  = [pscustomobject]@{ stamp = $true }
        commands    = @(
            [pscustomobject]@{ key = 'document_metadata'; command = 'document.metadata';    params = [pscustomobject]@{} }
            [pscustomobject]@{ key = 'materials';         command = 'material.list';        params = [pscustomobject]@{} }
            [pscustomobject]@{ key = 'appearances';       command = 'appearance.list';      params = [pscustomobject]@{ active_only = $true } }
            [pscustomobject]@{ key = 'bom';               command = 'assembly.bom';         params = [pscustomobject]@{ levels = 'all'; mass = $false } }
            [pscustomobject]@{ key = 'components';        command = 'component.list';       params = [pscustomobject]@{ compact = $true; bodies = $true } }
            [pscustomobject]@{ key = 'parameters';        command = 'parameters.list';      params = [pscustomobject]@{} }
            [pscustomobject]@{ key = 'sections';          command = 'inspect.section.list'; params = [pscustomobject]@{} }
            [pscustomobject]@{ key = 'views';             command = 'view.list';            params = [pscustomobject]@{} }
            [pscustomobject]@{ key = 'notes';             command = 'note.list';            params = [pscustomobject]@{} }
        )
    }
}

function Get-ArrayCount {
    param($Obj)
    if ($null -eq $Obj) { return 0 }
    if ($Obj -is [System.Array] -or $Obj -is [System.Collections.ICollection]) {
        return $Obj.Count
    }
    return 1
}

function Quote-Arg {
    param([string]$Value)
    if ($null -eq $Value) { return '""' }
    if ($Value -match '[\s"]') {
        return '"' + ($Value -replace '(\\*)"', '$1$1\"' -replace '(\\+)$', '$1$1') + '"'
    }
    return $Value
}

$utf8NoBom = New-Object System.Text.UTF8Encoding($false)
$tempScriptPath = $null
$tempRawJsonPath = $null
$tempStepPath = $null
$tempFinalJsonPath = $null

try {
    if ([string]::IsNullOrWhiteSpace($InputFile) -or -not (Test-Path -LiteralPath $InputFile -PathType Leaf)) {
        Write-ManifestAndExit -ExitCode 2 -Manifest @{
            ok    = $false
            error = "SolidCraft source file not found: $InputFile"
        }
    }

    $fullInput = (Resolve-Path -LiteralPath $InputFile).Path
    $srcItem = Get-Item -LiteralPath $fullInput
    $srcDir = $srcItem.DirectoryName
    $srcStem = [System.IO.Path]::GetFileNameWithoutExtension($fullInput)

    $finalStepPath = if (-not [string]::IsNullOrWhiteSpace($StepOut)) {
        [System.IO.Path]::GetFullPath($StepOut)
    } else {
        Join-Path $srcDir ($srcStem + '.step')
    }

    $finalJsonPath = if (-not [string]::IsNullOrWhiteSpace($JsonOut)) {
        [System.IO.Path]::GetFullPath($JsonOut)
    } else {
        Join-Path $srcDir ($srcStem + '.sc.json')
    }

    $cliPath = Resolve-SolidCraftCliPath -ExplicitPath $SolidCraftCli
    if ([string]::IsNullOrWhiteSpace($cliPath)) {
        Write-ManifestAndExit -ExitCode 3 -Manifest @{
            ok         = $false
            sourcePath = $fullInput
            error      = 'Could not locate solidcraft-cli.exe. Install SolidCraft or set *CadSetup-SolidCraft-Cli* in config\settings.local.lsp (or env CADSETUP_SOLIDCRAFT_CLI).'
        }
    }

    # Load recipe JSON (falls back cleanly to built-in defaults if missing)
    $resolvedRecipePath = $RecipePath
    if ([string]::IsNullOrWhiteSpace($resolvedRecipePath)) {
        $moduleRoot = Split-Path -Parent $PSScriptRoot
        $defaultRecipeFile = Join-Path $moduleRoot 'Config\sc_export_recipe.json'
        if (Test-Path -LiteralPath $defaultRecipeFile -PathType Leaf) {
            $resolvedRecipePath = $defaultRecipeFile
        }
    }

    $recipe = $null
    if (-not [string]::IsNullOrWhiteSpace($resolvedRecipePath) -and (Test-Path -LiteralPath $resolvedRecipePath -PathType Leaf)) {
        $recipeText = [System.IO.File]::ReadAllText($resolvedRecipePath, [System.Text.Encoding]::UTF8)
        $recipe = $recipeText | ConvertFrom-Json
    } else {
        $recipe = Get-DefaultRecipe
    }

    $allowErrors = $true
    if ($Strict) {
        $allowErrors = $false
    } elseif ($null -ne $recipe.PSObject.Properties['allowErrors']) {
        $allowErrors = [bool]$recipe.allowErrors
    }

    $useStamp = $true
    if ($null -ne $recipe.PSObject.Properties['stepExport'] -and $null -ne $recipe.stepExport -and
        $null -ne $recipe.stepExport.PSObject.Properties['stamp']) {
        $useStamp = [bool]$recipe.stepExport.stamp
    }

    $stepOutDir = Split-Path -Parent $finalStepPath
    $jsonOutDir = Split-Path -Parent $finalJsonPath
    if (-not (Test-Path -LiteralPath $stepOutDir)) { [void](New-Item -ItemType Directory -Path $stepOutDir -Force) }
    if (-not (Test-Path -LiteralPath $jsonOutDir)) { [void](New-Item -ItemType Directory -Path $jsonOutDir -Force) }

    $runId = [Guid]::NewGuid().ToString('N').Substring(0, 10)
    $scratchDir = Join-Path ([System.IO.Path]::GetTempPath()) 'CadSetup_SolidCraftLink'
    if (-not (Test-Path -LiteralPath $scratchDir)) { [void](New-Item -ItemType Directory -Path $scratchDir -Force) }

    $tempScriptPath = Join-Path $scratchDir ("sc_script_$runId.json")
    $tempRawJsonPath = Join-Path $scratchDir ("sc_raw_$runId.json")
    $tempStepPath = Join-Path $stepOutDir ("$srcStem.__sc_tmp_$runId.step")
    $tempFinalJsonPath = Join-Path $jsonOutDir ("$srcStem.__sc_tmp_$runId.sc.json")

    # Build single-invocation SolidCraft command script:
    # Step 0 = file.export_step (writes temp STEP file), Steps 1..N = metadata queries from recipe
    $stepParams = [ordered]@{
        path  = $tempStepPath
        stamp = $useStamp
    }
    $cliCommands = New-Object System.Collections.Generic.List[object]
    $cliCommands.Add([ordered]@{
        command = 'file.export_step'
        params  = $stepParams
    })

    $recipeEntries = New-Object System.Collections.Generic.List[object]
    if ($null -ne $recipe.commands) {
        foreach ($entry in $recipe.commands) {
            if ($null -eq $entry -or [string]::IsNullOrWhiteSpace([string]$entry.command)) { continue }
            $cmdParams = if ($null -ne $entry.PSObject.Properties['params'] -and $null -ne $entry.params) {
                $entry.params
            } else {
                [ordered]@{}
            }
            $entryKey = if (-not [string]::IsNullOrWhiteSpace([string]$entry.key)) {
                [string]$entry.key
            } else {
                ([string]$entry.command) -replace '\.', '_'
            }
            $recipeEntries.Add([pscustomobject]@{
                key     = $entryKey
                command = [string]$entry.command
            })
            $cliCommands.Add([ordered]@{
                command = [string]$entry.command
                params  = $cmdParams
            })
        }
    }

    $scriptPayload = [ordered]@{ commands = $cliCommands }
    $scriptJson = $scriptPayload | ConvertTo-Json -Depth 12
    [System.IO.File]::WriteAllText($tempScriptPath, $scriptJson, $utf8NoBom)

    # Launch solidcraft-cli.exe synchronously with timeout
    $argParts = New-Object System.Collections.Generic.List[string]
    $argParts.Add('run')
    $argParts.Add((Quote-Arg $tempScriptPath))
    $argParts.Add('--in')
    $argParts.Add((Quote-Arg $fullInput))
    $argParts.Add('--results')
    $argParts.Add('--quiet')
    $argParts.Add('--json-out')
    $argParts.Add((Quote-Arg $tempRawJsonPath))
    if ($allowErrors) {
        $argParts.Add('--allow-errors')
    }

    $psi = New-Object System.Diagnostics.ProcessStartInfo
    $psi.FileName = $cliPath
    $psi.Arguments = ($argParts -join ' ')
    $psi.WorkingDirectory = $srcDir
    $psi.UseShellExecute = $false
    $psi.CreateNoWindow = $true
    $psi.RedirectStandardOutput = $true
    $psi.RedirectStandardError = $true
    $psi.StandardOutputEncoding = [System.Text.Encoding]::UTF8
    $psi.StandardErrorEncoding = [System.Text.Encoding]::UTF8

    $proc = New-Object System.Diagnostics.Process
    $proc.StartInfo = $psi
    [void]$proc.Start()

    $stdoutTask = $proc.StandardOutput.ReadToEndAsync()
    $stderrTask = $proc.StandardError.ReadToEndAsync()

    $timeoutMs = [Math]::Max(30, $TimeoutSeconds) * 1000
    if (-not $proc.WaitForExit($timeoutMs)) {
        try { $proc.Kill() } catch { }
        Write-ManifestAndExit -ExitCode 4 -Manifest @{
            ok         = $false
            sourcePath = $fullInput
            error      = "solidcraft-cli timed out after $TimeoutSeconds seconds."
        }
    }

    $stdOut = $stdoutTask.GetAwaiter().GetResult()
    $stdErr = $stderrTask.GetAwaiter().GetResult()
    $exitCode = $proc.ExitCode
    $proc.Dispose()

    $rawOutput = $null
    if (Test-Path -LiteralPath $tempRawJsonPath -PathType Leaf) {
        $rawText = [System.IO.File]::ReadAllText($tempRawJsonPath, [System.Text.Encoding]::UTF8)
        if (-not [string]::IsNullOrWhiteSpace($rawText)) {
            $rawOutput = $rawText | ConvertFrom-Json
        }
    }

    $warnings = New-Object System.Collections.Generic.List[string]
    if (-not [string]::IsNullOrWhiteSpace($stdErr)) {
        foreach ($ln in ($stdErr -split "`r?`n")) {
            $trim = $ln.Trim()
            if (-not [string]::IsNullOrWhiteSpace($trim)) {
                $warnings.Add($trim)
            }
        }
    }

    if ($exitCode -ne 0) {
        $errDetail = ''
        if ($null -ne $rawOutput -and $null -ne $rawOutput.PSObject.Properties['error'] -and $null -ne $rawOutput.error) {
            $stepCmd = [string]$rawOutput.error.command
            $stepMsg = [string]$rawOutput.error.error
            $errDetail = "Step '$stepCmd' failed: $stepMsg"
        } elseif ($warnings.Count -gt 0) {
            $errDetail = ($warnings -join ' | ')
        } elseif (-not [string]::IsNullOrWhiteSpace($stdOut)) {
            $errDetail = $stdOut.Trim()
        } else {
            $errDetail = "solidcraft-cli exited with code $exitCode."
        }
        Write-ManifestAndExit -ExitCode 5 -Manifest @{
            ok         = $false
            sourcePath = $fullInput
            warnings   = @($warnings)
            error      = $errDetail
        }
    }

    if (-not (Test-Path -LiteralPath $tempStepPath -PathType Leaf) -or (Get-Item -LiteralPath $tempStepPath).Length -eq 0) {
        Write-ManifestAndExit -ExitCode 6 -Manifest @{
            ok         = $false
            sourcePath = $fullInput
            warnings   = @($warnings)
            error      = 'solidcraft-cli completed without producing a non-empty STEP file.'
        }
    }

    # Unpack step results from raw JSON output (bare array on success; {results, error} on partial failure)
    $resultsArray = @()
    if ($null -ne $rawOutput) {
        if ($rawOutput -is [System.Array]) {
            $resultsArray = $rawOutput
        } elseif ($null -ne $rawOutput.PSObject.Properties['results'] -and $null -ne $rawOutput.results) {
            $resultsArray = @($rawOutput.results)
        }
    }

    $stepResult = if ($resultsArray.Count -gt 0) { $resultsArray[0] } else { $null }
    $designHash = ''
    $solidCraftVersion = ''
    $stepBytes = (Get-Item -LiteralPath $tempStepPath).Length
    $stepWarnings = @()
    $stepSkipped = @()

    if ($null -ne $stepResult) {
        if ($null -ne $stepResult.PSObject.Properties['stamp'] -and $null -ne $stepResult.stamp) {
            if ($null -ne $stepResult.stamp.PSObject.Properties['design_hash']) {
                $designHash = [string]$stepResult.stamp.design_hash
            }
            if ($null -ne $stepResult.stamp.PSObject.Properties['version']) {
                $solidCraftVersion = [string]$stepResult.stamp.version
            }
        }
        if ($null -ne $stepResult.PSObject.Properties['warnings'] -and $null -ne $stepResult.warnings) {
            $stepWarnings = @($stepResult.warnings)
            foreach ($sw in $stepWarnings) { $warnings.Add([string]$sw) }
        }
        if ($null -ne $stepResult.PSObject.Properties['skipped'] -and $null -ne $stepResult.skipped) {
            $stepSkipped = @($stepResult.skipped)
            if ($stepSkipped.Count -gt 0) {
                $warnings.Add("Skipped bodies during STEP export: $($stepSkipped -join ', ')")
            }
        }
    }

    $dataMap = [ordered]@{}
    for ($i = 0; $i -lt $recipeEntries.Count; $i++) {
        $resIdx = $i + 1
        $val = if ($resIdx -lt $resultsArray.Count) { $resultsArray[$resIdx] } else { $null }
        $dataMap[$recipeEntries[$i].key] = $val
    }

    # Compute summary counts for AutoCAD command-line & XRecord
    $matCount = 0
    if ($dataMap.Contains('materials') -and $null -ne $dataMap['materials'] -and $null -ne $dataMap['materials'].PSObject.Properties['materials']) {
        $matCount = Get-ArrayCount $dataMap['materials'].materials
    }
    $appCount = 0
    if ($dataMap.Contains('appearances') -and $null -ne $dataMap['appearances'] -and $null -ne $dataMap['appearances'].PSObject.Properties['in_design']) {
        $appCount = Get-ArrayCount $dataMap['appearances'].in_design
    }
    $bomCount = 0
    if ($dataMap.Contains('bom') -and $null -ne $dataMap['bom'] -and $null -ne $dataMap['bom'].PSObject.Properties['rows']) {
        $bomCount = Get-ArrayCount $dataMap['bom'].rows
    }
    $compCount = 0
    if ($dataMap.Contains('components') -and $null -ne $dataMap['components'] -and $null -ne $dataMap['components'].PSObject.Properties['components']) {
        $compCount = Get-ArrayCount $dataMap['components'].components
    }
    $paramCount = 0
    if ($dataMap.Contains('parameters') -and $null -ne $dataMap['parameters'] -and $null -ne $dataMap['parameters'].PSObject.Properties['parameters']) {
        $paramCount = Get-ArrayCount $dataMap['parameters'].parameters
    }

    $envelope = [ordered]@{
        schemaVersion = 1
        exportedAt    = (Get-Date).ToString('yyyy-MM-ddTHH:mm:sszzz')
        source        = [ordered]@{
            path      = $fullInput
            fileName  = $srcItem.Name
            sizeBytes = $srcItem.Length
            mtimeUtc  = $srcItem.LastWriteTimeUtc.ToString('yyyy-MM-ddTHH:mm:ss.fffZ')
        }
        solidCraftCli = [ordered]@{
            path    = $cliPath
            version = $solidCraftVersion
        }
        stepExport    = [ordered]@{
            path       = $finalStepPath
            bytes      = $stepBytes
            designHash = $designHash
            warnings   = $stepWarnings
            skipped    = $stepSkipped
        }
        warnings      = @($warnings)
        summary       = [ordered]@{
            materials   = $matCount
            appearances = $appCount
            bomRows     = $bomCount
            components  = $compCount
            parameters  = $paramCount
        }
        data          = $dataMap
    }

    $envelopeJson = $envelope | ConvertTo-Json -Depth 20
    [System.IO.File]::WriteAllText($tempFinalJsonPath, $envelopeJson, $utf8NoBom)

    # Atomic replace of sidecar .step and .sc.json beside source .sc/.solidcraft
    if (Test-Path -LiteralPath $finalStepPath) {
        [System.IO.File]::Delete($finalStepPath)
    }
    [System.IO.File]::Move($tempStepPath, $finalStepPath)
    $tempStepPath = $null

    if (Test-Path -LiteralPath $finalJsonPath) {
        [System.IO.File]::Delete($finalJsonPath)
    }
    [System.IO.File]::Move($tempFinalJsonPath, $finalJsonPath)
    $tempFinalJsonPath = $null

    Write-ManifestAndExit -ExitCode 0 -Manifest @{
        ok                = $true
        sourcePath        = $fullInput
        stepPath          = $finalStepPath
        jsonPath          = $finalJsonPath
        designHash        = $designHash
        solidCraftVersion = $solidCraftVersion
        materialCount     = $matCount
        appearanceCount   = $appCount
        bomRowCount       = $bomCount
        componentCount    = $compCount
        parameterCount    = $paramCount
        warningCount      = $warnings.Count
        warnings          = @($warnings)
    }
}
catch {
    Write-ManifestAndExit -ExitCode 1 -Manifest @{
        ok         = $false
        sourcePath = $InputFile
        error      = $_.Exception.Message
    }
}
finally {
    foreach ($tmp in @($tempScriptPath, $tempRawJsonPath, $tempStepPath, $tempFinalJsonPath)) {
        if (-not [string]::IsNullOrWhiteSpace($tmp) -and (Test-Path -LiteralPath $tmp -PathType Leaf)) {
            try { [System.IO.File]::Delete($tmp) } catch { }
        }
    }
}
