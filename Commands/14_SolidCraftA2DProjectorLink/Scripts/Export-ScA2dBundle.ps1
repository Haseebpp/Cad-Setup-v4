<#
.SYNOPSIS
    Self-contained headless SolidCraft (.sc / .solidcraft) bundle exporter for
    14_SolidCraftA2DProjectorLink.

.DESCRIPTION
    1. Reads drawings/*.json directly from the .sc ZIP archive to discover sheet IDs.
    2. Invokes solidcraft-cli.exe in a single headless run to export:
       - <stem>.step       : Exact B-rep STEP assembly beside the source .sc file.
       - <stem>.sca2d.json : Rich bundle containing document metadata, materials,
                             appearances, BOM, components, parameters, drawing list,
                             and exact 2D drawing.scene anchor data per sheet.
    3. Uses atomic temp-file replacement so failed runs never corrupt working sidecars.
    4. Prints a single compact manifest line prefixed with SCA2D_MANIFEST_JSON:
       for DotNet_ScA2dBridge.cs.
#>
[CmdletBinding()]
param(
    [Parameter(Mandatory = $true)]
    [string]$InputFile,

    [string]$DrawingId = '',

    [string]$SolidCraftCli = '',

    [string]$RecipePath = '',

    [string]$StepOut = '',

    [string]$JsonOut = '',

    [int]$TimeoutSeconds = 600,

    [switch]$Strict
)

$ErrorActionPreference = 'Stop'
Add-Type -AssemblyName System.IO.Compression.FileSystem

function Write-ManifestAndExit {
    param([hashtable]$Manifest, [int]$ExitCode)
    $json = $Manifest | ConvertTo-Json -Depth 10 -Compress
    [Console]::Out.WriteLine("SCA2D_MANIFEST_JSON:$json")
    exit $ExitCode
}

function Resolve-SolidCraftCliPath {
    param([string]$ExplicitPath)
    $candidates = New-Object System.Collections.Generic.List[string]
    if (-not [string]::IsNullOrWhiteSpace($ExplicitPath)) { $candidates.Add($ExplicitPath.Trim().Trim('"')) }
    if (-not [string]::IsNullOrWhiteSpace($env:CADSETUP_SOLIDCRAFT_CLI)) { $candidates.Add($env:CADSETUP_SOLIDCRAFT_CLI.Trim().Trim('"')) }
    if (-not [string]::IsNullOrWhiteSpace($env:SOLIDCRAFT_CLI)) { $candidates.Add($env:SOLIDCRAFT_CLI.Trim().Trim('"')) }

    foreach ($root in @(
            [Environment]::GetFolderPath('ProgramFiles'),
            [Environment]::GetFolderPath('ProgramFilesX86'),
            (Join-Path ([Environment]::GetFolderPath('LocalApplicationData')) 'Programs')
        )) {
        if (-not [string]::IsNullOrWhiteSpace($root)) {
            $candidates.Add((Join-Path $root 'SolidCraft\solidcraft-cli.exe'))
        }
    }

    foreach ($cand in $candidates) {
        if (-not [string]::IsNullOrWhiteSpace($cand) -and (Test-Path -LiteralPath $cand -PathType Leaf)) {
            return (Resolve-Path -LiteralPath $cand).Path
        }
    }
    $cmd = Get-Command 'solidcraft-cli.exe' -ErrorAction SilentlyContinue
    if ($null -eq $cmd) { $cmd = Get-Command 'solidcraft-cli' -ErrorAction SilentlyContinue }
    if ($null -ne $cmd -and -not [string]::IsNullOrWhiteSpace($cmd.Source)) { return $cmd.Source }
    return $null
}

function Quote-Arg {
    param([string]$Value)
    if ($null -eq $Value) { return '""' }
    if ($Value -match '[\s"]') {
        return '"' + ($Value -replace '(\\*)"', '$1$1\"' -replace '(\\+)$', '$1$1') + '"'
    }
    return $Value
}

function Read-ArchiveDrawingsMeta {
    param([string]$ScPath, [string]$FilterDrawingId)
    $list = New-Object System.Collections.Generic.List[object]
    $zip = [System.IO.Compression.ZipFile]::OpenRead($ScPath)
    try {
        foreach ($e in $zip.Entries) {
            if ($e.FullName -match '^drawings/[^/]+\.json$') {
                $sr = New-Object System.IO.StreamReader($e.Open(), [System.Text.Encoding]::UTF8)
                $txt = $sr.ReadToEnd()
                $sr.Close()
                $obj = $txt | ConvertFrom-Json
                $dId = [string]$obj.id
                if (-not [string]::IsNullOrWhiteSpace($FilterDrawingId) -and $FilterDrawingId -ne 'ALL' -and $FilterDrawingId -ne 'AUTO' -and $dId -ne $FilterDrawingId) {
                    continue
                }
                $sheetIds = New-Object System.Collections.Generic.List[string]
                if ($null -ne $obj.sheets) {
                    foreach ($s in $obj.sheets) {
                        if (-not [string]::IsNullOrWhiteSpace([string]$s.id)) {
                            $sheetIds.Add([string]$s.id)
                        }
                    }
                }
                $list.Add([pscustomobject]@{
                        id       = $dId
                        name     = [string]$obj.name
                        sheetIds = @($sheetIds)
                        raw      = $obj
                    })
            }
        }
    }
    finally {
        $zip.Dispose()
    }
    return , ($list.ToArray())
}

function Extract-CompactSceneAnchors {
    param($SceneObj)
    # Extract compact view/dimension/note geometry anchors (drops raw glyph/border bloat)
    if ($null -eq $SceneObj -or $null -eq $SceneObj.PSObject.Properties['scene'] -or $null -eq $SceneObj.scene) {
        return $null
    }
    $sc = $SceneObj.scene
    $compactGroups = New-Object System.Collections.Generic.List[object]
    if ($null -ne $sc.groups) {
        foreach ($g in $sc.groups) {
            $k = [string]$g.kind
            if ($k -notin @('view', 'dimension', 'note', 'parts_list', 'revision_table')) { continue }
            $xs = New-Object System.Collections.Generic.List[double]
            $ys = New-Object System.Collections.Generic.List[double]
            $strokes = New-Object System.Collections.Generic.List[object]
            $arrowTips = New-Object System.Collections.Generic.List[object]
            $texts = New-Object System.Collections.Generic.List[object]

            if ($null -ne $g.items) {
                foreach ($it in $g.items) {
                    $ik = [string]$it.kind
                    if ($ik -eq 'stroke' -and $null -ne $it.path) {
                        foreach ($seg in $it.path) {
                            if ($seg.type -eq 'line' -and $null -ne $seg.a -and $null -ne $seg.b) {
                                $xs.Add([double]$seg.a[0]); $ys.Add([double]$seg.a[1])
                                $xs.Add([double]$seg.b[0]); $ys.Add([double]$seg.b[1])
                                if ($k -ne 'view') {
                                    $strokes.Add(@{ a = @([double]$seg.a[0], [double]$seg.a[1]); b = @([double]$seg.b[0], [double]$seg.b[1]) })
                                }
                            }
                            elseif ($seg.type -eq 'arc' -and $null -ne $seg.center) {
                                $r = [double]$seg.radius
                                $cx = [double]$seg.center[0]; $cy = [double]$seg.center[1]
                                $xs.Add($cx - $r); $xs.Add($cx + $r)
                                $ys.Add($cy - $r); $ys.Add($cy + $r)
                            }
                        }
                    }
                    elseif ($ik -eq 'fill' -and $k -in @('dimension', 'note') -and $null -ne $it.region -and $null -ne $it.region.outer -and $null -ne $it.region.outer.segs) {
                        $firstSeg = $it.region.outer.segs | Select-Object -First 1
                        if ($null -ne $firstSeg -and $null -ne $firstSeg.a) {
                            $arrowTips.Add(@([double]$firstSeg.a[0], [double]$firstSeg.a[1]))
                        }
                    }
                    elseif ($ik -eq 'text' -and $null -ne $it.origin) {
                        $tx = [double]$it.origin[0]; $ty = [double]$it.origin[1]
                        $xs.Add($tx); $ys.Add($ty)
                        $texts.Add([ordered]@{
                                origin = @($tx, $ty)
                                angle  = if ($null -ne $it.angle) { [double]$it.angle } else { 0.0 }
                                text   = if ($null -ne $it.text) { [string]$it.text } else { '' }
                            })
                    }
                }
            }

            $bbox = $null
            if ($xs.Count -gt 0) {
                $minX = [double]$xs[0]; $maxX = [double]$xs[0]
                $minY = [double]$ys[0]; $maxY = [double]$ys[0]
                for ($pi = 1; $pi -lt $xs.Count; $pi++) {
                    $vx = [double]$xs[$pi]; $vy = [double]$ys[$pi]
                    if ($vx -lt $minX) { $minX = $vx }; if ($vx -gt $maxX) { $maxX = $vx }
                    if ($vy -lt $minY) { $minY = $vy }; if ($vy -gt $maxY) { $maxY = $vy }
                }
                $cx = ([double]$minX + [double]$maxX) * 0.5
                $cy = ([double]$minY + [double]$maxY) * 0.5
                $bbox = [ordered]@{
                    min    = @($minX, $minY)
                    max    = @($maxX, $maxY)
                    center = @($cx, $cy)
                }
            }

            $compactGroups.Add([ordered]@{
                    kind      = $k
                    object    = [string]$g.object
                    bbox      = $bbox
                    strokes   = $strokes.ToArray()
                    arrowTips = $arrowTips.ToArray()
                    texts     = $texts.ToArray()
                })
        }
    }

    return [ordered]@{
        size_mm = $sc.size_mm
        groups  = $compactGroups.ToArray()
    }
}

$utf8NoBom = New-Object System.Text.UTF8Encoding($false)
$tempScriptPath = $null
$tempRawJsonPath = $null
$tempStepPath = $null
$tempFinalJsonPath = $null

try {
    if ([string]::IsNullOrWhiteSpace($InputFile) -or -not (Test-Path -LiteralPath $InputFile -PathType Leaf)) {
        Write-ManifestAndExit -ExitCode 2 -Manifest @{ ok = $false; error = "SolidCraft file not found: $InputFile" }
    }

    $fullInput = (Resolve-Path -LiteralPath $InputFile).Path
    $srcExt = [System.IO.Path]::GetExtension($fullInput).ToLowerInvariant()
    if ($srcExt -notin @('.sc', '.solidcraft')) {
        Write-ManifestAndExit -ExitCode 2 -Manifest @{
            ok         = $false
            sourcePath = $fullInput
            error      = "Export-ScA2dBundle.ps1 expects a SolidCraft (.sc / .solidcraft) file, got '$srcExt'. Direct STEP files are imported without CLI export."
        }
    }
    $srcItem = Get-Item -LiteralPath $fullInput
    $srcDir = $srcItem.DirectoryName
    $srcStem = [System.IO.Path]::GetFileNameWithoutExtension($fullInput)

    $finalStepPath = if (-not [string]::IsNullOrWhiteSpace($StepOut)) { [System.IO.Path]::GetFullPath($StepOut) } else { Join-Path $srcDir ($srcStem + '.step') }
    $finalJsonPath = if (-not [string]::IsNullOrWhiteSpace($JsonOut)) { [System.IO.Path]::GetFullPath($JsonOut) } else { Join-Path $srcDir ($srcStem + '.sca2d.json') }

    $cliPath = Resolve-SolidCraftCliPath -ExplicitPath $SolidCraftCli
    if ([string]::IsNullOrWhiteSpace($cliPath)) {
        Write-ManifestAndExit -ExitCode 3 -Manifest @{
            ok         = $false
            sourcePath = $fullInput
            error      = 'Could not locate solidcraft-cli.exe. Install SolidCraft or set *CadSetup-SolidCraft-Cli*.'
        }
    }

    # Load recipe JSON
    $resolvedRecipe = $RecipePath
    if ([string]::IsNullOrWhiteSpace($resolvedRecipe)) {
        $modRoot = Split-Path -Parent $PSScriptRoot
        $candRecipe = Join-Path $modRoot 'Config\sc_bundle_recipe.json'
        if (Test-Path -LiteralPath $candRecipe -PathType Leaf) { $resolvedRecipe = $candRecipe }
    }
    $recipe = if (-not [string]::IsNullOrWhiteSpace($resolvedRecipe) -and (Test-Path -LiteralPath $resolvedRecipe -PathType Leaf)) {
        ([System.IO.File]::ReadAllText($resolvedRecipe, [System.Text.Encoding]::UTF8)) | ConvertFrom-Json
    }
    else {
        [pscustomobject]@{ version = 1; allowErrors = $true; includeDrawingScenes = $true; stepExport = [pscustomobject]@{ stamp = $true }; commands = @() }
    }

    $allowErrors = if ($Strict) { $false } elseif ($null -ne $recipe.PSObject.Properties['allowErrors']) { [bool]$recipe.allowErrors } else { $true }
    $useStamp = if ($null -ne $recipe.PSObject.Properties['stepExport'] -and $null -ne $recipe.stepExport.PSObject.Properties['stamp']) { [bool]$recipe.stepExport.stamp } else { $true }
    $includeScenes = if ($null -ne $recipe.PSObject.Properties['includeDrawingScenes']) { [bool]$recipe.includeDrawingScenes } else { $true }

    $drawingsMeta = Read-ArchiveDrawingsMeta -ScPath $fullInput -FilterDrawingId $DrawingId

    $runId = [Guid]::NewGuid().ToString('N').Substring(0, 10)
    $scratchDir = Join-Path ([System.IO.Path]::GetTempPath()) 'CadSetup_ScA2dLink'
    if (-not (Test-Path -LiteralPath $scratchDir)) { [void](New-Item -ItemType Directory -Path $scratchDir -Force) }

    $tempScriptPath = Join-Path $scratchDir ("sca2d_script_$runId.json")
    $tempRawJsonPath = Join-Path $scratchDir ("sca2d_raw_$runId.json")
    $tempStepPath = Join-Path (Split-Path -Parent $finalStepPath) ("$srcStem.__sca2d_tmp_$runId.step")
    $tempFinalJsonPath = Join-Path (Split-Path -Parent $finalJsonPath) ("$srcStem.__sca2d_tmp_$runId.sca2d.json")

    $cliCommands = New-Object System.Collections.Generic.List[object]
    $cliCommands.Add([ordered]@{ command = 'file.export_step'; params = [ordered]@{ path = $tempStepPath; stamp = $useStamp } })

    $recipeKeys = New-Object System.Collections.Generic.List[string]
    if ($null -ne $recipe.commands) {
        foreach ($entry in $recipe.commands) {
            if ($null -eq $entry -or [string]::IsNullOrWhiteSpace([string]$entry.command)) { continue }
            $k = if (-not [string]::IsNullOrWhiteSpace([string]$entry.key)) { [string]$entry.key } else { ([string]$entry.command) -replace '\.', '_' }
            $p = if ($null -ne $entry.PSObject.Properties['params'] -and $null -ne $entry.params) { $entry.params } else { [ordered]@{} }
            $recipeKeys.Add($k)
            $cliCommands.Add([ordered]@{ command = [string]$entry.command; params = $p })
        }
    }

    # Append drawing.open + drawing.scene per sheet for exact 2D anchor extraction
    $sceneBindings = New-Object System.Collections.Generic.List[object]
    if ($includeScenes -and $drawingsMeta.Count -gt 0) {
        foreach ($dm in $drawingsMeta) {
            $cliCommands.Add([ordered]@{ command = 'drawing.open'; params = [ordered]@{ drawing = $dm.id; reply = 'short' } })
            foreach ($sid in $dm.sheetIds) {
                $resIdx = $cliCommands.Count
                $cliCommands.Add([ordered]@{ command = 'drawing.scene'; params = [ordered]@{ sheet = $sid } })
                $sceneBindings.Add([pscustomobject]@{ drawingId = $dm.id; sheetId = $sid; resultIndex = $resIdx })
            }
            $cliCommands.Add([ordered]@{ command = 'drawing.close'; params = [ordered]@{} })
        }
    }

    [System.IO.File]::WriteAllText($tempScriptPath, (([ordered]@{ commands = $cliCommands }) | ConvertTo-Json -Depth 12), $utf8NoBom)

    $argParts = New-Object System.Collections.Generic.List[string]
    $argParts.Add('run')
    $argParts.Add((Quote-Arg $tempScriptPath))
    $argParts.Add('--in')
    $argParts.Add((Quote-Arg $fullInput))
    $argParts.Add('--results')
    $argParts.Add('--quiet')
    $argParts.Add('--json-out')
    $argParts.Add((Quote-Arg $tempRawJsonPath))
    if ($allowErrors) { $argParts.Add('--allow-errors') }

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
    $outTask = $proc.StandardOutput.ReadToEndAsync()
    $errTask = $proc.StandardError.ReadToEndAsync()

    if (-not $proc.WaitForExit([Math]::Max(30, $TimeoutSeconds) * 1000)) {
        try { $proc.Kill() } catch { }
        Write-ManifestAndExit -ExitCode 4 -Manifest @{ ok = $false; sourcePath = $fullInput; error = "solidcraft-cli timed out after $TimeoutSeconds s." }
    }

    $stdOut = $outTask.GetAwaiter().GetResult()
    $stdErr = $errTask.GetAwaiter().GetResult()
    $exitCode = $proc.ExitCode
    $proc.Dispose()

    $rawOutput = $null
    if (Test-Path -LiteralPath $tempRawJsonPath -PathType Leaf) {
        $rawText = [System.IO.File]::ReadAllText($tempRawJsonPath, [System.Text.Encoding]::UTF8)
        if (-not [string]::IsNullOrWhiteSpace($rawText)) { $rawOutput = $rawText | ConvertFrom-Json }
    }

    $warnings = New-Object System.Collections.Generic.List[string]
    if (-not [string]::IsNullOrWhiteSpace($stdErr)) {
        foreach ($ln in ($stdErr -split "`r?`n")) { if (-not [string]::IsNullOrWhiteSpace($ln)) { $warnings.Add($ln.Trim()) } }
    }

    if ($exitCode -ne 0) {
        $errMsg = if ($warnings.Count -gt 0) { $warnings -join ' | ' } elseif (-not [string]::IsNullOrWhiteSpace($stdOut)) { $stdOut.Trim() } else { "solidcraft-cli exited with code $exitCode." }
        Write-ManifestAndExit -ExitCode 5 -Manifest @{ ok = $false; sourcePath = $fullInput; warnings = @($warnings); error = $errMsg }
    }
    if (-not (Test-Path -LiteralPath $tempStepPath -PathType Leaf) -or (Get-Item -LiteralPath $tempStepPath).Length -eq 0) {
        Write-ManifestAndExit -ExitCode 6 -Manifest @{ ok = $false; sourcePath = $fullInput; error = 'solidcraft-cli produced an empty STEP file.' }
    }

    $resultsArray = if ($rawOutput -is [System.Array]) { $rawOutput } elseif ($null -ne $rawOutput -and $null -ne $rawOutput.PSObject.Properties['results']) { @($rawOutput.results) } else { @() }
    $stepRes = if ($resultsArray.Count -gt 0) { $resultsArray[0] } else { $null }
    $designHash = ''
    $scVersion = ''
    if ($null -ne $stepRes -and $null -ne $stepRes.PSObject.Properties['stamp'] -and $null -ne $stepRes.stamp) {
        if ($null -ne $stepRes.stamp.PSObject.Properties['design_hash']) { $designHash = [string]$stepRes.stamp.design_hash }
        if ($null -ne $stepRes.stamp.PSObject.Properties['version']) { $scVersion = [string]$stepRes.stamp.version }
    }

    $dataMap = [ordered]@{}
    for ($i = 0; $i -lt $recipeKeys.Count; $i++) {
        $idx = $i + 1
        $dataMap[$recipeKeys[$i]] = if ($idx -lt $resultsArray.Count) { $resultsArray[$idx] } else { $null }
    }

    # Assemble compact drawingScenes map: drawingId -> sheetId -> compact anchors
    $scenesMap = [ordered]@{}
    foreach ($sb in $sceneBindings) {
        if (-not $scenesMap.Contains($sb.drawingId)) { $scenesMap[$sb.drawingId] = [ordered]@{} }
        $rawScene = if ($sb.resultIndex -lt $resultsArray.Count) { $resultsArray[$sb.resultIndex] } else { $null }
        $scenesMap[$sb.drawingId][$sb.sheetId] = Extract-CompactSceneAnchors -SceneObj $rawScene
    }

    $sheetTotal = 0; $viewTotal = 0; $dimTotal = 0; $noteTotal = 0
    foreach ($dm in $drawingsMeta) {
        $sheetTotal += $dm.sheetIds.Count
        if ($null -ne $dm.raw.views) { $viewTotal += @($dm.raw.views).Count }
        if ($null -ne $dm.raw.dimensions) { $dimTotal += @($dm.raw.dimensions).Count }
        if ($null -ne $dm.raw.notes) { $noteTotal += @($dm.raw.notes).Count }
    }
    $bomCnt = if ($dataMap.Contains('bom') -and $null -ne $dataMap['bom'] -and $null -ne $dataMap['bom'].PSObject.Properties['rows']) { @($dataMap['bom'].rows).Count } else { 0 }

    $envelope = [ordered]@{
        schemaVersion = 1
        exportedAt    = (Get-Date).ToString('yyyy-MM-ddTHH:mm:sszzz')
        source        = [ordered]@{
            path      = $fullInput
            fileName  = $srcItem.Name
            sizeBytes = $srcItem.Length
            mtimeUtc  = $srcItem.LastWriteTimeUtc.ToString('yyyy-MM-ddTHH:mm:ss.fffZ')
        }
        solidCraftCli = [ordered]@{ path = $cliPath; version = $scVersion }
        stepExport    = [ordered]@{ path = $finalStepPath; bytes = (Get-Item -LiteralPath $tempStepPath).Length; designHash = $designHash }
        warnings      = @($warnings)
        summary       = [ordered]@{
            drawings = $drawingsMeta.Count
            sheets   = $sheetTotal
            views    = $viewTotal
            dims     = $dimTotal
            notes    = $noteTotal
            bomRows  = $bomCnt
        }
        data          = $dataMap
        drawingScenes = $scenesMap
    }

    [System.IO.File]::WriteAllText($tempFinalJsonPath, ($envelope | ConvertTo-Json -Depth 20), $utf8NoBom)

    if (Test-Path -LiteralPath $finalStepPath) { [System.IO.File]::Delete($finalStepPath) }
    [System.IO.File]::Move($tempStepPath, $finalStepPath)
    $tempStepPath = $null

    if (Test-Path -LiteralPath $finalJsonPath) { [System.IO.File]::Delete($finalJsonPath) }
    [System.IO.File]::Move($tempFinalJsonPath, $finalJsonPath)
    $tempFinalJsonPath = $null

    Write-ManifestAndExit -ExitCode 0 -Manifest @{
        ok                = $true
        sourcePath        = $fullInput
        stepPath          = $finalStepPath
        bundleJsonPath    = $finalJsonPath
        designHash        = $designHash
        solidCraftVersion = $scVersion
        drawingCount      = $drawingsMeta.Count
        sheetCount        = $sheetTotal
        viewCount         = $viewTotal
        dimCount          = $dimTotal
        noteCount         = $noteTotal
        bomRowCount       = $bomCnt
        warningCount      = $warnings.Count
        warnings          = @($warnings)
    }
}
catch {
    $lineNo = if ($null -ne $_.InvocationInfo) { $_.InvocationInfo.ScriptLineNumber } else { 0 }
    Write-ManifestAndExit -ExitCode 1 -Manifest @{ ok = $false; sourcePath = $InputFile; error = "$($_.Exception.Message) (line $lineNo)" }
}
finally {
    foreach ($tmp in @($tempScriptPath, $tempRawJsonPath, $tempStepPath, $tempFinalJsonPath)) {
        if (-not [string]::IsNullOrWhiteSpace($tmp) -and (Test-Path -LiteralPath $tmp -PathType Leaf)) {
            try { [System.IO.File]::Delete($tmp) } catch { }
        }
    }
}
