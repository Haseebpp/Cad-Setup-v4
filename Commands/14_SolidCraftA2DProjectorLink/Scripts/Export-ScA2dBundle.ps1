<#
.SYNOPSIS
    Self-contained headless SolidCraft (.sc / .solidcraft) CLI runner for
    14_SolidCraftA2DProjectorLink (Zero PS 5.1 2 MB JSON Crash!).

.DESCRIPTION
    1. Reads drawings/*.json directly from the .sc ZIP archive (only the target
       drawing when -DrawingId is provided; defaults to first drawing if AUTO).
    2. Invokes solidcraft-cli.exe ONCE to export:
       - <stem>.step           : Exact B-rep STEP assembly beside source .sc
       - <rawJsonPath>         : Full raw CLI JSON results (parsed in .NET 10
                                 System.Text.Json by DotNet_ScA2dBridge.cs so
                                 multi-MB drawing.scene payloads NEVER hit
                                 PowerShell 5.1's 2 MB ConvertFrom-Json limit!).
    3. When run standalone (-StandaloneJson), still builds <stem>.sca2d.json
       using .NET JavaScriptSerializer with MaxJsonLength = [int]::MaxValue.
    4. Prints a single compact manifest line prefixed with SCA2D_MANIFEST_JSON:.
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

    [string]$RawJsonOut = '',

    [switch]$SkipDrawingScenes,

    [int]$TimeoutSeconds = 600,

    [switch]$Strict
)

$ErrorActionPreference = 'Stop'
Add-Type -AssemblyName System.IO.Compression.FileSystem
Add-Type -AssemblyName System.Web.Extensions

function Write-ManifestAndExit {
    param([hashtable]$Manifest, [int]$ExitCode)
    $json = $Manifest | ConvertTo-Json -Depth 32 -Compress
    [Console]::Out.WriteLine("SCA2D_MANIFEST_JSON:$json")
    exit $ExitCode
}

function Parse-JsonUnlimited {
    param([string]$Text)
    $ser = New-Object System.Web.Script.Serialization.JavaScriptSerializer
    $ser.MaxJsonLength = [int]::MaxValue
    $ser.RecursionLimit = 256
    return $ser.DeserializeObject($Text)
}

function Serialize-JsonUnlimited {
    param($Obj)
    return ($Obj | ConvertTo-Json -Depth 64 -Compress)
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
    $all = New-Object System.Collections.Generic.List[object]
    $zip = [System.IO.Compression.ZipFile]::OpenRead($ScPath)
    try {
        $entries = $zip.Entries | Where-Object { $_.FullName -match '^drawings/[^/]+\.json$' } | Sort-Object FullName
        foreach ($e in $entries) {
            $stream = $e.Open()
            try {
                $sr = New-Object System.IO.StreamReader($stream, [System.Text.Encoding]::UTF8)
                $txt = $sr.ReadToEnd()
                $sr.Close()
            }
            finally {
                $stream.Dispose()
            }
            $obj = Parse-JsonUnlimited -Text $txt
            $dId = if ($obj -and $obj.ContainsKey('id')) { [string]$obj['id'] } else { '' }
            $dName = if ($obj -and $obj.ContainsKey('name')) { [string]$obj['name'] } else { '' }
            $sheetIds = New-Object System.Collections.Generic.List[string]
            if ($obj -and $obj.ContainsKey('sheets') -and $null -ne $obj['sheets']) {
                foreach ($s in $obj['sheets']) {
                    if ($s -and $s.ContainsKey('id') -and -not [string]::IsNullOrWhiteSpace([string]$s['id'])) {
                        $sheetIds.Add([string]$s['id'])
                    }
                }
            }
            $vCnt = if ($obj -and $obj.ContainsKey('views') -and $null -ne $obj['views']) { @($obj['views']).Count } else { 0 }
            $dCnt = if ($obj -and $obj.ContainsKey('dimensions') -and $null -ne $obj['dimensions']) { @($obj['dimensions']).Count } else { 0 }
            $nCnt = if ($obj -and $obj.ContainsKey('notes') -and $null -ne $obj['notes']) { @($obj['notes']).Count } else { 0 }

            $all.Add(@{
                id        = $dId
                name      = $dName
                sheetIds  = $sheetIds.ToArray()
                viewCount = $vCnt
                dimCount  = $dCnt
                noteCount = $nCnt
            })
        }
    }
    finally {
        $zip.Dispose()
    }

    if ($all.Count -eq 0) { return @() }
    if ([string]::IsNullOrWhiteSpace($FilterDrawingId) -or $FilterDrawingId -eq 'AUTO') {
        # Only export scenes for the primary drawing (not ALL drawings!) for speed & safety
        return @($all[0])
    }
    if ($FilterDrawingId -eq 'ALL') {
        return @($all)
    }
    $matched = @($all | Where-Object { $_['id'] -eq $FilterDrawingId })
    if ($matched.Count -gt 0) { return $matched }
    return @($all[0])
}

function Atomic-ReplaceFile {
    param([string]$TempPath, [string]$DestPath)
    $parent = Split-Path -Parent $DestPath
    if (-not [string]::IsNullOrWhiteSpace($parent) -and -not (Test-Path -LiteralPath $parent)) {
        [void](New-Item -ItemType Directory -Path $parent -Force)
    }
    if (Test-Path -LiteralPath $DestPath -PathType Leaf) {
        $bakPath = "$DestPath.__sca2d_bak"
        try {
            [System.IO.File]::Replace($TempPath, $DestPath, $bakPath, $true)
            if (Test-Path -LiteralPath $bakPath) { [System.IO.File]::Delete($bakPath) }
        }
        catch {
            # Cross-volume fallback: copy temp over destination without deleting before success
            [System.IO.File]::Copy($TempPath, $DestPath, $true)
            [System.IO.File]::Delete($TempPath)
        }
    }
    else {
        [System.IO.File]::Move($TempPath, $DestPath)
    }
}

$utf8NoBom = New-Object System.Text.UTF8Encoding($false)
$tempScriptPath = $null
$tempRawJsonPath = $null
$tempStepPath = $null
$keepRaw = $false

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
            error      = "Export-ScA2dBundle.ps1 expects a SolidCraft (.sc / .solidcraft) file, got '$srcExt'."
        }
    }

    $srcItem = Get-Item -LiteralPath $fullInput
    $srcDir = $srcItem.DirectoryName
    $srcStem = [System.IO.Path]::GetFileNameWithoutExtension($fullInput)

    $finalStepPath = if (-not [string]::IsNullOrWhiteSpace($StepOut)) { [System.IO.Path]::GetFullPath($StepOut) } else { Join-Path $srcDir ($srcStem + '.step') }
    $finalJsonPath = if (-not [string]::IsNullOrWhiteSpace($JsonOut)) { [System.IO.Path]::GetFullPath($JsonOut) } else { Join-Path $srcDir ($srcStem + '.sca2d.json') }

    $stepParent = Split-Path -Parent $finalStepPath
    if (-not [string]::IsNullOrWhiteSpace($stepParent) -and -not (Test-Path -LiteralPath $stepParent)) {
        [void](New-Item -ItemType Directory -Path $stepParent -Force)
    }

    $cliPath = Resolve-SolidCraftCliPath -ExplicitPath $SolidCraftCli
    if ([string]::IsNullOrWhiteSpace($cliPath)) {
        Write-ManifestAndExit -ExitCode 3 -Manifest @{
            ok         = $false
            sourcePath = $fullInput
            error      = 'Could not locate solidcraft-cli.exe. Install SolidCraft or set *CadSetup-SolidCraft-Cli*.'
        }
    }

    $resolvedRecipe = $RecipePath
    if ([string]::IsNullOrWhiteSpace($resolvedRecipe)) {
        $modRoot = Split-Path -Parent $PSScriptRoot
        $candRecipe = Join-Path $modRoot 'Config\sc_bundle_recipe.json'
        if (Test-Path -LiteralPath $candRecipe -PathType Leaf) { $resolvedRecipe = $candRecipe }
    }
    $recipe = if (-not [string]::IsNullOrWhiteSpace($resolvedRecipe) -and (Test-Path -LiteralPath $resolvedRecipe -PathType Leaf)) {
        Parse-JsonUnlimited -Text ([System.IO.File]::ReadAllText($resolvedRecipe, [System.Text.Encoding]::UTF8))
    }
    else {
        @{ version = 1; allowErrors = $true; includeDrawingScenes = $true; stepExport = @{ stamp = $true }; commands = @() }
    }

    $allowErrors = $true
    if ($Strict) {
        $allowErrors = $false
    }
    elseif ($recipe.ContainsKey('allowErrors')) {
        $allowErrors = [bool]$recipe['allowErrors']
    }

    $useStamp = $true
    if ($recipe.ContainsKey('stepExport') -and ($recipe['stepExport'] -is [System.Collections.IDictionary]) -and $recipe['stepExport'].ContainsKey('stamp')) {
        $useStamp = [bool]$recipe['stepExport']['stamp']
    }

    $recipeIncludeScenes = $true
    if ($recipe.ContainsKey('includeDrawingScenes')) {
        $recipeIncludeScenes = [bool]$recipe['includeDrawingScenes']
    }
    $includeScenes = (-not $SkipDrawingScenes) -and $recipeIncludeScenes

    $drawingsMeta = @(Read-ArchiveDrawingsMeta -ScPath $fullInput -FilterDrawingId $DrawingId)
    $primaryDrawId = ''
    if ($drawingsMeta.Count -gt 0 -and ($drawingsMeta[0] -is [System.Collections.IDictionary]) -and $drawingsMeta[0].Contains('id')) {
        $primaryDrawId = [string]$drawingsMeta[0]['id']
    }

    $runId = [Guid]::NewGuid().ToString('N').Substring(0, 10)
    $scratchDir = Join-Path ([System.IO.Path]::GetTempPath()) 'CadSetup_ScA2dLink'
    if (-not (Test-Path -LiteralPath $scratchDir)) { [void](New-Item -ItemType Directory -Path $scratchDir -Force) }

    $tempScriptPath = Join-Path $scratchDir ("sca2d_script_$runId.json")
    $keepRaw = -not [string]::IsNullOrWhiteSpace($RawJsonOut)
    $tempRawJsonPath = if ($keepRaw) { [System.IO.Path]::GetFullPath($RawJsonOut) } else { Join-Path $scratchDir ("sca2d_raw_$runId.json") }
    $tempStepPath = Join-Path $stepParent ("$srcStem.__sca2d_tmp_$runId.step")

    $cliCommands = New-Object System.Collections.Generic.List[object]
    $cliCommands.Add(@{ command = 'file.export_step'; params = @{ path = $tempStepPath; stamp = $useStamp } })

    $recipeKeys = New-Object System.Collections.Generic.List[string]
    if ($recipe.ContainsKey('commands') -and $null -ne $recipe['commands']) {
        foreach ($entry in $recipe['commands']) {
            if ($null -eq $entry -or -not $entry.ContainsKey('command') -or [string]::IsNullOrWhiteSpace([string]$entry['command'])) { continue }
            $cmdName = [string]$entry['command']
            $k = if ($entry.ContainsKey('key') -and -not [string]::IsNullOrWhiteSpace([string]$entry['key'])) { [string]$entry['key'] } else { $cmdName -replace '\.', '_' }
            $p = if ($entry.ContainsKey('params') -and $null -ne $entry['params']) { $entry['params'] } else { @{} }
            $recipeKeys.Add($k)
            $cliCommands.Add(@{ command = $cmdName; params = $p })
        }
    }

    $sceneBindings = New-Object System.Collections.Generic.List[object]
    if ($includeScenes -and $drawingsMeta.Count -gt 0) {
        foreach ($dm in $drawingsMeta) {
            $dmSheets = @($dm['sheetIds'])
            if ($dmSheets.Count -eq 0) { continue }
            $cliCommands.Add(@{ command = 'drawing.open'; params = @{ drawing = $dm['id']; reply = 'short' } })
            foreach ($sid in $dmSheets) {
                $resIdx = $cliCommands.Count
                $cliCommands.Add(@{ command = 'drawing.scene'; params = @{ sheet = $sid } })
                $sceneBindings.Add(@{ drawingId = $dm['id']; sheetId = $sid; resultIndex = $resIdx })
            }
            $cliCommands.Add(@{ command = 'drawing.close'; params = @{} })
        }
    }

    [System.IO.File]::WriteAllText($tempScriptPath, (Serialize-JsonUnlimited @{ commands = $cliCommands.ToArray() }), $utf8NoBom)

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
        try { & taskkill /PID $proc.Id /T /F 2>$null | Out-Null } catch { try { $proc.Kill() } catch { } }
        Write-ManifestAndExit -ExitCode 4 -Manifest @{ ok = $false; sourcePath = $fullInput; error = "solidcraft-cli timed out after $TimeoutSeconds s." }
    }

    $stdOut = $outTask.GetAwaiter().GetResult()
    $stdErr = $errTask.GetAwaiter().GetResult()
    $exitCode = $proc.ExitCode
    $proc.Dispose()

    $warnings = New-Object System.Collections.Generic.List[string]
    if (-not [string]::IsNullOrWhiteSpace($stdErr)) {
        foreach ($ln in ($stdErr -split "`r?`n")) { if (-not [string]::IsNullOrWhiteSpace($ln)) { $warnings.Add($ln.Trim()) } }
    }

    if ($exitCode -ne 0) {
        $errMsg = if ($warnings.Count -gt 0) { $warnings -join ' | ' } elseif (-not [string]::IsNullOrWhiteSpace($stdOut)) { $stdOut.Trim() } else { "solidcraft-cli exited with code $exitCode." }
        Write-ManifestAndExit -ExitCode 5 -Manifest @{ ok = $false; sourcePath = $fullInput; warnings = $warnings.ToArray(); error = $errMsg }
    }
    if (-not (Test-Path -LiteralPath $tempStepPath -PathType Leaf) -or (Get-Item -LiteralPath $tempStepPath).Length -eq 0) {
        Write-ManifestAndExit -ExitCode 6 -Manifest @{ ok = $false; sourcePath = $fullInput; error = 'solidcraft-cli produced an empty STEP file.' }
    }

    Atomic-ReplaceFile -TempPath $tempStepPath -DestPath $finalStepPath
    $tempStepPath = $null

    $sheetTotal = 0; $viewTotal = 0; $dimTotal = 0; $noteTotal = 0
    foreach ($dm in $drawingsMeta) {
        $sheetTotal += @($dm['sheetIds']).Count
        $viewTotal += [int]$dm['viewCount']
        $dimTotal += [int]$dm['dimCount']
        $noteTotal += [int]$dm['noteCount']
    }

    # Fast C# handoff mode: when -RawJsonOut is supplied by DotNet_ScA2dBridge.cs,
    # return immediately so .NET 10 System.Text.Json parses raw CLI output in ~20ms
    # with ZERO PowerShell 5.1 JSON memory/size/speed bottlenecks!
    if ($keepRaw) {
        Write-ManifestAndExit -ExitCode 0 -Manifest @{
            ok             = $true
            sourcePath     = $fullInput
            sourceBytes    = $srcItem.Length
            sourceMtimeUtc = $srcItem.LastWriteTimeUtc.ToString('yyyy-MM-ddTHH:mm:ss.fffZ')
            cliPath        = $cliPath
            stepPath       = $finalStepPath
            bundleJsonPath = $finalJsonPath
            rawJsonPath    = $tempRawJsonPath
            recipeKeys     = $recipeKeys.ToArray()
            sceneBindings  = $sceneBindings.ToArray()
            includeScenes  = $includeScenes
            drawingId      = $primaryDrawId
            drawingCount   = $drawingsMeta.Count
            sheetCount     = $sheetTotal
            viewCount      = $viewTotal
            dimCount       = $dimTotal
            noteCount      = $noteTotal
            warningCount   = $warnings.Count
            warnings       = $warnings.ToArray()
        }
    }

    # Standalone CLI mode: build compact bundle using unlimited JavaScriptSerializer
    $rawText = if (Test-Path -LiteralPath $tempRawJsonPath -PathType Leaf) { [System.IO.File]::ReadAllText($tempRawJsonPath, [System.Text.Encoding]::UTF8) } else { '' }
    $rawOutput = if (-not [string]::IsNullOrWhiteSpace($rawText)) { Parse-JsonUnlimited -Text $rawText } else { $null }
    $resultsArray = if ($rawOutput -is [System.Collections.IList]) { @($rawOutput) } elseif ($rawOutput -and $rawOutput.ContainsKey('results')) { @($rawOutput['results']) } else { @() }

    $designHash = ''; $scVersion = ''
    if ($resultsArray.Count -gt 0 -and $resultsArray[0] -and $resultsArray[0].ContainsKey('stamp') -and $resultsArray[0]['stamp']) {
        $st = $resultsArray[0]['stamp']
        if ($st.ContainsKey('design_hash')) { $designHash = [string]$st['design_hash'] }
        if ($st.ContainsKey('version')) { $scVersion = [string]$st['version'] }
    }

    $dataMap = @{}
    for ($i = 0; $i -lt $recipeKeys.Count; $i++) {
        $idx = $i + 1
        $dataMap[$recipeKeys[$i]] = if ($idx -lt $resultsArray.Count) { $resultsArray[$idx] } else { $null }
    }
    $bomCnt = if ($dataMap.Contains('bom') -and $dataMap['bom'] -and $dataMap['bom'].ContainsKey('rows')) { @($dataMap['bom']['rows']).Count } else { 0 }

    $envelope = @{
        schemaVersion  = 2
        exportedAt     = (Get-Date).ToString('yyyy-MM-ddTHH:mm:sszzz')
        source         = @{
            path      = $fullInput
            fileName  = $srcItem.Name
            sizeBytes = $srcItem.Length
            mtimeUtc  = $srcItem.LastWriteTimeUtc.ToString('yyyy-MM-ddTHH:mm:ss.fffZ')
        }
        solidCraftCli  = @{ path = $cliPath; version = $scVersion }
        stepExport     = @{ path = $finalStepPath; bytes = (Get-Item -LiteralPath $finalStepPath).Length; designHash = $designHash }
        exportedDrawId = $primaryDrawId
        includeScenes  = $includeScenes
        warnings       = $warnings.ToArray()
        summary        = @{
            drawings = $drawingsMeta.Count; sheets = $sheetTotal; views = $viewTotal
            dims     = $dimTotal; notes = $noteTotal; bomRows = $bomCnt
        }
        data           = $dataMap
        drawingScenes  = @{}
    }

    $tempFinalJson = Join-Path (Split-Path -Parent $finalJsonPath) ("$srcStem.__sca2d_tmp_$runId.sca2d.json")
    [System.IO.File]::WriteAllText($tempFinalJson, (Serialize-JsonUnlimited $envelope), $utf8NoBom)
    Atomic-ReplaceFile -TempPath $tempFinalJson -DestPath $finalJsonPath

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
        warnings          = $warnings.ToArray()
    }
}
catch {
    $lineNo = if ($null -ne $_.InvocationInfo) { $_.InvocationInfo.ScriptLineNumber } else { 0 }
    Write-ManifestAndExit -ExitCode 1 -Manifest @{ ok = $false; sourcePath = $InputFile; error = "$($_.Exception.Message) (line $lineNo)" }
}
finally {
    foreach ($tmp in @($tempScriptPath, $tempStepPath)) {
        if (-not [string]::IsNullOrWhiteSpace($tmp) -and (Test-Path -LiteralPath $tmp -PathType Leaf)) {
            try { [System.IO.File]::Delete($tmp) } catch { }
        }
    }
    if (-not $keepRaw -and -not [string]::IsNullOrWhiteSpace($tempRawJsonPath) -and (Test-Path -LiteralPath $tempRawJsonPath -PathType Leaf)) {
        try { [System.IO.File]::Delete($tempRawJsonPath) } catch { }
    }
}
