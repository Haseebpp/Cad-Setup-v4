<#
.SYNOPSIS
    Generates (or checks for drift in) docs\COMMANDS.md from all active AutoLISP
    commands, consolidated aliases, and .NET CommandMethod / LispFunction exports.

.PARAMETER Check
    Do not write docs\COMMANDS.md; compare generated output against the existing
    file and exit with code 1 if stale.

.EXAMPLE
    powershell -ExecutionPolicy Bypass -File .\setup\Generate-CommandIndex.ps1

.EXAMPLE
    powershell -ExecutionPolicy Bypass -File .\setup\Generate-CommandIndex.ps1 -Check
#>
[CmdletBinding()]
param(
    [switch]$Check
)

$ErrorActionPreference = 'Stop'
$repoRoot = Split-Path -Parent $PSScriptRoot
$outPath  = Join-Path $repoRoot 'docs\COMMANDS.md'

function Clean-Desc([string]$raw) {
    if ([string]::IsNullOrWhiteSpace($raw)) { return '' }
    $s = $raw.Trim()
    $s = $s -replace '^;+\s*', ''
    $s = $s -replace '\|', '\|'
    return $s.Trim()
}

function Extract-LispDesc([string[]]$lines, [int]$idx, [string]$cmdName) {
    $line = $lines[$idx]
    # 1. Trailing inline comment on the defun line (outside quoted strings)
    $inStr = $false; $esc = $false; $semi = -1
    for ($c = 0; $c -lt $line.Length; $c++) {
        $ch = $line[$c]
        if ($inStr) {
            if ($esc) { $esc = $false }
            elseif ($ch -eq '\') { $esc = $true }
            elseif ($ch -eq '"') { $inStr = $false }
        } else {
            if ($ch -eq '"') { $inStr = $true }
            elseif ($ch -eq ';') { $semi = $c; break }
        }
    }
    if ($semi -ge 0) {
        $d = Clean-Desc ($line.Substring($semi))
        # Strip leading "CMD -> " / "CMD : " noise
        $d = $d -replace ("^(?i)" + [regex]::Escape($cmdName) + "\s*(->|:|-)\s*"), ''
        if ($d) { return $d }
    }

    # 2. Immediately preceding single comment line (skip separator banners)
    for ($p = $idx - 1; $p -ge [Math]::Max(0, $idx - 3); $p--) {
        $prev = $lines[$p].Trim()
        if ($prev -eq '') { break }
        if ($prev -match '^;+\s*[=\-]{4,}\s*$') { break }
        if ($prev -match '^;+') {
            $d = Clean-Desc $prev
            if ($d -and $d -notmatch '^(Command Aliases|Short alias|Alias for|Requires|Suite|Layer)') {
                $d = $d -replace ("^(?i)" + [regex]::Escape($cmdName) + "\s*(->|:|-)\s*"), ''
                return $d
            }
        } else {
            break
        }
    }

    # 3. Single-line delegating alias fallback: (defun c:FOO () (c:BAR))
    if ($line -match '\(\s*c:([^\s\(\)]+)\s*\)') {
        $target = $Matches[1].ToUpperInvariant()
        if ($target -ne $cmdName.ToUpperInvariant()) {
            return "Alias for ``$target``"
        }
    }
    return ''
}

# Collect active LISP files
$lspFiles = Get-ChildItem -Path $repoRoot -Recurse -Filter '*.lsp' | Where-Object {
    $rel = $_.FullName.Substring($repoRoot.Length + 1)
    $rel -notmatch '^(Roaming|Temp|ErrorReports|templates|tests|docs)\\' -and
    $rel -notmatch '\\(_Archive|Config|Logs|UI|templates|tests|bin|obj)\\' -and
    $rel -notmatch '^config\\settings\.local\.lsp$'
} | Sort-Object { $_.FullName.Substring($repoRoot.Length + 1).Replace('\', '/') }

$primaryGroups = [System.Collections.Generic.List[object]]::new()
$aliasRows     = [System.Collections.Generic.List[object]]::new()
$totalLispCmds = 0

foreach ($f in $lspFiles) {
    $rel = $f.FullName.Substring($repoRoot.Length + 1).Replace('\', '/')
    $lines = Get-Content $f.FullName
    $fileCmds = [System.Collections.Generic.List[object]]::new()

    for ($i = 0; $i -lt $lines.Count; $i++) {
        if ($lines[$i] -match '^\s*\(defun\s+c:([^\s\(\)]+)') {
            $cmd = $Matches[1]
            $desc = Extract-LispDesc $lines $i $cmd
            $row = [PSCustomObject]@{
                Command = $cmd
                Line    = $i + 1
                Desc    = $desc
                RelPath = $rel
            }
            $totalLispCmds++
            if ($rel -eq 'Commands/99_Aliases.lsp') {
                $aliasRows.Add($row)
            } else {
                $fileCmds.Add($row)
            }
        }
    }

    if ($fileCmds.Count -gt 0) {
        $primaryGroups.Add([PSCustomObject]@{
            RelPath  = $rel
            Commands = $fileCmds
        })
    }
}

# Collect .NET CommandMethod and LispFunction exports
$csFiles = Get-ChildItem (Join-Path $repoRoot 'DotNet') -Filter 'DotNet_*.cs' | Sort-Object Name
$netCmds  = [System.Collections.Generic.List[object]]::new()
$netFuncs = [System.Collections.Generic.List[object]]::new()

foreach ($cs in $csFiles) {
    $rel = 'DotNet/' + $cs.Name
    $lines = Get-Content $cs.FullName
    for ($i = 0; $i -lt $lines.Count; $i++) {
        $ln = $lines[$i]
        if ($ln -match '\[CommandMethod\(([^\]]+)\)\]') {
            $argStr = $Matches[1]
            $qMatches = [regex]::Matches($argStr, '"([^"]+)"')
            $cmdName = if ($qMatches.Count -ge 2) { $qMatches[1].Groups[1].Value }
                       elseif ($qMatches.Count -eq 1) { $qMatches[0].Groups[1].Value }
                       else { $argStr }
            $netCmds.Add([PSCustomObject]@{
                Name    = $cmdName
                RelPath = $rel
                Line    = $i + 1
            })
        }
        if ($ln -match '\[LispFunction\(\s*"([^"]+)"\s*\)\]') {
            $netFuncs.Add([PSCustomObject]@{
                Name    = $Matches[1]
                RelPath = $rel
                Line    = $i + 1
            })
        }
    }
}

# Render deterministic Markdown (LF line endings)
$sb = New-Object System.Text.StringBuilder
$null = $sb.AppendLine('# Cad-Setup-v4: Command & API Reference')
$null = $sb.AppendLine('')
$null = $sb.AppendLine('> **Auto-generated** by `setup/Generate-CommandIndex.ps1` (verified automatically by `setup/Verify-CadSetup.ps1`). Do not hand-edit.')
$null = $sb.AppendLine('')
$null = $sb.AppendLine("## Summary")
$null = $sb.AppendLine('')
$null = $sb.AppendLine("- **AutoLISP Commands (`c:*`):** $totalLispCmds ($($totalLispCmds - $aliasRows.Count) module commands + $($aliasRows.Count) consolidated aliases in ``Commands/99_Aliases.lsp``)")
$null = $sb.AppendLine("- **.NET AutoCAD Commands (`[CommandMethod]`):** $($netCmds.Count)")
$null = $sb.AppendLine("- **.NET AutoLISP Bridges (`[LispFunction]`):** $($netFuncs.Count)")
$null = $sb.AppendLine('')
$null = $sb.AppendLine('---')
$null = $sb.AppendLine('')
$null = $sb.AppendLine('## 1. AutoLISP Commands by Module')
$null = $sb.AppendLine('')

foreach ($grp in $primaryGroups) {
    $null = $sb.AppendLine("### ``$($grp.RelPath)``")
    $null = $sb.AppendLine('')
    $null = $sb.AppendLine('| Command | Line | Description |')
    $null = $sb.AppendLine('| :--- | ---: | :--- |')
    foreach ($r in $grp.Commands) {
        $d = if ($r.Desc) { $r.Desc } else { '—' }
        $cmdEsc = $r.Command -replace '\|', '\|'
        $null = $sb.AppendLine("| ``$cmdEsc`` | L$($r.Line) | $d |")
    }
    $null = $sb.AppendLine('')
}

$null = $sb.AppendLine('---')
$null = $sb.AppendLine('')
$null = $sb.AppendLine('## 2. Consolidated Aliases & Overrides (`Commands/99_Aliases.lsp`)')
$null = $sb.AppendLine('')
$null = $sb.AppendLine('| Alias | Line | Action / Target |')
$null = $sb.AppendLine('| :--- | ---: | :--- |')
foreach ($r in $aliasRows) {
    $d = if ($r.Desc) { $r.Desc } else { '—' }
    $cmdEsc = $r.Command -replace '\|', '\|'
    $null = $sb.AppendLine("| ``$cmdEsc`` | L$($r.Line) | $d |")
}
$null = $sb.AppendLine('')

$null = $sb.AppendLine('---')
$null = $sb.AppendLine('')
$null = $sb.AppendLine('## 3. .NET AutoCAD Commands (`[CommandMethod]`)')
$null = $sb.AppendLine('')
$null = $sb.AppendLine('| Command | Source Module | Line |')
$null = $sb.AppendLine('| :--- | :--- | ---: |')
foreach ($r in $netCmds) {
    $null = $sb.AppendLine("| ``$($r.Name)`` | ``$($r.RelPath)`` | L$($r.Line) |")
}
$null = $sb.AppendLine('')

$null = $sb.AppendLine('## 4. .NET AutoLISP Bridges (`[LispFunction]`)')
$null = $sb.AppendLine('')
$null = $sb.AppendLine('| LISP Function | Source Module | Line |')
$null = $sb.AppendLine('| :--- | :--- | ---: |')
foreach ($r in $netFuncs) {
    $null = $sb.AppendLine("| ``$($r.Name)`` | ``$($r.RelPath)`` | L$($r.Line) |")
}

$generated = ($sb.ToString() -replace "`r`n", "`n")
$utf8NoBom = New-Object System.Text.UTF8Encoding($false)

if ($Check) {
    if (-not (Test-Path $outPath)) {
        Write-Host "[FAIL] docs\COMMANDS.md is missing. Run .\setup\Generate-CommandIndex.ps1 to create it." -ForegroundColor Red
        exit 1
    }
    $existing = ([System.IO.File]::ReadAllText($outPath) -replace "`r`n", "`n")
    if ($existing -ne $generated) {
        Write-Host "[FAIL] docs\COMMANDS.md is out of date. Run .\setup\Generate-CommandIndex.ps1 to regenerate it." -ForegroundColor Red
        exit 1
    }
    Write-Host "[PASS] docs\COMMANDS.md is up to date ($totalLispCmds LISP commands, $($netCmds.Count) .NET commands, $($netFuncs.Count) .NET LISP bridges)." -ForegroundColor Green
    exit 0
} else {
    $dir = Split-Path -Parent $outPath
    if (-not (Test-Path $dir)) { New-Item -ItemType Directory -Path $dir -Force | Out-Null }
    [System.IO.File]::WriteAllText($outPath, $generated, $utf8NoBom)
    Write-Host "[OK] Generated docs\COMMANDS.md ($totalLispCmds LISP commands, $($netCmds.Count) .NET commands, $($netFuncs.Count) .NET LISP bridges)." -ForegroundColor Green
}
