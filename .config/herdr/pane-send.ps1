# Herdr send pane: pick where the focused pane goes, in fzf.
#   + new tab / + new workspace, or an existing tab (Enter: split right, Ctrl+D: split down;
#   the target tab is balanced afterwards with pane-balance.ps1). Focus follows the pane;
#   prefix+; (last_pane) goes back. Bound in config.toml as a popup command (prefix+alt+m).
# Dry run without the UI: pane-send.ps1 -List   (prints the choices)
param([switch]$List)
$ErrorActionPreference = 'Stop'
[Console]::OutputEncoding = [Text.Encoding]::UTF8
$OutputEncoding = New-Object Text.UTF8Encoding($false)  # no BOM: a BOM corrupts the first fzf row
$herdr = if ($env:HERDR_BIN_PATH -and (Test-Path $env:HERDR_BIN_PATH)) { $env:HERDR_BIN_PATH } else { 'herdr' }

$workspaces = @((& $herdr workspace list | ConvertFrom-Json).result.workspaces)
$fw = $workspaces | Where-Object focused | Select-Object -First 1
$panes = @((& $herdr pane list | ConvertFrom-Json).result.panes)
$src = $panes | Where-Object { $_.focused -and $_.workspace_id -eq $fw.workspace_id } | Select-Object -First 1
if (-not $src) { exit 0 }

function Get-PaneName($p) {
    $n = @($p.label, $p.terminal_title_stripped, $p.agent) | Where-Object { $_ } | Select-Object -First 1
    if (-not $n) { $n = $p.cwd }
    "$($p.agent) $n".Trim()
}

$tmp = Join-Path $env:TEMP 'herdr-pane-send'
Remove-Item $tmp -Recurse -Force -ErrorAction SilentlyContinue
New-Item -ItemType Directory $tmp | Out-Null
$utf8 = New-Object Text.UTF8Encoding($false)

# hidden: 1 = target (new-tab | new-workspace | tab id), 2 = preview file; shown: 3..
$rows = New-Object System.Collections.Generic.List[string]
$p0 = Join-Path $tmp 'new.txt'
[IO.File]::WriteAllLines($p0, [string[]]@("move $($src.pane_id) ($(Get-PaneName $src))", '', 'to a new tab (tmux break-pane) or a new workspace'), $utf8)
$rows.Add("new-tab`t$p0`t+ new tab")
$rows.Add("new-workspace`t$p0`t+ new workspace")
foreach ($w in $workspaces) {
    foreach ($t in @((& $herdr tab list --workspace $w.workspace_id | ConvertFrom-Json).result.tabs)) {
        if ($t.tab_id -eq $src.tab_id) { continue }
        $inTab = @($panes | Where-Object tab_id -eq $t.tab_id)
        $pf = Join-Path $tmp (($t.tab_id -replace '[:\\/]', '_') + '.txt')
        [IO.File]::WriteAllLines($pf, [string[]](@("$($w.label) / $($t.label)  ($($t.tab_id))", '') +
            @($inTab | ForEach-Object { '  {0,-8} {1}  {2}' -f $_.pane_id, (Get-PaneName $_), $_.cwd })), $utf8)
        $rows.Add(("{0}`t{1}`t{2} / {3}`t({4} panes)" -f $t.tab_id, $pf, $w.label, $t.label, $inTab.Count))
    }
}

if ($List) { $rows | ForEach-Object { ($_ -split "`t")[0, 2, 3] -join '  ' }; exit 0 }

$out = @($rows | fzf --delimiter "`t" --with-nth '3..' --layout reverse --border `
    --prompt "move $($src.pane_id) to> " --expect 'ctrl-d' `
    --header 'Enter: new tab/workspace, or join a tab on the right   Ctrl+D: join below   Esc: cancel' `
    --preview 'type {2}' --preview-window 'down,40%')
if ($out.Count -lt 2 -or -not $out[1]) { exit 0 }
$split = if ($out[0] -eq 'ctrl-d') { 'down' } else { 'right' }
$target = ($out[1] -split "`t")[0]

switch ($target) {
    'new-tab'       { & $herdr pane move $src.pane_id --new-tab --focus | Out-Null }
    'new-workspace' { & $herdr pane move $src.pane_id --new-workspace --focus | Out-Null }
    default {
        $r = & $herdr pane move $src.pane_id --tab $target --split $split --focus | ConvertFrom-Json
        $moved = $r.result.move_result.pane.pane_id
        if ($moved) { & pwsh -NoProfile -File (Join-Path $PSScriptRoot 'pane-balance.ps1') -Pane $moved }
    }
}
