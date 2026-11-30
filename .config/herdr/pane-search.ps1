# Herdr pane search: fuzzy-search the recent output of every pane in fzf,
# Enter jumps to the pane that printed the selected line, Esc cancels.
# Bound in config.toml as a popup command (prefix+alt+s).
# Dry run without the UI: pane-search.ps1 -Filter "text" (prints matches only).
param(
    [int]$Lines = 300,
    [string]$Filter
)
$ErrorActionPreference = 'Stop'
[Console]::OutputEncoding = [Text.Encoding]::UTF8
$OutputEncoding = New-Object Text.UTF8Encoding($false)  # no BOM: a BOM corrupts the first fzf row

$panes = (herdr pane list | ConvertFrom-Json).result.panes
if (-not $panes) { Write-Host 'No panes.'; Start-Sleep -Seconds 1; exit 0 }

$wsLabel = @{}
$tabLabel = @{}
foreach ($w in (herdr workspace list | ConvertFrom-Json).result.workspaces) {
    $wsLabel[$w.workspace_id] = $w.label
    foreach ($t in (herdr tab list --workspace $w.workspace_id | ConvertFrom-Json).result.tabs) {
        $tabLabel[$t.tab_id] = $t.label
    }
}

# One text file per pane, so the preview can show the context around the match.
$tmp = Join-Path $env:TEMP 'herdr-pane-search'
Remove-Item $tmp -Recurse -Force -ErrorAction SilentlyContinue
New-Item -ItemType Directory $tmp | Out-Null
$utf8 = New-Object Text.UTF8Encoding($false)

# Each `herdr pane read` takes 0.2-2 s (agent panes are slow), so read all panes in parallel.
$texts = @{}
$panes | ForEach-Object -ThrottleLimit 16 -Parallel {
    [pscustomobject]@{ Id = $_.pane_id; Text = @(herdr pane read $_.pane_id --source recent-unwrapped --lines $using:Lines 2>$null) }
} | ForEach-Object { $texts[$_.Id] = $_.Text }

$rows = foreach ($p in $panes) {
    $text = @($texts[$p.pane_id])
    if ($text.Count -eq 0) { continue }
    $file = Join-Path $tmp (($p.pane_id -replace '[:\\/]', '_') + '.txt')
    [IO.File]::WriteAllLines($file, [string[]]$text, $utf8)

    $ws = $wsLabel[$p.workspace_id]; if (-not $ws) { $ws = $p.workspace_id }
    $tab = $tabLabel[$p.tab_id]; if (-not $tab) { $tab = $p.tab_id }
    $name = $p.label
    if (-not $name) { $name = $p.terminal_title_stripped }
    if (-not $name) { $name = $p.agent }
    if (-not $name) { $name = $p.pane_id }
    $where = "$ws/$tab $name"

    for ($i = 0; $i -lt $text.Count; $i++) {
        $line = ($text[$i] -replace "`t", ' ').Trim()
        if ($line.Length -lt 3) { continue }
        # hidden columns: 1 = file, 2 = line number, 3 = pane id; shown: 4 = where, 5 = text
        "{0}`t{1}`t{2}`t{3}`t{4}" -f $file, ($i + 1), $p.pane_id, $where, $line
    }
}
if (-not $rows) { Write-Host 'No pane output.'; Start-Sleep -Seconds 1; exit 0 }

if ($Filter) {
    $rows | fzf --delimiter "`t" --with-nth '4..' --filter $Filter |
        ForEach-Object { $c = $_ -split "`t"; '{0}  [{1}]  {2}' -f $c[2], $c[3], $c[4] }
    exit 0
}

$selected = $rows | fzf --delimiter "`t" --with-nth '4..' --tac `
    --layout reverse --border --prompt 'pane text> ' `
    --header 'Enter: jump to pane  Esc: cancel  (type to filter; newest lines first)' `
    --preview 'type {1}' --preview-window 'down,50%,wrap,+{2}/2'

if (-not $selected) { exit 0 }
$paneId = ($selected -split "`t")[2]
$target = $panes | Where-Object pane_id -eq $paneId
herdr workspace focus $target.workspace_id | Out-Null
herdr tab focus $target.tab_id | Out-Null

# herdr has no "focus pane by id", so step toward the target with directional focus.
for ($n = 0; $n -lt 12; $n++) {
    $layout = (herdr pane layout --pane $paneId | ConvertFrom-Json).result.layout
    $cur = $layout.focused_pane_id
    if ($cur -eq $paneId) { break }
    $c = ($layout.panes | Where-Object pane_id -eq $cur).rect
    $t = ($layout.panes | Where-Object pane_id -eq $paneId).rect
    if (-not $c -or -not $t) { break }
    $dir = if ($t.x -ge $c.x + $c.width) { 'right' }
           elseif ($t.x + $t.width -le $c.x) { 'left' }
           elseif ($t.y -ge $c.y + $c.height) { 'down' }
           else { 'up' }
    herdr pane focus --direction $dir --pane $cur | Out-Null
}
