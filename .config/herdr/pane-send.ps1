# Herdr send pane: pick where the focused pane goes, in fzf.
#   + new tab / + new workspace
#   a tab  -> next to that tab's focused pane
#   a pane -> next to that pane (panes of the current tab are listed too)
#   Enter: right   Alt+Right/Left/Up/Down: right/left/above/below   Ctrl+D: below   Esc: cancel
#   (Alt, not Ctrl: Ctrl+Left/Right move by word while editing the fzf query)
# The target tab is balanced afterwards (pane-balance.ps1). Focus follows the pane;
# prefix+; (last_pane) goes back. Bound in config.toml as a popup command (prefix+alt+m).
# Dry run without the UI: pane-send.ps1 -List   (prints the choices)
# Test without the UI:    pane-send.ps1 -From w1:p3 -To pane:w1:p5 -Dir left -NoFocus
#
# herdr 0.9.5 notes: `pane move --tab <same tab>` does nothing ("changed": false), so a move
# inside the current tab goes through a temporary new tab (herdr closes it once empty).
# `pane move --split` only takes right|down; left/up = right/down, then `pane swap`.
param(
    [switch]$List,
    [string]$From,                 # tests: source pane instead of the focused one
    [string]$To,                   # tests: action instead of the fzf choice (pane:<id> | tab:<id> | new-tab)
    [ValidateSet('right', 'left', 'up', 'down')] [string]$Dir = 'right',
    [switch]$NoFocus
)
$ErrorActionPreference = 'Stop'
[Console]::OutputEncoding = [Text.Encoding]::UTF8
$OutputEncoding = New-Object Text.UTF8Encoding($false)  # no BOM: a BOM corrupts the first fzf row
$herdr = if ($env:HERDR_BIN_PATH -and (Test-Path $env:HERDR_BIN_PATH)) { $env:HERDR_BIN_PATH } else { 'herdr' }

$workspaces = @((& $herdr workspace list | ConvertFrom-Json).result.workspaces)
$fw = $workspaces | Where-Object focused | Select-Object -First 1
$panes = @((& $herdr pane list | ConvertFrom-Json).result.panes)
$src = if ($From) { $panes | Where-Object pane_id -eq $From }
       else { $panes | Where-Object { $_.focused -and $_.workspace_id -eq $fw.workspace_id } | Select-Object -First 1 }
if (-not $src) { exit 0 }
$focus = if ($NoFocus) { '--no-focus' } else { '--focus' }

function Get-PaneName($p) {
    $n = @($p.label, $p.terminal_title_stripped, $p.agent) | Where-Object { $_ } | Select-Object -First 1
    if (-not $n) { $n = $p.cwd }
    "$($p.agent) $n".Trim()
}

$tmp = Join-Path $env:TEMP 'herdr-pane-send'
Remove-Item $tmp -Recurse -Force -ErrorAction SilentlyContinue
New-Item -ItemType Directory $tmp | Out-Null
$utf8 = New-Object Text.UTF8Encoding($false)

# Tabs in order, the current tab first.
$tabs = foreach ($w in $workspaces) {
    foreach ($t in @((& $herdr tab list --workspace $w.workspace_id | ConvertFrom-Json).result.tabs)) {
        [pscustomobject]@{ Id = $t.tab_id; Label = "$($w.label) / $($t.label)"; Current = ($t.tab_id -eq $src.tab_id) }
    }
}
$tabs = @($tabs | Sort-Object @{ Expression = { -not $_.Current } }, @{ Expression = { $_.Id } })

# hidden: 1 = action, 2 = preview file or "-" (then the pane screen is shown), 3 = pane id; shown: 4..
$rows = New-Object System.Collections.Generic.List[string]
$p0 = Join-Path $tmp 'new.txt'
[IO.File]::WriteAllLines($p0, [string[]]@("move $($src.pane_id) ($(Get-PaneName $src))", '',
    'to a new tab (tmux break-pane) or a new workspace'), $utf8)
$rows.Add("new-tab`t$p0`t-`t+ new tab")
$rows.Add("new-workspace`t$p0`t-`t+ new workspace")
foreach ($t in $tabs) {
    $inTab = @($panes | Where-Object tab_id -eq $t.Id)
    $others = @($inTab | Where-Object pane_id -ne $src.pane_id)
    if ($others.Count -eq 0) { continue }
    if (-not $t.Current) {
        $pf = Join-Path $tmp (($t.Id -replace '[:\\/]', '_') + '.txt')
        [IO.File]::WriteAllLines($pf, [string[]](@("$($t.Label)  ($($t.Id))", '') +
            @($inTab | ForEach-Object { '  {0,-8} {1}  {2}' -f $_.pane_id, (Get-PaneName $_), $_.cwd })), $utf8)
        $rows.Add(("tab:{0}`t{1}`t-`t{2}`t({3} panes)" -f $t.Id, $pf, $t.Label, $inTab.Count))
    }
    foreach ($p in $others) {
        $tag = if ($t.Current) { "$($t.Label) (current)" } else { $t.Label }
        $rows.Add(("pane:{0}`t-`t{1}`t    {1}  {2}`t[{3}]" -f $p.pane_id, $p.pane_id, (Get-PaneName $p), $tag))
    }
}

if ($List) { $rows | ForEach-Object { $c = $_ -split "`t"; ($c[0], ($c[3..($c.Count - 1)] -join ' ')) -join '  ' }; exit 0 }

if ($To) {
    $action = $To; $dir = $Dir
} else {
    $out = @($rows | fzf --delimiter "`t" --with-nth '4..' --layout reverse --border `
        --prompt "move $($src.pane_id) to> " --expect 'alt-right,alt-left,alt-up,alt-down,ctrl-d' `
        --header 'Enter: right  Alt+Arrow: right/left/above/below the target  Esc: cancel' `
        --preview 'if exist {2} (type {2}) else (herdr pane read {3} --source visible)' `
        --preview-window 'down,45%')
    if ($out.Count -lt 2 -or -not $out[1]) { exit 0 }
    $dir = switch ($out[0]) { 'alt-left' { 'left' } 'alt-up' { 'up' } 'alt-down' { 'down' } 'ctrl-d' { 'down' } default { 'right' } }
    $action = ($out[1] -split "`t")[0]

    # Do the move in a detached process and close the popup now. The popup belongs to the
    # source tab: when the moved pane was alone there, herdr closes that tab (and the popup
    # with it) as soon as the pane leaves, which would kill the swap/balance/focus steps.
    Start-Process -FilePath (Get-Process -Id $PID).Path -WindowStyle Hidden -ArgumentList @(
        '-NoProfile', '-File', "`"$PSCommandPath`"", '-From', $src.pane_id, '-To', $action, '-Dir', $dir)
    exit 0
}

function Get-Id($json) { ($json | ConvertFrom-Json).result.move_result.pane.pane_id }

if ($action -eq 'new-tab') { & $herdr pane move $src.pane_id --new-tab $focus | Out-Null; exit 0 }
if ($action -eq 'new-workspace') { & $herdr pane move $src.pane_id --new-workspace $focus | Out-Null; exit 0 }

$kind, $id = $action -split ':', 2
if ($kind -eq 'tab') {
    $targetTab = $id
    $any = ($panes | Where-Object tab_id -eq $targetTab | Select-Object -First 1).pane_id
    $targetPane = (& $herdr pane layout --pane $any | ConvertFrom-Json).result.layout.focused_pane_id
} else {
    $targetPane = $id
    $targetTab = ($panes | Where-Object pane_id -eq $targetPane).tab_id
}

# Show the target tab first: if the source tab empties, herdr closes it while it is no
# longer on screen, so there is no detour through whatever tab herdr would pick instead.
if (-not $NoFocus -and $targetTab -ne $src.tab_id) {
    $targetWs = ($panes | Where-Object pane_id -eq $targetPane).workspace_id
    & $herdr workspace focus $targetWs | Out-Null
    & $herdr tab focus $targetTab | Out-Null
}

$moving = $src.pane_id
if ($targetTab -eq $src.tab_id) {   # same tab: herdr can't move in place, go through a new tab
    $moving = Get-Id (& $herdr pane move $moving --new-tab --no-focus)
}
# Move without focus, then swap (left/up) and balance; the moved pane gets focus last.
$split = if ($dir -in 'left', 'right') { 'right' } else { 'down' }
$moved = Get-Id (& $herdr pane move $moving --tab $targetTab --split $split --target-pane $targetPane --no-focus)
if (-not $moved) { exit 0 }
if ($dir -in 'left', 'up') {
    & $herdr pane swap --source-pane $moved --target-pane $targetPane | Out-Null
}
& pwsh -NoProfile -File (Join-Path $PSScriptRoot 'pane-balance.ps1') -Pane $moved
if ($NoFocus) { exit 0 }

# herdr has no "focus pane by id": step toward it inside the (already shown) target tab.
for ($n = 0; $n -lt 12; $n++) {
    $layout = (& $herdr pane layout --pane $moved | ConvertFrom-Json).result.layout
    $cur = $layout.focused_pane_id
    if ($cur -eq $moved) { break }
    $c = ($layout.panes | Where-Object pane_id -eq $cur).rect
    $t = ($layout.panes | Where-Object pane_id -eq $moved).rect
    if (-not $c -or -not $t) { break }
    $d = if ($t.x -ge $c.x + $c.width) { 'right' } elseif ($t.x + $t.width -le $c.x) { 'left' }
         elseif ($t.y -ge $c.y + $c.height) { 'down' } else { 'up' }
    & $herdr pane focus --direction $d --pane $cur | Out-Null
}
