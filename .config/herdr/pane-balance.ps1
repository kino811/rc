# Herdr pane balance (like Emacs balance-windows, C-x +): make the panes of a tab equal.
# Panes laid out in the same direction share the space evenly, e.g. three side-by-side
# columns get 1/3 each, however the splits were nested.
# Bound in config.toml as a shell command (prefix+plus). Default target: the focused pane's tab.
#   pane-balance.ps1 -Pane w1:p3   balance the tab of that pane (for tests)
#
# herdr 0.9.5 has no "set split ratio": `pane resize --pane P --direction right|down
# --amount A` adds A to the ratio of P's nearest same-axis ancestor split (left|up
# subtracts), where ratio = share of the first (left/top) child. So every split is fixed
# with one resize on a pane whose nearest same-axis ancestor is that split.
param([string]$Pane)
$ErrorActionPreference = 'Stop'
[Console]::OutputEncoding = [Text.Encoding]::UTF8
$herdr = if ($env:HERDR_BIN_PATH -and (Test-Path $env:HERDR_BIN_PATH)) { $env:HERDR_BIN_PATH } else { 'herdr' }

if (-not $Pane) {
    $ws = ((& $herdr workspace list | ConvertFrom-Json).result.workspaces | Where-Object focused | Select-Object -First 1).workspace_id
    $Pane = ((& $herdr pane list | ConvertFrom-Json).result.panes |
             Where-Object { $_.focused -and $_.workspace_id -eq $ws } | Select-Object -First 1).pane_id
}
if (-not $Pane) { exit 0 }

function Get-Layout { (& $herdr pane layout --pane $Pane | ConvertFrom-Json).result.layout }

function Test-Same($a, $b) {
    [Math]::Abs($a.x - $b.x) -le 1 -and [Math]::Abs($a.y - $b.y) -le 1 -and
    [Math]::Abs($a.width - $b.width) -le 1 -and [Math]::Abs($a.height - $b.height) -le 1
}

# Rebuild the binary split tree from rectangles: a region is a split if a split has that
# rect, otherwise it is a single pane.
function Build-Node($region, $panes, $splits) {
    if (@($panes).Count -le 1) { return @{ Leaf = $true; Pane = @($panes)[0] } }
    $s = $splits | Where-Object { Test-Same $_.rect $region } | Select-Object -First 1
    if (-not $s) { return @{ Leaf = $true; Pane = @($panes)[0] } }   # unexpected: treat as leaf
    $horizontal = $s.direction -eq 'right'
    $cut = if ($horizontal) { $region.x + $region.width * $s.ratio } else { $region.y + $region.height * $s.ratio }
    $first = @(); $second = @()
    foreach ($p in $panes) {
        $center = if ($horizontal) { $p.rect.x + $p.rect.width / 2 } else { $p.rect.y + $p.rect.height / 2 }
        if ($center -lt $cut) { $first += $p } else { $second += $p }
    }
    $node = @{ Leaf = $false; Split = $s; Horizontal = $horizontal }
    $node.First = Build-Node (Get-Box $first) $first $splits
    $node.Second = Build-Node (Get-Box $second) $second $splits
    return $node
}

function Get-Box($panes) {
    $x1 = ($panes | ForEach-Object { $_.rect.x } | Measure-Object -Minimum).Minimum
    $y1 = ($panes | ForEach-Object { $_.rect.y } | Measure-Object -Minimum).Minimum
    $x2 = ($panes | ForEach-Object { $_.rect.x + $_.rect.width } | Measure-Object -Maximum).Maximum
    $y2 = ($panes | ForEach-Object { $_.rect.y + $_.rect.height } | Measure-Object -Maximum).Maximum
    [pscustomobject]@{ x = $x1; y = $y1; width = $x2 - $x1; height = $y2 - $y1 }
}

# Number of panes along an axis: same-axis splits add up, cross-axis splits count as one.
function Get-Count($node, $horizontal) {
    if ($node.Leaf -or $node.Horizontal -ne $horizontal) { return 1 }
    return (Get-Count $node.First $horizontal) + (Get-Count $node.Second $horizontal)
}

# A pane whose nearest same-axis ancestor is the split being fixed: walk down a child,
# passing only through cross-axis splits.
function Find-Handle($node, $horizontal) {
    if ($node.Leaf) { return $node.Pane }
    if ($node.Horizontal -eq $horizontal) { return $null }
    $h = Find-Handle $node.First $horizontal
    if ($h) { return $h }
    return Find-Handle $node.Second $horizontal
}

# First split (pre-order) whose ratio is off, with what to do about it.
function Find-Fix($node) {
    if ($node.Leaf) { return $null }
    $target = (Get-Count $node.First $node.Horizontal) / (Get-Count $node $node.Horizontal)
    $delta = $target - $node.Split.ratio
    if ([Math]::Abs($delta) -gt 0.005) {
        $handle = Find-Handle $node.First $node.Horizontal
        if (-not $handle) { $handle = Find-Handle $node.Second $node.Horizontal }
        if ($handle -and -not $script:skipped.ContainsKey($node.Split.id)) {
            $dir = if ($node.Horizontal) { if ($delta -gt 0) { 'right' } else { 'left' } }
                   else { if ($delta -gt 0) { 'down' } else { 'up' } }
            return @{ Split = $node.Split.id; Pane = $handle.pane_id; Direction = $dir; Amount = [Math]::Abs($delta) }
        }
        $script:skipped[$node.Split.id] = $true
    }
    $f = Find-Fix $node.First
    if ($f) { return $f }
    return Find-Fix $node.Second
}

$script:skipped = @{}
for ($round = 0; $round -lt 30; $round++) {
    $layout = Get-Layout
    if ($layout.zoomed -or @($layout.splits).Count -eq 0) { break }
    $panes = @($layout.panes)
    $tree = Build-Node (Get-Box $panes) $panes @($layout.splits)
    $fix = Find-Fix $tree
    if (-not $fix) { break }
    $before = ($layout.splits | Where-Object id -eq $fix.Split).ratio
    & $herdr pane resize --pane $fix.Pane --direction $fix.Direction --amount ([string]$fix.Amount) | Out-Null
    $after = ((Get-Layout).splits | Where-Object id -eq $fix.Split).ratio
    if ([Math]::Abs($after - $before) -lt 0.001) { $script:skipped[$fix.Split] = $true }   # no effect: give up on it
}
