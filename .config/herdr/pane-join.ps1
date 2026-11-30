# Herdr join pane: put the focused pane into its neighbor's slot.
#   left/right neighbor -> stacked below that neighbor
#   up/down neighbor    -> placed right of that neighbor
# The tab is balanced afterwards and focus stays on the moved pane (done by pane-send.ps1).
# Bound in config.toml as shell commands (prefix+ctrl+alt+Left/Right/Up/Down).
#   pane-join.ps1 -Direction right [-Pane w1:p3] [-NoFocus]   (for tests)
param(
    [Parameter(Mandatory)] [ValidateSet('left', 'right', 'up', 'down')] [string]$Direction,
    [string]$Pane,
    [switch]$NoFocus
)
$ErrorActionPreference = 'Stop'
$herdr = if ($env:HERDR_BIN_PATH -and (Test-Path $env:HERDR_BIN_PATH)) { $env:HERDR_BIN_PATH } else { 'herdr' }

if (-not $Pane) {
    $ws = ((& $herdr workspace list | ConvertFrom-Json).result.workspaces | Where-Object focused | Select-Object -First 1).workspace_id
    $Pane = ((& $herdr pane list | ConvertFrom-Json).result.panes |
             Where-Object { $_.focused -and $_.workspace_id -eq $ws } | Select-Object -First 1).pane_id
}
if (-not $Pane) { exit 0 }

$neighbor = (& $herdr pane neighbor --direction $Direction --pane $Pane | ConvertFrom-Json).result.neighbor.neighbor_pane_id
if (-not $neighbor) { exit 0 }   # nothing on that side

$side = if ($Direction -in 'left', 'right') { 'down' } else { 'right' }
$sendArgs = @('-NoProfile', '-File', (Join-Path $PSScriptRoot 'pane-send.ps1'),
              '-From', $Pane, '-To', "pane:$neighbor", '-Dir', $side)
if ($NoFocus) { $sendArgs += '-NoFocus' }
& pwsh @sendArgs
