# Herdr break pane (like tmux prefix+!): move the focused pane to a new tab and follow it.
# prefix+; (last_pane) goes back. Bound in config.toml as a shell command (prefix+!).
#   pane-break.ps1 -Pane w1:p3 [-NoFocus]   (for tests)
param([string]$Pane, [switch]$NoFocus)
$ErrorActionPreference = 'Stop'
$herdr = if ($env:HERDR_BIN_PATH -and (Test-Path $env:HERDR_BIN_PATH)) { $env:HERDR_BIN_PATH } else { 'herdr' }

if (-not $Pane) {
    $ws = ((& $herdr workspace list | ConvertFrom-Json).result.workspaces | Where-Object focused | Select-Object -First 1).workspace_id
    $Pane = ((& $herdr pane list | ConvertFrom-Json).result.panes |
             Where-Object { $_.focused -and $_.workspace_id -eq $ws } | Select-Object -First 1).pane_id
}
if (-not $Pane) { exit 0 }

$focus = if ($NoFocus) { '--no-focus' } else { '--focus' }
& $herdr pane move $Pane --new-tab $focus | Out-Null
