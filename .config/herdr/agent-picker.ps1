# Herdr agent picker: list live agents in fzf (incremental fuzzy search),
# Enter focuses the selected agent, Esc cancels.
# Bound in config.toml as a popup command (prefix+alt+w).
$ErrorActionPreference = 'Stop'
[Console]::OutputEncoding = [Text.Encoding]::UTF8
$OutputEncoding = New-Object Text.UTF8Encoding($false)  # no BOM: a BOM corrupts the first fzf row

$agents = (herdr agent list | ConvertFrom-Json).result.agents
if (-not $agents) { Write-Host 'No live agents.'; Start-Sleep -Seconds 1; exit 0 }

$wsLabel = @{}
$tabLabel = @{}
foreach ($w in (herdr workspace list | ConvertFrom-Json).result.workspaces) {
    $wsLabel[$w.workspace_id] = $w.label
    foreach ($t in (herdr tab list --workspace $w.workspace_id | ConvertFrom-Json).result.tabs) {
        $tabLabel[$t.tab_id] = $t.label
    }
}

$esc = [char]27
$statusOrder = @{ blocked = 0; done = 1; working = 2; idle = 3; unknown = 4 }
$statusColor = @{ blocked = '31'; done = '32'; working = '33'; idle = '90'; unknown = '35' }

$lines = $agents |
    Sort-Object @{ Expression = { $o = $statusOrder[$_.agent_status]; if ($null -eq $o) { 9 } else { $o } } },
                @{ Expression = { $_.workspace_id } }, @{ Expression = { $_.tab_id } } |
    ForEach-Object {
        $st = $_.agent_status
        $color = $statusColor[$st]; if (-not $color) { $color = '0' }
        $mark = if ($_.focused) { '*' } else { ' ' }
        $ws = $wsLabel[$_.workspace_id]; if (-not $ws) { $ws = $_.workspace_id }
        $tab = $tabLabel[$_.tab_id]; if (-not $tab) { $tab = $_.tab_id }
        $title = $_.terminal_title_stripped
        # column 1 (pane id) is hidden from display but still used as the focus target
        "{0}`t{1} {2}[{3}m{4,-8}{2}[0m`t{5}/{6}`t{7}`t{8}`t{9}" -f `
            $_.pane_id, $mark, $esc, $color, $st, $ws, $tab, $title, $_.agent, $_.cwd
    }

$selected = $lines | fzf --ansi --delimiter "`t" --with-nth '2..' --nth '2..' `
    --layout reverse --border --prompt 'agent> ' `
    --header 'Enter: focus  Esc: cancel  (type to filter)' `
    --preview 'herdr agent read {1} --source recent-unwrapped --lines 40' `
    --preview-window 'down,50%,wrap'

if (-not $selected) { exit 0 }
$paneId = ($selected -split "`t")[0]
herdr agent focus $paneId | Out-Null
