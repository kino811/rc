# Herdr Claude session picker: list Claude Code sessions (newest first) in fzf.
#   ● shown in a herdr pane  -> Enter jumps to that pane
#   ◆ background job (~/.claude/jobs) -> Enter opens a new tab with `claude attach <id8>`
#     other                  -> Enter opens a new tab in the session's cwd with `claude --resume <id>`
# Bound in config.toml as a popup command (prefix+alt+r).
# Dry run without the UI: session-resume.ps1 -Filter "text" (prints matches only).
param(
    [int]$Max = 150,
    [string]$Filter
)
$ErrorActionPreference = 'Stop'
[Console]::OutputEncoding = [Text.Encoding]::UTF8
$OutputEncoding = New-Object Text.UTF8Encoding($false)  # no BOM: a BOM corrupts the first fzf row

$claudeDir = Join-Path $HOME '.claude'
$tmp = Join-Path $env:TEMP 'herdr-session-resume'
Remove-Item $tmp -Recurse -Force -ErrorAction SilentlyContinue
New-Item -ItemType Directory $tmp | Out-Null
$utf8 = New-Object Text.UTF8Encoding($false)

# Read only the tail of a (possibly 100 MB) transcript.
function Read-Tail([string]$path, [int]$bytes) {
    $fs = [IO.File]::Open($path, 'Open', 'Read', 'ReadWrite')
    try {
        $len = $fs.Length
        $start = [Math]::Max(0, $len - $bytes)
        $fs.Seek($start, 'Begin') | Out-Null
        $buf = New-Object byte[] ($len - $start)
        $read = $fs.Read($buf, 0, $buf.Length)
        $text = [Text.Encoding]::UTF8.GetString($buf, 0, $read)
        if ($start -gt 0) { $text = $text.Substring($text.IndexOf("`n") + 1) }
        return $text
    } finally { $fs.Dispose() }
}

function Get-MessageText($m) {
    $c = $m.content
    if ($c -is [string]) { return $c }
    if ($c) { return (($c | Where-Object { $_.type -eq 'text' } | ForEach-Object { $_.text }) -join ' ') }
    return ''
}

# --- sessions shown in herdr panes: match the pane title or the "#<id8>" status-line tag
$panes = @((herdr pane list | ConvertFrom-Json).result.panes)
$claudePanes = @($panes | Where-Object { $_.agent -eq 'claude' })
$tagPane = @{}
$claudePanes | ForEach-Object -ThrottleLimit 16 -Parallel {
    $screen = (herdr pane read $_.pane_id --source visible 2>$null) -join "`n"
    foreach ($m in [regex]::Matches($screen, '#([0-9a-f]{8})\b')) {
        [pscustomobject]@{ Tag = $m.Groups[1].Value; Pane = $_.pane_id }
    }
} | ForEach-Object { if (-not $tagPane.ContainsKey($_.Tag)) { $tagPane[$_.Tag] = $_.Pane } }
$titlePane = @{}
foreach ($p in $claudePanes) {
    if ($p.terminal_title_stripped -and -not $titlePane.ContainsKey($p.terminal_title_stripped)) {
        $titlePane[$p.terminal_title_stripped] = $p.pane_id
    }
}

# --- background jobs
$jobs = @{}
$jobsDir = Join-Path $claudeDir 'jobs'
if (Test-Path $jobsDir) {
    foreach ($d in Get-ChildItem $jobsDir -Directory) {
        $sf = Join-Path $d.FullName 'state.json'
        if (Test-Path $sf) {
            try { $jobs[$d.Name] = Get-Content $sf -Raw | ConvertFrom-Json } catch { }
        }
    }
}

# --- sessions, newest first
$files = Get-ChildItem (Join-Path $claudeDir 'projects') -Filter '*.jsonl' -File -Recurse -Depth 1 |
    Where-Object { $_.Directory.Parent.Name -eq 'projects' } |
    Sort-Object LastWriteTime -Descending | Select-Object -First $Max

$esc = [char]27
$rows = foreach ($f in $files) {
    $sid = $f.BaseName
    $id8 = $sid.Substring(0, [Math]::Min(8, $sid.Length))
    $tail = Read-Tail $f.FullName 262144
    $title = $null; $cwd = $null; $msgs = New-Object System.Collections.Generic.List[string]
    foreach ($line in ($tail -split "`n")) {
        if (-not $line.Trim()) { continue }
        try { $o = $line | ConvertFrom-Json -ErrorAction Stop } catch { continue }
        if ($o.customTitle) { $title = $o.customTitle }
        elseif ($o.agentName -and -not $title) { $title = $o.agentName }
        if ($o.cwd) { $cwd = $o.cwd }
        if (($o.type -eq 'user' -or $o.type -eq 'assistant') -and $o.message) {
            $t = (Get-MessageText $o.message) -replace '\s+', ' '
            if ($t -and -not $t.StartsWith('<')) {
                $who = if ($o.type -eq 'user') { '>>' } else { '  ' }
                $msgs.Add("$who " + $t.Substring(0, [Math]::Min(400, $t.Length)))
            }
        }
    }
    if (-not $title) {
        $ai = [regex]::Matches($tail, '"aiTitle":"([^"]+)"')
        if ($ai.Count) { $title = $ai[$ai.Count - 1].Groups[1].Value }
    }
    if (-not $title) { $title = '(untitled)' }
    if (-not $cwd) { $cwd = $HOME }

    $pane = $tagPane[$id8]; if (-not $pane) { $pane = $titlePane[$title] }
    $job = $jobs[$id8]
    if ($pane) { $mark = "$esc[32m●$esc[0m"; $action = "focus:$pane" }
    elseif ($job) { $mark = "$esc[36m◆$esc[0m"; $action = "attach:$id8" }
    else { $mark = ' '; $action = "resume:$sid" }

    $preview = Join-Path $tmp "$sid.txt"
    $head = @("session  $sid", "title    $title", "cwd      $cwd", "updated  $($f.LastWriteTime.ToString('yyyy-MM-dd HH:mm'))")
    if ($pane) { $head += "pane     $pane (Enter jumps there)" }
    if ($job) { $head += "job      $id8 state=$($job.state) (Enter: claude attach)" }
    $last = if ($msgs.Count -gt 12) { $msgs.GetRange($msgs.Count - 12, 12) } else { $msgs }
    [IO.File]::WriteAllLines($preview, [string[]]($head + '' + $last), $utf8)

    # hidden: 1 = action, 2 = cwd, 3 = title, 4 = preview file; shown: 5..
    "{0}`t{1}`t{2}`t{3}`t{4} {5}`t{6}`t{7}`t{8}" -f `
        $action, $cwd, $title, $preview, $mark, $f.LastWriteTime.ToString('MM-dd HH:mm'), $title, $id8, $cwd
}
if (-not $rows) { Write-Host 'No sessions.'; Start-Sleep -Seconds 1; exit 0 }

if ($Filter) {
    $rows | fzf --delimiter "`t" --with-nth '5..' --filter $Filter |
        ForEach-Object { $c = $_ -split "`t"; '{0}  {1}  [{2}]' -f $c[0], $c[2], $c[1] }
    exit 0
}

$selected = $rows | fzf --ansi --delimiter "`t" --with-nth '5..' `
    --layout reverse --border --prompt 'session> ' `
    --header "Enter: ● jump to pane / ◆ attach job / resume in new tab   Esc: cancel" `
    --preview 'type {4}' --preview-window 'down,45%,wrap'
if (-not $selected) { exit 0 }

$c = $selected -split "`t"
$kind, $arg = $c[0] -split ':', 2
$cwd = $c[1]; $title = $c[2]

if ($kind -eq 'focus') {
    herdr agent focus $arg | Out-Null
    exit 0
}

if (-not (Test-Path $cwd)) { $cwd = $HOME }
$ws = ((herdr workspace list | ConvertFrom-Json).result.workspaces | Where-Object focused | Select-Object -First 1).workspace_id
$tabArgs = @('tab', 'create', '--cwd', $cwd, '--label', $title, '--focus')
if ($ws) { $tabArgs += @('--workspace', $ws) }
$pane = ((& herdr @tabArgs | ConvertFrom-Json).result.root_pane).pane_id
$cmd = if ($kind -eq 'attach') { "claude attach $arg" } else { "claude --resume $arg" }
herdr pane run $pane $cmd | Out-Null
