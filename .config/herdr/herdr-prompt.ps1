# Herdr command prompt (like tmux prefix+:) with completion for every herdr command.
#   Tab / Ctrl+Space  complete: subcommands and flags (herdr's own PowerShell completion),
#                     flag values (parsed from herdr usage text), and live ids with descriptions
#                     (--pane/--tab/--workspace and <pane_id>/<tab_id>/<workspace_id>/<target> slots).
#   @pane @tab @ws    the pane/tab/workspace that was focused when the prompt opened.
#   Up/Down, Ctrl+R   history (kept in %LOCALAPPDATA%\herdr-prompt\history.txt).
#   Enter runs `herdr <line>` and stays open; Enter on an empty line closes.
# Bound in config.toml as a popup command (prefix+:).
# Test without the UI: herdr-prompt.ps1 -Test "pane move " "agent focus "   (prints completions)
# Run one line without the UI: herdr-prompt.ps1 -Run "pane get @pane"
[CmdletBinding(PositionalBinding = $false)]
param(
    [switch]$Test,
    [string]$Run,
    [Parameter(ValueFromRemainingArguments)] [string[]]$Inputs
)

$ErrorActionPreference = 'Stop'
[Console]::OutputEncoding = [Text.Encoding]::UTF8
$OutputEncoding = New-Object Text.UTF8Encoding($false)

$global:HP_herdr = if ($env:HERDR_BIN_PATH -and (Test-Path $env:HERDR_BIN_PATH)) { $env:HERDR_BIN_PATH }
                   else { (Get-Command herdr.exe -CommandType Application | Select-Object -First 1).Source }
$cacheDir = Join-Path $env:LOCALAPPDATA 'herdr-prompt'
New-Item -ItemType Directory $cacheDir -Force | Out-Null
$version = ((& $global:HP_herdr --version) -replace '^herdr\s+', '').Trim()

# ---- 1. herdr's official completion, turned into a reusable script block (cached per version)
$officialFile = Join-Path $cacheDir "completion-$version.ps1"
if (-not (Test-Path $officialFile)) {
    $text = (& $global:HP_herdr completion powershell) -join "`n"
    $text = $text.Replace("Register-ArgumentCompleter -Native -CommandName 'herdr' -ScriptBlock {",
                          '$global:HP_official = {')
    [IO.File]::WriteAllText($officialFile, $text, (New-Object Text.UTF8Encoding($false)))
}
. $officialFile

# ---- 2. usage text -> positional id slots and flag values (cached per version)
$usageFile = Join-Path $cacheDir "usage-$version.json"
if (-not (Test-Path $usageFile)) {
    $groups = 'agent', 'pane', 'tab', 'workspace', 'worktree', 'terminal', 'notification',
              'integration', 'session', 'machine', 'plugin', 'config', 'channel', 'api'   # never `server`
    $positional = @{}; $values = @{}
    foreach ($g in $groups) {
        $help = @(& $global:HP_herdr $g 2>&1 | ForEach-Object { "$_" })
        foreach ($line in $help) {
            $m = [regex]::Match($line, '^\s*herdr ((?:[a-z][a-z-]* )+)\[?<(pane_id|tab_id|workspace_id|target)>')
            if ($m.Success) {
                $path = 'herdr;' + ($m.Groups[1].Value.Trim() -replace ' ', ';')
                $positional[$path] = @{ pane_id = 'pane'; tab_id = 'tab'; workspace_id = 'ws'; target = 'agent' }[$m.Groups[2].Value]
            }
            foreach ($v in [regex]::Matches($line, '(--[a-z][a-z-]*) ([A-Za-z0-9_-]+(?:\|[A-Za-z0-9_-]+)+)')) {
                $flag = $v.Groups[1].Value
                $list = @($values[$flag]) + ($v.Groups[2].Value -split '\|') | Where-Object { $_ } | Select-Object -Unique
                $values[$flag] = @($list)
            }
        }
    }
    @{ positional = $positional; values = $values } | ConvertTo-Json -Depth 5 |
        Set-Content $usageFile -Encoding utf8
}
$usage = Get-Content $usageFile -Raw | ConvertFrom-Json -AsHashtable
$global:HP_positional = $usage.positional
$global:HP_values = $usage.values
$global:HP_idFlags = @{ '--pane' = 'pane'; '--target-pane' = 'pane'; '--source-pane' = 'pane'
                        '--tab' = 'tab'; '--workspace' = 'ws' }

# ---- 3. live ids with descriptions
function global:Update-HerdrIds {
    $h = $global:HP_herdr
    $ws = @((& $h workspace list | ConvertFrom-Json).result.workspaces)
    $wsLabel = @{}; $tabs = @()
    foreach ($w in $ws) {
        $wsLabel[$w.workspace_id] = $w.label
        $tabs += @((& $h tab list --workspace $w.workspace_id | ConvertFrom-Json).result.tabs)
    }
    $tabLabel = @{}; foreach ($t in $tabs) { $tabLabel[$t.tab_id] = $t.label }
    $panes = @((& $h pane list | ConvertFrom-Json).result.panes)

    $global:HP_ids = @{ pane = @(); agent = @(); tab = @(); ws = @() }
    foreach ($p in $panes) {
        $name = @($p.label, $p.terminal_title_stripped) | Where-Object { $_ } | Select-Object -First 1
        $desc = ('{0} {1}  [{2}/{3}]  {4}' -f $p.agent, $name, $wsLabel[$p.workspace_id], $tabLabel[$p.tab_id], $p.cwd).Trim()
        $item = [pscustomobject]@{ Id = $p.pane_id; Desc = $desc }
        $global:HP_ids.pane += $item
        if ($p.agent) { $global:HP_ids.agent += $item }
    }
    foreach ($t in $tabs) {
        $global:HP_ids.tab += [pscustomobject]@{ Id = $t.tab_id; Desc = "$($t.label)  [$($wsLabel[$t.workspace_id])]" }
    }
    foreach ($w in $ws) { $global:HP_ids.ws += [pscustomobject]@{ Id = $w.workspace_id; Desc = $w.label } }

    $fw = $ws | Where-Object focused | Select-Object -First 1
    $fp = $panes | Where-Object { $_.focused -and (-not $fw -or $_.workspace_id -eq $fw.workspace_id) } | Select-Object -First 1
    if (-not $global:HP_ctx) {   # the context is captured once, before the prompt can change focus
        $global:HP_ctx = @{ '@pane' = $fp.pane_id; '@tab' = $fp.tab_id; '@ws' = $fw.workspace_id }
    }
}
Update-HerdrIds

# ---- 4. completer: live ids / flag values first, herdr's own completion otherwise
$global:HP_completer = {
    param($wordToComplete, $commandAst, $cursorPosition)
    $before = @($commandAst.CommandElements | Where-Object { $_.Extent.EndOffset -lt $cursorPosition } |
                ForEach-Object { $_.Extent.Text })
    $path = @('herdr')
    for ($i = 1; $i -lt $before.Count -and -not $before[$i].StartsWith('-'); $i++) { $path += $before[$i] }
    $prev = $before[-1]

    $kind = $null
    if ($global:HP_idFlags.ContainsKey($prev)) { $kind = $global:HP_idFlags[$prev] }
    elseif ($path.Count -eq $before.Count -and $global:HP_positional.ContainsKey($path -join ';')) {
        $kind = $global:HP_positional[$path -join ';']
    }

    if ($kind) {
        $token = @{ pane = '@pane'; agent = '@pane'; tab = '@tab'; ws = '@ws' }[$kind]
        $items = @([pscustomobject]@{ Id = $token; Desc = "focused when opened: $($global:HP_ctx[$token])" }) +
                 @($global:HP_ids[$kind])
        $items | Where-Object { $_.Id -like "$wordToComplete*" -or ($wordToComplete -and $_.Desc -like "*$wordToComplete*") } |
            ForEach-Object {
                [System.Management.Automation.CompletionResult]::new($_.Id, ('{0,-8} {1}' -f $_.Id, $_.Desc),
                    [System.Management.Automation.CompletionResultType]::ParameterValue, $_.Desc)
            }
        return
    }
    if ($prev -and $global:HP_values.ContainsKey($prev)) {
        $global:HP_values[$prev] | Where-Object { $_ -like "$wordToComplete*" } | ForEach-Object {
            [System.Management.Automation.CompletionResult]::new($_, $_,
                [System.Management.Automation.CompletionResultType]::ParameterValue, "$prev $_")
        }
        return
    }
    & $global:HP_official $wordToComplete $commandAst $cursorPosition
}
Register-ArgumentCompleter -Native -CommandName 'herdr' -ScriptBlock $global:HP_completer

# The prompt line holds only the arguments; complete it as "herdr <line>".
function global:TabExpansion2 {
    [CmdletBinding(DefaultParameterSetName = 'ScriptInputSet')]
    param(
        [Parameter(ParameterSetName = 'ScriptInputSet', Mandatory, Position = 0)] [AllowEmptyString()] [string]$inputScript,
        [Parameter(ParameterSetName = 'ScriptInputSet', Position = 1)] [int]$cursorColumn = $inputScript.Length,
        [Parameter(ParameterSetName = 'AstInputSet', Mandatory, Position = 0)] [System.Management.Automation.Language.Ast]$ast,
        [Parameter(ParameterSetName = 'AstInputSet', Mandatory, Position = 1)] [System.Management.Automation.Language.Token[]]$tokens,
        [Parameter(ParameterSetName = 'AstInputSet', Mandatory, Position = 2)] [System.Management.Automation.Language.IScriptPosition]$positionOfCursor,
        [Parameter(ParameterSetName = 'ScriptInputSet', Position = 2)]
        [Parameter(ParameterSetName = 'AstInputSet', Position = 3)] [Hashtable]$options = $null
    )
    if ($PSCmdlet.ParameterSetName -eq 'AstInputSet') {
        return [System.Management.Automation.CommandCompletion]::CompleteInput($ast, $tokens, $positionOfCursor, $options)
    }
    $shift = 0
    if ($inputScript -notmatch '^\s*herdr(\s|$)') { $inputScript = 'herdr ' + $inputScript; $shift = 6 }
    $r = [System.Management.Automation.CommandCompletion]::CompleteInput($inputScript, $cursorColumn + $shift, $options)
    $r.ReplacementIndex = [Math]::Max(0, $r.ReplacementIndex - $shift)
    return $r
}

# Runs one line. Returns 'error', 'query' (succeeded, output worth reading) or 'done'.
$global:HP_queryVerbs = 'list', 'get', 'current', 'layout', 'read', 'process-info', 'neighbor', 'edges',
                        'status', 'schema', 'snapshot', 'explain', 'check', 'config-dir'
function global:Invoke-HerdrLine([string]$line) {
    $cmd = ($line.Trim() -replace '^herdr\s+', '')
    foreach ($k in $global:HP_ctx.Keys) { $cmd = $cmd -replace ([regex]::Escape($k) + '\b'), $global:HP_ctx[$k] }
    Write-Host "herdr $cmd" -ForegroundColor DarkGray
    $words = @($cmd -split '\s+' | Where-Object { $_ -and -not $_.StartsWith('-') } | Select-Object -First 3)
    $isQuery = @($words | Where-Object { $global:HP_queryVerbs -contains $_ }).Count -gt 0
    try {
        $global:LASTEXITCODE = 0
        $out = Invoke-Expression "& `$global:HP_herdr $cmd 2>&1" | ForEach-Object { "$_" }
        $code = $global:LASTEXITCODE
        $text = ($out -join "`n").Trim()
        $failed = [bool]$code
        $shown = $false
        if ($text.StartsWith('{')) {
            try {
                $j = $text | ConvertFrom-Json -ErrorAction Stop
                if ($j.error) { Write-Host "error: $($j.error.code): $($j.error.message)" -ForegroundColor Red; $failed = $true }
                else { Write-Host ($j.result | ConvertTo-Json -Depth 8) }
                $shown = $true
            } catch { }
        }
        if (-not $shown -and $text) { Write-Host $text }
        if ($code) { Write-Host "(exit $code)" -ForegroundColor DarkGray }
        if ($failed) { return 'error' }
        if ($isQuery -and $text) { return 'query' }
        return 'done'
    } catch {
        Write-Host $_.Exception.Message -ForegroundColor Red
        return 'error'
    }
}

if ($Run) { $s = Invoke-HerdrLine $Run; Write-Host "[status: $s]" -ForegroundColor DarkGray; exit 0 }

if ($Test) {
    foreach ($t in @($Inputs)) {
        if ($null -eq $t) { $t = '' }
        $r = TabExpansion2 $t $t.Length
        '{0,-32} -> {1}' -f "[$t]", (($r.CompletionMatches | Select-Object -First 8 | ForEach-Object { $_.CompletionText }) -join ', ')
    }
    exit 0
}

# ---- 5. read / run loop
Import-Module PSReadLine
Set-PSReadLineOption -HistorySavePath (Join-Path $cacheDir 'history.txt') -BellStyle None
Set-PSReadLineKeyHandler -Key Tab -Function MenuComplete
Set-PSReadLineKeyHandler -Key Ctrl+Spacebar -Function MenuComplete
# Esc closes the prompt (like the fzf popups). While the completion menu is open, PSReadLine
# handles Esc itself and only closes the menu.
$global:HP_cancel = $false
Set-PSReadLineKeyHandler -Key Escape -ScriptBlock {
    $global:HP_cancel = $true
    [Microsoft.PowerShell.PSConsoleReadLine]::RevertLine()
    [Microsoft.PowerShell.PSConsoleReadLine]::AcceptLine()
}
function global:prompt { "herdr> " }

$esc = [char]27
Write-Host "herdr command prompt  (Tab: complete  @pane=$($global:HP_ctx['@pane']) @tab=$($global:HP_ctx['@tab']) @ws=$($global:HP_ctx['@ws'])  Enter: run and close  Esc: close)" -ForegroundColor DarkGray
while ($true) {
    Write-Host -NoNewline "$esc[36mherdr>$esc[0m "
    $line = [Microsoft.PowerShell.PSConsoleReadLine]::ReadLine($Host.Runspace, $ExecutionContext, $null)
    if ($global:HP_cancel -or -not $line -or -not $line.Trim()) { break }
    $status = Invoke-HerdrLine $line
    if ($status -eq 'done') { break }                       # action ran: close (focus may have moved)
    if ($status -eq 'query') {                              # show the result until a key is pressed
        Write-Host 'press any key to close' -ForegroundColor DarkGray
        [void][Console]::ReadKey($true)
        break
    }
    Write-Host 'fix and retry (Up recalls the line), Esc closes' -ForegroundColor DarkGray   # error: stay open
    Update-HerdrIds
}
