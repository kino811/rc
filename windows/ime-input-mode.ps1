# ime-input-mode.ps1 - switch the foreground window's IME to English and back.
#
# Used by windows/bin/emacs-q.cmd so a quick terminal Emacs starts with the
# Windows IME in English (Emacs has its own Korean input method, C-\), and the
# terminal goes back to the previous mode (for example Korean in a Claude Code
# pane) when Emacs exits.  The IME mode belongs to the terminal window
# (WezTerm), not to a pane, so every pane in that window shares it.
#
#   -Enter   <file>  save the foreground window's IME mode to <file>, then
#                    switch that window to English (alphanumeric)
#   -Restore <file>  put the window saved in <file> back to its saved mode and
#                    delete <file>; waits up to 3 s for <file>, in case Emacs
#                    exited before -Enter finished
#
# The window is remembered by its IME window handle, so -Restore goes back to
# the same terminal window even if another window has the focus by then.

param(
    [string]$Enter,
    [string]$Restore
)

$ErrorActionPreference = 'Stop'

Add-Type -Namespace ImeInputMode -Name Native -MemberDefinition @'
[DllImport("user32.dll")] public static extern IntPtr GetForegroundWindow();
[DllImport("user32.dll")] public static extern bool IsWindow(IntPtr hWnd);
[DllImport("imm32.dll")] public static extern IntPtr ImmGetDefaultIMEWnd(IntPtr hWnd);
[DllImport("user32.dll")] public static extern IntPtr SendMessage(IntPtr hWnd, uint msg, IntPtr wParam, IntPtr lParam);
'@

$WM_IME_CONTROL        = 0x283
$IMC_GETCONVERSIONMODE = 1
$IMC_SETCONVERSIONMODE = 2

function Get-ConversionMode([IntPtr]$imeWnd) {
    [int][ImeInputMode.Native]::SendMessage($imeWnd, $WM_IME_CONTROL, [IntPtr]$IMC_GETCONVERSIONMODE, [IntPtr]::Zero)
}

function Set-ConversionMode([IntPtr]$imeWnd, [int]$mode) {
    [void][ImeInputMode.Native]::SendMessage($imeWnd, $WM_IME_CONTROL, [IntPtr]$IMC_SETCONVERSIONMODE, [IntPtr]$mode)
}

if ($Enter) {
    $imeWnd = [ImeInputMode.Native]::ImmGetDefaultIMEWnd([ImeInputMode.Native]::GetForegroundWindow())
    if ($imeWnd -eq [IntPtr]::Zero) { exit 0 }
    $mode = Get-ConversionMode $imeWnd
    Set-Content -Path $Enter -Value "$([int64]$imeWnd) $mode" -Encoding ascii
    if ($mode -ne 0) { Set-ConversionMode $imeWnd 0 }
    exit 0
}

if ($Restore) {
    $deadline = (Get-Date).AddSeconds(3)
    while (-not (Test-Path $Restore) -and (Get-Date) -lt $deadline) {
        Start-Sleep -Milliseconds 100
    }
    if (-not (Test-Path $Restore)) { exit 0 }
    $fields = (Get-Content -Path $Restore -TotalCount 1) -split ' '
    Remove-Item -Path $Restore -ErrorAction SilentlyContinue
    $imeWnd = [IntPtr][int64]$fields[0]
    if ([ImeInputMode.Native]::IsWindow($imeWnd)) {
        Set-ConversionMode $imeWnd ([int]$fields[1])
    }
    exit 0
}

Write-Error 'Usage: ime-input-mode.ps1 -Enter <file> | -Restore <file>'
exit 2
