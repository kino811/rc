@echo off
rem emacs-q - quick terminal Emacs with a minimal config (Windows console).
rem Usage: emacs-q [file ...]
rem Loads .emacs.d/quick-init.el from this repo instead of the full init.
rem
rem The Windows IME is switched to English while Emacs runs (Emacs has its own
rem Korean input method, C-\) and put back to its previous mode on exit, see
rem windows/ime-input-mode.ps1.  The switch runs in the background so it does not
rem delay Emacs.  The restore waits for PowerShell: started in the background it
rem would be killed with the pane, which closes as soon as this script exits.
rem
rem Inside herdr (HERDR_ENV=1) the switch is skipped: herdr's agent-mru IME rule
rem (.config/herdr/plugins/agent-mru/ime-rule.js) sets English when an emacs-q pane
rem gets the focus, and herdr's prefix key has already turned the IME off, so the
rem saved "previous" mode would be English anyway.  Except as Claude Code's editor
rem (claude-editor.cmd sets EMACS_Q_NO_SERVER): Ctrl+G opens Emacs in the Claude
rem pane itself, no focus event fires, and the pane is in Korean.
setlocal
if "%HERDR_ENV%"=="1" if not defined EMACS_Q_NO_SERVER goto :no_ime
set "EMACS_Q_IME_STATE=%TEMP%\emacs-q-ime-%RANDOM%%RANDOM%.txt"
set "EMACS_Q_IME_SCRIPT=%~dp0..\ime-input-mode.ps1"
start "" /b powershell -NoProfile -NonInteractive -ExecutionPolicy Bypass -File "%EMACS_Q_IME_SCRIPT%" -Enter "%EMACS_Q_IME_STATE%" <nul >nul 2>&1
emacs -nw -Q -l "%~dp0..\..\.emacs.d\quick-init.el" %*
set "EMACS_Q_STATUS=%ERRORLEVEL%"
powershell -NoProfile -NonInteractive -ExecutionPolicy Bypass -File "%EMACS_Q_IME_SCRIPT%" -Restore "%EMACS_Q_IME_STATE%" <nul >nul 2>&1
exit /b %EMACS_Q_STATUS%
:no_ime
emacs -nw -Q -l "%~dp0..\..\.emacs.d\quick-init.el" %*
