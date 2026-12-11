@echo off
rem claude-editor - $EDITOR for Claude Code on Windows: emacs-q, after one Enter for Ctrl+G.
rem
rem Claude Code opens the editor two ways:
rem   Ctrl+G (edit the prompt): a line-mode console read stays pending while the editor
rem     runs and takes every key until an Enter arrives, so console-enter.ps1 sends that
rem     Enter first.
rem   C-o v (view the transcript, cc-transcript-*.txt): no read is pending, so the Enter
rem     would land in the editor as a blank line (and mark the buffer modified); skip it.
rem Set it only as Claude Code's EDITOR (settings.json "env"). See console-enter.ps1.
rem EMACS_Q_NO_SERVER: this short-lived emacs-q starts no q-FOLDER server
rem (see .emacs.d/lisp/emacs-q-server.el).
setlocal
set "EMACS_Q_NO_SERVER=1"
if "%~1"=="" goto :edit
set "CLAUDE_EDITOR_FILE=%~n1"
if /i "%CLAUDE_EDITOR_FILE:~0,14%"=="cc-transcript-" goto :edit
powershell.exe -NoProfile -ExecutionPolicy Bypass -File "%~dp0console-enter.ps1"
:edit
call "%~dp0emacs-q.cmd" %*
