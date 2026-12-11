@echo off
rem emacs-q-servers - list running emacs-q servers (q-FOLDER names), see
rem windows/emacs-q-servers.ps1.
powershell -NoProfile -NonInteractive -ExecutionPolicy Bypass -File "%~dp0..\emacs-q-servers.ps1"
