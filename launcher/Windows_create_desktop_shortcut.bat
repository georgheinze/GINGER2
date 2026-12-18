@echo off
rem Creates a GINGER2 shortcut (with the Ginger icon) on the desktop and in the Start menu.
powershell -NoProfile -ExecutionPolicy Bypass -File "%~dp0helpers\create_shortcut_windows.ps1"
pause
