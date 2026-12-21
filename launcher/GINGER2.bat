@echo off
rem GINGER2 launcher for Windows: finds R and starts GINGER2 in the default browser.
setlocal
set "RSCRIPT="
for /f "delims=" %%i in ('where Rscript.exe 2^>nul') do if not defined RSCRIPT set "RSCRIPT=%%i"
if not defined RSCRIPT for /f "tokens=2,*" %%a in ('reg query "HKLM\SOFTWARE\R-core\R" /v InstallPath 2^>nul ^| find "InstallPath"') do set "RSCRIPT=%%b\bin\Rscript.exe"
if not defined RSCRIPT for /f "tokens=2,*" %%a in ('reg query "HKCU\SOFTWARE\R-core\R" /v InstallPath 2^>nul ^| find "InstallPath"') do set "RSCRIPT=%%b\bin\Rscript.exe"
if not defined RSCRIPT for /d %%d in ("%ProgramFiles%\R\R-*") do set "RSCRIPT=%%d\bin\Rscript.exe"
if not defined RSCRIPT for /d %%d in ("%LOCALAPPDATA%\Programs\R\R-*") do set "RSCRIPT=%%d\bin\Rscript.exe"
if not defined RSCRIPT goto noR
if not exist "%RSCRIPT%" goto noR
title GINGER2 (close the GINGER2 window to quit)
"%RSCRIPT%" "%~dp0launch_GINGER2.R"
if errorlevel 1 pause
exit /b
:noR
echo R was not found on this computer. Please install R from https://cran.r-project.org/
pause
exit /b 1
