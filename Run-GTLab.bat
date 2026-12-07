@echo off
rem Windows: double-click to start GTLab (requires R: https://cran.r-project.org/bin/windows/base/)
setlocal
cd /d "%~dp0"
set "RSCRIPT="
where Rscript >nul 2>nul && set "RSCRIPT=Rscript"
if not defined RSCRIPT for /f "delims=" %%i in ('dir /b /s /o-n "%ProgramFiles%\R\Rscript.exe" 2^>nul') do if not defined RSCRIPT set "RSCRIPT=%%i"
if not defined RSCRIPT for /f "delims=" %%i in ('dir /b /s /o-n "%LOCALAPPDATA%\Programs\R\Rscript.exe" 2^>nul') do if not defined RSCRIPT set "RSCRIPT=%%i"
if not defined RSCRIPT (
  echo R was not found. Please install R from https://cran.r-project.org/bin/windows/base/ and run this file again.
  start https://cran.r-project.org/bin/windows/base/
  pause
  exit /b 1
)
echo Starting GTLab ... (the first run installs the shiny package and can take a few minutes)
"%RSCRIPT%" launch.R
pause
