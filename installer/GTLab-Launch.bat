@echo off
title GTLab - close this window to stop the program
cd /d "%~dp0"
"%~dp0R\bin\Rscript.exe" launch.R
