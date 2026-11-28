@echo off
rem Usage: update_database.bat --scope=<scope_id> [--expected-schema=<integer>]
rem Arguments are passed through to run_update.R; see its header for the options.
where Rscript >nul 2>&1
if not errorlevel 1 goto run
echo Rscript was not found on PATH.
echo Open the R project in RStudio, set PARAGUAY_MACRO_RELEASE_SCOPE and run source("run_update.R").
pause
exit /b 1
:run
Rscript --vanilla run_update.R %*
pause
