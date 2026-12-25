@echo off
cd /d "%~dp0"
set "RS="
for /f "delims=" %%i in ('where Rscript.exe 2^>nul') do set "RS=%%i"
if not defined RS for /d %%i in ("%ProgramFiles%\R\R-*") do if exist "%%i\bin\Rscript.exe" set "RS=%%i\bin\Rscript.exe"
if not defined RS (
 echo Install R or open pimcalc.Rproj in RStudio and run source^("run.R"^).
 pause
 exit /b 1
)
"%RS%" run.R
pause
