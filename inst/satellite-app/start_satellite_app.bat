@echo off
setlocal
cd /d "%~dp0"

set "RS="
for /f "delims=" %%i in ('where Rscript 2^>nul') do if not defined RS set "RS=%%i"
if not defined RS for /d %%d in ("%ProgramFiles%\R\R-*") do if exist "%%d\bin\Rscript.exe" set "RS=%%d\bin\Rscript.exe"
if not defined RS (
  echo Rscript.exe not found. Please install R 4.2 or later.
  pause
  exit /b 1
)

echo Starting... the page will open in your browser. Keep this window open while downloading.
"%RS%" "%~dp0run_app.R"
if errorlevel 1 pause