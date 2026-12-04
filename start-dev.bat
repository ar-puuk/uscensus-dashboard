@echo off
rem Start the Zone Data Studio dev server on http://localhost:5199/ and open it in the browser.
rem Close this window, press Ctrl+C, or run stop-dev.bat to stop it.
setlocal
cd /d "%~dp0"

netstat -ano | findstr /r /c:":5199 .*LISTENING" >nul
if not errorlevel 1 (
  echo The dev server is already running. Opening http://localhost:5199/
  start "" http://localhost:5199/
  exit /b 0
)

where npm >nul 2>nul
if errorlevel 1 (
  echo Node.js is not installed or not on PATH. Get it from https://nodejs.org/ ^(20.19+ or 22.12+^).
  pause
  exit /b 1
)

if not exist node_modules (
  echo Installing dependencies...
  call npm install
  if errorlevel 1 (
    pause
    exit /b 1
  )
)

title Zone Data Studio dev server
call npm run dev -- --open
