@echo off
rem Stop the Zone Data Studio dev server: whatever is listening on port 5199.
setlocal
set found=
for /f "tokens=5" %%p in ('netstat -ano ^| findstr /r /c:":5199 .*LISTENING"') do (
  if not "%%p"=="0" (
    set found=1
    taskkill /PID %%p /T /F >nul 2>nul && echo Stopped the dev server ^(process %%p^).
  )
)
if not defined found echo The dev server is not running.
