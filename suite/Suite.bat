@echo off
rem Suite.bat - start OpenSuite (start.ps1: set up, then the Suite menu). PURE ASCII.
rem   Suite.bat          set up what is missing, then open the menu window
rem   Suite.bat -Text    the same menu in this console
powershell.exe -NoProfile -ExecutionPolicy Bypass -File "%~dp0start.ps1" -Hold %*
exit /b %ERRORLEVEL%
