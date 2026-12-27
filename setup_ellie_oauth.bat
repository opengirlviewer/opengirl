@echo off
setlocal
rem [NAME-SCRUB 2026-12-16] the user folder: the pre-rename one when only it exists (same rule as the viewer).
set "OG_USERDIR=%LOCALAPPDATA%\OpenGirl"
if not exist "%OG_USERDIR%\" if exist "%LOCALAPPDATA%\Babygirl\" set "OG_USERDIR=%LOCALAPPDATA%\Babygirl"
cd /d "%~dp0"

REM Every exit pauses so the window stays readable where a person launched it (the viewer's
REM Sign in / Install opens it in its own window). Unattended callers set ELLIE_NOPAUSE=1:
REM they are never asked anything and nothing is installed.
REM A missing program is installed only after a Y here; winget and npm then ask or show
REM whatever they want themselves (no terms are accepted for the user).

where node >nul 2>&1
if not errorlevel 1 goto node_ok
if defined ELLIE_NOPAUSE goto node_missing
where winget >nul 2>&1
if errorlevel 1 goto node_missing
echo Ellie needs Node.js. It is not on this PC yet.
echo   What:  Node.js LTS, the program that runs her connection
echo   From:  the OpenJS Foundation (nodejs.org), through winget, the installer in Windows
echo   Size:  about 40 MB to download
choice /c YN /n /m "Install Node.js now? Press Y or N: "
if errorlevel 2 goto node_missing
if not errorlevel 1 goto node_missing
call winget install --id OpenJS.NodeJS.LTS --exact --source winget
REM This window started before the install, so it does not know the new folders yet.
set "PATH=%PATH%;%ProgramFiles%\nodejs;%APPDATA%\npm"
where node >nul 2>&1
if errorlevel 1 goto node_missing
echo.
:node_ok

where codex >nul 2>&1
if not errorlevel 1 goto codex_ok
if defined ELLIE_NOPAUSE goto codex_missing
where npm >nul 2>&1
if errorlevel 1 goto codex_missing
echo Ellie talks through Codex. It is not on this PC yet.
echo   What:  the Codex program (@openai/codex)
echo   From:  OpenAI, through npm, the installer that comes with Node.js
echo   Size:  about 170 MB to download, about 510 MB on the disk
choice /c YN /n /m "Install Codex now? Press Y or N: "
if errorlevel 2 goto codex_missing
if not errorlevel 1 goto codex_missing
call npm install -g @openai/codex
set "PATH=%PATH%;%APPDATA%\npm"
where codex >nul 2>&1
if errorlevel 1 goto codex_missing
echo.
:codex_ok

set "CODEX_HOME=%OG_USERDIR%\EllieCodexAuth"
if not exist "%CODEX_HOME%" mkdir "%CODEX_HOME%"

echo Opening the browser so you can sign Ellie in with your ChatGPT account...
call codex login
if errorlevel 1 (
    echo ELLIE SETUP STOPPED: the sign-in in the browser did not finish. Press Sign in again to retry.
    goto stopped
)

call codex login status
if errorlevel 1 (
    echo ELLIE SETUP STOPPED: Codex did not keep the sign-in. Press Sign in again to retry.
    goto stopped
)

echo Done. Go back to OpenGirl and press Refresh in Ellie's window.
if not defined ELLIE_NOPAUSE pause
exit /b 0

:node_missing
echo ELLIE SETUP STOPPED: Ellie needs Node.js. Install the LTS version from https://nodejs.org, then press Install again.
goto stopped

:codex_missing
echo ELLIE SETUP STOPPED: Ellie needs the Codex program. Install it with:  npm install -g @openai/codex
echo Then press Refresh in Ellie's window.

:stopped
if not defined ELLIE_NOPAUSE pause
exit /b 1
