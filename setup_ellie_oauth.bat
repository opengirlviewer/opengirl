@echo off
setlocal
rem [NAME-SCRUB 2026-12-16] the user folder: the pre-rename one when only it exists (same rule as the viewer).
set "OG_USERDIR=%LOCALAPPDATA%\OpenGirl"
if not exist "%OG_USERDIR%\" if exist "%LOCALAPPDATA%\Babygirl\" set "OG_USERDIR=%LOCALAPPDATA%\Babygirl"
cd /d "%~dp0"

REM Every exit pauses so the window stays readable where a person launched it (the viewer's
REM Sign in opens it in its own window). Unattended callers set ELLIE_NOPAUSE=1.

where node >nul 2>&1
if errorlevel 1 (
    echo ELLIE OAUTH SETUP FAILED: Ellie needs Node.js: install the LTS from nodejs.org, then run this again.
    if not defined ELLIE_NOPAUSE pause
    exit /b 1
)

where codex >nul 2>&1
if errorlevel 1 (
    echo ELLIE OAUTH SETUP FAILED: Codex CLI is not installed or not on PATH.
    echo Install it once with:  npm i -g @openai/codex
    if not defined ELLIE_NOPAUSE pause
    exit /b 1
)

set "CODEX_HOME=%OG_USERDIR%\EllieCodexAuth"
if not exist "%CODEX_HOME%" mkdir "%CODEX_HOME%"

echo Opening the browser for Ellie's dedicated ChatGPT authorization...
call codex login
if errorlevel 1 (
    echo ELLIE OAUTH SETUP FAILED: browser authorization did not complete.
    if not defined ELLIE_NOPAUSE pause
    exit /b 1
)

call codex login status
if errorlevel 1 (
    echo ELLIE OAUTH SETUP FAILED: Codex did not retain the authorized session.
    if not defined ELLIE_NOPAUSE pause
    exit /b 1
)

echo Ellie's Codex provider is ready. Press Refresh in Ellie Controls.
if not defined ELLIE_NOPAUSE pause
exit /b 0
