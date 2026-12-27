@echo off
setlocal EnableExtensions EnableDelayedExpansion
cd /d "%~dp0"

REM Build first
cabal build exe:opengirl
if errorlevel 1 (
    echo BUILD FAILED
    pause
    exit /b 1
)

REM Resolve the exact Cabal output instead of assuming one machine's GHC layout.
set "VIEWER_EXE="
for /f "delims=" %%I in ('cabal list-bin exe:opengirl 2^>nul') do (
    if not defined VIEWER_EXE set "VIEWER_EXE=%%I"
)
if not defined VIEWER_EXE (
    echo RUNTIME STAGE FAILED: cabal did not report the viewer executable.
    pause
    exit /b 1
)
for %%I in ("!VIEWER_EXE!") do set "BUILD=%%~dpI"

REM Which GHC runtime did this exe link? A missing integration\rts\lib falls back to the stock one in silence, and that
REM one can freeze (integration\rts\README.md). This only tells; it never stops the launch.
powershell -NoLogo -NoProfile -ExecutionPolicy Bypass -File "%~dp0tools\check_rts.ps1" -Exe "!VIEWER_EXE!"
if errorlevel 1 (
    echo.
    echo WARNING: this viewer is NOT proven to have OpenGirl's fixed GHC runtime. See the [rts] line above.
    echo.
)

REM DJ is optional: failure must never prevent the main viewer launching.
REM This process-local flag also prevents a stale sibling worker being used.
set "OPENGIRL_DJ_WORKER_UNAVAILABLE=1"
set "DJ_WORKER_EXE="
cabal build exe:dj-broadcast-worker
if errorlevel 1 goto :dj_unavailable
for /f "delims=" %%I in ('cabal list-bin exe:dj-broadcast-worker 2^>nul') do (
    if not defined DJ_WORKER_EXE set "DJ_WORKER_EXE=%%I"
)
if not defined DJ_WORKER_EXE goto :dj_unavailable
if not exist "!DJ_WORKER_EXE!" goto :dj_unavailable
copy /Y "!DJ_WORKER_EXE!" "!BUILD!dj-broadcast-worker.exe" >nul
if errorlevel 1 goto :dj_unavailable
set "OPENGIRL_DJ_WORKER_UNAVAILABLE="
goto :dj_done
:dj_unavailable
echo WARNING: DJ worker could not be built or installed. The viewer will still open.
echo WARNING: DJ broadcast is unavailable for this launch. Rebuild it, then relaunch.
:dj_done

REM Copy runtime deps to build dir (relink wipes them)
if not exist "!BUILD!shaders" mkdir "!BUILD!shaders"
copy /Y shaders\*.spv "!BUILD!shaders\" >nul 2>&1
copy /Y sl-engine-dll.dll "!BUILD!" >nul 2>&1
REM Audio/runtime DLLs — the audio WORKER (opengirl.exe --audio-worker) is spawned
REM with the build dir as cwd, so it needs these next to the exe or it fails to load
REM (0xC0000135) and there's NO music/sound. A relink wipes them; re-copy every launch.
REM (yeuph-authorized run.bat change, 2026-06-21 — fixes the recurring lost-audio bug.)
copy /Y libmpg123-0.dll "!BUILD!" >nul 2>&1
copy /Y libc++.dll "!BUILD!" >nul 2>&1
copy /Y libunwind.dll "!BUILD!" >nul 2>&1
copy /Y libwinpthread-1.dll "!BUILD!" >nul 2>&1
copy /Y libopenjp2.dll "!BUILD!" >nul 2>&1
copy /Y openjp2.dll "!BUILD!" >nul 2>&1
REM openjp2.dll needs libgcc_s_seh-1.dll (a source build gets it from tools\fetch_runtime_dlls.ps1).
copy /Y libgcc_s_seh-1.dll "!BUILD!" >nul 2>&1

REM The current Ellie kit's GHC build imports zlib1.dll. Other fleet toolchains
REM may link it differently, so only the Ellie provider path checks the actual
REM executable import and only a real unresolved import is fatal.
if defined OPENGIRL_ELLIE_PROVIDER_CONFIG (
    powershell -NoLogo -NoProfile -ExecutionPolicy Bypass -File "%~dp0tools\stage_ellie_zlib.ps1" -ViewerExe "!VIEWER_EXE!"
    if errorlevel 1 (
        echo RUNTIME STAGE FAILED: Ellie's required zlib1.dll could not be staged.
        pause
        exit /b 1
    )
)

REM Session-36 Item 3: enable per-frame trace by default. User override via
REM `set OPENGIRL_PERF_LOG=0 && run.bat` if needed.
if "%OPENGIRL_PERF_LOG%"=="" set OPENGIRL_PERF_LOG=1

REM Run
powershell -Command "cabal run opengirl -- %* 2>&1 | Tee-Object -FilePath launch_log.txt"
timeout /t 2 /nobreak >nul
exit /b
