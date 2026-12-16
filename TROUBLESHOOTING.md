# Troubleshooting a source build

This page lists the problems people most often hit when they build OpenGirl from source on Windows 10/11 (x64) by
following `AGENTS.md`, and run the test gate as `CONTRIBUTING.md` describes. Each entry shows the message you see,
which file prints it, why it happens, and what to do.

A word in braces, like `{path}`, stands for text that changes from machine to machine. Everything else in a message
block is printed exactly as shown. Where a message comes from another program (cabal, CMake, the linker, Windows)
and not from our scripts, the entry says so and describes it in words, because those programs word it differently
from version to version.

Contents:

1. [Toolchain: GHC, cabal, CMake, Ninja](#1-toolchain-ghc-cabal-cmake-ninja)
2. [Vulkan SDK](#2-vulkan-sdk)
3. [Engine build](#3-engine-build)
4. [Viewer build](#4-viewer-build)
5. [Runtime DLLs](#5-runtime-dlls)
6. [The clean-room commit hook](#6-the-clean-room-commit-hook)
7. [The test gate (`qc_local.ps1`)](#7-the-test-gate-qc_localps1)

If your problem is not here, open an issue with the problem form and paste the message you got.

## 1. Toolchain: GHC, cabal, CMake, Ninja

### GHC 9.12.2 is not installed where the engine build looks

```text
ERROR: Clang not found at {path} (set OPENGIRL_CLANGXX to GHC's mingw clang++.exe)
```

Printed by: `build_engine.sh` line 143.

Cause: the engine is compiled with the clang that ships inside GHC 9.12.2. The script looks for it at
`C:/ghcup/ghc/9.12.2/mingw/bin/clang++.exe`. You see this when GHC 9.12.2 is not installed, when a different GHC
version is installed instead, or when GHCup installed it somewhere else.

Fix:

1. Install the right version: `ghcup install ghc 9.12.2`, then `ghcup set ghc 9.12.2`.
2. If GHCup lives somewhere other than `C:\ghcup`, tell the script where the clang is, in Git Bash:
   `export OPENGIRL_CLANGXX=<GHC dir>/mingw/bin/clang++.exe`, then run `./build_engine.sh --force` again.
3. Do not point it at an MSVC clang or a clang from LLVM's own installer: see
   [the DLL is smaller than expected](#the-engine-dll-is-smaller-than-expected) below.

### The Suite says the toolchain is missing

```text
Install the toolchain first (see AGENTS.md in your OpenGirl checkout).
```

Printed by: `suite/suite_menu.json` line 362.

```text
[run-tests] Nothing to run: no OpenGirl checkout with its toolchain, and no prebuilt tests in qc\. See AGENTS.md.
```

Printed by: `suite/tools/run_tests.ps1` line 42.

Cause: OpenSuite counts the toolchain as ready only when `ghc --numeric-version` prints exactly `9.12.2`
and `cabal` is on `PATH`. Another GHC version, or no `ghc` on `PATH` at all, greys out the test button.

Fix:

1. In a new terminal, run `ghc --numeric-version` and `cabal --version`.
2. If GHC is not 9.12.2, run `ghcup install ghc 9.12.2` and `ghcup set ghc 9.12.2`. If either command is not
   found, add GHCup's `bin` folder to `PATH`.
3. Restart the Suite so it checks again.

### cabal is not on PATH

```text
[qc-local] FAIL: cabal is not on PATH
```

Printed by: `tools/qc_local.ps1` line 168.

Cause: the test gate runs `cabal` and cannot find it. This is usually a terminal that was open before GHCup was
installed.

Fix:

1. Open a new terminal and run `cabal --version`.
2. If it is still not found, install it with `ghcup install cabal 3.14.2.0` and `ghcup set cabal 3.14.2.0`, and make
   sure GHCup's `bin` folder is on `PATH`.

### cabal says the package list does not exist

This message comes from cabal, not from our scripts. Our command that runs into it: `run.bat` line 6:
`cabal build exe:opengirl`.

Cause: cabal has never downloaded the list of Haskell packages on this machine, so it cannot find any dependency.
It says the package list for hackage.haskell.org does not exist and suggests running `cabal update`.

Fix:

1. Run `cabal update` once.
2. Build again.

### Ninja is not found

```text
ERROR: Ninja not found at {path} (set OPENGIRL_NINJA, or put ninja on PATH)
```

Printed by: `build_engine.sh` line 148.

Cause: the engine build uses Ninja. The script looks at `C:/tools/ninja.exe` first and then on `PATH`.

Fix:

1. Download Ninja from https://ninja-build.org and put `ninja.exe` in a folder on `PATH`, or
2. tell the script where it is, in Git Bash: `export OPENGIRL_NINJA=<path to ninja.exe>`.
3. Run `./build_engine.sh --force` again from a new Git Bash window.

### CMake is not found

```text
ERROR: cmake not found on PATH
```

Printed by: `build_engine.sh` line 153.

Cause: CMake is not installed, or its `bin` folder is not on `PATH` in the Git Bash window you build from.

Fix:

1. Install CMake 3.20 or newer from https://cmake.org and let the installer add it to `PATH`.
2. Open a new Git Bash window, check `cmake --version`, and run `./build_engine.sh --force` again.

### CMake is too old

This message comes from CMake, not from our scripts. Our line that causes it: `engine/CMakeLists.txt` line 1:
`cmake_minimum_required(VERSION 3.20)`.

Cause: CMake stops at the first line of the engine's build file and says that CMake 3.20 or higher is required.

Fix: install a current CMake (3.20 or newer) and open a new terminal so the new one comes first on `PATH`.

## 2. Vulkan SDK

### CMake cannot find Vulkan

This message comes from CMake, not from our scripts. Our line that causes it: `engine/CMakeLists.txt` line 8:
`find_package(Vulkan REQUIRED)`.

Cause: CMake reports that it could not find Vulkan (it names the missing library and include folder). The Vulkan
SDK is not installed, or the terminal was opened before the installer set the `VULKAN_SDK` variable.

Fix:

1. Install the Vulkan SDK from https://vulkan.lunarg.com (the version `AGENTS.md` names).
2. Open a new Git Bash window and check that `echo $VULKAN_SDK` prints the SDK folder.
3. Delete `engine/build_clang` (CMake remembers a failed search) and run `./build_engine.sh --force` again.

### glslc is not found

```text
glslc not found. Install the Vulkan SDK or add glslc to PATH.
```

Printed by: `engine/CMakeLists.txt` line 886. CMake shows it under a `CMake Error` line.

Cause: `glslc` compiles the shaders. It comes with the Vulkan SDK, in its `Bin` folder. The SDK is missing, or
`VULKAN_SDK` is not set in this terminal.

Fix: the same three steps as [CMake cannot find Vulkan](#cmake-cannot-find-vulkan) above.

## 3. Engine build

### The OpenJPEG import library is missing

```text
OpenJPEG import library missing: {path}
```

Printed by: `engine/CMakeLists.txt` line 170. CMake shows it under a `CMake Error` line.

Cause: the engine links `engine/build_baseline/Release/libopenjp2.a`, which is part of the repository. It is missing
when the checkout is partial (a sparse checkout, or a download of only some folders).

Fix:

1. Use a full clone: `git clone` the repository, not a partial download.
2. If you use a sparse checkout, add `engine/build_baseline/Release/`, then build again.

### The engine DLL is smaller than expected

```text
WARNING: DLL is smaller than expected (<1.5MB). This may be an MSVC build.
```

Printed by: `build_engine.sh` line 115.

Cause: the engine was compiled by an MSVC-style compiler (MSVC, or a clang that targets MSVC). That DLL has the
wrong ABI for the viewer and fails at run time, even though the build said it succeeded.

Fix:

1. Point the build at GHC's own clang: `export OPENGIRL_CLANGXX=<GHC dir>/mingw/bin/clang++.exe`.
2. Delete `engine/build_clang`. CMake remembers the compiler from the first configure, so this step is needed.
3. Run `./build_engine.sh --force`.

### The dist-newstyle note after an engine build

```text
Note: dist-newstyle build dir not found (run cabal build first)
```

Printed by: `build_engine.sh` line 126.

Cause: the script also copies the new engine DLL beside the viewer exe, at a path that assumes GHC 9.12.2. You see
this note when you have not built the viewer yet, or when cabal built it with another GHC version.

Fix: nothing to do if you start the viewer with `run.bat`, which copies the engine DLL from the repo root on every
launch. If you see it after a viewer build, check `ghc --numeric-version` (it should print `9.12.2`).

## 4. Viewer build

### clone_setup.ps1 says libmpg123.a is missing

```text
[clone-setup] FAIL: {libs folder}\libmpg123.a is missing (partial or sparse checkout?)
```

Printed by: `tools/clone_setup.ps1` line 33.

Cause: the viewer links the tracked `libs\libmpg123.a`, and this checkout does not have it.

Fix: use a full clone (or add `libs/` to your sparse checkout), then run `tools\clone_setup.ps1` again.

### clone_setup.ps1 refuses to touch cabal.project.local

```text
[clone-setup] REFUSED: {path} exists and was not written by this script.
```

Printed by: `tools/clone_setup.ps1` line 53.

Cause: you already have your own `cabal.project.local` (the `{path}` in the message), and the script never overwrites
a file it did not write.

Fix: add the two lines the script prints next (`package opengirlH` and `  extra-lib-dirs: <repo>/libs`) to your file
yourself, then build again.

### The linker cannot find mpg123

This message comes from the linker, not from our scripts. Our line that causes it: `opengirlH.cabal` line 47:
`extra-lib-dirs:  libs`.

Cause: every executable and test-suite links `libmpg123.a` from the clone's own `libs` folder (the `mpg123-link`
stanza; the path is relative to the repo root). The link fails, saying it cannot find `mpg123`, when that file is
missing (a partial or sparse checkout), or when cabal was started from another folder.

Fix:

1. Check that `libs\libmpg123.a` exists in your clone; if not, restore it with git (`git checkout -- libs`).
2. Run once, from the repo root: `powershell -NoProfile -ExecutionPolicy Bypass -File tools\clone_setup.ps1`
   (it also gives cabal the folder as an absolute path).
3. Build again, from the repo root.

### run.bat says the build failed

```text
BUILD FAILED
```

Printed by: `run.bat` line 8.

Cause: `cabal build exe:opengirl` failed. The real error is in cabal's output just above this line.

Fix: scroll up to the first `error:` line and look it up on this page (most often: `cabal update` not run, the engine
not built yet, or the mpg123 link error above). Build the engine with `./build_engine.sh` before the viewer.

### run.bat cannot find the viewer exe

```text
RUNTIME STAGE FAILED: cabal did not report the viewer executable.
```

Printed by: `run.bat` line 19.

Cause: the build passed, but `cabal list-bin exe:opengirl` printed nothing. This happens when `cabal` on `PATH` is not
the one that did the build, or when the build folder was deleted halfway.

Fix: open a new terminal, check `cabal --version` (3.14.2.0), and run `run.bat` again.

## 5. Runtime DLLs

The viewer loads third-party DLLs at run time (OpenJPEG, mpg123, the LLVM and GCC runtimes). A source build gets
them with `tools\fetch_runtime_dlls.ps1`, which takes them from a pinned release zip and checks every file's sha256.

### The runtime DLL list is not pinned yet

```text
[fetch-runtime] FAIL: {list} lists no DLLs yet: the release is not pinned in this checkout
```

Printed by: `tools/fetch_runtime_dlls.ps1` line 97.

Cause: `tools/runtime_dlls.txt` names the release zip and the sha256 of each DLL. The published
list is filled in, so you see this only when your copy of that file lost its DLL lines; the script then refuses both
the download and `-From`.

Fix:

1. Restore the file (`git checkout -- tools/runtime_dlls.txt`), or pull the latest code (`git pull`).
2. If that does not help, download the release zip from the project's Releases page, unzip it, and copy the DLLs listed in the
   "What the Windows kit ships" table of `THIRD-PARTY-NOTICES.md` into the repo root. Do not copy
   `sl-engine-dll.dll`: your own engine build makes that one.

### The list has no download address

```text
[fetch-runtime] FAIL: {list} has no release_url: use -From <release zip or folder>
```

Printed by: `tools/fetch_runtime_dlls.ps1` line 106.

Cause: the list names DLLs but no download address.

Fix: download the release zip yourself and run
`powershell -NoProfile -ExecutionPolicy Bypass -File tools\fetch_runtime_dlls.ps1 -From <the zip>`.

### The download failed

```text
[fetch-runtime] FAIL: download failed: {reason}
```

Printed by: `tools/fetch_runtime_dlls.ps1` line 113.

Cause: no network, a proxy or firewall in the way, or the release address is not reachable right now.

Fix:

1. Open the address the script printed on its `downloading` line in a browser and save the zip.
2. Run the script again with `-From <the saved zip>`. It checks the same sha256 values.

### A sha256 does not match

```text
[fetch-runtime] FAIL: zip sha256 is {got}, the list pins {expected} ({zip})
```

Printed by: `tools/fetch_runtime_dlls.ps1` line 119.

```text
[fetch-runtime] FAIL: {dll}: sha256 is {got}, the list pins {expected}
```

Printed by: `tools/fetch_runtime_dlls.ps1` line 144.

Cause: the zip or one DLL is not the file the list pins: a broken download, a different release, or a file that was
changed. The script stops and copies nothing it cannot check.

Fix:

1. Delete the zip it names (the first message gives its path) and run the script again to download it fresh.
2. If you used `-From`, make sure it is the release the list names. Do not edit `tools/runtime_dlls.txt` by hand.

### A DLL is missing when the viewer or a test starts

This first part comes from Windows, not from our scripts: a dialog says that a `.dll` was not found, or a program
exits with code `-1073741515` (`0xC0000135`). Our line that copies the DLLs beside the exe: `run.bat` line 57:
`copy /Y libopenjp2.dll "!BUILD!" >nul 2>&1`.

The test gate names the same problem in the first line of `qc_summary.txt`:

```text
DLL-NOT-FOUND (0xC0000135: the exe never started; a runtime DLL is missing, not a test result)
```

Printed by: `tools/qc_local.ps1` line 99.

```text
[qc-local] WARNING: libgcc_s_seh-1.dll not found (set OPENGIRL_LIBGCC); openjp2.dll may fail to load (exit 0xC0000135)
```

Printed by: `tools/qc_local.ps1` line 222.

Cause: one of the runtime DLLs is not in the repo root, so it is not copied beside the exe. `openjp2.dll` also needs
`libgcc_s_seh-1.dll`.

Fix:

1. Run `tools\fetch_runtime_dlls.ps1` (see above) so the DLLs are in the repo root.
2. If only `libgcc_s_seh-1.dll` is missing, the test gate also looks in Git for Windows
   (`C:\Program Files\Git\mingw64\bin`), or wherever `OPENGIRL_LIBGCC` points.
3. Start the viewer with `run.bat`, which copies the DLLs beside the exe on every launch.

## 6. The clean-room commit hook

The clean-room hook is optional: it runs only in a clone where someone ran `tools\install_cleanroom_hook.ps1`. It
checks the lines a commit adds, and the commit message, for names that only appear in another viewer's source code.

### The hook refuses a commit

```text
 CLEAN-ROOM CHECK FAILED - LL/Firestorm source material found
```

Printed by: `tools/cleanroom_check.ps1` line 267.

Cause: an added line or the commit message matches one of the patterns at the top of `tools/cleanroom_check.ps1`. The
hits are listed just below the banner. Besides symbol and file names from another viewer, one pattern is the full
English name of the LGPL licence, so a licence header that spells the name out is refused too.

Fix:

1. Rewrite the line in your own words, or describe what you measured instead of how another program works inside.
2. For a licence note, write the short name `LGPL-2.1` instead of the licence's full name.
3. If the hit really is fine (for example a document that quotes a licence), add a line
   `CLEANROOM-OK: <why>` to the commit message. The hits are still printed and kept with the commit, so say why.

### The hook cannot find the checker

```text
cleanroom hook: no tools/cleanroom_check.ps1 in '{repo}' - REFUSING an unchecked commit.
```

Printed by: `.githooks/commit-msg` line 19.

Cause: you are committing on a branch that is older than the checker, so `tools/cleanroom_check.ps1` is not in the
working tree.

Fix: rebase your branch onto the current `master`, or add `CLEANROOM-OK: <why>` to the commit message.

### The hook fails on Linux or macOS

This message comes from the shell, not from our scripts. Our line that causes it: `.githooks/commit-msg` line 23:
`exec powershell -NoProfile -ExecutionPolicy Bypass -File "$chk" -MessageFile "$1"`.

Cause: the hook runs Windows PowerShell under the name `powershell`. Outside Windows that command usually does not
exist, so the shell says it is not found and the commit is refused.

Fix: the hook is optional. On that machine, turn it off with `git config --unset core.hooksPath` (or delete the
`commit-msg` file the installer copied into `.git/hooks`), and run `tools\cleanroom_check.ps1` on Windows before you
open a pull request.

### The installer will not replace an existing hook

```text
REFUSING: {hook} already exists. Inspect it and merge by hand, or pass -Force.
```

Printed by: `tools/install_cleanroom_hook.ps1` line 43.

Cause: your clone already has a `commit-msg` hook, and the installer never overwrites one silently.

Fix: look at the existing hook. If you do not need it, run the installer again with `-Force`; otherwise add the
clean-room call from `.githooks/commit-msg` to your hook by hand.

## 7. The test gate (`qc_local.ps1`)

`tools\qc_local.ps1` builds and runs the QuickCheck suite and the source gate. The first line of
`dist-newstyle\qc-local\qc_summary.txt` is the verdict: `PASS`, `FAIL` or `INCOMPLETE`. Its exit codes: 0 PASS,
1 FAIL, 2 INCOMPLETE, 3 a setup or build problem, 4 the bench lock is held.

### The engine is not built yet

```text
[qc-local] FAIL: missing {path} (build and deploy the engine: ./build_engine.sh)
```

Printed by: `tools/qc_local.ps1` line 173.

Cause: the test suites link the engine. The gate needs `sl-engine-dll.dll` and `openjp2.dll` in the repo root and
`engine\build-oa1-channel\libsl-engine-dll.dll.a`.

Fix:

1. Build the engine from Git Bash: `./build_engine.sh --force`.
2. If `openjp2.dll` is the missing file, get the runtime DLLs ([section 5](#5-runtime-dlls)).
3. Run the gate again.

### The engine DLL and its import library do not match

```text
[qc-local] WARNING: sl-engine-dll.dll is newer than engine\build-oa1-channel\libsl-engine-dll.dll.a; if they do not match, run ./build_engine.sh --copy
```

Printed by: `tools/qc_local.ps1` line 176.

Cause: the DLL in the repo root was replaced after the import library was copied, so the two may come from different
builds.

Fix: run `./build_engine.sh --copy` from Git Bash (it copies both from the last engine build), then run the gate again.

### The properties suite does not build

```text
[qc-local] FAIL: the properties suite did not build
```

Printed by: `tools/qc_local.ps1` line 196.

Cause: a compile error in the code or tests, or a toolchain problem from section 1.

Fix: open `dist-newstyle\qc-local\build_properties.err.txt` (the gate prints the path on the line before) and read
the first `error:`. If it is a dependency or toolchain message, check sections 1 and 4 first.

### The test gate refuses to run: bench lock

```text
[qc-local] REFUSED: bench lock held: {lock file} : {holder}
```

Printed by: `tools/qc_local.ps1` line 135.

Cause: a file named `.bench-lock` in the repo root (or the file `OPENGIRL_BENCH_LOCK` names) says a performance
measurement is using this machine, and a heavy build would spoil it.

Fix: wait for the measurement to finish. If you know nothing is running, delete the stale lock file, or run the gate
with `-IgnoreBenchLock`.

### The verdict is FAIL

```text
failed properties: {names}
```

Printed by: `tools/qc_local.ps1` line 120. It is a line of `qc_summary.txt`.

Cause: one or more QuickCheck properties failed; their names are on this line.

Fix:

1. Look up each name in `dist-newstyle\qc-local\properties.out.txt`: the lines after `*** Failed` give the
   counterexample QuickCheck found.
2. Fix the code (or the property, if the property is wrong) and run the gate again.

### properties.exe exits 1 at the very end

```text
exit-1-is-the-final-oracle-step (the oracle file is absent by design; it runs after every property group)
```

Printed by: `tools/qc_local.ps1` line 102. It appears as the `note=` on the first line of `qc_summary.txt`.

Cause: the last step of the properties suite reads a data file that is never distributed, so the program exits 1
after all the property groups have run.

Fix: nothing. The gate knows about this exit and does not count it as a failure; the verdict on the same line is the
one that counts.

### properties.exe is not found

```text
[qc-local] FAIL: properties.exe not found under dist-newstyle\qc (run without -NoBuild)
```

Printed by: `tools/qc_local.ps1` line 215.

Cause: you ran the gate with `-NoBuild`, but it has never built the suites in `dist-newstyle\qc`.

Fix: run the gate once without `-NoBuild`.
