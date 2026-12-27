# Working on OpenGirl with an AI coding agent

OpenGirl is a Second Life viewer written in Haskell, with a C++ Vulkan engine. The suite around it (network capture,
offline replay, readers, oracles) is there so that an agent can change the viewer and **prove** the change with
numbers instead of guessing. This page is the contract a fresh agent works under: build, check, measure, and the rules
that keep it correct.

**The name:** OpenGirl was called "Babygirl" until December 2026. A few internal identifiers and older files
still say Babygirl; it is the same project.

**Getting Claude Code** (if that is your agent): install it with Anthropic's own installer, in PowerShell
`irm https://claude.ai/install.ps1 | iex` (code.claude.com/docs/en/setup). It needs a paid Claude plan or an Anthropic
Console account. Claude Code uses Git Bash when Git for Windows is installed and PowerShell without it; building the
viewer needs Git either way (section 2). OpenSuite is the `suite\` folder of this repository. Start it
with `suite\Suite.bat`, or install it with OpenSuite Setup from
https://github.com/opengirlviewer/releases/releases (this repository's own Releases page is empty). Its "Install Claude Code" button runs exactly that command in a window you can watch, after you say
yes; the Suite never ships its own copy. OpenSuite is not affiliated with or endorsed by Anthropic. In OpenSuite, four
buttons run their scripts directly (Run OpenGirl development build / Run my build, Record, Replay, Run tests); most of
the others open Claude Code and run one of the Suite's own commands. The Suite's `AGENTS.md` says what each one does.

## 1. Layout

| path | what |
|---|---|
| `app/OpenGirl.hs` | main loop, state, callback wiring |
| `src/Viewer/` | the viewer: protocol (`UdpCircuit.hs`), scene, meshes, avatars, GUI as pure `[UICmd]` lists |
| `src/LL*/` | Haskell rewrites of the protocol, maths, imaging, character and appearance libraries |
| `engine/` | the C++ Vulkan engine, built separately into `sl-engine-dll.dll`; shaders in `engine/shaders/` |
| `app/*Selftest.hs` | about 60 selftest executables (§5) |
| `test/` | test-suites, including `properties` (the QuickCheck suite) |
| `tools/` | the suite: setup, QC, replay, capture readers, guards |

GUI is immediate-mode: Haskell emits a declarative `[UICmd]` list every frame, ImGui draws it, and `[UIEvent]`s come
back. Do not add retained widget state.

## 2. Set up and build (Windows x64)

You also need a GPU and driver with Vulkan 1.2, and a Second Life account to log in. Replays need no account.
Stuck at any step? See `TROUBLESHOOTING.md`.

**Time and disk, once per PC.** Downloads apart, the first full build is about an hour of waiting. Measured on a
laptop with a Ryzen 5 5500U (6 cores), 2026-12-16: the engine 2 minutes, the viewer 38, the QC gate of section 3 29; later
builds only compile what changed. The build takes about 2 GB of disk. Unpacked on another PC, GHC takes 3.5 GB and the
Vulkan SDK 3.6 GB.

### Prerequisites (install once)

These four, plus Python below, are the only installers. The table's versions are the ones the clean-account build was
tested with, and each of its commands was checked to resolve to exactly that version.

| prerequisite | tested version | install |
|---|---|---|
| Vulkan SDK | 1.4.350.0 | `winget install --id KhronosGroup.VulkanSDK --exact --version 1.4.350.0` (its installer sets `VULKAN_SDK`) |
| Git for Windows | 2.54.0 | `winget install --id Git.Git --exact --version 2.54.0` |
| CMake | 4.3.3 | `winget install --id Kitware.CMake --exact --version 4.3.3` |
| Visual C++ 2015-2022 runtime (x64) | 14.51.36231.0 | `winget install --id Microsoft.VCRedist.2015+.x64 --exact --version 14.51.36231.0` |

The clean-account test ran on a machine that already had these four, so it did not exercise the install commands
themselves. Newer versions are untested (a newer Visual C++ runtime is backward compatible). Run the winget lines in a
window you watch: the first winget run on a PC asks you to accept its source agreements. No `winget`? Install App
Installer from the Microsoft Store.

**Python 3.12 or newer** is needed too: the QC gate (section 3) runs a Python script (`test/Gate/test_m31_reduce.py`),
and the capture readers (section 4) are Python. Install it from python.org. The gate looks first in python.org's
default per-user folder (`%LOCALAPPDATA%\Programs\Python\`), then for `python3` and `python` on PATH; on a clean PC,
`python` only opens the Microsoft Store.

### Toolchain (download and unpack; nothing to install)

| tool | version | get it |
|---|---|---|
| GHC | 9.12.2, **int_native** build | https://downloads.haskell.org/~ghc/9.12.2/ghc-9.12.2-x86_64-unknown-mingw32-int_native.tar.xz, sha256 `680a85bbe2611c2b60e892a7157701a512864412bed5275ff46a468c45681668`. Windows' own `tar -xf` unpacks it. |
| cabal-install | 3.14.2.0 | https://downloads.haskell.org/~cabal/cabal-install-3.14.2.0/cabal-install-3.14.2.0-x86_64-windows.zip, sha256 `7b97779519f7c4e86d7a87ff2ec57777c17ca69389b968f363fbfbdbf4ae8536` |
| Ninja | 1.13.2 | https://github.com/ninja-build/ninja/releases/download/v1.13.2/ninja-win.zip, sha256 `07fc8261b42b20e71d1720b39068c2e14ffcee6396b76fb7a795fb460b78dc65` |
| clang / clang++ | 14.0.6 | already inside GHC: `<ghc>\mingw\bin\`. Do not install another clang. |
| bash | (Git's) | `C:\Program Files\Git\bin\bash.exe`, or `bin\bash.exe` in the folder you installed Git into. Git for Windows does not put it on PATH: call it by full path, or use Git Bash. |

`<ghc>` is the folder you unpacked GHC into: the one that holds `bin\` and `mingw\`. Every build window needs GHC's
`bin\`, cabal and ninja on PATH, `C:\Program Files\Git\usr\bin` appended LAST (two dependencies, network and
unix-time, run a ./configure script that needs `sh`; last, so its Unix tools never shadow Windows or GHC ones), and
`OPENGIRL_CLANGXX=<ghc>\mingw\bin\clang++.exe` (without it, `build_engine.sh` looks for clang++ under
`C:\ghcup\ghc\9.12.2\mingw\bin\`). Set them once for your user. In **PowerShell**, with your own three folders:

```
$ghc   = 'C:\tools\ghc-9.12.2'   # the unpacked GHC: holds bin\ and mingw\
$cabal = 'C:\tools\cabal'        # holds cabal.exe
$ninja = 'C:\tools\ninja'        # holds ninja.exe
$old = [Environment]::GetEnvironmentVariable('Path', 'User')
[Environment]::SetEnvironmentVariable('Path', "$ghc\bin;$cabal;$ninja;$old;C:\Program Files\Git\usr\bin", 'User')
[Environment]::SetEnvironmentVariable('OPENGIRL_CLANGXX', "$ghc\mingw\bin\clang++.exe", 'User')
```
Then close every Command Prompt and PowerShell window and open a new one: only new windows see these values, and the
`VULKAN_SDK` the Vulkan SDK installer set. If ninja is not on PATH, set `OPENGIRL_NINJA=<path>\ninja.exe` instead.
cabal keeps its downloads and package store in `%APPDATA%\cabal` unless `CABAL_DIR` says otherwise.

Use the **int_native** GHC (its big-number code is GHC's own, not the GMP library). A stock GHC 9.12.2 also builds the
viewer and is legal, but it links GMP into the binary, so the result differs from a release build (its viewer may also
need zlib1.dll, which the release does not carry; the int_native GHC does not).

### Build

In **Command Prompt** (cmd.exe), one line at a time (the first two lines get the source and enter its folder):

```
git clone https://github.com/opengirlviewer/opengirl.git
cd opengirl
cabal update
powershell -NoProfile -ExecutionPolicy Bypass -File tools\clone_setup.ps1
"C:\Program Files\Git\bin\bash.exe" ./build_engine.sh
powershell -NoProfile -ExecutionPolicy Bypass -File tools\fetch_runtime_dlls.ps1
powershell -NoProfile -ExecutionPolicy Bypass -File tools\fetch_rts.ps1
run.bat
```
- `cabal update` downloads cabal's package list: once per machine. Without it the first viewer build stops ("the
  package list for hackage.haskell.org does not exist").
- `clone_setup.ps1` (once per clone) points cabal at this clone's `libs\`: it writes a gitignored
  `cabal.project.local`, and it never overwrites one it did not write.
- `build_engine.sh` builds the engine: once per clone, and after any `engine/` change.
- `fetch_runtime_dlls.ps1` (once per clone) fetches the runtime DLLs from the pinned release, sha256-checked.
- `fetch_rts.ps1` (once per clone, before the first viewer build) fetches our fixed GHC runtime the same way.
- `run.bat` builds the viewer, stages DLLs and shaders beside the exe, and launches it. It is for a person at the
  keyboard: after a failed build it waits at `pause` for a key, and after a good one it returns only when the viewer
  window closes. **Agents** build with `cabal build exe:opengirl` instead, and check with section 3.
- **A fresh clone has no engine DLL, no import lib and no compiled shaders**: they are release assets, not part of the
  repository.
  `build_engine.sh` writes `sl-engine-dll.dll` (repo root) and its import lib (`engine/build-oa1-channel/`), which the
  viewer and the test-suites link, so the two always match. Run it before `run.bat`: without it the viewer build fails,
  because the `sl-engine-dll` library it links does not exist.
- `build_engine.sh` finds its compilers through `OPENGIRL_CLANGXX` (GHC's mingw `clang++.exe`; **not** an MSVC-target
  clang, which builds a broken DLL), `OPENGIRL_CLANG` (default: the `clang.exe` beside it) and `OPENGIRL_NINJA`
  (default: ninja on PATH). `--force` rebuilds and `--copy` only deploys. After a real build it also copies the
  compiled shaders into `shaders/` (only the files whose bytes changed; `run.bat` stages them beside the exe).
- After an engine build, `git status` stays clean: `sl-engine-dll.dll`, its import lib, `engine/build_clang/` (the CMake
  build directory) and the compiled shaders in `shaders/` are build output, and `.gitignore` ignores them. Never commit
  them: the release assets carry the prebuilt copies.
- **GHC runtime:** the viewer links our copy of GHC's runtime with four fixes (a freeze, slow memory growth,
  a crash and a wait at exit: `integration/rts/README.md`). `fetch_rts.ps1` puts that file in place, sha256-checked. **Without it the build does not
  fail: it links GHC's stock runtime.** `run.bat` prints which one the finished viewer has (`[rts] OURS` or
  `[rts] STOCK`; `OURS, OLDER` = run `fetch_rts.ps1` again); a plain `cabal build` prints nothing, so run `tools\check_rts.ps1` after it.
- **Runtime DLLs:** what you build loads third-party DLLs at run time (OpenJPEG, mpg123, the LLVM and GCC runtimes);
  the repository does not carry them. `tools\fetch_runtime_dlls.ps1` takes them from the release zip pinned in
  `tools/runtime_dlls.txt`, checks every sha256, and puts them in the repo root, where `run.bat` stages them. It stops
  on any missing file or wrong hash and never copies the release's `sl-engine-dll.dll` (your build makes its own).
  Offline: `-From <release zip or unpacked kit>`. Git ignores them: never commit them.
- **Prebuilt release binaries** (the release assets, also in the Suite's `runtime\` folder): the engine DLL, its
  shaders and the runtime DLLs, built from one tag, sha256 in the release notes. They are for running without
  building.
- The recorder exists only in builds with the cabal flag `capture` (the OpenSuite record build) or `dev-tools` (the
  development build, which also has the other capture tools). Both flags are off by default. User builds never contain
  a recorder, and `tools/devtools_absence_scan.ps1` checks the binaries for that.
- **Gate:** before you ask anyone to test, the build succeeds and section 3's QC command exits 0. No broken builds on
  the main branch.

## 3. QC: one command

In **Command Prompt**:
```
powershell -NoProfile -ExecutionPolicy Bypass -File tools\qc_local.ps1
```
Exit codes: 0 PASS, 1 FAIL, 2 INCOMPLETE, 3 precondition, 4 bench lock. It builds `properties`, builds and runs the
`m31-gate-phase01` gate, compiles every other test-suite, and writes
`dist-newstyle\qc-local\qc_summary.txt`. **PASS** needs all properties and all 11 groups passed, the gate passed and
every suite compiled. It uses its own build dir (`dist-newstyle\qc`) so it never forces a viewer rebuild.
`-SummarizeOnly` re-reads the last run. 741 properties in the v0.7.3.1 release.

**Rule:** every new pure function that encodes a protocol fact or an invariant gets a property. Write the property first.

## 4. Replay: the offline bench

There is no recording of a real place to download yet, and recording your own needs the record build (**Record** below).
For a first PASS without a login, make a small made-up capture (a few test messages, not a real place):
```
python tools\nrpcap_synth_richer.py my.nrpcap
```
Replay needs an exe with its DLLs and shaders beside it: run `run.bat` once, or pass `-Exe` with the Suite's
`runtime\opengirl.exe`. Then, in **Command Prompt**:
```
powershell -NoProfile -ExecutionPolicy Bypass -File tools\replay.ps1 -Capture my.nrpcap
powershell -NoProfile -ExecutionPolicy Bypass -File tools\replay.ps1 -Capture my.nrpcap -FrameTarget 1500 -PauseAtEof -TimeoutSec 300
```
The first line plays the capture offline and keeps the logs; the second renders a fixed frame (below).
- `--replay-mode` means no login. The viewer refuses every non-loopback connection and reports it as
  `[REPLAY-EGRESS-VIOLATION]`, and `replay.ps1` calls such a run **VOID** (exit 2). The launcher
  (`tools/u10_replay_job_launcher.ps1`) refuses argv without replay mode and kills the whole process tree at the
  timeout.
- `-FrameTarget N` plays the recording frame by frame instead of by the clock, and stops at frame N, so runs are
  comparable. Byte-identical frames between two runs are not proven yet: run the same build twice first, and count
  only a difference larger than that. That frame is your A/B unit. `-PauseAtEof` holds it until the timeout.
- **Assets:** a replay is hermetic only with the capture's bundle `<capture>.assets\`. The recorder writes it
  when the recording ends. Without it `replay.ps1` refuses, and `-AllowNoAssets` runs anyway (misses are logged as
  `[REPLAY-MISS]`).
- Output (`dist-newstyle\replay-local\...`): viewer logs, `replay.perf.csv` (per-frame phase timings) and
  `replay_summary.txt`. Exit 0 means EOF was reached cleanly.
- **Record:** the easy way is the **Record** button in OpenSuite, which comes with the record build. To build that
  yourself, run `run.bat` once (it puts the DLLs and shaders beside the exe), then in the same clone:
  ```
  cabal build exe:opengirl --flags="-dev-tools +capture"
  ```
  This replaces the normal exe in the same folder; the next plain build or `run.bat` puts the normal one back. Start the
  exe with `OPENGIRL_NETCAPTURE_PATH` set to the file to write, for example `C:\captures\my.nrpcap`, log in yourself,
  and quit normally to finish the recording. The folder must exist. (These source steps are read from the code and not
  yet tested from a fresh clone.)
- **Login name:** the record build signs in to Second Life as **OpenGirlDev**. The user build and the development build
  sign in as **OpenGirl**.
- **What a recording keeps:** in the record build the **privacy filter** is always on: chat and IM text are emptied,
  names and the avatar UUIDs the filter recognises become stable stand-ins ("Avatar P0003"), and downloaded asset files
  are encrypted before they are written. The rest is not encrypted, and it holds the session's access links: share a
  recording only after that session has logged out, and only with someone you trust. `suite/AGENTS.md` has the details.
  **The filter's limits:** it can miss an ID, so a recording can still point to a person or a group; region names, places
  and times stay readable. A development build does not encrypt the asset files, and it keeps free text outside the known
  carriers (object names, hover text, notecards, group and inventory names). A filtered replay is consistent but not
  byte-identical to the unfiltered session. **Never publish a capture of other people without their consent.** Known
  issue: a filtered capture can replay with some avatars missing.
- **Never drive a live login from automation.** Measurements come from replays; a live session is a human at the
  keyboard.
- **Read a capture:** `tools/nrpcap_list.py` (summary + format check), `tools/texanim/capdecode.py` (object,
  texture-animation and light decode), `tools/nrpcap_avatar_audit.py` (avatar delivery). `tools/nrpcap_synth_*.py` make
  synthetic captures for tests.

## 5. Selftests: the PASS line and the NEG control

Each `app/*Selftest.hs` is a small executable. It prints one PASS line, and it takes a **NEG argument** that breaks its
own input on purpose; with that argument it **must** fail. `tools/selftest_registry.txt` lists the ones every build
runs, one per line:
```
name | PASS regex | NEG arg | source | NEG regex
```
A selftest without a working NEG control proves nothing: it may never look at the thing it claims to check.

## 6. Measuring performance

- The perf trace (`OPENGIRL_PERF_LOG=1`; `run.bat` and `replay.ps1` turn it on) writes per-frame phase timings.
- One measurement per machine at a time. `qc_local.ps1` refuses to run while `<repo>\.bench-lock` exists. Use the
  same file to keep your own builds off a box that is measuring.
- A/B means the same capture, the same `-FrameTarget` and the same machine, run **A/B/B/A** (A, then B twice, then A
  again, so slow drift cancels out). Report the noise floor next to the delta.
- Per-frame hot-path work belongs in the C++ engine and should be change-driven, not polled every frame.

## 7. Oracles: what they prove, how to add one

An oracle is a check whose verdict a change cannot argue with.

| oracle | proves |
|---|---|
| QC properties | pure laws: codecs round-trip, decoders match the wire format, maths identities |
| selftests + NEG | one subsystem's contract, with a control that shows the check can fail |
| the m31 gate (`test/Gate/Main.hs`) | a fixed list of in-process GUI and state checks (FFI stub coverage, the GUI reducer, inventory, login menu, teleport, panels and dock layout, landmarks, camera, the Suite menu) |
| replay | the same recorded session on every run; a change shows up as a pixel or timing delta on the same frame, larger than the difference between two runs of one build |

**Adding one:**
1. Write down **before running** what it proves and which result would prove it wrong.
2. Build the **negative control**: a mutant input or NEG argument that must fail. An oracle that is wired but cannot
   discriminate is not an oracle.
3. Make it print one machine-readable PASS/FAIL line, and register it (the selftest registry or a test-suite).
4. Run it on replays only.
5. Report the numbers you got, including when they say "no".

## 8. The frame: PIN taxonomy (the anti-spaghetti rule)

Every node in the frame belongs to exactly one class:

| class | meaning |
|---|---|
| `PIN_RENDER` | must run on the render thread: GPU and palette frees, the deferred-destroy drain, buffer create/destroy, ImGui |
| `PIN_ENGINE` | Vulkan record / submit / present |
| `PIN_SOLE_FORCER(domain)` | a Haskell node that is the **only** forcer of its thunk domain, at most one live per domain. This is what makes an off-render-thread Haskell lane legal: disjointness, not serialization |
| `PIN_SEQ(chain)` | order-carrying chains. A missed member is a use-after-free or a silently wrong avatar |
| `FREE` | plain data in, plain data out, any thread |

Rules: (1) nobody claims "more parallelism available" without publishing `SE_max = totalNodeMs / pinnedMs`;
(2) new frame-path code declares its class, and Haskell runs off the render thread only under a written sole-forcer
claim; (3) changing a pin needs an oracle that provably discriminates.
**Sort order is part of the contract:** the transparent pass needs a **total** order (tie-break on values that do not
depend on list length). `std::stable_sort` is not a fix.

## 9. Do not break (each of these was a crash or a regression once)

- Free palette buffers on the **render thread only**. Other threads queue the work (`paletteInvalidQueueRef`).
- No `forkIO` for scene resolution. Two threads forcing the same lazy thunk crash the RTS; see `PIN_SOLE_FORCER`.
- Keep the `-xn` RTS flag (non-moving GC) and the `crashPhasePtr` pokes.
- Keep the synchronous image-pool drain in the engine's texture-clear path. It prevents allocator fragmentation.
- Texture-manager lock order is `lookup < claim < pendingUploads < resolution < {flip, meshReady}`. Some writers are
  render-thread-only by convention, and "fixing" them with a lock deadlocks.
- When you move code out of a module, add `{-# INLINE #-}` to the exported functions.
- The viewer (`src/`, `app/`) is Haskell only. C++ lives in `engine/` and is built by `build_engine.sh`; do not mix
  it into the Haskell tree.
- The avatar visibility classifier (`isNonSentinel`, `isBodyDetail`, `isMeshHeadPart`) decides which avatar faces
  draw, and eyes (the sclera) have broken here before. A change to it carries a written argument for why eyes stay
  right, plus a before/after check on real avatars at a normal camera distance.
- `.gitignore` keeps every line that holds credentials and private files out of git. Adding lines is fine; removing
  one needs a stated reason in the commit.
- Features ship **on by default**. A flag, if any, is an opt-out. Only throwaway diagnostics may default off, and they
  are deleted when done.

## 10. Code from other viewers

OpenGirl is LGPL-2.1, the same licence as the Second Life Viewer and Firestorm. You may read their source and reuse
it. When you take code from them (or from any other project):
- keep its copyright notice, and add a source note beside it: which project, which file;
- add an entry to `THIRD-PARTY-NOTICES.md` in the same change;
- bring nothing proprietary along. Those viewers link pieces under other licences (FMOD and Kakadu, for example);
  none of that may enter OpenGirl.
- Until 2026-12-16 this project worked under a clean-room rule (no reading of another viewer's source). The owner
  dropped it that day. `DISCLOSURE.md` keeps the history of how older modules were written.

## 11. Working style that holds up

- Measure, then claim. "It should be faster" is not a result.
- Small shippable steps: each builds, passes `qc_local.ps1` and is measured.
- Say what you did not check.
