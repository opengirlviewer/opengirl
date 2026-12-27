# OpenGirl Viewer, and OpenSuite

OpenGirl is a Second Life viewer written in Haskell, with a C++ Vulkan engine. It also uses open source libraries, and
some code, data and rules from Linden Lab's open source viewer. Its third-party notices list the ones we know of.

This repository holds the viewer **and** the tools we use to build it: a network recorder with a privacy filter, an
offline replay bench, capture readers, and the QC gates (the checks every change must pass). They are built for fast
iteration with AI coding agents.

**To play OpenGirl, get the normal player build from opengirlviewer.com.** The OpenGirl in the Suite, and anything built with
the cabal flag `dev-tools`, is a development build: dev use only, not for everyday play.

Babygirl is the project's former name. You may still see it in a few identifiers and older files.

**Got Claude? Clone it, read `AGENTS.md`, and start.**

## The three friends

OpenSuite is the `suite\` folder of this repository. Start it with `suite\Suite.bat`, or install it with
OpenSuite Setup from https://github.com/opengirlviewer/releases/releases
(`suite\AGENTS.md` says more; this repository's own Releases page is empty). Its three friends: CaliGirl, CottageGirl, GothGirl.

## Quick start (Windows x64)

**First** install everything `AGENTS.md` section 2 lists, and set the environment the way it shows: Git for Windows,
the Vulkan SDK, CMake, the Visual C++ runtime, Python 3.12 or newer, GHC 9.12.2, cabal and Ninja. You also need a GPU
and driver with Vulkan 1.2, and a Second Life account to log in (replays need no account).

The first full build is about an hour of waiting on a 6-core laptop, and needs about 10 GB of disk with the tools.

Then open **Command Prompt** (cmd.exe) and run these lines in order:

Type these one at a time. Don't paste the whole block: anything typed while the viewer is open gets lost.

```
git clone https://github.com/opengirlviewer/opengirl.git
cd opengirl
cabal update
powershell -NoProfile -ExecutionPolicy Bypass -File tools\clone_setup.ps1
"C:\Program Files\Git\bin\bash.exe" ./build_engine.sh
powershell -NoProfile -ExecutionPolicy Bypass -File tools\fetch_runtime_dlls.ps1
powershell -NoProfile -ExecutionPolicy Bypass -File tools\fetch_rts.ps1
run.bat
powershell -NoProfile -ExecutionPolicy Bypass -File tools\qc_local.ps1
```
1. `cabal update`: once per machine (it downloads cabal's package list).
2. `clone_setup.ps1`: once per clone.
3. `build_engine.sh`: the Vulkan engine, once per clone and after any `engine\` change. Git installed somewhere else?
   Use the `bin\bash.exe` in your Git folder.
4. `fetch_runtime_dlls.ps1`: once per clone; the runtime DLLs from the pinned release, sha256-checked.
5. `fetch_rts.ps1`: once per clone; our fixed copy of GHC's runtime. Without it the build silently links the stock one,
   which can freeze. `run.bat` prints which one you have: `[rts] OURS` or `[rts] STOCK`.
6. `run.bat`: builds the viewer and launches it. It waits for you (for a key after a failed build, for the viewer
   window to close after a good one), so it is for a person at the keyboard; agents build as `AGENTS.md` section 2 says.
7. `qc_local.ps1`: the full QC gate; exit 0 = PASS. If this step stops with `m31 gate: FAIL`, type `chcp 65001` in the same
   window and run it again. That happens on PCs whose console isn't set to UTF-8 or US English. If it still fails, it's a
   real failure.

Stuck? See `TROUBLESHOOTING.md`.

## Record, replay, measure

There is no recording of a real place to download yet (`AGENTS.md` §4 has one command that makes a small made-up one), and
recording needs the record build. The easy way is the **Record** button in OpenSuite,
which comes with that build. `run.bat` builds the normal flavor, which has no recorder; to build the record build yourself,
see `AGENTS.md` §4. It signs in to Second Life as **OpenGirlDev**; the normal viewer signs in as **OpenGirl**.

- Chat, IMs and names are filtered at record time (see `AGENTS.md` §4 for the filter's limits).
- `powershell -NoProfile -ExecutionPolicy Bypass -File tools\replay.ps1 -Capture C:\captures\my.nrpcap -FrameTarget 1500`
  replays a capture offline, with no login and no network, so runs can be compared.
- The perf trace and the replay summary land in `dist-newstyle\replay-local\`.

## Licence

OpenGirl is under the GNU Lesser General Public License, version 2.1 (`LICENSE`). Third-party components and their
licences are in `THIRD-PARTY-NOTICES.md`. How some older modules were written is in `DISCLOSURE.md`.

The name OpenGirl is not covered by the licence. Forks pick their own name. The artwork has its own licences (mostly
CC BY 4.0), listed under "Artwork" in `THIRD-PARTY-NOTICES.md`.

Second Life is a trademark of Linden Research, Inc. OpenGirl is not affiliated with or endorsed by Linden Lab.
Claude and Claude Code are trademarks of Anthropic, PBC. OpenGirl is not affiliated with or endorsed by Anthropic.

## Report a problem

- Bugs and crashes: open an issue on this repository. Say what you did, what you saw, and which build you ran.
- Security problems: report them privately with GitHub's private vulnerability reporting on this repository
  (Security tab, "Report a vulnerability"), or write to support@opengirlviewer.com. Please do not post them in a public issue.

## Rules for contributors

- Code from another viewer is welcome if its licence fits LGPL-2.1: keep its copyright notice, say where it came
  from, and add it to `THIRD-PARTY-NOTICES.md` (`AGENTS.md` §10). Nothing proprietary.
- Measure, then claim. Every change passes `tools/qc_local.ps1`.
- Never automate a live Second Life login. Measurements come from replays.
- The rest is in `CONTRIBUTING.md`.
