# The GHC runtime this viewer links

`opengirl.exe` links a copy of GHC 9.12.2's threaded runtime (`libHSrts-1.0.2_thr.a`) with **four small fixes**. Every
other part of that file is GHC's own, unchanged, and your installed GHC is never touched.

| fix | patch | what the stock runtime does |
|---|---|---|
| freeze | `ghc-9.12.2-nonmoving-flags-hoist-fix.patch` | `NonMovingMark.c`: a wait loop reads a flag once and never again, so it can spin forever while the background garbage collector runs. The viewer freezes. This carries over a fix made in GHC itself. |
| memory | `ghc-9.12.2-nursery-trim-fix.patch` | `Storage.c`: some memory blocks are never given back after a collection, so memory use grows slowly over hours. This fix is ours. |
| crash | `ghc-9.12.2-apstack-remember.patch` | `Apply.cmm`, `NonMovingMark.c`: when an interrupted calculation is taken up again, the background garbage collector isn't told which values it still needs, and can free them. A small test program of ours crashed this way; we haven't seen it happen in the viewer. This fix is ours. |
| exit | `ghc-9.12.2-nonmoving-worker-fix.patch` | `NonMoving.c`: a program that ends right after it started can wait forever at its end. The same patch stops the collector from reading one step past the end of its list of free memory. This fix is ours. |

## Get it

```
powershell -NoProfile -ExecutionPolicy Bypass -File tools\fetch_rts.ps1
```
This downloads the file from the release pinned in `tools/rts_runtime.txt`, checks its sha256 and puts it in
`integration\rts\lib\`, where `opengirlH.cabal` looks first. **If the file is missing, the build does not fail and prints
no warning: it links GHC's stock runtime.** To see which one a finished viewer has:

```
powershell -NoProfile -ExecutionPolicy Bypass -File tools\check_rts.ps1
```
It prints `[rts] OURS` (all four fixes), `[rts] OURS, OLDER` (only the first two: run `tools\fetch_rts.ps1` again, then build)
or `[rts] STOCK`. `run.bat` runs this check for you after each build.

## Build it yourself

You need GHC 9.12.2 and Git Bash. `GHC_ROOT` is the folder that holds GHC's `bin` and `mingw`.
Run the three scripts in this order, from the top folder of the repository:

```
GHC_ROOT=/c/tools/ghc-9.12.2 bash integration/rts/build_rts_hoistfix.sh
GHC_ROOT=/c/tools/ghc-9.12.2 bash integration/rts/build_rts_nurseryfix.sh
GHC_ROOT=/c/tools/ghc-9.12.2 BASELIB="$PWD/integration/rts/lib/libHSrts-1.0.2_thr.a" bash integration/rts/build_rts_markfix.sh
```
Each one downloads GHC's source, compiles every file it changes twice (without and with the patch), and stops unless the
unpatched version matches your installed GHC instruction for instruction and the patch changed only the functions it
should. Your file will not have the same sha256 as ours: the object files hold the folder they were built in.

## Licence

GHC's runtime is under the Glasgow Haskell Compiler License (BSD-3-Clause), Copyright 2002, The University Court of the
University of Glasgow. The full text is in `licenses/GHC-LICENSE.txt`. The four patches change that code and are under the same
licence.
