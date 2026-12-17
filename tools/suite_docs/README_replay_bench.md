# replay_bench.ps1 — deterministic offline replay and screenshot

Plays a `.nrpcap` capture back through the viewer with deterministic time, holds the
replay at the frame target, waits for loading to settle, then saves a screenshot of
the viewer window. Same capture + same frame target holds at the same replay frame every
run, so two builds can be compared at that frame when the viewer runs windowed (see
"Getting a real screenshot" below). The screenshots are not byte-identical even between two
runs of the same build: take that A/A floor first (run one build twice) and count only a
difference larger than it. No live login. Windows, PowerShell 5.1+.

```
powershell -NoProfile -File tools\replay_bench.ps1 -Tag mybuild
powershell -NoProfile -File tools\replay_bench.ps1 -Tag mybuild -Cap <path>\other.nrpcap -FrameTarget 1500
```

| parameter | default | meaning |
|---|---|---|
| `-Tag` | `rep` | names the outputs `_rep_<Tag>.out.txt/.err.txt/.png` |
| `-Cap` | `BG_REPLAY_CAPTURE` | capture to play |
| `-FrameTarget` | 1500 | replay frame to stop on |
| `-MaxWaitSec` | 1200 | give up waiting for the hold after this |
| `-SettleHoldSec` | 240 | wait at the frozen frame before the screenshot |
| `-DrawDist` | 96 | draw distance (also tags the perf CSV name `_dd<N>`) |
| `-SelfTest` | off | checks the hold-line pattern only (no viewer); exit 0 = pass |

**Config keys used** (tools/suite_config.local.env): `BG_REPO_ROOT`,
`BG_VIEWER_BUILD_DIR`, `BG_REPLAY_CAPTURE`, `BG_OUT_DIR`, `BG_GHC_MINGW_BIN`,
`BG_GIT_MINGW_BIN`, and through `sample_cache_prov.ps1` `BG_ASSET_CACHE_DIR`.

What it does, in order: stops any running `opengirl.exe`; copies `shaders\*.spv` and
the three MinGW runtime DLLs next to the exe; sets `OPENGIRL_PERF_LOG=1` so the viewer
writes a per-run perf CSV into `BG_REPO_ROOT`; samples the asset cache for the CSV's
provenance line; launches `opengirl.exe --replay-mode --replay-capture <cap>
--replay-deterministic-time --replay-frame-target <N>`; waits for the viewer's
`[Replay] EOF at frame <N>` line (the hold); waits `-SettleHoldSec`; screenshots the
window with PrintWindow; kills the viewer.

**Getting a real screenshot.** Run the viewer windowed. The viewer keeps its window mode
in `window_mode.txt` next to `opengirl.exe` (`BG_VIEWER_BUILD_DIR`): switch that build to
windowed once in the viewer, or create the file containing the single word `Windowed`.
Delete the file (or switch back) to return to fullscreen. In fullscreen the saved PNG can
be all black: on an AMD GPU every screen-grab method read the fullscreen replay window as
black, while the same replay run windowed grabbed a normal picture. A windowed run renders
a smaller frame, so do not compare its perf CSV with a fullscreen run's.

Run it in the background; it can take 10–25 minutes. Find the perf CSV afterwards with
`resolve_perf_csv.ps1 -DrawDist 96`, then analyse it with the slow-frame tools.
