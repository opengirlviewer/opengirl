# OpenGirl test-tool suite — for viewer developers

These are the tools we use to record a session, replay it offline, and find out why
frames are slow. They read OpenGirl's own outputs only: network captures (`.nrpcap`),
per-run perf CSVs, and RenderDoc GPU captures (`.rdc`). This page lists them and
shows how they fit together. Each tool has a short how-to (linked below).

## Setup: one config file

All machine-specific paths live in **one file**. Nothing in the tools is tied to a
particular machine, drive or user folder.

1. Copy `tools/suite_config.template.env` to `tools/suite_config.local.env`
   (git-ignored), or put it anywhere and set `BG_SUITE_CONFIG` to its path.
2. Fill in only what differs from the defaults. Empty values use the default; most
   defaults are worked out from where the checkout is.
3. Check what the tools will use: `python tools/suite_config.py`.

Lookup order for every key: environment variable of the same name, then the config
file, then the default. PowerShell tools load it through `tools/suite_config.ps1`,
Python tools through `tools/suite_config.py`. The shell and JavaScript tools take
their inputs as arguments and need no config.

| key | used by | default |
|---|---|---|
| `BG_REPO_ROOT` | replay bench, cache sampler | the folder above `tools/` |
| `BG_VIEWER_BUILD_DIR` | replay bench, cache sampler | cabal's `dist-newstyle` output folder for `opengirl.exe` |
| `BG_REPLAY_CAPTURE` | replay bench | `<repo>/captures/TestVenue_busy_20260614.nrpcap` |
| `BG_GHC_MINGW_BIN`, `BG_GIT_MINGW_BIN` | replay bench | found from `ghc` / `git` on PATH |
| `BG_PERF_DIR` | perf CSV finder | `<repo>` |
| `BG_OUT_DIR` | replay bench outputs | `<repo>` |
| `BG_ASSET_CACHE_DIR` | cache sampler | auto (exe-folder cache, then `<repo>/cache`) |
| `BG_PERF_GLOB` | spike helpers with no arguments | `<BG_PERF_DIR>/perf_*_dd*.csv` |
| `BG_SCRATCH_DIR` | RenderDoc boot logs | system temp folder |

## How the pieces fit

```
 live session ──(OPENGIRL_NETCAPTURE_PATH=x.nrpcap)──► x.nrpcap ──► capture readers
                                                          │
                                                          ▼
                                   replay_bench.ps1 (deterministic offline replay)
                                     │   sample_cache_prov.ps1 stamps cache size
                                     ├──► _rep_<Tag>.png   (screenshot at a fixed frame; windowed mode)
                                     └──► perf_<git>_<exe>_<UTC>_dd<N>.csv  (OPENGIRL_PERF_LOG=1)
                                                          │  resolve_perf_csv.ps1 finds it
                                                          ▼
                                   slow-frame analysis (spike_anatomy, cam_stress,
                                                        fspan, dlbtail)

 RenderDoc .rdc of one frame ──► renderdoc/ scripts (what the GPU was actually fed)
```

A typical loop: record a capture once on a live login; replay it on build A and
build B with the same `-FrameTarget`; compare the two screenshots (run the viewer
windowed for those: a fullscreen replay can save a black image, see the replay_bench
page); run the slow-frame tools on the two perf CSVs to see which phase moved.

The OpenSuite record build identifies itself to Second Life as OpenGirlDev.

## The tools

**Capture readers** (`.nrpcap`; Python 3 standard library, any OS)
- [nrpcap_list.py](suite_docs/README_nrpcap_list.md) — streams, counts, records, frame index. The reference parser.
- [nrpcap_giants.py](suite_docs/README_nrpcap_giants.md) — objects 24 m or larger, and the biggest linksets.
- [nrpcap_missing_roots.py](suite_docs/README_nrpcap_missing_roots.md) — linkset roots children point at that never arrived.
- [nrpcap_avatar_audit.py](suite_docs/README_nrpcap_avatar_audit.md) — per-avatar delivery and mesh-fetch classification (self-test: `nrpcap_avatar_audit_test.py`).
- [nrpcap_avmotion_audit.js](suite_docs/README_nrpcap_avmotion_audit.md) — avatar motion update gaps and precision (Bun or Node).

**Replay bench** (Windows, PowerShell)
- [replay_bench.ps1](suite_docs/README_replay_bench.md) — offline deterministic replay, hold at a fixed frame, screenshot (windowed mode), perf CSV.
- [sample_cache_prov.ps1](suite_docs/README_sample_cache_prov.md) — asset-cache size into the CSV's provenance line.
- [resolve_perf_csv.ps1](suite_docs/README_resolve_perf_csv.md) — newest per-run perf CSV; fails loudly on none.

**Slow-frame analysis** (perf CSVs)
- [spike_anatomy/](spike_anatomy/README.md) — which phase and leaf own the >150 ms frames; tail ceilings (Python).
- [cam_stress_analyze.ps1](suite_docs/README_cam_stress_analyze.md) — 1 % and 0.1 % lows with phase attribution, A/B deltas (PowerShell).
- [fspan_analyze.sh](suite_docs/README_fspan_analyze.md) — where GPU-fence wait goes on spike frames (bash + awk).
- [dlbtail_analyze.sh](suite_docs/README_dlbtail_analyze.md) — draw-loop leaves, median vs tail (bash + gawk).

**GPU capture readers** (RenderDoc 1.44, inside `qrenderdoc --python`)
- [renderdoc/](renderdoc/README.md) — headless extraction of bound textures, descriptors and material bytes per draw.

**All Python checks at once** (any OS): `python suite/tools/run_suite_checks.py` runs every `*_test.py` under
`suite/tools/` plus the shipped reader tests and prints one PASS/FAIL row per file (exit 0 = all pass).

## Perf CSV basics
- Turn it on with `OPENGIRL_PERF_LOG=1`; the viewer writes one CSV per run into its
  working folder.
- Line 1: a `#` provenance comment (git sha, exe sha, cache size). Line 2: header.
  Then one row per frame. Always read columns **by name**; the set of columns grows.
- The first ~600 frames are load-in; the tools skip them by default.

## Captures are private
**A recording can show who was there.** Names are replaced, but people can still be recognized by their
clothes, their skin and the shape of their body. Treat it like a photo of the people around you: keep it
for yourself and do not post it. **Do not share a capture you did not make, either.**
[RECORDINGS.md](../suite/RECORDINGS.md) says what a recording shows and what is left out.

A `.nrpcap` records the session's traffic. The recorder prints which privacy filter it used:
- **The OpenSuite record build** has the full filter, and nothing turns it off. It writes only what is
  on its list. Chat, instant messages and hover text are emptied. Names, the IDs of people and groups,
  the IDs of the pictures on an avatar's body, the names of objects, parcels and regions, and the
  session's access links become stand-ins. Whose the land and the objects are is left out.
- **A development build** has a smaller filter, on by default (`OPENGIRL_NETCAP_PRIVACY=0` turns it
  off). It empties chat and instant messages and replaces names and avatar ids. It does not look at free
  text elsewhere (object names, hover text, notecards, group and inventory names), and the file holds
  region and parcel data, server addresses and the session's access links.

A `.rdc` holds full textures from the frame: keep it for yourself, too. The readers here do not print
chat; an unfiltered file contains it.

## Not in this suite
Tools that compare OpenGirl against another viewer are deliberately left out of this
suite and were not changed.
