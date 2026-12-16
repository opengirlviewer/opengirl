# Headless RenderDoc extraction toolkit (BoxName, 2026-06-23)

The analysis capability that cracked the NRRETAIN color-grid bug: read the **actual GPU
state** (bound textures, descriptor sets, per-draw MaterialUBO bytes) from a `.rdc` capture
**without a human in the qrenderdoc GUI**. Pairs with the FLIP oracle + deterministic replay
(`tools/oracle_score.py`, `tools/replay_bench.ps1`) — those score *what's on screen*; this
reads *what the GPU was actually fed*.

RenderDoc itself is a 3rd-party install (NOT committed) — portable build lives at
`_renderdoc/RenderDoc_1.44_64/` on this box; install separately on other machines.

## How it works (the two non-obvious blockers)
RenderDoc 1.44 ships no standalone `renderdoc.pyd`, so a vanilla Python cannot `import
renderdoc`. The scripting API is only available inside qrenderdoc's embedded interpreter:

    qrenderdoc.exe --python <script.py>

Two gotchas that otherwise make it silently hang / no-op:
1. **A modal "Analytics" dialog blocks the Qt event loop before your script runs.** Set
   `"Analytics_TotalOptOut": true` in `%APPDATA%\qrenderdoc\UI.config` first.
2. **The embedded interpreter has NO `sys.argv`** (touching it aborts the script silently —
   errors go to `%LOCALAPPDATA%\Temp\RenderDoc\RenderDoc_*.log`, not stderr). Pass args via
   **environment variables** instead (`RDPY_CAP`, `RDPY_OUT`, optional `RDPY_EVENT`).

Captures load in ~30-90s (they're ~1GB); use long timeouts / background runs.

## Scripts
- `extract.py` — single-draw extraction. Opens the capture, enumerates actions, reads
  `GetPipelineState().GetReadOnlyResources(Fragment)`, matches the reflection binding
  `fixedBindSetOrSpace==1 && fixedBindNumber==1` (set 1 / binding 1 = albedo), then
  `SaveTexture(TextureSave→PNG)` and dumps the bound resource ids/dims/format + the
  MaterialUBO bytes (uvXform0..3, alphaCutoff, etc.).
  Usage: `set RDPY_CAP=...rdc & set RDPY_OUT=...prefix & qrenderdoc.exe --python tools\renderdoc\extract.py`
- `survey.py` — all draws → TSV (per-draw albedo id/dims/fmt/UBO-offset). Find the draw you want.
- `extract_events.py` — batch extraction by eventId.
- `probe.py` — minimal API smoke test (does the capture open + actions enumerate).

## What it proved (worked example)
For matched TestVenue display draws, NRRETAIN vs pure-HS: the bound albedo texture was
**byte-identical**, but the MaterialUBO `uvXform0` was `(0,0,0,0)` in NR vs `(1,1,0,0)` in HS
→ pinned the root cause (uvTransform zero-init → center-texel collapse) that no CPU-side
value-snapshot had caught. See `memory/project_colorgrid_uvtransform_rootcause_2026-06-23.md`.

## Setup in the tool suite (2026-12-13)
- The scripts used to write their boot trace (`_rdpy_boot.txt`, `_rdinspect_boot.txt`)
  to a fixed folder on one machine. They now write it to `BG_SCRATCH_DIR`: taken from
  the environment, else from the suite's config file (`tools/suite_config.local.env`),
  else the system temp folder. If a script seems to do nothing, read that file first.
- Install RenderDoc 1.44 yourself (portable build is fine) and run
  `qrenderdoc.exe --python tools\renderdoc\<script>.py` with `RDPY_CAP`, `RDPY_OUT`
  (and `RDPY_EVENT` where needed) set, as above.
- A `.rdc` capture is a full GPU frame from your machine (textures included). Treat it
  as private, like a network capture. See `tools/SUITE.md`.
