---
description: Break every slow frame of a replay into its phases.
argument-hint: [replay run folder]
---
# /slow-frames
Explain the slow frames of one replay.
- **Needs first:** a finished replay in `runs\replay\` (press **Replay a capture** first) and Python 3.12 or newer
  (an installed Suite has its own: `python\python.exe`).
- **If it fails:** show the error and say which run folder it read, then stop.
1. Pick the run: `$ARGUMENTS` if given, else the newest folder in `runs\replay\` (`suite_read_results` with kind
   `replay` reads its summary). Its `replay.perf.csv` holds the per-frame phase timings.
2. Run `tools\readers\spike_anatomy\spike_anatomy.py` (ships with the Suite) on that CSV. Its argument is
   `<label>=<csv path or glob>`; env `SPIKE_MS` sets the slow-frame bar (default 150) and `START_FRAME` the first frame
   counted (default 601, skips loading). Run it once with `SPIKE_MS=33` and once with `SPIKE_MS=50`.
   If `tools\readers\` is missing (a Suite run straight from an OpenGirl clone), use the same file from the OpenGirl
   checkout instead: `EXPORT_MANIFEST.txt` names where each reader comes from (for example `tools\nrpcap_list.py`).
3. Report: how many frames passed 33 ms and 50 ms, the worst 10 with their biggest phases, and which phase dominates
   overall.

## Ground rules (every Suite command)
- Work from the Suite folder. This command needs no OpenGirl checkout: its readers ship in `tools\readers\`. If one is
  missing there, say so and stop; do not clone for it.
- Before running a script, read its header or `--help` for its arguments. Show the command you are about to run.
- Never log in to Second Life, never read, print or store a password, token or key, and never commit, push or spend
  money without the person's explicit yes in this session.
- Recordings are private to the person who made them: report counts, sizes and names of things, never chat or IM text.
- Measure, then claim: say what the tool printed, with its numbers; if a step fails, show the error and stop.
