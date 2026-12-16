# spike_anatomy — what makes the slow frames slow

Four Python scripts (3, standard library only) that read per-run perf CSVs and explain
frames over a spike threshold (default 150 ms). Run them from anywhere.

| script | answers |
|---|---|
| `spike_anatomy.py` | Full breakdown: the 21 outer phases that add up to `totalMs` (with a check that they do), which phase "owns" each spike, spike tiers, leaf tables inside the owning phase, a flat leaf ranking, GC and camera-segment notes, and the mean anatomy of all frames. |
| `leaf_owner.py` | For each spike, the single leaf that grew most over its own normal median, counted. |
| `mode_check.py` | For a few lanes with a mode column, which code path was taken on the big frames. |
| `tail_ceiling.py` | How far the tail (p99, p99.9, frames >150 ms per leg) would drop if one lane, or a set of lanes, only ever cost its normal median. |

```
python tools/spike_anatomy/spike_anatomy.py "BASE=runs/base/*.csv" "TEST=runs/test/*.csv"
python tools/spike_anatomy/leaf_owner.py   "BASE=runs/base/*.csv"
python tools/spike_anatomy/mode_check.py   "runs/test/*.csv"
python tools/spike_anatomy/tail_ceiling.py "runs/test/*.csv"
COINC=1 python tools/spike_anatomy/spike_anatomy.py "TEST=runs/test/*.csv"   # adds the lane-coincidence table
```

- **Inputs:** `LABEL=GLOB` groups (quote them so the shell does not expand the glob).
  The three helpers also take a bare glob, and with **no arguments** read
  `BG_PERF_GLOB` from the suite config (default `<BG_PERF_DIR>/perf_*_dd*.csv`).
  `spike_anatomy.py` itself always needs `LABEL=GLOB` arguments.
- **Knobs (environment):** `SPIKE_MS` (threshold, default 150), `START_FRAME` (skip
  load-in, default 601).
- A missing column is skipped, so CSVs from older or newer builds still load.
- `_inputs.py` is the shared argument and config handling for the helpers.

See `tools/SUITE.md` for where the CSVs come from.
