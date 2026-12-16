# resolve_perf_csv.ps1 — find the perf CSV a run just wrote

The viewer (with `OPENGIRL_PERF_LOG=1`) writes one CSV per run named
`perf_<gitsha8>_<exesha8>_<UTC>_dd<N>.csv`. This returns the newest match as a full
path, and **throws** when nothing matches rather than returning nothing.

```
$csv = & tools\resolve_perf_csv.ps1 -DrawDist 96                 # newest dd96 CSV
$csv = & tools\resolve_perf_csv.ps1 -DrawDist 96 -Since $t0      # newest written after $t0
$csv = & tools\resolve_perf_csv.ps1 -Explicit <path>\a.csv         # just check it exists
$csv = & tools\resolve_perf_csv.ps1 -Dir <folder>                 # look somewhere else
```

**Config key used:** `BG_PERF_DIR` (default for `-Dir`).

CSV layout, which every slow-frame tool relies on: line 1 is a `#` provenance comment
(`[PROV] gitSha=... cacheGB=...`), line 2 is the header, then one row per frame. Read
columns **by name**, never by position.
