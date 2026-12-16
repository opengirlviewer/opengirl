# dlbtail_analyze.sh — draw-loop cost on median frames vs tail frames

Breaks `dlbLoopMs` (the draw-loop body) into its 25 leaf columns and reports, side by
side, median frames and tail frames (over `tailMs`), plus how many frames exceed the
tail threshold and 150 ms. Median and tail are never pooled into one mean: a leaf can
be tiny on normal frames and huge on slow ones.

```
bash tools/dlbtail_analyze.sh leg.perf.csv [minFrame=601] [tailMs=50]
```

`minFrame` skips the load-in; only rows with `gpuValid=1` count. Needs **GNU awk
(gawk)**, because it uses `asort` (Git Bash ships gawk; plain mawk fails).
**Config:** none.
