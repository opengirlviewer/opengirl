# fspan_analyze.sh — where GPU-fence wait time goes

For each perf CSV, splits the `gpFenceMs` wait into handoff, real fence wait, atlas
drain and other preparation, separately for steady frames (`gpuPhaseMs` < 5 ms) and
spike frames, and prints how much of the spike mass each part owns. It then scores
the five bars of the study it was written for (residual size, fence share, and so on).

```
bash tools/fspan_analyze.sh leg1.perf.csv [leg2.perf.csv ...]
```

Needs bash, awk, sort, cut, sed (Git Bash on Windows is fine). The PASS/FAIL bars are
that study's; the ownership table is the generally useful part. Prints
`MISSING fspan columns` for CSVs from builds without these columns.
**Config:** none; CSVs are the only input.
