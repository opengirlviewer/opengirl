# cam_stress_analyze.ps1 — frame-time lows and which phases cause them

Per perf CSV: median, 1 % low (p99), 0.1 % low (p99.9), the mean of the worst 0.1 %
of frames, and two attribution tables for those worst frames. Table A uses the
top-level phases that add up to `totalMs`, so their excess milliseconds add up too.
Table B ranks every `*Ms` column to find the leaf behind it, but those columns nest,
so **never add Table B rows together**. With two or more CSVs it also prints a
baseline-vs-test delta table.

```
powershell -NoProfile -File tools\cam_stress_analyze.ps1 -Csv base.csv,test.csv -Label base,test
powershell -NoProfile -File tools\cam_stress_analyze.ps1 -Csv a.csv -WarmFrom 601 -TopPhases 10 -Markdown
powershell -NoProfile -File tools\cam_stress_analyze.ps1 -DetPair runA.csv,runB.csv   # camera determinism check
```

`-WarmFrom` skips the load-in frames. Windows PowerShell 5.1 safe; reads by index for
speed on 7k-row × 390-column files. **Config:** none.
