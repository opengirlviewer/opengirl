"""Mode check: for big-lane frames, which code path (mode column) was taken. All inputs pooled.
usage: python mode_check.py [GLOB ...]   (no args: BG_PERF_GLOB from tools/suite_config.local.env)
"""
import sys, glob
import _inputs
PATHS=_inputs.all_paths(sys.argv[1:])   # LABEL=GLOB or GLOB args, or BG_PERF_GLOB from the suite config
sys.argv=[sys.argv[0]]
import spike_anatomy as sa
from collections import Counter
paths=PATHS
if not paths: sys.exit("no perf CSVs found (pass GLOBs or set BG_PERF_GLOB)")
rows=[]; idx=None
for p in paths:
    h,ix,r=sa.load(p); idx=idx or ix; rows+=[x for x in r if int(x[0])>=sa.START]
tot=sa.col(rows,idx,"totalMs"); n=len(rows)
for lane,mode,extra in [("fbNrBuildMs","fbNrMode",None),("ffTexMs","ffPath","ffFullN"),("ffTexMs","ffPath","ffEntN")]:
    v=sa.col(rows,idx,lane); m=sa.col(rows,idx,mode); e=sa.col(rows,idx,extra) if extra else None
    thr=sa.pct([v[i] for i in range(n) if tot[i]<=150],0.95)
    big=[i for i in range(n) if v[i]>20]
    print(f"\n{lane}: frames with lane>20ms: {len(big)} ; mode column {mode} distribution on those: {Counter(int(m[i]) for i in big)}")
    print(f"   mode distribution on ALL frames: {Counter(int(m[i]) for i in range(n))}")
    for k in sorted(set(int(m[i]) for i in range(n))):
        sub=[v[i] for i in range(n) if int(m[i])==k]
        print(f"   mode {k}: n={len(sub)} lane mean {sa.mean(sub):.2f} p99 {sa.pct(sub,0.99):.1f} max {max(sub):.1f}" + (f"  {extra} mean {sa.mean([e[i] for i in range(n) if int(m[i])==k]):.0f}" if e else ""))
# how often does a big fbNrBuild frame coincide with a big ffTex frame etc: already done. Also: what is the p50 of lane cost when mode=2 vs frame spike
