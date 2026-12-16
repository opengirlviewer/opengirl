"""Tail ceiling: frame-time tail if a lane cost only its steady-state median. Per-leg stats, averaged.
usage: python tail_ceiling.py [GLOB ...]   (no args: BG_PERF_GLOB from tools/suite_config.local.env)
"""
import sys, glob, os
import _inputs
PATHS=_inputs.all_paths(sys.argv[1:])   # LABEL=GLOB or GLOB args, or BG_PERF_GLOB from the suite config
sys.argv=[sys.argv[0]]
import spike_anatomy as sa
paths=PATHS
if not paths: sys.exit("no perf CSVs found (pass GLOBs or set BG_PERF_GLOB)")
LANES=["fbNrBuildMs","ffTexMs","protAsmMs","lodReconMs","colInfrMs","evOthTier12Ms","evOthTel120Ms","reqMeshMs","palPushMs","gpFenceMs"]
# per-leg so the spread is visible
def stats(t): 
    s=sorted(t); n=len(s); return (sum(s)/n, s[int(0.99*n)], s[int(0.999*n)], sum(1 for x in s if x>150))
legs={}
for p in paths:
    h,ix,r=sa.load(p); r=[x for x in r if int(x[0])>=sa.START]
    tot=sa.col(r,ix,"totalMs"); legs[p]=(tot,{c:sa.col(r,ix,c) for c in LANES})
NLEG=len(legs)   # was a fixed 12 (the original 12-leg corpus); now the number of legs passed
print(f"PERFECT-ORACLE TAIL CEILING on {NLEG} legs: totalMs minus lane, same frames (lane cost -> normal median, not zero: a lane made incremental still costs its steady-state)")
print(f"{'lane':16s} {'mean':>7s} {'p99':>7s} {'p99.9':>7s} {'>150/leg':>9s}   (per-leg min..max of >150 count)")
base=[stats(t) for t,_ in legs.values()]
print(f"{'BASELINE':16s} {sum(b[0] for b in base)/NLEG:7.2f} {sum(b[1] for b in base)/NLEG:7.1f} {sum(b[2] for b in base)/NLEG:7.1f} {sum(b[3] for b in base)/NLEG:9.1f}   ({min(b[3] for b in base)}..{max(b[3] for b in base)})")
def ceiling(names):
    out=[]
    for name,(tot,cs) in legs.items():
        meds={c:sa.med(cs[c]) for c in names}
        t2=[tot[i]-sum(max(0.0,cs[c][i]-meds[c]) for c in names) for i in range(len(tot))]
        out.append(stats(t2))
    return out
for c in LANES:
    o=ceiling([c])
    print(f"{c:16s} {sum(b[0] for b in o)/NLEG:7.2f} {sum(b[1] for b in o)/NLEG:7.1f} {sum(b[2] for b in o)/NLEG:7.1f} {sum(b[3] for b in o)/NLEG:9.1f}   ({min(b[3] for b in o)}..{max(b[3] for b in o)})")
for combo in [["fbNrBuildMs","ffTexMs","protAsmMs"],["fbNrBuildMs","ffTexMs","protAsmMs","lodReconMs","colInfrMs"]]:
    o=ceiling(combo)
    print(f"{'+'.join(x[:-2] for x in combo)[:16]:16s} {sum(b[0] for b in o)/NLEG:7.2f} {sum(b[1] for b in o)/NLEG:7.1f} {sum(b[2] for b in o)/NLEG:7.1f} {sum(b[3] for b in o)/NLEG:9.1f}   ({min(b[3] for b in o)}..{max(b[3] for b in o)})")
