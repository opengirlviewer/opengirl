"""Leaf owner: for each >SPIKE_MS frame, the leaf column that grew most over its normal median.
usage: python leaf_owner.py [LABEL=GLOB ...]   (no args: BG_PERF_GLOB from tools/suite_config.local.env)
"""
import sys, glob, os
import _inputs
GROUPS=_inputs.groups(sys.argv[1:])   # LABEL=GLOB args, or BG_PERF_GLOB from the suite config
sys.argv=[sys.argv[0]]
import spike_anatomy as sa
from collections import Counter
LEAVES=["ffTexMs","ffFpMs","ffSetMs","protAsmMs","lodReconMs","closeSelfMs","evLpSpineMs","evOthRefitMs","evOthTel120Ms","evOthTier12Ms","evVisUnionMs",
        "fbNrBuildMs","fbNrRefeedMs","fbTouchMs","fbAddGraphMs","reqMeshMs","reqPreMs","prRestMs","colInfrMs","dlbLoopMs","dlPrimMs","dlKeptMs","dlXformMs",
        "palPushMs","palRehomeMs","palPrepMs","gpFenceMs","gpTexQMs","meshSnapMs","animMs","endFrameMs","postFrameMs","gcMs"]
def run(label, paths):
    rows=[]; idx=None
    for p in paths:
        h,ix,r=sa.load(p); idx=idx or ix; rows+=[x for x in r if int(x[0])>=sa.START]
    tot=sa.col(rows,idx,"totalMs"); sp=[i for i,t in enumerate(tot) if t>sa.SPIKE]; no=[i for i,t in enumerate(tot) if t<=sa.SPIKE]
    cols={c:sa.col(rows,idx,c) for c in LEAVES if c in idx}
    medn={c:sa.med([v[i] for i in no]) for c,v in cols.items()}
    own=Counter(); ms=Counter(); mx=Counter()
    for i in sp:
        g={c:cols[c][i]-medn[c] for c in cols}; c=max(g,key=g.get); own[c]+=1; ms[c]+=g[c]; mx[c]=max(mx[c],cols[c][i])
    print(f"\n=== LEAF OWNER {label}: {len(sp)} spikes (leaf that grew most over its normal median)")
    print(f"{'leaf':16s} {'spikes':>7s} {'share':>6s} {'avg growth':>11s} {'max single-frame':>16s}")
    for c,k in own.most_common(14): print(f"{c:16s} {k:7d} {100*k/len(sp):5.1f}% {ms[c]/k:10.1f} ms {mx[c]:13.1f} ms")
for label, paths in GROUPS.items():
    run(f"{label} ({len(paths)} legs)", paths)
