#!/usr/bin/env python
"""Spike anatomy: decompose >150 ms frames by the disjoint outer-phase tiling of totalMs.

Tiling (PerfTrace.hs ~1885-1909, every boundary a QPC read, in order):
  sceneMs postSceneMs meshSnapMs gltfSnapMs collectMs oracleMs requestMs setupMs animMs palMs
  drawLoopMs gpuPhaseMs feedBuildMs postSubmitMs hudPassMs prePanelsMs panelsMs imguiMs hudMs
  endFrameMs postFrameMs
residMs is the proof obligation (~0). gcMs / betweenMs are NOT in the sum (RTS counter / outside).
"""
import csv, sys, glob, os, statistics as st
from collections import Counter, defaultdict

TILING = ["sceneMs","postSceneMs","meshSnapMs","gltfSnapMs","collectMs","oracleMs","requestMs",
          "setupMs","animMs","palMs","drawLoopMs","gpuPhaseMs","feedBuildMs","postSubmitMs",
          "hudPassMs","prePanelsMs","panelsMs","imguiMs","hudMs","endFrameMs","postFrameMs"]
# secondary decompositions (children; reported as components, not re-summed)
SCENE_LEAVES = ["scSoundMs","scResolveMs","scCullMs","scSortMs","scStampMs","scHoverMs","scOracleMs",
                "scPostTPMs","scEvictMs","scPicksMs","scDiagMs","scResidMs","scSnapMs"]
EVICT_LEAVES = ["distProtMs","visSetMs","frustFfiMs","touchMs","protAsmMs","lodPresMs","evictSweepMs","otherMs",
                "evOthPreRefitMs","evOthRefitMs","evOthTel120Ms","evOthTier12Ms","evOthTel60Ms","evOthTailMs"]
GPU_LEAVES = ["fspanHandoffMs","fspanFenceMs","fspanAtlasMs","fspanOtherMs","fspanResidMs","gpFenceMs",
              "gpTexQMs","gpBeginMs","gpSkyMs","gpLightMs","gpResidMs","vkAcquireMs","vkPresentMs","vkSubmitMs"]
DRAW_LEAVES = ["dlXformMs","dlPrepMs","dlbLoopMs","dlPostLoopMs","dlMidMs","dlKeptMs","dlEndMs"]
ANNOT = ["gcMs","gcN","gcSyncMs","gcNmSyncMs","betweenMs","residMs","gapMs","avCount","camStressSeg",
         "snDrainN","snDecN","snBytes","texUpInFr","texUpOutFr","dc","gpuTotal"]

SPIKE = float(os.environ.get("SPIKE_MS", "150"))
START = int(os.environ.get("START_FRAME", "601"))

def load(path):
    rows = []
    try:
        with open(path, newline="", encoding="utf-8", errors="replace") as f:
            lines = f.read().splitlines()
    except OSError as e:
        sys.exit(f"spike_anatomy: {path}: {e.strerror or e}")
    # skip preamble lines starting with '#'
    i = 0
    while i < len(lines) and lines[i].startswith("#"): i += 1
    if i >= len(lines): sys.exit(f"spike_anatomy: {path}: empty file (no CSV header line)")
    hdr = lines[i].split(","); width = len(hdr)
    idx = {n: k for k, n in enumerate(hdr)}
    if "totalMs" not in idx: sys.exit(f"spike_anatomy: {path}: not a perf CSV (no totalMs column in its header)")
    for ln in lines[i+1:]:
        parts = ln.split(",")
        if len(parts) != width: continue          # truncated terminal row etc.
        try:
            fr = int(parts[0]); tot = float(parts[idx["totalMs"]])
        except ValueError: continue
        rows.append(parts)
    return hdr, idx, rows

def col(rows, idx, name):
    k = idx.get(name)
    if k is None: return None
    out = []
    for r in rows:
        try: out.append(float(r[k]))
        except ValueError: out.append(float("nan"))
    return out

def mean(xs): xs=[x for x in xs if x==x]; return sum(xs)/len(xs) if xs else float("nan")
def med(xs):  xs=[x for x in xs if x==x]; return st.median(xs) if xs else float("nan")
def pct(xs,p): xs=sorted(x for x in xs if x==x); return xs[min(len(xs)-1, max(0,int(round(p*len(xs)+0.5))-1))] if xs else float("nan")

def analyse(paths, label):
    allrows=[]; idx=None
    for p in paths:
        hdr, ix, rows = load(p)
        if idx is None: idx = ix
        rows = [r for r in rows if int(r[0]) >= START]
        for r in rows: r.append(os.path.basename(p))
        allrows += rows
    n = len(allrows)
    if n == 0: sys.exit(f"spike_anatomy: {', '.join(paths)}: no frame rows at or after START_FRAME={START} (cut short?)")
    tot = col(allrows, idx, "totalMs")
    spike = [i for i,t in enumerate(tot) if t > SPIKE]
    normal = [i for i,t in enumerate(tot) if t <= SPIKE]
    print(f"\n=== {label}: {len(paths)} legs, {n} frames >= {START}; spikes(>{SPIKE:.0f}) = {len(spike)} ({100*len(spike)/n:.2f}%)")
    print(f"totalMs mean {mean(tot):.2f}  p50 {med(tot):.2f}  p99 {pct(tot,0.99):.1f}  p99.9 {pct(tot,0.999):.1f}  max {max(tot):.1f}")
    # tiling proof
    cols = {c: col(allrows, idx, c) for c in TILING}
    missing = [c for c,v in cols.items() if v is None]
    if missing: print("MISSING tiling columns:", missing)
    tsum = [sum(cols[c][i] for c in TILING if cols[c]) for i in range(n)]
    resid = [tot[i]-tsum[i] for i in range(n)]
    print(f"tiling check: mean(totalMs - sum(tiles)) = {mean(resid):+.3f} ms, max |resid| = {max(abs(x) for x in resid):.3f}")

    def table(names, title, subset_spike, subset_norm, parent=None):
        ms = mean([tot[i] for i in subset_spike]); mn = mean([tot[i] for i in subset_norm]); excess = ms - mn
        print(f"\n-- {title}: spike mean {ms:.1f} vs normal mean {mn:.1f}  (excess {excess:.1f} ms)")
        print(f"{'phase':16s} {'normal':>8s} {'spike':>8s} {'delta':>8s} {'%excess':>8s} {'spk p90':>8s} {'spk max':>8s}")
        rows=[]
        for c in names:
            v = col(allrows, idx, c)
            if v is None: continue
            a = mean([v[i] for i in subset_norm]); b = mean([v[i] for i in subset_spike])
            rows.append((c, a, b, b-a, 100*(b-a)/excess if excess else 0, pct([v[i] for i in subset_spike],0.9), max(v[i] for i in subset_spike) if subset_spike else 0))
        rows.sort(key=lambda r: -r[3])
        for r in rows: print(f"{r[0]:16s} {r[1]:8.2f} {r[2]:8.2f} {r[3]:+8.2f} {r[4]:8.1f} {r[5]:8.1f} {r[6]:8.1f}")

    table(TILING, "OUTER TILING (disjoint, sums to totalMs)", spike, normal)

    # spike ownership: per spike frame, which tile grew most vs the normal median of that tile
    medn = {c: med([cols[c][i] for i in normal]) for c in TILING if cols[c]}
    owner = Counter(); owner_ms = defaultdict(float); dom_share=[]
    for i in spike:
        grow = {c: cols[c][i]-medn[c] for c in TILING if cols[c]}
        c = max(grow, key=grow.get)
        owner[c]+=1; owner_ms[c]+=grow[c]
        dom_share.append(grow[c]/max(1e-9, tot[i]-med([tot[j] for j in normal])))
    print("\n-- SPIKE OWNER (tile that grew most over its normal median), count and share of spikes")
    for c,k in owner.most_common():
        print(f"{c:16s} {k:5d}  {100*k/len(spike):5.1f}%   avg growth on those frames {owner_ms[c]/k:7.1f} ms")
    print(f"dominant tile explains median {100*med(dom_share):.0f}% of a spike's excess (p10 {100*pct(dom_share,0.10):.0f}%, p90 {100*pct(dom_share,0.90):.0f}%)")

    # two-owner: top two tiles
    two=[]
    for i in spike:
        grow = sorted(((cols[c][i]-medn[c]),c) for c in TILING if cols[c])[::-1]
        ex = tot[i]-med([tot[j] for j in normal])
        two.append((grow[0][0]+grow[1][0])/max(1e-9,ex))
    print(f"top-two tiles explain median {100*med(two):.0f}% of a spike's excess")

    # tiers
    for lo,hi in [(150,250),(250,400),(400,1e9)]:
        sub=[i for i in spike if lo<tot[i]<=hi]
        if not sub: continue
        oc=Counter()
        for i in sub:
            grow={c: cols[c][i]-medn[c] for c in TILING if cols[c]}; oc[max(grow,key=grow.get)]+=1
        print(f"tier {lo:.0f}-{hi if hi<1e9 else 'inf'}: n={len(sub)}  owners: " + ", ".join(f"{c} {k}" for c,k in oc.most_common(4)))

    # secondary decompositions restricted to spikes owned by that parent
    def sub_by_owner(parent):
        return [i for i in spike if max(((cols[c][i]-medn[c]),c) for c in TILING if cols[c])[1]==parent]
    for parent, leaves, title in [("sceneMs",SCENE_LEAVES,"SCENE leaves (scResidMs is the tiling proof; scSnapMs is a sibling, pre-t0)"),
                                  ("sceneMs",EVICT_LEAVES,"EVICT leaves inside scEvictMs (tile evictPassMs)"),
                                  ("gpuPhaseMs",GPU_LEAVES,"GPU-PHASE leaves (fspan* tile gpFenceMs bracket; nested, do not sum)"),
                                  ("drawLoopMs",DRAW_LEAVES,"DRAW-LOOP leaves (tile drawLoopMs)"),
                                  ("meshSnapMs",["snGateMs","snDrainMs","snLoopMs","snPostMs","snGenMs","snResolveMs","snWalkMs","snPubMs","snItemsMs","snReqMs","snResidMs"],"MESH-SNAP leaves")]:
        sub = sub_by_owner(parent)
        if len(sub) >= 3:
            table(leaves, f"{title} — on the {len(sub)} spikes OWNED by {parent}", sub, normal)

    # deeper leaf families, on ALL spikes (not owner-restricted), so lanes can be compared flat
    FAMS = {
      "FRUSTFFI leaves (tile frustFfiMs)": ["ffHovMs","ffGateMs","ffDrainMs","ffMembMs","ffSetMs","ffFpMs","ffTexMs","ffTailMs","ffResidMs","ffDrCallMs","ffDrPeekMs","ffMbCallMs","ffMbPeekMs"],
      "LODPRES leaves (inside lodPresMs)": ["lodReconMs","closeSelfMs","evLpGateMs","evLpSelfMs","evLpSpineMs","evLpBudgetMs"],
      "PROTASM / PA leaves": ["evPaStatMs","evPaPubMs","evPaFullMs","evPaDistMs"],
      "REQUEST leaves (pr*, tile requestMs)": ["prGateMs","prPreMs","prSpineMs","prInvMs","prOvMs","prPostMs","prRestMs"],
      "FEEDBUILD leaves (fb*)": ["fbFeedMs","fbBuildMs","fbTouchMs","fbNrBuildMs","fbNrRefeedMs","fbAddGraphMs","fbSubmitTailMs"],
      "COLLECT / DRAWLOOP-INPUT leaves (dl*)": ["dlArmMs","dlRdyGateMs","dlRdySigMs","dlRdyFoldMs","dlRdyRestMs","dlRehomeMs","dlGateTelMs","dlCloudMs","dlPreRestMs","dlObjTopMs","dlAvDispMs","dlAvRetMs","dlFolMs","dlPrimMs","dlSkipNRMs","dlSgAddMs","dlRetTelMs","dlLoopRestMs","dlTailTelMs","dlTailRestMs","dlInpBuildMs","dlInpListsMs","dlInpSnapsMs","dlInpDirtyMs","dlInpCtxMs"],
      "PALETTE leaves": ["palMovedMs","palSkinAMs","palSolveMs","palPushMs","palRehomeMs","palMintMs","palPrepMs","palGateMs","palSolveMathMs","palSolveCopyMs","palSolveGatherMs"],
    }
    for title, leaves in FAMS.items():
        table(leaves, title + " — ALL spikes", spike, normal)
    # flat ranking of every *Ms leaf by mean growth on spike frames (children and parents mixed; read with the tiling in mind)
    print("\n-- FLAT LEAF RANKING: every *Ms column (excluding am*/simulated, cumulative, and outer tiles), mean growth on spikes")
    skip = set(TILING) | {"totalMs","gapMs","residMs","betweenMs","gcMs","gcSyncMs","gcNmSyncMs","pinnedMs","qpcFrameMs","amSimMs"}
    flat=[]
    for c in idx:
        if not c.endswith("Ms") or c in skip or c.startswith("am") or c.startswith("qlat") or c in ("fenceWaitMs",): continue
        v = col(allrows, idx, c)
        a = mean([v[i] for i in normal]); b = mean([v[i] for i in spike])
        if a > 400 or b > 400: continue   # cumulative counters
        flat.append((c, a, b, b-a))
    flat.sort(key=lambda r:-r[3])
    for c,a,b,d in flat[:25]: print(f"{c:18s} normal {a:7.2f}  spike {b:7.2f}  growth {d:+7.2f}")

    # annotations
    print("\n-- ANNOTATIONS (not in the wall sum): normal mean vs spike mean")
    for c in ANNOT:
        v = col(allrows, idx, c)
        if v is None: continue
        print(f"{c:14s} normal {mean([v[i] for i in normal]):9.2f}   spike {mean([v[i] for i in spike]):9.2f}   spike p90 {pct([v[i] for i in spike],0.9):9.2f}")
    # GC on spike frames
    gcn = col(allrows, idx, "gcN"); gcm = col(allrows, idx, "gcMs")
    if gcn and gcm:
        k = sum(1 for i in spike if gcm[i] > 20)
        print(f"spikes with gcMs > 20 ms: {k}/{len(spike)}; spikes with gcMs > 0.5*excess: {sum(1 for i in spike if gcm[i] > 0.5*(tot[i]-med([tot[j] for j in normal])))}")
    # camera segment
    cs = col(allrows, idx, "camStressSeg")
    if cs:
        segs = Counter(int(cs[i]) for i in spike); segn = Counter(int(cs[i]) for i in range(n))
        print("spike rate by camStressSeg: " + ", ".join(f"seg{s}: {segs[s]}/{segn[s]} ({100*segs[s]/segn[s]:.1f}%)" for s in sorted(segn)))

    # mean anatomy (all frames): ranked tiles
    print("\n-- MEAN ANATOMY, all frames: tile mean, share of totalMs, and 'serial block' size (p50)")
    tm = mean(tot)
    rows=[(c, mean(cols[c]), med(cols[c]), pct(cols[c],0.99)) for c in TILING if cols[c]]
    rows.sort(key=lambda r:-r[1])
    for c,a,m,p in rows: print(f"{c:16s} mean {a:7.2f} ({100*a/tm:5.1f}%)  p50 {m:7.2f}  p99 {p:7.1f}")

if __name__ == "__main__":
    if len(sys.argv) < 2: sys.exit("usage: spike_anatomy.py <label>=<perf csv path or glob> [...]")
    groups = {}
    for arg in sys.argv[1:]:
        if "=" not in arg: sys.exit(f"spike_anatomy: {arg}: an argument must be <label>=<perf csv path or glob>")
        label, pat = arg.split("=",1)
        groups[label] = sorted(glob.glob(pat))
        if not groups[label]: sys.exit(f"spike_anatomy: {pat}: no files match (label {label})")
    for label, paths in groups.items():
        analyse(paths, label)

def coincidence(paths, label, lanes=("ffTexMs","protAsmMs","lodReconMs","fbNrBuildMs","reqMeshMs","frustFfiMs","evVisUnionMs","palRehomeMs","gpFenceMs","gcMs")):
    allrows=[]; idx=None
    for p in paths:
        hdr, ix, rows = load(p)
        if idx is None: idx = ix
        allrows += [r for r in rows if int(r[0]) >= START]
    n=len(allrows); tot=col(allrows,idx,"totalMs")
    spike=[i for i,t in enumerate(tot) if t>SPIKE]; normal=[i for i,t in enumerate(tot) if t<=SPIKE]
    print(f"\n=== COINCIDENCE {label}: {len(spike)} spikes. A lane 'fires' on a frame when it exceeds its own normal-frame p95.")
    thr={}; fired={}
    for c in lanes:
        v=col(allrows,idx,c)
        if v is None: continue
        thr[c]=pct([v[i] for i in normal],0.95); fired[c]=set(i for i in spike if v[i]>thr[c])
        print(f"{c:14s} normal p95 {thr[c]:7.2f}  fires on {len(fired[c]):4d}/{len(spike)} spikes ({100*len(fired[c])/len(spike):4.0f}%)   fires on {sum(1 for i in normal if v[i]>thr[c])}/{len(normal)} normal (5% by construction)")
    core=[c for c in ("ffTexMs","protAsmMs","lodReconMs","fbNrBuildMs","reqMeshMs") if c in fired]
    k=Counter(sum(1 for c in core if i in fired[c]) for i in spike)
    print("spikes by number of the 5 arrival lanes (ffTex, protAsm, lodRecon, fbNrBuild, reqMesh) firing together: " + ", ".join(f"{j} lanes: {k[j]}" for j in sorted(k)))
    # pairwise: P(b fires | a fires) among spikes
    print("conditional firing among spikes, P(col | row):")
    print(" "*14 + "".join(f"{c[:10]:>11s}" for c in core))
    for a in core:
        print(f"{a:14s}" + "".join(f"{(100*len(fired[a]&fired[b])/max(1,len(fired[a]))):10.0f}%" for b in core))
    # what about normal frames where the 5 lanes ALL fire — do they exist (i.e. is the trigger sufficient)?
    allfire=[i for i in range(n) if all(col(allrows,idx,c)[i]>thr[c] for c in core)]
    print(f"frames where all 5 lanes fire: {len(allfire)}; of those, spikes: {sum(1 for i in allfire if tot[i]>SPIKE)}; their totalMs p50 {med([tot[i] for i in allfire]):.0f}")

if __name__ == "__main__" and os.environ.get("COINC"):
    for arg in sys.argv[1:]:
        label, pat = arg.split("=",1); coincidence(sorted(glob.glob(pat)), label)
