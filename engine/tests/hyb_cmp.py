"""hyb_cmp.py -- (b1) term 6b: engine ladder_hyb picks (hyb-replay) vs lane-QD's reference picks (hyb3.py ff6d487e).
GATE = previewArm AND finalArm identical on every (key, band, tier), both files the same key set. REPORTED: routed, rej, chk,
previewCut, finalCut (and gArm where the reference has a screened pick). [lane-OP 2026-10-17]
Usage: hyb_cmp.py <ref.picks.tsv> <engine.picks.tsv>"""
import csv, sys, collections


def load(fn):
    with open(fn, newline="") as f:
        return {(r["key"], str(float(r["band"])), r["tier"]): r for r in csv.DictReader(f, delimiter="\t")}


ref, eng = load(sys.argv[1]), load(sys.argv[2])
if not ref or not eng:   # an oracle that sees no input must REFUSE, never MATCH (lane-QD review R1, 10-17)
    print("REFUSE: zero picks (ref=%d eng=%d)" % (len(ref), len(eng)))
    sys.exit(2)
both = sorted(set(ref) & set(eng))
gate, rep, ex = collections.Counter(), collections.Counter(), []
for k in both:
    a, b = ref[k], eng[k]
    for c in ("previewArm", "finalArm"):
        if a[c] != b[c]:
            gate[c] += 1
            if len(ex) < 8:
                ex.append("%s band %s %s %s ref=%s eng=%s" % (k[0][:16], k[1], k[2], c, a[c], b[c]))
    for c in ("routed", "rej", "chk", "previewCut", "finalCut"):
        if c in a and str(a[c]) != str(b[c]):
            rep[c] += 1
    if a.get("routed") == "0" and b.get("gArm") not in ("-", a.get("gArm")):
        rep["gArm"] += 1
ok = not gate and len(ref) == len(eng) == len(both)
print("6b picks ref=%d eng=%d both=%d GATE mismatches %s REPORTED diffs %s -> %s" % (
    len(ref), len(eng), len(both), dict(gate) if gate else "{}", dict(rep) if rep else "{}", "MATCH" if ok else "DIFF"))
for x in ex:
    print("   " + x)
by = collections.Counter((ref[k]["tier"], ref[k]["routed"]) for k in both)
print("   picks by (tier, routed): " + ", ".join("%s/%s=%d" % (t, r, n) for (t, r), n in sorted(by.items())))
sys.exit(0 if ok else 1)
