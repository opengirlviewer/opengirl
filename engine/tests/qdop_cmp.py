"""qdop_cmp.py -- (b1) gate 6a: engine qd_operator rows (qdop-bench) vs REF_L1_v3, EXACT on srcTris / target / tris /
floor / chash per (set, grid, key, k). [lane-OP 2026-10-17]
Usage: qdop_cmp.py <ref.tsv> <engine1.tsv> [engine2.tsv ...]
Prints one line per (set, grid): rows, missing on either side, mismatches per column, the first 5 mismatching rows, and
per mismatching mesh its FIRST differing level (the spec's localisation rule). Exit 0 only if every row matches.
REFUSE (exit 2) on zero rows on either side: an oracle that sees no input must not pass (lane-QD review R1, 10-17).
Groups = ref | eng, so a (set, grid) the engine never produced is a DIFF, not silence."""
import csv, sys, collections

COLS = ("srcTris", "target", "tris", "floor", "chash")


def load(fn):
    out = {}
    with open(fn, newline="") as f:
        for r in csv.DictReader(f, delimiter="\t"):
            if r.get("mx") == "LOADFAIL" or r.get("srcTris") is None:
                out[(r["set"], r["grid"], r["key"], "LOADFAIL")] = r
                continue
            out[(r["set"], r["grid"], r["key"], int(r["k"]))] = r
    return out


ref = load(sys.argv[1])
eng = {}
for fn in sys.argv[2:]:
    eng.update(load(fn))
if not ref or not eng:
    print("REFUSE: zero rows (ref=%d eng=%d)" % (len(ref), len(eng)))
    sys.exit(2)
groups = sorted(set((s, g) for (s, g, _, _) in eng) | set((s, g) for (s, g, _, _) in ref))
allok = True
for s, g in groups:
    rk = {k for k in ref if k[0] == s and k[1] == g}
    ek = {k for k in eng if k[0] == s and k[1] == g}
    miss_e = sorted(rk - ek)
    miss_r = sorted(ek - rk)
    bad = collections.Counter()
    ex = []
    first = {}
    for k in sorted(rk & ek, key=lambda x: (x[2], x[3])):
        diff = [c for c in COLS if str(ref[k][c]).lower() != str(eng[k][c]).lower()]
        for c in diff:
            bad[c] += 1
        if diff:
            if len(ex) < 5:
                ex.append("%s k=%d %s" % (k[2], k[3], " ".join("%s ref=%s eng=%s" % (c, ref[k][c], eng[k][c]) for c in diff)))
            if k[2] not in first:
                first[k[2]] = (k[3], int(ref[k]["tris"]) - int(eng[k]["tris"]))
    ok = not miss_e and not miss_r and not bad
    allok &= ok
    print("%s %s rows=%d both=%d missingEngine=%d missingRef=%d mismatch %s -> %s" % (
        s, g, len(rk), len(rk & ek), len(miss_e), len(miss_r), dict(bad) if bad else "{}", "MATCH" if ok else "DIFF"))
    for x in ex:
        print("   " + x)
    if first:
        print("   meshes differing: %d; first differing level (k, ref-eng tris): %s" % (
            len(first), ", ".join("%s:%d/%d" % (m[:16], v[0], v[1]) for m, v in list(first.items())[:12])))
    if miss_e[:3]:
        print("   missing in engine e.g. " + ", ".join("%s k=%s" % (k[2], k[3]) for k in miss_e[:3]))
sys.exit(0 if allok else 1)
