"""club_split.py - lane D 2026-10-01 (Envy TEXANIM change 5): split the club's "animated lights" into two classes.
  A  TEXTURE-ANIMATED faces: a live TextureAnim block (the engine evaluates them per frame; tools/texanim census).
  B  SCRIPT-DRIVEN changes over time: an object's later full updates change face colour / alpha / glow / fullbright /
     texture, or its light (colour, intensity, radius), without the change being a texture animation.
Objects can be in both. Usage: python club_split.py <capture.nrpcap> [top N]"""
import collections, os, statistics, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import capdecode as cd

cap = sys.argv[1]; top = int(sys.argv[2]) if len(sys.argv) > 2 else 25
hist = collections.defaultdict(list)   # (rh, lid, uuid) -> [(t, faces signature, light, anim, pos)]
for t, rh, o in cd.objects(cap):
    faces = cd.parse_te(o['te']) if o['te'] else []
    sig = tuple((f.get('tex'), f.get('rgb'), f.get('alpha'), f.get('glow'), f.get('fullbright')) for f in faces)
    lt = cd.parse_light(o['ep'])
    an = o['anim'] if (o['anim'] and len(o['anim']) == 16 and o['anim'][0] & 1) else b''
    hist[(rh, o['lid'], o['uuid'])].append((t, sig, tuple(sorted(lt.items())) if lt else None, an, o['pos']))

A, B, AB = [], [], []
detail = []
for k, ev in hist.items():
    anim = any(e[3] for e in ev)
    changes = collections.Counter(); times = []
    for p, q in zip(ev, ev[1:]):
        what = []
        if p[1] and q[1] and p[1] != q[1]:
            fa = [x for x, y in zip(p[1], q[1]) if x != y]
            if any(x[0] != y[0] for x, y in zip(p[1], q[1])): what.append('texture')
            if any(x[1] != y[1] or x[2] != y[2] for x, y in zip(p[1], q[1])): what.append('colour/alpha')
            if any(x[3] != y[3] for x, y in zip(p[1], q[1])): what.append('glow')
            if any(x[4] != y[4] for x, y in zip(p[1], q[1])): what.append('fullbright')
        if p[2] != q[2]: what.append('light')
        if what:
            for w in what: changes[w] += 1
            times.append(q[0])
    script = sum(changes.values()) >= 2   # one change could be a single edit; a script repeats
    if anim and script: AB.append(k)
    elif anim: A.append(k)
    elif script: B.append(k)
    if script:
        gaps = [b - a for a, b in zip(times, times[1:])]
        detail.append((len(times), k, dict(changes), statistics.median(gaps) if gaps else None, anim, ev[-1][4],
                       ev[-1][2]))

print('== %s: %d objects with updates' % (os.path.basename(cap), len(hist)))
print('A texture-animated only: %d | B script-driven only: %d | both: %d' % (len(A), len(B), len(AB)))
print('B+both by what changes: %s' % dict(sum((collections.Counter(d[2]) for d in detail), collections.Counter())))
print('== top %d script-driven objects (changes, cadence = median seconds between changes)' % top)
for n, k, ch, gap, anim, pos, light in sorted(detail, key=lambda d: -d[0])[:top]:
    print('  lid=%d uuid=%s changes=%d %s cadence=%s anim=%s pos=%s light=%s' % (
        k[1], k[2][:8], n, ch, ('%.2fs' % gap) if gap is not None else '-', 'yes' if anim else 'no', cd.fmtpos(pos), dict(light) if light else None))
