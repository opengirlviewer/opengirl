"""texanim_census.py - lane D 2026-10-01: TEXANIM census oracle (Envy's accepted spec, changes 1/2/3/6).

  python texanim_census.py <capture.nrpcap> <leg stdout> [<leg stdout> ...]

Joins the engine's [TEXANIM-DUMP] rows (OPENGIRL_TEXANIM_DUMP_AT) with the capture:
 arithmetic  every dumped slot-0 transform vs texanim_expected.expected_uv (independent transcription of the spec text),
             from the dumped block, travelled distance d and base transform; tolerance 1e-4, rotation modulo 2pi.
 plumbing    the dumped (localId, UUID) carried that exact block somewhere in the capture, and the face is addressed;
             d = rate * tAnchor outside the carry class (smooth ROTATE).
 restart     capture: identical resends vs byte changes per object; engine [TEXANIM] starts/resends/restarts/carried.
 continuity  the same (localId, face, copy handle) across dump frames: d advances by rate * dt, restarts unchanged
             (frustum re-entry and LOD changes re-resolve the copy; `lookups` shows that they happened).
 coverage    dumped rows by class, HUD and PBR rows; capture animated objects never dumped (never drawn).
Exit 1 when any arithmetic or plumbing row fails."""
import collections, math, os, re, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import capdecode as cd
import texanim_expected as ox

cap, outs = sys.argv[1], sys.argv[2:]
# ---- capture: blocks per (lid, uuid), resends vs byte changes
blocks = collections.defaultdict(set); prev = {}; resend = collections.Counter(); change = collections.Counter(); uuids = {}
for t, rh, o in cd.objects(cap):
    b = o.get('anim') or b''
    k = (o['lid'], o['uuid'])
    if len(b) == 16 and b[0] & 1:
        blocks[k].add(b.hex())
        if k in prev:
            if prev[k] == b: resend[k] += 1
            else: change[k] += 1
        prev[k] = b
    uuids[o['lid']] = o['uuid']
anim_objs = set(blocks)
print('== capture: %d animated (lid,uuid); identical resends %d; byte changes %d on %d objects' % (
    len(anim_objs), sum(resend.values()), sum(change.values()), len(change)))

# ---- dumps + witness
rx = re.compile(r'(\w+)=([^ ]+)')
rows = []; wit = []
for path in outs:
    tag = os.path.basename(path)
    for line in open(path, encoding='utf-8', errors='replace'):
        if line.startswith('[TEXANIM-DUMP]'):
            d = dict(rx.findall(line)); d['_leg'] = tag; rows.append(d)
        elif line.startswith('[TEXANIM] '):
            wit.append((tag, dict(rx.findall(line))))
print('== dumps: %d rows from %d legs; frames %s' % (len(rows), len(outs), sorted({int(r['f']) for r in rows})))

def angdiff(a, b):
    x = math.fmod(a - b, 2 * math.pi); return min(abs(x), 2 * math.pi - abs(x))
def kind(blk):
    m = blk['mode']
    if m & 0x20: return 'rotate'
    if m & 0x40: return 'scale'
    return 'frame-smooth' if m & 0x10 else 'frame'

arith_bad = []; plumb_bad = []; dbad = []; cls = collections.Counter(); hud = pbr = 0
for r in rows:
    bb = bytes.fromhex(r['block']); blk = ox.decode(bb)
    d = float(r['d']); orig = tuple(float(x) for x in r['orig'].split(',')); out = [float(x) for x in r['out'].split(',')]
    cls[kind(blk)] += 1; hud += r['hud'] == '1'; pbr += r['pbr'] == '1'
    want = ox.expected_uv(bb, d, orig, pbr=r['pbr'] == '1', khr=r['khr'] == '1')
    e = max([abs(out[j] - want[j]) / max(1.0, abs(want[j])) for j in range(4)] + [angdiff(out[4], want[4])])
    if e > 1e-4: arith_bad.append((r, want, e))
    k = (int(r['lid']), r['uuid'])
    if r['block'] not in blocks.get(k, ()): plumb_bad.append((r, 'block/uuid not in capture for this localId'))
    elif not ox.includes_face(blk, int(r['face'])): plumb_bad.append((r, 'face not addressed'))
    if not ox.carry_class(blk) and int(r['restarts']) == 0 and int(r['carried']) == 0:
        want_d = blk['rate'] * float(r['tAnchor'])
        if abs(d - want_d) > 1e-3 * max(1.0, abs(want_d)): dbad.append((r, want_d))
print('== arithmetic: %d rows, %d mismatches (1e-4)' % (len(rows), len(arith_bad)))
for r, w, e in arith_bad[:12]:
    print('  MISMATCH %s f=%s lid=%s face=%s block=%s d=%s orig=%s out=%s want=%s err=%.3g' % (
        r['_leg'], r['f'], r['lid'], r['face'], r['block'], r['d'], r['orig'], r['out'], tuple(round(x, 7) for x in w), e))
print('== plumbing: %d mismatches; d vs rate*tAnchor: %d mismatches' % (len(plumb_bad), len(dbad)))
for r, why in plumb_bad[:12]: print('  PLUMB %s f=%s lid=%s uuid=%s face=%s block=%s: %s' % (r['_leg'], r['f'], r['lid'], r['uuid'], r['face'], r['block'], why))
for r, w in dbad[:8]: print('  DTIME %s f=%s lid=%s d=%s want=%.6g tAnchor=%s' % (r['_leg'], r['f'], r['lid'], r['d'], w, r['tAnchor']))

# ---- continuity across dump frames
seq = collections.defaultdict(list)
for r in rows: seq[(r['_leg'], r['lid'], r['face'])].append(r)
pairs = jumps = relooked = 0
for key, rs in seq.items():
    rs.sort(key=lambda r: int(r['f']))
    for a, b in zip(rs, rs[1:]):
        if a['block'] != b['block'] or a['handle'] != b['handle']: continue
        pairs += 1
        rate = ox.decode(bytes.fromhex(a['block']))['rate']
        dt = float(b['tAnchor']) - float(a['tAnchor'])
        jumped = int(b['restarts']) != int(a['restarts']) or dt < 0 or abs((float(b['d']) - float(a['d'])) - rate * dt) > 1e-3 * max(1.0, abs(rate * dt))
        jumps += jumped; relooked += int(b['lookups']) > int(a['lookups'])
print('== continuity: %d same-copy pairs across dump frames, %d re-resolved in between (re-entry/LOD/rebuild), %d jumps/restarts' % (pairs, relooked, jumps))

# ---- restart census vs engine witness
if wit:
    for tag in sorted({t for t, _ in wit}):
        w = [x for t, x in wit if t == tag][-1]
        print('== engine %s: starts=%s resends=%s restarts=%s carried=%s clears=%s | copies=%s peakCopies=%s bound=%s overflow=%s | evalUs=%s max=%s writesPerFrame=%s failures=%s threadMismatch=%s' % (
            tag, w.get('starts'), w.get('resends'), w.get('restarts'), w.get('carried'), w.get('clears'), w.get('copies'), w.get('peakCopies'),
            w.get('bound'), w.get('overflow'), w.get('evalUs'), w.get('evalUsMax'), w.get('writesPerFrame'), w.get('failures'), w.get('threadMismatch')))
print('== restart rule: capture byte changes %d vs engine restarts+carried (per leg above); capture resends %d must not restart' % (
    sum(change.values()), sum(resend.values())))

# ---- coverage
dumped = {(int(r['lid']), r['uuid']) for r in rows}
print('== coverage: rows by class %s; hud rows %d; pbr rows %d; capture animated objects never dumped (never drawn): %d of %d' % (
    dict(cls), hud, pbr, len(anim_objs - dumped), len(anim_objs)))
ok = not arith_bad and not plumb_bad and rows
print('TEXANIM-CENSUS %s rows=%d arithmetic=%d plumbing=%d dtime=%d jumps=%d' % ('PASS' if ok else 'FAIL', len(rows), len(arith_bad), len(plumb_bad), len(dbad), jumps))
sys.exit(0 if ok else 1)
