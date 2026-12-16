"""texanim_diff.py - lane D: differential check, engine evaluator (texanim_eval_driver.exe over engine/texanim_eval.h)
against the independent oracle (texanim_expected.py, transcribed from the spec text). Every FSI census mode byte plus
random bit combinations, grids, starts, lengths, rates, distances, base transforms (legacy and KHR).
Usage: python texanim_diff.py <driver.exe> [N]. Exit 1 on any mismatch beyond 1e-4 (rotation compared modulo 2pi)."""
import math, os, random, struct, subprocess, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import texanim_expected as ox

drv = sys.argv[1]; N = int(sys.argv[2]) if len(sys.argv) > 2 else 20000
rng = random.Random(20261001)
CENSUS = [0x13, 0x3b, 0x03, 0x33, 0x5b, 0x17, 0x1b, 0x05, 0x31, 0x01, 0x0b]
def rf(): return struct.unpack('<f', struct.pack('<f', rng.uniform(-5, 5)))[0]
cases = []
for i in range(N):
    mode = rng.choice(CENSUS) if i % 2 == 0 else (rng.randrange(0, 128) | 1)
    face = rng.choice([-1, -1, 0, 1, 2, 6])
    sx, sy = rng.choice([0, 1, 1, 2, 4, 8, 3]), rng.choice([0, 1, 1, 2, 4, 8, 3])
    start = rng.choice([0.0, 1.0, 4.0, -0.3, 2.6, 0.975, rf()])
    length = rng.choice([0.0, 1.0, 4.0, 64.0, 0.6, 6.283, 0.087, 99999.0, abs(rf()), -1.0])
    rate = rng.choice([12.0, -0.25, 0.015, 0.0, -0.06, 0.002, rf()])
    blk = struct.pack('<BbBBfff', mode, face, sx, sy, start, length, rate)
    d = rate * rng.uniform(0, 300) if i % 3 else rng.uniform(-500, 500)
    if rng.random() < 0.5: orig = (0.0, 0.0, 1.0, 1.0, 0.0)
    else: orig = tuple(struct.unpack('<5f', struct.pack('<5f', rng.uniform(-1, 1), rng.uniform(-1, 1), rng.uniform(0.2, 4), rng.uniform(0.2, 4), rng.uniform(-3, 3))))
    khr = rng.random() < 0.3
    cases.append((blk, d, orig, khr))
inp = ''.join('%s %.17g %.9g %.9g %.9g %.9g %.9g %d\n' % (b.hex(), d, *o, int(k)) for b, d, o, k in cases)
out = subprocess.run([drv], input=inp, capture_output=True, text=True).stdout.splitlines()
assert len(out) == len(cases), (len(out), len(cases))
bad = 0; worst = 0.0
def angdiff(a, b):
    x = math.fmod(a - b, 2 * math.pi)
    return min(abs(x), 2 * math.pi - abs(x))
for (b, d, o, k), line in zip(cases, out):
    try: want = ox.expected_uv(b, d, o, pbr=False, khr=k)
    except ValueError: want = None
    if line == 'REJECT' or want is None:
        if not (line == 'REJECT' and want is None):
            bad += 1; print('REJECT mismatch', b.hex(), line, want)
        continue
    got = [float(x) for x in line.split()]
    errs = [abs(got[j] - want[j]) / max(1.0, abs(want[j])) for j in range(4)] + [angdiff(got[4], want[4])]
    e = max(errs); worst = max(worst, e)
    if e > 1e-4:
        bad += 1
        if bad <= 15: print('MISMATCH block=%s d=%.6g orig=%s khr=%d got=%s want=%s' % (b.hex(), d, o, k, got, tuple(round(w, 7) for w in want)))
print('[TEXANIM-DIFF] cases=%d mismatches=%d worst=%.3g %s' % (len(cases), bad, worst, 'PASS' if bad == 0 else 'FAIL'))
sys.exit(1 if bad else 0)
