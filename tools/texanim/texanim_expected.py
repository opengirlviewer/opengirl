"""Independent transcription of memory/_LANED_TEXANIM_SPEC_2026-10-01.md
Section "Evaluation"; written without reading the engine C++.

Pure stdlib (struct, math). This is a TEST ORACLE: an independent
reimplementation of the spec text, not a port of any existing code.

Ambiguities hit while transcribing (resolved by the most literal reading of
the spec text, per instructions -- not by reading any code):
  1. "slot a non-identity KHR transform" (step 7) names a property of the
     slot, but the only inputs here are the `khr` bool ("whether that slot
     is a KHR transform") and the `orig` tuple. Chosen reading:
     non_identity_khr = khr AND (orig != the exact identity transform
     ox=0,oy=0,sx=1,sy=1,rot=0).
  2. That identity check uses exact equality, no epsilon -- the spec gives
     no tolerance, and an authored-identity slot should compare bit-exact;
     any deviation, however small, is read as "non-identity".
  3. Step 5's "if L <= 0 (or not a number): u = 0" is dead code under this
     oracle's contract: decode() rejects any non-finite float, so L can
     never be NaN here. Kept as a defensive math.isnan() check regardless.
  4. expected_uv()'s `pbr` param is part of the required signature, but per
     the task note "(Slot 0 is animated for both legacy and PBR
     materials.)" it does not change the slot-0 formula -- accepted for
     interface parity only, otherwise unused.
  5. Revised step 7's non-KHR FRAME scale rule reads "scale = (1/nx, 1/ny)
     when sizeX != 0 and sizeY != 0, otherwise scale = (orig.sx, orig.sy)".
     It names the condition "sizeX"/"sizeY", not "nx"/"ny", even though step
     3 is the only place those symbols were defined and nx/ny (by step 3's
     own "or 1 if ... is 0") can never be 0. Read literally as nx/ny, the
     condition would be a vacuous always-true, making the revision a no-op
     -- so it must mean the raw, pre-default block bytes. Implemented as:
     test blk['sizeX']/blk['sizeY'] directly, not the normalized nx/ny.
"""

import math
import struct

MODE_ON, MODE_LOOP, MODE_REVERSE = 0x01, 0x02, 0x04
MODE_PING_PONG, MODE_SMOOTH = 0x08, 0x10
MODE_ROTATE, MODE_SCALE = 0x20, 0x40

_STRUCT = struct.Struct("<BbBBfff")
_TWO_PI = 2.0 * math.pi

# Two OPEN readings of the public llSetTextureAnim text (item 67; Envy ruling 2026-12-12: not shipped until a
# capture decides). They mirror texanim_eval.h Opts::lengthDefaultRotScale / Opts::stepped; keep both False to
# match the shipped engine math.
OPEN_D1 = False   # length 0 = sizex*sizey (both > 0) or 1 for ROTATE / SCALE too
OPEN_D2 = False   # ROTATE / SCALE without SMOOTH move in whole units


def decode(block16):
    """mode u8, face s8, sizeX u8, sizeY u8, start/length/rate f32 LE."""
    if len(block16) != 16:
        raise ValueError("block16 must be 16 bytes, got %d" % len(block16))
    mode, face, size_x, size_y, start, length, rate = _STRUCT.unpack(block16)
    for name, v in (("start", start), ("length", length), ("rate", rate)):
        if not math.isfinite(v):
            raise ValueError("%s is not finite: %r" % (name, v))
    return {"mode": mode, "face": face, "sizeX": size_x, "sizeY": size_y,
            "start": float(start), "length": float(length), "rate": float(rate)}


def carry_class(blk):
    """Step 1: carry class = ROTATE and SMOOTH both set."""
    return bool(blk["mode"] & MODE_ROTATE) and bool(blk["mode"] & MODE_SMOOTH)


def includes_face(blk, face):
    """Step 8: face == -1 -> all; face >= 0 -> only that face; else none."""
    bf = blk["face"]
    if bf == -1:
        return True
    if bf >= 0:
        return face == bf
    return False


def _wrap(x, length):
    return x - length * math.floor(x / length)


def _tri(x, length):
    p = _wrap(x, 2.0 * length)
    return p if p <= length else 2.0 * length - p


def value(blk, d):
    """Steps 2-6: {'kind', 'col', 'row', 'scalar'}, unused fields 0."""
    mode = blk["mode"]
    rotate, scale = bool(mode & MODE_ROTATE), bool(mode & MODE_SCALE)
    loop, reverse = bool(mode & MODE_LOOP), bool(mode & MODE_REVERSE)
    ping_pong, smooth = bool(mode & MODE_PING_PONG), bool(mode & MODE_SMOOTH)
    kind = "rotate" if rotate else ("scale" if scale else "frame")

    size_x, size_y = blk["sizeX"], blk["sizeY"]
    nx, ny = (size_x if size_x != 0 else 1), (size_y if size_y != 0 else 1)
    n = nx * ny

    start, length = blk["start"], blk["length"]
    # Public llSetTextureAnim text (duet item 67, 2026-12-13): length 0 "is considered to be sizex*sizey if both
    # are above 0, otherwise 1". Shipped for frames; for ROTATE / SCALE only under OPEN_D1 (Envy ruling 2026-12-12:
    # the same page calls the sizes "ignored" there). Other non-positive lengths keep the spec-memo rule.
    if length == 0 and (kind == "frame" or OPEN_D1):
        L = float(size_x * size_y) if (size_x > 0 and size_y > 0) else 1.0
    else:
        L = (length if length > 0 else float(n)) if kind == "frame" else length
    unbounded = rotate and smooth and not loop and not ping_pong

    if unbounded:
        u = -d if reverse else d
    elif L <= 0 or (isinstance(L, float) and math.isnan(L)):
        u = 0.0
    else:
        rev = reverse != (d < 0)
        s = abs(d)
        if loop and ping_pong:
            q = _tri(s, L)
        elif loop:
            q = _wrap(s, L)
        elif ping_pong:
            q = _tri(s, L) if s <= 2.0 * L else 0.0
        else:
            q = s if s < L else L
        u = (L - q) if rev else q

    # OPEN_D2: the public text gives SMOOTH as what "causes smooth transitions" for SCALE / ROTATE; the stepped
    # reading moves them in whole units (radians / repeats). The text gives no step, so it is not shipped.
    if OPEN_D2 and kind != "frame" and not smooth:
        u = math.floor(u)

    if kind == "rotate":
        return {"kind": "rotate", "col": 0, "row": 0, "scalar": _wrap(start + u, _TWO_PI)}
    if kind == "scale":
        return {"kind": "scale", "col": 0, "row": 0, "scalar": start + u}
    if smooth:
        f = start + u
        col, row = _wrap(f, nx), _wrap(math.floor(f / nx), ny)
    else:
        k = math.floor(u)
        kmax = math.ceil(L) - 1
        k = 0 if k < 0 else (kmax if k > kmax else k)
        cell = _wrap(math.floor(start) + k, n)
        row = math.floor(cell / nx)
        col = cell - nx * row
    return {"kind": "frame", "col": col, "row": row, "scalar": 0}


def expected_uv(block16, d, orig, pbr=False, khr=False):
    """Step 7: material-space slot-0 (offset0, offset1, scale0, scale1, rotation)."""
    blk = decode(block16)
    val = value(blk, d)
    ox, oy, sx, sy, rot = orig

    if val["kind"] == "rotate":
        return (ox, oy, sx, sy, val["scalar"])
    if val["kind"] == "scale":
        r = val["scalar"]
        return (ox, oy, r, r, rot)

    size_x, size_y = blk["sizeX"], blk["sizeY"]
    nx, ny = (size_x if size_x != 0 else 1), (size_y if size_y != 0 else 1)
    col, row = val["col"], val["row"]
    is_identity = (ox == 0.0 and oy == 0.0 and sx == 1.0 and sy == 1.0 and rot == 0.0)

    if not (khr and not is_identity):
        if size_x != 0 and size_y != 0:
            scale0, scale1 = 1.0 / nx, 1.0 / ny
        else:
            scale0, scale1 = sx, sy  # prim's base repeats kept (raw size field is 0)
        offset0, offset1 = (col + 0.5) / nx - 0.5, (row + 0.5) / ny - 0.5
        return (offset0, offset1, scale0, scale1, rot)

    bx, by = (1.0 - 1.0 / nx) / 2.0, (1.0 - 1.0 / ny) / 2.0
    x, y = col / nx, (ny - 1 - row) / ny
    scale0, scale1 = sx / nx, sy / ny
    offset0 = ox + math.cos(rot) * sx * (x - bx) - math.sin(rot) * sy * (y + by)
    offset1 = oy - math.sin(rot) * sx * (x + bx) + math.cos(rot) * sy * (by - y)
    return (offset0, offset1, scale0, scale1, rot)


def _mk(mode, face, sx, sy, start, length, rate):
    return struct.pack("<BbBBfff", mode, face, sx, sy, start, length, rate)


def _close(a, b, tol=1e-9):
    return abs(a - b) <= tol


if __name__ == "__main__":
    results = []

    def _eq(g, w):
        return (g == w) if isinstance(w, str) else _close(g, w)

    def check(name, got, want):
        ok = all(_eq(g, w) for g, w in zip(got, want)) if isinstance(want, tuple) else _eq(got, want)
        results.append((name, ok, got, want))

    def note(name, ok):
        results.append((name, ok, None, None))

    # 1. 8x8 discrete loop flipbook, incl. wrap: N=64, d=70 -> 70 mod 64 = 6 -> row0,col6
    v = value(decode(_mk(MODE_ON | MODE_LOOP, -1, 8, 8, 0, 0, 10)), 70.0)
    check("1 8x8 discrete loop wrap", (v["kind"], v["col"], v["row"]), ("frame", 6, 0))

    # 2. 1x1 smooth loop scroll, negative rate: d=-3 -> rev=True, wrap(3,1)=0, u=1-0=1
    #    f=0.25+1=1.25 -> col=wrap(1.25,1)=0.25, row=wrap(floor(1.25),1)=0
    v = value(decode(_mk(MODE_ON | MODE_LOOP | MODE_SMOOTH, -1, 1, 1, 0.25, 0, -2.0)), -3.0)
    check("2 1x1 smooth loop neg rate", (v["kind"], v["col"], v["row"]), ("frame", 0.25, 0.0))

    # 3. smooth rotate ping-pong loop: L=2, d=2.5 -> tri(2.5,2)=1.5 -> angle=wrap(0.5+1.5,2pi)=2.0
    v = value(decode(_mk(MODE_ON | MODE_PING_PONG | MODE_SMOOTH | MODE_ROTATE, -1, 0, 0, 0.5, 2.0, 1.0)), 2.5)
    check("3 smooth rotate pingpong", (v["kind"], v["scalar"]), ("rotate", 2.0))

    # 4. unbounded smooth rotate, negative rate: d=-3 -> u=d=-3 -> angle=wrap(1-3,2pi)=2pi-2
    v = value(decode(_mk(MODE_ON | MODE_SMOOTH | MODE_ROTATE, -1, 0, 0, 1.0, 0, -0.5)), -3.0)
    check("4 unbounded smooth rotate neg rate", (v["kind"], v["scalar"]), ("rotate", _TWO_PI - 2.0))

    # 5. smooth scale ping-pong loop: L=3, d=4 -> tri(4,3)=2 -> repeats=1+2=3
    v = value(decode(_mk(MODE_ON | MODE_PING_PONG | MODE_SMOOTH | MODE_SCALE, -1, 0, 0, 1.0, 3.0, 1.0)), 4.0)
    check("5 smooth scale pingpong", (v["kind"], v["scalar"]), ("scale", 3.0))

    # 6. discrete no-loop REVERSE grid, start beyond frame count: N=4, start=10, d=1.5
    #    rev: q=1.5, u=4-1.5=2.5, k=2, cell=wrap(10+2,4)=0 -> row0,col0
    v = value(decode(_mk(MODE_ON | MODE_REVERSE, -1, 4, 1, 10, 0, 1.0)), 1.5)
    check("6 discrete reverse start-beyond-N", (v["kind"], v["col"], v["row"]), ("frame", 0, 0))

    # 7. discrete ping-pong: N=5, d=7 -> tri(7,5)=3 -> k=3, cell=3 -> row0,col3
    v = value(decode(_mk(MODE_ON | MODE_PING_PONG, -1, 5, 1, 0, 0, 1.0)), 7.0)
    check("7 discrete pingpong", (v["kind"], v["col"], v["row"]), ("frame", 3, 0))

    # 8. rate 0 -> d=0 holds start value: N=3, start=1 -> cell=1 -> row0,col1
    v = value(decode(_mk(MODE_ON, -1, 3, 1, 1, 0, 0.0)), 0.0)
    check("8 rate 0 holds start", (v["kind"], v["col"], v["row"]), ("frame", 1, 0))

    # 9. sizeX/sizeY = 0 -> nx=ny=1, N=1: d=2.5 -> wrap(2.5,1)=0.5, k=0, cell=0 -> row0,col0
    v = value(decode(_mk(MODE_ON | MODE_LOOP, -1, 0, 0, 0, 0, 1.0)), 2.5)
    check("9 sizeX/sizeY 0 default 1x1", (v["kind"], v["col"], v["row"]), ("frame", 0, 0))

    # 10. face filtering: -1 = all faces, >=0 = exactly that face, other = none
    blk_all, blk_f2 = decode(_mk(MODE_ON, -1, 1, 1, 0, 0, 0)), decode(_mk(MODE_ON, 2, 1, 1, 0, 0, 0))
    blk_other = decode(_mk(MODE_ON, -5, 1, 1, 0, 0, 0))
    note("10 face filtering",
         includes_face(blk_all, 0) and includes_face(blk_all, 5)
         and includes_face(blk_f2, 2) and not includes_face(blk_f2, 0)
         and not includes_face(blk_other, 0) and not includes_face(blk_other, 2))

    # 11. FRAME output, identity transform: nx=4,ny=2,N=8,d=3 -> q=3,u=3,k=3,cell=3 -> row0,col3
    #     scale=(1/4,1/2)=(.25,.5); offset=((3.5/4-.5),(.5/2-.5))=(.375,-.25); rot kept=0
    raw11 = _mk(MODE_ON, -1, 4, 2, 0, 0, 1.0)
    check("11 FRAME identity transform",
          expected_uv(raw11, 3.0, (0.0, 0.0, 1.0, 1.0, 0.0), khr=False),
          (0.375, -0.25, 0.25, 0.5, 0.0))
    # identity must also bypass the KHR branch even when khr=True (ambiguity #1/#2)
    check("11b FRAME identity bypasses KHR branch",
          expected_uv(raw11, 3.0, (0.0, 0.0, 1.0, 1.0, 0.0), khr=True),
          (0.375, -0.25, 0.25, 0.5, 0.0))

    # 12. FRAME output, non-identity KHR transform: same block -> col=3,row=0,nx=4,ny=2
    #     bx=(1-.25)/2=.375, by=(1-.5)/2=.25, x=3/4=.75, y=(2-1-0)/2=.5; scale=(2/4,.5/2)=(.5,.25)
    #     offset0=.1+cos(.3)*2*(.75-.375)-sin(.3)*.5*(.5+.25)
    #     offset1=.2-sin(.3)*2*(.75+.375)+cos(.3)*.5*(.25-.5)
    orig, c, s = (0.1, 0.2, 2.0, 0.5, 0.3), math.cos(0.3), math.sin(0.3)
    exp_o0 = 0.1 + c * 2.0 * (0.75 - 0.375) - s * 0.5 * (0.5 + 0.25)
    exp_o1 = 0.2 - s * 2.0 * (0.75 + 0.375) + c * 0.5 * (0.25 - 0.5)
    check("12 FRAME non-identity KHR transform",
          expected_uv(raw11, 3.0, orig, khr=True), (exp_o0, exp_o1, 0.5, 0.25, 0.3))

    # 13. size 0x0 (raw sizeX=sizeY=0) with non-unit base repeats: nx=ny=1, N=1, d=0.5
    #     neither loop/pingpong: s=0.5<L(1) -> q=0.5=u; discrete: k=floor(.5)=0, kmax=ceil(1)-1=0
    #     cell=wrap(0+0,1)=0 -> row0,col0 -> offset=((.5)/1-.5,(.5)/1-.5)=(0,0)
    #     sizeX==0 -> scale kept = orig.sx,sy = (3.0, 2.0); rotation kept = 0.4
    raw13 = _mk(MODE_ON, -1, 0, 0, 0, 0, 1.0)
    check("13 size-zero keeps base repeats",
          expected_uv(raw13, 0.5, (0.1, 0.2, 3.0, 2.0, 0.4), khr=False),
          (0.0, 0.0, 3.0, 2.0, 0.4))

    # 14. explicit 1x1 grid (sizeX=sizeY=1, non-zero) with the SAME non-unit base repeats
    #     and the SAME d=0.5 -> identical grid math (nx=ny=1, col0,row0,offset=(0,0))
    #     but sizeX!=0 and sizeY!=0 -> scale = (1/nx,1/ny) = (1.0,1.0), overriding orig.sx/sy
    raw14 = _mk(MODE_ON, -1, 1, 1, 0, 0, 1.0)
    check("14 explicit 1x1 overrides scale to 1",
          expected_uv(raw14, 0.5, (0.1, 0.2, 3.0, 2.0, 0.4), khr=False),
          (0.0, 0.0, 1.0, 1.0, 0.4))

    # 15. 4x4 grid, non-unit base repeats: N=16, d=5, no loop/pingpong/reverse/smooth
    #     s=5<L(16) -> q=5=u; k=floor(5)=5, kmax=ceil(16)-1=15 -> cell=wrap(0+5,16)=5
    #     row=floor(5/4)=1, col=5-4*1=1 -> offset=((1.5)/4-.5,(1.5)/4-.5)=(-.125,-.125)
    #     sizeX,sizeY=4!=0 -> scale=(1/4,1/4)=(0.25,0.25), overriding orig.sx/sy=(3.0,2.0)
    raw15 = _mk(MODE_ON, -1, 4, 4, 0, 0, 1.0)
    check("15 4x4 overrides scale to 1/4",
          expected_uv(raw15, 5.0, (0.1, 0.2, 3.0, 2.0, 0.4), khr=False),
          (-0.125, -0.125, 0.25, 0.25, 0.4))

    # bonus: carry_class and decode() guards
    note("16 carry_class",
         carry_class(decode(_mk(MODE_ON | MODE_ROTATE | MODE_SMOOTH, -1, 0, 0, 0, 0, 0)))
         and not carry_class(decode(_mk(MODE_ON | MODE_ROTATE, -1, 0, 0, 0, 0, 0))))

    def _raises(fn):
        try:
            fn()
            return False
        except ValueError:
            return True

    note("17 decode rejects bad length", _raises(lambda: decode(b"\x00" * 15)))
    note("18 decode rejects non-finite",
         _raises(lambda: decode(_mk(MODE_ON, -1, 1, 1, float("nan"), 0, 0))))

    failed = 0
    for name, ok, got, want in results:
        print("%-45s %s" % (name, "PASS" if ok else "FAIL (got=%r want=%r)" % (got, want)))
        failed += 0 if ok else 1

    print("---")
    print("%d/%d passed" % (len(results) - failed, len(results)))
    raise SystemExit(1 if failed else 0)
