// [TEXANIM] evaluator selftest (lane D 2026-10-01). Every mode byte in the FSI census plus the settled and
// provisional edges. Expected values are worked by hand from the spec text (memory/_LANED_TEXANIM_SPEC_2026-10-01.md),
// not printed from the evaluator. Build: clang++ -std=c++17 -O2 -Iengine engine/tests/texanim_selftest.cpp
#include "texanim_eval.h"
#include <cstdio>
#include <cmath>

using namespace texanim;
static int fails = 0, checks = 0;
static void near(const char* what, double got, double want, double tol = 1e-6) {
    ++checks;
    if (!(std::fabs(got - want) <= tol)) { ++fails; std::printf("FAIL %s: got %.9g want %.9g\n", what, got, want); }
}
static void truth(const char* what, bool ok) { ++checks; if (!ok) { ++fails; std::printf("FAIL %s\n", what); } }
static Block blk(uint8_t mode, int8_t face, uint8_t sx, uint8_t sy, float start, float length, float rate) {
    Block b; b.mode = mode; b.face = face; b.sizeX = sx; b.sizeY = sy; b.start = start; b.length = length; b.rate = rate; return b;
}
static Value at(const Block& b, double t) { return evaluate(b, double(b.rate) * t); }
static void cell(const char* what, const Block& b, double t, double col, double row) {
    const Value v = at(b, t); char w[96];
    std::snprintf(w, sizeof w, "%s col", what); near(w, v.col, col);
    std::snprintf(w, sizeof w, "%s row", what); near(w, v.row, row);
}
static const double TWO_PI = 6.283185307179586;

int main() {
    // 0x03 ON|LOOP flipbook 8x8, length 0 = all 64 frames, 12 fps.
    const Block fb = blk(0x03, -1, 8, 8, 0, 0, 12);
    cell("fb t0", fb, 0.0, 0, 0);
    cell("fb frame1", fb, 1.5 / 12, 1, 0);
    cell("fb frame8", fb, 8.5 / 12, 0, 1);
    cell("fb frame63", fb, 63.5 / 12, 7, 7);
    cell("fb wrap", fb, 64.5 / 12, 0, 0);
    {   // cell (0,1) of 8x8 in material space: scale 1/8, offset ((c+.5)/8-.5, (r+.5)/8-.5); TE rotation kept
        UV o; o.rotation = 0.7f; o.scale[0] = 3; o.offset[0] = 0.2f;
        const UV u = apply(fb, at(fb, 8.5 / 12), o, false);
        near("fb uv sx", u.scale[0], 0.125); near("fb uv sy", u.scale[1], 0.125);
        near("fb uv ox", u.offset[0], -0.4375); near("fb uv oy", u.offset[1], -0.3125);
        near("fb uv rot kept", u.rotation, 0.7, 1e-7);
    }
    // 0x13 ON|LOOP|SMOOTH 1x1 start 1 length 1 rate -0.25: reversed smooth scroll.
    const Block sc = blk(0x13, -1, 1, 1, 1, 1, -0.25f);
    near("scroll t0 col", at(sc, 0).col, 0);
    near("scroll t1 col", at(sc, 1).col, 0.75);
    near("scroll t2 col", at(sc, 2).col, 0.5);
    near("scroll t1 ox", apply(sc, at(sc, 1), UV{}, false).offset[0], 0.75, 1e-6);
    // 0x13 grid 0x0 (treated 1x1) start 0 length 1 rate 0.002: forward.
    const Block sc0 = blk(0x13, -1, 0, 0, 0, 1, 0.002f);
    near("scroll0 t100 col", at(sc0, 100).col, 0.2, 1e-6);
    // 0x17 ON|LOOP|REVERSE|SMOOTH grid 0x0 length 0 rate 0.3.
    const Block rv = blk(0x17, -1, 0, 0, 0, 0, 0.3f);
    near("rev smooth t1 col", at(rv, 1).col, 0.7, 1e-6);
    // 0x3b ON|LOOP|PING_PONG|SMOOTH|ROTATE start -0.3 length 0.6 rate 0.015 (sway).
    const Block sw = blk(0x3b, -1, 1, 1, -0.3f, 0.6f, 0.015f);
    near("sway t10", at(sw, 10).scalar, TWO_PI - 0.15, 1e-6);
    near("sway t50", at(sw, 50).scalar, 0.15, 1e-6);
    near("sway t80", at(sw, 80).scalar, TWO_PI - 0.3, 1e-6);  // a=1.2: back at start
    {   UV o; o.offset[0] = 0.1f; o.offset[1] = -0.2f; o.scale[0] = 2; o.scale[1] = 3; o.rotation = 0.5f;
        const UV u = apply(sw, at(sw, 50), o, false);
        near("rotate keeps sx", u.scale[0], 2); near("rotate keeps sy", u.scale[1], 3);
        near("rotate keeps ox", u.offset[0], 0.1, 1e-7); near("rotate keeps oy", u.offset[1], -0.2, 1e-7);
        near("rotate sets rot", u.rotation, 0.15, 1e-6); }
    // 0x33 ON|LOOP|SMOOTH|ROTATE start 0 length 2pi rate 0.1.
    near("spin t10", at(blk(0x33, -1, 1, 1, 0, 6.283f, 0.1f), 10).scalar, 1.0, 1e-6);
    // 0x31 ON|SMOOTH|ROTATE, no LOOP: unbounded (measured class), past length, both signs.
    near("portal neg", at(blk(0x31, -1, 0, 0, 0, 99999, -0.06f), 10).scalar, TWO_PI - 0.6, 1e-5);
    near("portal past len1", at(blk(0x31, -1, 0, 0, 0, 1, 0.5f), 4).scalar, 2.0, 1e-6);
    // 0x5b ON|LOOP|PING_PONG|SMOOTH|SCALE start 0.975 length 0.087 rate 0.25 (pulse).
    const Block pu = blk(0x5b, 0, 1, 1, 0.975f, 0.087f, 0.25f);
    near("pulse t0.2", at(pu, 0.2).scalar, 1.025, 1e-6);
    near("pulse t0.5", at(pu, 0.5).scalar, 1.024, 1e-6);
    {   UV o; o.offset[0] = 0.3f; o.rotation = 0.2f; const UV u = apply(pu, at(pu, 0.2), o, false);
        near("scale sets sx", u.scale[0], 1.025, 1e-6); near("scale sets sy", u.scale[1], 1.025, 1e-6);
        near("scale keeps ox", u.offset[0], 0.3, 1e-7); near("scale keeps rot", u.rotation, 0.2, 1e-7); }
    // 0x05 ON|REVERSE, no LOOP, 2x2 start 4 length 4 rate 10: starts on the last frame, stops on the first.
    const Block nr = blk(0x05, -1, 2, 2, 4, 4, 10);
    cell("norepeat rev t0", nr, 0.0, 1, 1);
    cell("norepeat rev t0.15", nr, 0.15, 0, 1);
    cell("norepeat rev end", nr, 1.0, 0, 0);
    // 0x01 ON only 4x4 rate 4: plays once, holds the last frame.
    cell("once end", blk(0x01, -1, 4, 4, 0, 0, 4), 10.0, 3, 3);
    // 0x0b ON|LOOP|PING_PONG discrete 4x1 rate 1 (PROVISIONAL: endpoints shown for two frame times).
    const Block pp = blk(0x0b, -1, 4, 1, 0, 0, 1);
    cell("pp 3.5", pp, 3.5, 3, 0); cell("pp 4.5", pp, 4.5, 3, 0); cell("pp 7.5", pp, 7.5, 0, 0); cell("pp 8.5", pp, 8.5, 0, 0);
    cell("pp 5.5", pp, 5.5, 2, 0);
    // rate 0 (PROVISIONAL): holds the start frame. 0x03 grid 0x0 length 0 rate 0 -> full texture.
    {   const Block z = blk(0x03, 0, 0, 0, 0, 0, 0); const UV u = apply(z, at(z, 123), UV{}, false);
        near("rate0 sx", u.scale[0], 1); near("rate0 ox", u.offset[0], 0); }
    cell("rate0 4x4 start5", blk(0x03, -1, 4, 4, 5, 0, 0), 50, 1, 1);
    // A size of 0 keeps the prim's repeats (public llSetTextureAnim caveat); the offset is still the animation's.
    {   const Block z0 = blk(0x13, -1, 0, 0, 0, 1, 0.002f); UV o; o.scale[0] = 4; o.scale[1] = 2; o.offset[0] = 0.3f;
        const UV u = apply(z0, at(z0, 100), o, false);
        near("size0 keeps sx", u.scale[0], 4); near("size0 keeps sy", u.scale[1], 2); near("size0 anim offset", u.offset[0], 0.2, 1e-6);
        const Block z1 = blk(0x13, -1, 1, 1, 0, 1, 0.002f);
        near("1x1 overrides repeats", apply(z1, at(z1, 100), o, false).scale[0], 1); }
    // [TEXANIM-LEN0] public text: length 0 "is considered to be sizex*sizey if both are above 0, otherwise 1" (frames, ON).
    cell("len0 4x0 is one frame", blk(0x03, -1, 4, 0, 0, 0, 1), 2.5, 0, 0);          // old rule: 4 frames -> col 2
    // Shipped default (Envy ruling 2026-12-12): the OPEN readings D1 / D2 are off, so ROTATE / SCALE keep the
    // pre-item-67 math.
    near("default: len0 smooth rotate holds still", at(blk(0x33, -1, 2, 3, 0, 0, 1), 2.0).scalar, 0.0, 1e-9);
    near("default: len0 smooth scale holds still", at(blk(0x53, -1, 0, 0, 1, 0, 0.5f), 1.0).scalar, 1.0, 1e-9);
    near("default: non-smooth rotate is continuous", at(blk(0x23, -1, 1, 1, 0, 6.2831853f, 1), 2.5).scalar, 2.5, 1e-6);
    near("default: non-smooth scale is continuous", at(blk(0x43, -1, 1, 1, 1, 4, 1), 2.5).scalar, 3.5, 1e-6);
    near("smooth rotate", at(blk(0x33, -1, 1, 1, 0, 6.2831853f, 1), 2.5).scalar, 2.5, 1e-6);
    // OPEN D1 / D2 candidates (not shipped): the math still tells them apart from the default, for a later capture.
    {   const Opts open{true, true, true};
        near("D1 len0 smooth rotate 2x3 spans 6 rad", evaluate(blk(0x33, -1, 2, 3, 0, 0, 1), 2.0, open).scalar, 2.0, 1e-6);
        near("D1 len0 smooth scale 0x0 spans 1", evaluate(blk(0x53, -1, 0, 0, 1, 0, 0.5f), 0.5, open).scalar, 1.5, 1e-6);
        near("D2 stepped rotate", evaluate(blk(0x23, -1, 1, 1, 0, 6.2831853f, 1), 2.5, open).scalar, 2.0, 1e-6);
        near("D2 stepped scale", evaluate(blk(0x43, -1, 1, 1, 1, 4, 1), 2.5, open).scalar, 3.0, 1e-6);
        near("D2 stepped scale reverse", evaluate(blk(0x47, -1, 1, 1, 1, 4, 1), 2.5, open).scalar, 2.0, 1e-6); }  // 4-2.5=1.5 -> 1
    {   const Opts old{false, false, false};
        truth("opt-out: old len0 4x0 is four frames", evaluate(blk(0x03, -1, 4, 0, 0, 0, 1), 2.5, old).col == 2);
        near("opt-out: old continuous rotate", evaluate(blk(0x23, -1, 1, 1, 0, 6.2831853f, 1), 2.5, old).scalar, 2.5, 1e-6);
        near("opt-out: old len0 rotate still", evaluate(blk(0x33, -1, 2, 3, 0, 0, 1), 2.0, old).scalar, 0.0, 1e-9); }
    // Face addressing.
    truth("face -1 all", includesFace(fb, 0) && includesFace(fb, 7));
    const Block f0 = blk(0x03, 0, 2, 1, 0, 0, 14);
    truth("face 0 only", includesFace(f0, 0) && !includesFace(f0, 1));
    truth("face -2 none", !includesFace(blk(0x03, -2, 2, 1, 0, 0, 14), 0));
    // PBR: an identity KHR slot takes the plain cell; a non-identity KHR slot composes (measured atlas convention).
    {   const Block g = blk(0x03, -1, 4, 4, 0, 0, 1);
        const UV id = apply(g, at(g, 5.5), UV{}, true);   // cell 5 = col 1 row 1
        near("khr identity ox", id.offset[0], -0.125); near("khr identity oy", id.offset[1], -0.125);
        UV o; o.scale[0] = 2; o.scale[1] = 2;            // KHR scale 2, no rotation
        const UV k = apply(g, at(g, 5.5), o, true);
        near("khr sx", k.scale[0], 0.5); near("khr sy", k.scale[1], 0.5);
        // x = 1/4, y = (4-1-1)/4 = 0.5, bx = by = 0.375: ox = 2*(0.25-0.375) = -0.25, oy = 2*(0.375-0.5) = -0.25
        near("khr ox", k.offset[0], -0.25); near("khr oy", k.offset[1], -0.25); }
    // Restart rule: identical bytes are a resend; a byte change restarts; smooth ROTATE carries.
    {   uint8_t a[16] = {0x03, 0xff, 8, 8}, b2[16] = {0x03, 0xff, 8, 8}, c[16] = {0x03, 0xff, 4, 4};
        uint8_t r1[16] = {0x31, 0xff}, r2[16] = {0x31, 0xff}; r2[12] = 1;
        Block A, B, C, R1, R2;
        truth("decode a", decode(a, 16, A)); decode(b2, 16, B); decode(c, 16, C); decode(r1, 16, R1); decode(r2, 16, R2);
        truth("resend", reapply(a, A, b2, B) == Reapply::Resend);
        truth("restart", reapply(a, A, c, C) == Reapply::Restart);
        truth("carry rotate", reapply(r1, R1, r2, R2) == Reapply::Carry);
        truth("rotate->frame restarts", reapply(r1, R1, a, A) == Reapply::Restart); }
    // Decode: 16 bytes exactly, face is signed, non-finite floats rejected.
    {   uint8_t w[16] = {0x13, 0xff, 1, 1}; const float st = 1.0f, ln = 1.0f, rt = -0.25f;
        std::memcpy(w + 4, &st, 4); std::memcpy(w + 8, &ln, 4); std::memcpy(w + 12, &rt, 4);
        Block d; truth("decode ok", decode(w, 16, d) && d.face == -1 && d.rate == -0.25f && d.start == 1.0f);
        truth("decode short", !decode(w, 15, d));
        const float inf = INFINITY; std::memcpy(w + 12, &inf, 4); truth("decode inf", !decode(w, 16, d)); }
    // Continuity: the value is a function of (block, travelled distance) only, so a frustum re-entry or LOD
    // change (which re-resolves the face's copy) cannot move it; resends do not reset the distance.
    {   const Value v1 = at(sc, 7.25), v2 = at(sc, 7.25); near("pure", v1.col, v2.col, 0); }
    // Long sessions: a day of LOOP smooth scroll stays exact enough (double distance).
    near("day scroll", at(sc0, 86400.25).col, std::fmod(double(0.002f) * 86400.25, 1.0), 1e-6);

    std::printf("[TEXANIM-SELFTEST] checks=%d fails=%d %s\n", checks, fails, fails ? "FAIL" : "PASS");
    return fails ? 1 : 0;
}
