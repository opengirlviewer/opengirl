// [TEXANIM] randomized property checks of the mode math (duet item 67, 2026-12-13). Seeded, deterministic.
// Each property states a rule of the public llSetTextureAnim text or an invariant of the evaluator.
// Build: clang++ -std=c++17 -O2 -Iengine engine/tests/texanim_props.cpp && ./a.out [iterations] [seed]
#include "texanim_eval.h"
#include <cstdio>
#include <cstdlib>
#include <cmath>
#include <random>
#include <set>

using namespace texanim;
static int fails = 0, checks = 0;
static void prop(const char* name, bool ok, const Block& b, double d) {
    ++checks;
    if (!ok && fails < 20)
        std::printf("FAIL %s: mode=%#x face=%d size=%ux%u start=%.9g length=%.9g rate=%.9g d=%.9g\n", name, b.mode, b.face,
                    b.sizeX, b.sizeY, b.start, b.length, b.rate, d);
    if (!ok) ++fails;
}
static bool same(const Value& a, const Value& b) {
    return a.kind == b.kind && a.col == b.col && a.row == b.row && a.scalar == b.scalar;
}

int main(int argc, char** argv) {
    const int iters = argc > 1 ? std::atoi(argv[1]) : 200000;
    std::mt19937_64 rng(argc > 2 ? std::strtoull(argv[2], nullptr, 10) : 67);
    auto uni = [&](double lo, double hi) { return std::uniform_real_distribution<double>(lo, hi)(rng); };
    auto pick = [&](int n) { return int(rng() % uint64_t(n)); };
    // on = the shipped math; open = with the two OPEN readings D1 / D2 (not shipped, Envy ruling 2026-12-12).
    const Opts on, oldRules{false, false, false}, open{true, true, true};
    for (int i = 0; i < iters; ++i) {
        Block b;
        b.mode = uint8_t(ON | (rng() & 0x7e));
        if ((b.mode & ROTATE) && (b.mode & SCALE) && pick(2)) b.mode &= uint8_t(~SCALE);
        b.face = int8_t(pick(10) - 1);
        const int sz[] = {0, 0, 1, 2, 3, 4, 8, 16, 255};
        b.sizeX = uint8_t(sz[pick(9)]); b.sizeY = uint8_t(sz[pick(9)]);
        b.start = float(pick(3) ? std::floor(uni(-8, 8)) : uni(-8, 8));
        b.length = float(pick(3) == 0 ? 0.0 : (pick(2) ? std::floor(uni(1, 70)) : uni(0.01, 7)));
        b.rate = float(pick(8) == 0 ? 0.0 : uni(-20, 20));
        const double d = uni(-500, 500);
        const Value v = evaluate(b, d);

        // Totality: every finite block gives a finite value in range.
        bool finite = std::isfinite(v.col) && std::isfinite(v.row) && std::isfinite(v.scalar);
        if (v.kind == Kind::Frame) finite = finite && v.col >= 0 && v.col < gridX(b) && v.row >= 0 && v.row < gridY(b);
        if (v.kind == Kind::Rotate) finite = finite && v.scalar >= 0 && v.scalar < 6.283185307179587;
        prop("total and in range", finite, b, d);

        // [TEXANIM-LEN0] frames: length 0 "is considered to be sizex*sizey if both are above 0, otherwise 1" (shipped).
        // ROTATE / SCALE: the shipped math keeps length 0 = 0 (holds still); the OPEN D1 reading applies the frame rule.
        if (b.length == 0) {
            const double want = (b.sizeX > 0 && b.sizeY > 0) ? double(b.sizeX) * b.sizeY : 1.0;
            if (kind(b) == Kind::Frame) prop("length 0 default (frames)", span(b) == want, b, d);
            else prop("length 0 rotate/scale unchanged (D1 off)", span(b) == 0.0, b, d);
            prop("D1: length 0 default, every kind", span(b, open) == want, b, d);
        } else {
            prop("nonzero length unchanged by LEN0", span(b, on) == span(b, oldRules) && span(b, open) == span(b, oldRules), b, d);
        }

        // Shipped default: ROTATE / SCALE math is exactly the pre-item-67 math (D1 and D2 off).
        if (kind(b) != Kind::Frame)
            prop("rotate/scale shipped == pre-item-67", same(v, evaluate(b, d, oldRules)), b, d);

        // [TEXANIM-STEP] (OPEN D2) SMOOTH blocks and frame flipbooks do not depend on the stepped switch.
        const Value vo = evaluate(b, d, open);
        prop("total and in range (open)", std::isfinite(vo.scalar) && (vo.kind != Kind::Rotate || (vo.scalar >= 0 && vo.scalar < 6.283185307179587)), b, d);
        if ((b.mode & SMOOTH) || kind(b) == Kind::Frame)
            prop("stepped switch only touches non-smooth rotate/scale", same(vo, evaluate(b, d, Opts{true, true, false})), b, d);
        // D2: non-smooth SCALE moves in whole repeats: value - start is an integer.
        if (kind(b) == Kind::Scale && !(b.mode & SMOOTH)) {
            const double k = vo.scalar - double(b.start);
            prop("D2: stepped scale whole repeats", std::fabs(k - std::round(k)) < 1e-9, b, d);
        }
        // D2: non-smooth ROTATE / SCALE over one LOOP cycle shows at most ceil(L)+1 distinct values.
        if (kind(b) != Kind::Frame && !(b.mode & SMOOTH) && (b.mode & LOOP) && !(b.mode & PING_PONG) && b.rate != 0) {
            const double L = span(b, open);
            if (L > 0 && L < 100) {
                std::set<double> seen;
                for (int s = 0; s < 64; ++s) seen.insert(evaluate(b, std::copysign(L * s / 64.0, double(b.rate)), open).scalar);
                prop("D2: stepped few distinct values per cycle", seen.size() <= size_t(std::ceil(L)) + 1, b, d);
            }
        }

        // Negative rate works like REVERSE; both cancel (public text).
        if (b.rate != 0 && !unbounded(b)) {
            Block r = b; r.mode ^= REVERSE;
            prop("negative rate == REVERSE", same(evaluate(b, -std::fabs(d)), evaluate(r, std::fabs(d))), b, d);
        }

        // Identical bytes are a resend, never a restart.
        uint8_t bytes[16]; bytes[0] = b.mode; bytes[1] = uint8_t(b.face); bytes[2] = b.sizeX; bytes[3] = b.sizeY;
        std::memcpy(bytes + 4, &b.start, 4); std::memcpy(bytes + 8, &b.length, 4); std::memcpy(bytes + 12, &b.rate, 4);
        Block back; prop("decode round trip", decode(bytes, 16, back) && back.mode == b.mode && back.start == b.start, b, d);
        prop("same bytes resend", reapply(bytes, b, bytes, b) == Reapply::Resend, b, d);

        // ALL_SIDES covers every face; a face number covers that face only.
        const uint32_t f = uint32_t(pick(9));
        prop("face addressing", includesFace(b, f) == (b.face == -1 || (b.face >= 0 && uint32_t(b.face) == f)), b, d);

        // Frame UV: sizes both nonzero override repeats with 1/n; a 0 size keeps the prim's repeats; offsets always the animation's.
        if (kind(b) == Kind::Frame) {
            UV o; o.scale[0] = 3; o.scale[1] = 5; o.offset[0] = 0.4f; o.rotation = 0.3f;
            const UV u = apply(b, v, o, false);
            const bool sizes = b.sizeX != 0 && b.sizeY != 0;
            bool ok = sizes ? (u.scale[0] == float(1.0 / gridX(b)) && u.scale[1] == float(1.0 / gridY(b)))
                            : (u.scale[0] == 3 && u.scale[1] == 5);
            ok = ok && u.rotation == 0.3f && u.offset[0] == float((v.col + 0.5) / gridX(b) - 0.5);
            prop("frame uv rules", ok, b, d);
        }
        // The old rules are still reachable through the opt-outs (sanity of the switch plumbing).
        if (b.length != 0 && ((b.mode & SMOOTH) || kind(b) == Kind::Frame))
            prop("opt-outs reproduce old math off the changed cases", same(v, evaluate(b, d, oldRules)), b, d);
    }
    std::printf("[TEXANIM-PROPS] iters=%d checks=%d fails=%d %s\n", iters, checks, fails, fails ? "FAIL" : "PASS");
    return fails ? 1 : 0;
}
