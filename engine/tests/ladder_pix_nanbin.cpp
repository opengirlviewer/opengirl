/* ladder_pix_nanbin.cpp -- [NANBIN lane-HPFEED 2026-12-07] the pixel screen's COMPARE pass (shaders/ladder_pix_cmp.comp) bins a
 * NaN slide inside its own slot. Before: bin = int(min(kHist, NaN)) -- SPIR-V FMin and float -> int of a NaN are undefined, so the
 * hist write index was unbounded (no robustBufferAccess). After: NaN -> bin kHist (the CPU walk's histBin gives kHist for a NaN),
 * then clamp(bin, 0, kHist).
 * One standalone service (ladder_gpu::create_standalone, device index as ladder-gpu-selftest). Synthetic grid: a 1 m double-sided
 * patch (16 x 16 quads), HIGH with a valid uv (u = y, v = z: the det guard passes), three levels on the SAME positions:
 *   L0 finite  uv + (0.01, 0): a finite slide, far below the top bin (a tile is <= 3840 px, so slide <= 38 px < kHist x 0.025)
 *   L1 NaN     uv = quiet NaN at every vertex: every slide sample's sl is NaN
 *   L2 same    HIGH's own triangles
 * Raw readback (ladder_pixgpu::test_raw_counts), every slot (slot = band x 3 + level):
 *   CONSERVE  sum of the slot's hist words 0 .. kHist == its slide counter cnt[11] (every slide sample landed in ITS slot, once)
 *   CANARY    the slot's last word (kHist + 1) == 0 (the shader never writes it)
 *   NANTOP    L1: hist[kHist] == cnt[11] (every NaN sample in the top bin, CPU parity)
 *   LEAK      L0 / L2: hist[kHist] == 0 (nothing NaN-binned outside L1)
 *   REACH     L1 slide samples > 0 over the bands (else VOID: the fixture never reached the slide path)
 * + P99: L1's row slideP99 == kHist x 0.025 (the product readout: NaN = the worst slide, never a pass).
 * NEGs (each must FIRE): N1 one L1 count moved top bin -> bin 0 => NANTOP; N2 one L1 top count moved to the next slot => CONSERVE +
 * LEAK; N3 a slot's last word set => CANARY (all three on a copy of the real readback); N4 the GPU run again with L1's uv FINITE
 * (+0.02) => NANTOP fires and nothing else does (the NaN input is what fills the top bin).
 * Bound: what this cannot show is a write PAST the hist buffer: the clamp bounds the index to slot x kHistSlot + kHist by
 * construction, and CONSERVE + CANARY show every write of this job inside its own slot.
 * usage: ladder-pix-nanbin [devIndex]; exit 0 = PASS (every check ok, every NEG fired), 1 = FAIL, 2 = no device, 3 = VOID. */
#include "ladder_gpu.h"
#include "ladder_pixgpu.h"
#include "ladder_hyb.h"

#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <limits>
#include <memory>
#include <string>
#include <vector>

/* [link fix, BoxName e787ef46 build.log:463-467] sl-engine-lib's Renderer_Shutdown (renderer_api.cpp:184/190) calls
 * lod_cheapmed_emit_final, which only draw_builder.cpp defines (sl-engine-dll, not the lib) and tests/bridge_stubs.cpp does not
 * stub. This test never calls Renderer_Shutdown, so the no-op is exact. Same stub as tests/ladder_gpu_selftest.cpp:56 and
 * tests/ladder_start_unlocked_selftest.cpp:50; if bridge_stubs.cpp gains it, delete this one in the same commit. */
extern "C" void lod_cheapmed_emit_final() {}

namespace lg = ladder_gpu;
namespace lp = ladder_pixgpu;

namespace {
int g_fail = 0;
void check(bool ok, const char* what) {
    std::printf("[NANBIN] %s: %s\n", ok ? "ok  " : "FAIL", what);
    if (!ok) ++g_fail;
}

constexpr int kLevels = 3, kFinite = 0, kNan = 1, kSame = 2;
enum { C_SHAPE = 1, C_CONSERVE = 2, C_CANARY = 4, C_NANTOP = 8, C_LEAK = 16, C_REACH = 32 };

struct Syn {
    std::vector<float> pos, nrm, uv;
    std::vector<int32_t> tri[1 + kLevels];   /* [0] = HIGH, [1 + l] = level l */
    /* one (n + 1)^2 vertex sheet in the x = 0 plane; uv = (y, z) + (du, 0), or NaN */
    std::vector<int32_t> sheet(int n, float du, bool nan) {
        const float q = std::numeric_limits<float>::quiet_NaN();
        std::vector<int32_t> id((size_t)(n + 1) * (n + 1));
        for (int j = 0; j <= n; ++j)
            for (int i = 0; i <= n; ++i) {
                const float y = (float)i / n, z = (float)j / n;
                pos.insert(pos.end(), { 0.f, y, z }); nrm.insert(nrm.end(), { 1.f, 0.f, 0.f });
                if (nan) uv.insert(uv.end(), { q, q }); else uv.insert(uv.end(), { y + du, z });
                id[(size_t)j * (n + 1) + i] = (int32_t)(pos.size() / 3 - 1);
            }
        return id;
    }
    static void quads(int n, const std::vector<int32_t>& id, std::vector<int32_t>& out) {
        for (int j = 0; j < n; ++j)
            for (int i = 0; i < n; ++i) {
                const int32_t a = id[(size_t)j * (n + 1) + i], b = a + 1, c = a + (n + 1), d = c + 1;
                out.insert(out.end(), { a, b, d, a, d, c, a, d, b, a, c, d });   /* both sides: a front face in every view */
            }
    }
    explicit Syn(bool nanLevel) {
        const int n = 16;
        const std::vector<int32_t> h = sheet(n, 0.f, false), f = sheet(n, 0.01f, false);
        const std::vector<int32_t> x = nanLevel ? sheet(n, 0.f, true) : sheet(n, 0.02f, false);
        quads(n, h, tri[0]);
        quads(n, f, tri[1 + kFinite]);
        quads(n, x, tri[1 + kNan]);
        quads(n, h, tri[1 + kSame]);
    }
    void grid(ladder_hyb::Grid& g) const {
        g = ladder_hyb::Grid{};
        g.key = 0x4E414E42ull; g.mx = 1.0;
        g.pos = pos.data(); g.nrm = nrm.data(); g.uv = uv.data(); g.nVerts = (uint32_t)(pos.size() / 3);
        g.srcTri = tri[0].data(); g.nSrcTri = (uint32_t)(tri[0].size() / 3);
        g.nLevels = kLevels;
        for (int l = 0; l < kLevels; ++l) { g.lvTri[l] = tri[1 + l].data(); g.lvNTri[l] = (uint32_t)(tri[1 + l].size() / 3); }
    }
};

struct Run { bool ok = false; ladder_hyb::MeshRows rows; lp::RawCounts raw; };
Run run(lg::Service* s, const Syn& syn, const double px[ladder_hyb::kBands]) {
    Run r;
    ladder_hyb::Grid g; syn.grid(g);
    std::shared_ptr<lp::Screen> S = lp::start(s, g, px);
    if (!S) { std::printf("[NANBIN] start() returned null (routed / no service)\n"); return r; }
    std::string why;
    if (!lp::finish(*S, r.rows, &why)) { std::printf("[NANBIN] finish failed: %s\n", why.c_str()); return r; }
    r.ok = lp::test_raw_counts(*S, &r.raw);
    if (!r.ok) std::printf("[NANBIN] no raw readback\n");
    return r;
}

/* the checker: a bit per failed class (0 = all ok); print = one line per band for L1 */
int checkRaw(const lp::RawCounts& R, bool print) {
    const int nS = ladder_hyb::kBands * kLevels;
    if (R.slots != nS || R.nLevels != kLevels || R.cntPerSlot < 12 || R.histPerSlot != R.histTop + 2 ||
        R.cnt.size() != (size_t)nS * R.cntPerSlot || R.hist.size() != (size_t)nS * R.histPerSlot) return C_SHAPE;
    int bad = 0;
    uint64_t nanSlides = 0;
    for (int s = 0; s < nS; ++s) {
        const uint32_t* h = &R.hist[(size_t)s * R.histPerSlot];
        const uint64_t slide = R.cnt[(size_t)s * R.cntPerSlot + 11];
        uint64_t sum = 0;
        for (int i = 0; i <= R.histTop; ++i) sum += h[i];
        if (sum != slide) bad |= C_CONSERVE;
        if (h[R.histTop + 1] != 0) bad |= C_CANARY;
        const int l = s % kLevels;
        if (l == kNan) {
            nanSlides += slide;
            if (h[R.histTop] != slide) bad |= C_NANTOP;
            if (print)
                std::printf("[NANBIN]   band %d L1: covH=%u slide=%llu top=%u bin0=%u sum=%llu last=%u\n", s / kLevels,
                            R.cnt[(size_t)s * R.cntPerSlot], (unsigned long long)slide, h[R.histTop], h[0],
                            (unsigned long long)sum, h[R.histTop + 1]);
        } else if (h[R.histTop] != 0) bad |= C_LEAK;
    }
    if (nanSlides == 0) bad |= C_REACH;
    return bad;
}
const char* names(int b, char* buf) {
    buf[0] = 0;
    const char* n[] = { "SHAPE", "CONSERVE", "CANARY", "NANTOP", "LEAK", "REACH" };
    for (int k = 0; k < 6; ++k)
        if (b & (1 << k)) { std::strcat(buf, n[k]); std::strcat(buf, " "); }
    if (!buf[0]) std::strcpy(buf, "none");
    return buf;
}
int firstNanSlot(const lp::RawCounts& R) {
    for (int b = 0; b < ladder_hyb::kBands; ++b) {
        const int s = b * kLevels + kNan;
        if (R.hist[(size_t)s * R.histPerSlot + R.histTop] > 0) return s;
    }
    return -1;
}
}  // namespace

int main(int argc, char** argv) {
    const int devIndex = argc > 1 ? std::atoi(argv[1]) : -1;
    std::string why;
    lg::Service* s = lg::create_standalone(nullptr, devIndex, &why);
    if (!s) { std::printf("[NANBIN] FAIL create_standalone: %s\n", why.c_str()); return 2; }
    std::printf("[NANBIN] device: %s\n", lg::device_name(s));
    double px[ladder_hyb::kBands];
    lp::px_mesh_qd(1.0, px);
    char nb[96];

    /* POS: the NaN level */
    const Syn synN(true);
    const Run a = run(s, synN, px);
    if (!a.ok) { lg::destroy(s); std::printf("[NANBIN] VOID: the NaN run gave no readback\n"); return 3; }
    std::printf("[NANBIN] raw: slots=%d cntPerSlot=%d histPerSlot=%d histTop=%d\n", a.raw.slots, a.raw.cntPerSlot,
                a.raw.histPerSlot, a.raw.histTop);
    const int ba = checkRaw(a.raw, true);
    std::printf("[NANBIN] POS failed classes: %s\n", names(ba, nb));
    if (ba & (C_SHAPE | C_REACH)) { lg::destroy(s); std::printf("[NANBIN] VOID: %s\n", names(ba, nb)); return 3; }
    check(!(ba & C_CONSERVE), "CONSERVE every slot's hist sum == its slide counter (each write in its own slot)");
    check(!(ba & C_CANARY), "CANARY every slot's last word (kHist + 1) untouched");
    check(!(ba & C_NANTOP), "NANTOP every NaN slide sample in the top bin (CPU histBin parity)");
    check(!(ba & C_LEAK), "LEAK no top-bin count outside the NaN level");
    {
        bool p99 = true; int nB = 0;
        for (int b = 0; b < ladder_hyb::kBands; ++b) {
            const ladder_hyb::Row& r = a.rows.row[b][kNan];
            if (r.atlasRef || a.raw.cnt[(size_t)(b * kLevels + kNan) * a.raw.cntPerSlot + 11] == 0) continue;
            ++nB;
            if (r.g.slideP99 != a.raw.histTop * 0.025) p99 = false;
            std::printf("[NANBIN]   band %d L1 slideP99=%.3f (L0 %.3f, L2 %.3f)\n", b, r.g.slideP99, a.rows.row[b][kFinite].g.slideP99,
                        a.rows.row[b][kSame].g.slideP99);
        }
        check(nB > 0 && p99, "P99 the NaN level's slideP99 == kHist x 0.025 on every band it reached (the worst slide)");
    }

    /* NEGs on copies of the real readback */
    const int s0 = firstNanSlot(a.raw);
    check(s0 >= 0, "a NaN slot with a top-bin count exists (NEG input)");
    if (s0 >= 0) {
        const size_t top = (size_t)s0 * a.raw.histPerSlot + a.raw.histTop;
        lp::RawCounts n1 = a.raw; n1.hist[top] -= 1; n1.hist[(size_t)s0 * a.raw.histPerSlot] += 1;
        const int b1 = checkRaw(n1, false);
        std::printf("[NANBIN] N1 (top -> bin 0) failed classes: %s\n", names(b1, nb));
        check((b1 & C_NANTOP) != 0, "N1 FIRED: NANTOP");
        lp::RawCounts n2 = a.raw; n2.hist[top] -= 1; n2.hist[top + (size_t)a.raw.histPerSlot] += 1;   /* slot s0 + 1 = L2, same band */
        const int b2 = checkRaw(n2, false);
        std::printf("[NANBIN] N2 (top -> next slot) failed classes: %s\n", names(b2, nb));
        check((b2 & C_CONSERVE) && (b2 & C_LEAK), "N2 FIRED: CONSERVE + LEAK");
        lp::RawCounts n3 = a.raw; n3.hist[top + 1] = 1;
        const int b3 = checkRaw(n3, false);
        std::printf("[NANBIN] N3 (last word set) failed classes: %s\n", names(b3, nb));
        check((b3 & C_CANARY) != 0, "N3 FIRED: CANARY");
    }

    /* N4: the GPU run with L1 finite */
    const Syn synF(false);
    const Run f = run(s, synF, px);
    if (!f.ok) check(false, "N4 run gave a readback");
    else {
        const int b4 = checkRaw(f.raw, false);
        std::printf("[NANBIN] N4 (L1 finite) failed classes: %s\n", names(b4, nb));
        check(b4 == C_NANTOP, "N4 FIRED: NANTOP alone (a finite L1 fills no top bin; every other class ok)");
    }

    lg::destroy(s);
    std::printf("[NANBIN] %s fails=%d\n", g_fail ? "FAIL" : "PASS", g_fail);
    std::fflush(stdout);
    return g_fail ? 1 : 0;
}
