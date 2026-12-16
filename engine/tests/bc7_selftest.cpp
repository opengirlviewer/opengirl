// bc7_selftest.cpp — Standalone, throwaway sanity check for the BC7 mode-6
// encode/decode reference (engine/bc7_ref.h). NOT part of the engine build.
//
// Build + run (from repo root LocalDir):
//   & C:\ghcup\ghc\9.12.2\mingw\bin\clang++.exe -std=c++17 -O2 \
//       engine\tests\bc7_selftest.cpp -o _bc7_selftest.exe
//   .\_bc7_selftest.exe
//
// It encodes a handful of synthetic 4x4 RGBA blocks, decodes them with the same
// reference, and asserts PSNR / max-per-channel-error within tolerance. If this
// passes, the bit-packing + endpoint/index/anchor logic is sound and can be
// ported verbatim to the GLSL compute shader.
#include "../bc7_ref.h"
#include <cstdio>
#include <cstdlib>
#include <cmath>
#include <cstdint>

using namespace bc7ref;

static double psnr(const uint8_t a[16][4], const uint8_t b[16][4]) {
    double mse = 0.0;
    for (int i = 0; i < 16; ++i)
        for (int c = 0; c < 4; ++c) { double d = (double)a[i][c] - b[i][c]; mse += d * d; }
    mse /= (16.0 * 4.0);
    if (mse < 1e-9) return 999.0;
    return 10.0 * std::log10(255.0 * 255.0 / mse);
}

static int maxErr(const uint8_t a[16][4], const uint8_t b[16][4]) {
    int m = 0;
    for (int i = 0; i < 16; ++i)
        for (int c = 0; c < 4; ++c) { int d = std::abs((int)a[i][c] - (int)b[i][c]); if (d > m) m = d; }
    return m;
}

static int g_fail = 0;

static void check(const char* name, const uint8_t in[16][4], double minPsnr, int maxMaxErr) {
    Block128 blk = encodeMode6(in);
    uint8_t out[16][4];
    decodeMode6(blk, out);
    double p = psnr(in, out);
    int me = maxErr(in, out);
    bool ok = (p >= minPsnr) && (me <= maxMaxErr);
    std::printf("  [%-12s] PSNR=%7.2f dB  maxErr=%3d  (need >=%.1f dB, <=%d)  -> %s\n",
                name, p, me, minPsnr, maxMaxErr, ok ? "PASS" : "FAIL");
    if (!ok) ++g_fail;
}

// --- M1b-2: validate the linear-sRGB footprint box-average (mirrors bc7_encode.comp fetchTexel) ---
static double srgb2lin(double c) { return (c <= 0.04045) ? (c / 12.92) : std::pow((c + 0.055) / 1.055, 2.4); }
static double lin2srgb(double c) { return (c <= 0.0031308) ? (c * 12.92) : (1.055 * std::pow(c, 1.0 / 2.4) - 0.055); }
// Box-average n sRGB byte values in LINEAR space; return the re-encoded sRGB byte.
static int boxAvgSrgb(const int* vals, int n) {
    double lin = 0.0;
    for (int i = 0; i < n; ++i) lin += srgb2lin(vals[i] / 255.0);
    return (int)std::lround(lin2srgb(lin / n) * 255.0);
}
static void test_footprint() {
    // sRGB 0 and 255 averaged in LINEAR space -> linear 0.5 -> sRGB ~188. A naive
    // sRGB-space average would give 127, so this discriminates the correct path.
    int two[2] = { 0, 255 };
    int avg = boxAvgSrgb(two, 2);
    bool ok = (avg >= 185 && avg <= 191);
    std::printf("  [%-12s] linear-avg(0,255)=%d   (expect ~188; sRGB-space-bug=127)  -> %s\n",
                "footprint", avg, ok ? "PASS" : "FAIL");
    if (!ok) ++g_fail;
    int same[2] = { 188, 188 };
    int a2 = boxAvgSrgb(same, 2);
    bool ok2 = (a2 >= 186 && a2 <= 190);
    std::printf("  [%-12s] linear-avg(188,188)=%d (expect ~188; idempotent)          -> %s\n",
                "footprint2", a2, ok2 ? "PASS" : "FAIL");
    if (!ok2) ++g_fail;
}

int main() {
    std::printf("=== BC7 mode-6 encode/decode reference self-test ===\n");
    uint8_t blk[16][4];

    // 1. Solid color (should be near-lossless).
    for (int i = 0; i < 16; ++i) { blk[i][0] = 200; blk[i][1] = 100; blk[i][2] = 50; blk[i][3] = 255; }
    check("solid", blk, 46.0, 3);

    // 2. Horizontal red gradient.
    for (int y = 0; y < 4; ++y) for (int x = 0; x < 4; ++x) {
        int i = y * 4 + x; blk[i][0] = (uint8_t)(x * 85); blk[i][1] = 128; blk[i][2] = 0; blk[i][3] = 255;
    }
    check("grad_r", blk, 38.0, 16);

    // 3. Diagonal luminance gradient.
    for (int y = 0; y < 4; ++y) for (int x = 0; x < 4; ++x) {
        int i = y * 4 + x; uint8_t v = (uint8_t)((x + y) * 255 / 6);
        blk[i][0] = v; blk[i][1] = v; blk[i][2] = v; blk[i][3] = 255;
    }
    // Steep full-range gradient: mode-6's fixed 4-bit indices floor max-error at
    // ~half an index step (255/15/2 ~= 8.5), so ~35 dB is the *correct* ceiling
    // here, not an encoder bug. Mode 1 / endpoint refinement (M2) improves it.
    check("grad_lum", blk, 34.0, 12);

    // 4. Alpha gradient (exercises the 4th channel).
    for (int y = 0; y < 4; ++y) for (int x = 0; x < 4; ++x) {
        int i = y * 4 + x; blk[i][0] = 255; blk[i][1] = 0; blk[i][2] = 0; blk[i][3] = (uint8_t)(x * 85);
    }
    check("alpha_grad", blk, 38.0, 16);

    // 5. Two-color checker — endpoints land on the two colors -> near-lossless.
    for (int i = 0; i < 16; ++i) {
        bool on = ((i ^ (i >> 2)) & 1) != 0;
        uint8_t v = on ? 255 : 0;
        blk[i][0] = v; blk[i][1] = v; blk[i][2] = v; blk[i][3] = 255;
    }
    check("checker", blk, 40.0, 8);

    // 6. Anchor-swap trigger: texel 0 is the bright corner -> idx[0] high -> swap path.
    for (int i = 0; i < 16; ++i) { blk[i][0] = 20; blk[i][1] = 20; blk[i][2] = 20; blk[i][3] = 255; }
    blk[0][0] = 240; blk[0][1] = 240; blk[0][2] = 240;
    check("anchor_swap", blk, 34.0, 24);

    test_footprint();

    std::printf("=== Result: %s (%d failure%s) ===\n",
                g_fail == 0 ? "ALL PASS" : "FAILURES", g_fail, g_fail == 1 ? "" : "s");
    return g_fail == 0 ? 0 : 1;
}
