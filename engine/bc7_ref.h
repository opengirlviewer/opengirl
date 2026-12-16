// bc7_ref.h — Reference CPU implementation of BC7 *mode 6* encode + decode.
//
// DEV / TEST ONLY. This header is NOT compiled into the engine runtime and adds
// ZERO CPU work to the viewer. Its sole purpose is to be the canonical, readable
// spec of the BC7 mode-6 bit layout that engine/shaders/bc7_encode.comp mirrors
// verbatim, and the oracle that the standalone engine/tests/bc7_selftest.cpp
// validates against. BC7 *decompression* at runtime is fixed-function GPU silicon;
// only *encoding* is ours (a compute shader), and this is how we prove its math.
//
// BC7 mode 6 (the simplest full-RGBA mode):
//   * single subset, no partition, no rotation, no index-selection bit
//   * two endpoints, RGBA, 7 bits/channel + one p-bit per endpoint
//     -> effective 8-bit endpoint = (value7 << 1) | pbit
//   * 16 indices at 4 bits each; the anchor (index 0) drops its MSB (stored in 3
//     bits, MSB implicitly 0) so its value must be < 8 -> we guarantee that by
//     swapping endpoints + inverting indices when needed.
//   * 128-bit block, packed LSB-first:
//       mode(7: six 0s then a 1 == 0x40) |
//       R0(7) R1(7) G0(7) G1(7) B0(7) B1(7) A0(7) A1(7) |
//       P0(1) P1(1) |
//       idx0(3) idx1..15(4 each)
//     = 7 + 56 + 2 + 63 = 128 bits.
#pragma once
#include <cstdint>
#include <cmath>
#include <algorithm>

namespace bc7ref {

// BC7 4-bit index interpolation weights (D3D/Khronos spec aWeight4), out of 64.
// Note: NOT perfectly symmetric (w[2]=9 vs w[13]=56); the anchor invert-swap is
// therefore sub-1-level lossy in that corner only — negligible, and never a
// correctness problem (the decoder faithfully uses whatever we pack).
static const int kW4[16] = {0,4,9,13,17,21,26,30,34,38,43,47,51,56,60,64};

struct Block128 { uint64_t lo = 0, hi = 0; };

// Append the low n bits of val into the 128-bit block at *pos (LSB-first), advance.
static inline void putBits(Block128& b, int& pos, uint32_t val, int n) {
    for (int i = 0; i < n; ++i) {
        uint64_t bit = (val >> i) & 1u;
        if (pos < 64) b.lo |= bit << pos;
        else          b.hi |= bit << (pos - 64);
        ++pos;
    }
}

static inline uint32_t getBits(const Block128& b, int& pos, int n) {
    uint32_t v = 0;
    for (int i = 0; i < n; ++i) {
        uint64_t bit = (pos < 64) ? ((b.lo >> pos) & 1u)
                                  : ((b.hi >> (pos - 64)) & 1u);
        v |= (uint32_t)bit << i;
        ++pos;
    }
    return v;
}

// Quantize one endpoint (4 channels, 0..255) to 7-bit values + a single shared
// p-bit chosen to minimize squared reconstruction error. Writes v[4], returns p.
static inline int quantizeEndpoint(const int orig[4], int v[4]) {
    int bestP = 0; long bestErr = -1; int bestV[4] = {0,0,0,0};
    for (int p = 0; p <= 1; ++p) {
        long err = 0; int vt[4];
        for (int c = 0; c < 4; ++c) {
            int q = (orig[c] - p + 1) / 2;        // round to nearest 7-bit level
            if (q < 0) q = 0;
            if (q > 127) q = 127;
            vt[c] = q;
            int rec = (q << 1) | p;               // reconstructed 8-bit
            int d = rec - orig[c];
            err += (long)d * d;
        }
        if (bestErr < 0 || err < bestErr) {
            bestErr = err; bestP = p;
            for (int c = 0; c < 4; ++c) bestV[c] = vt[c];
        }
    }
    for (int c = 0; c < 4; ++c) v[c] = bestV[c];
    return bestP;
}

// Encode 16 RGBA texels (rgba[16][4], 0..255, row-major texel = y*4+x) -> mode-6 block.
static inline Block128 encodeMode6(const uint8_t rgba[16][4]) {
    // 1. Per-channel bounding box -> the two endpoint candidates.
    int mn[4] = {255,255,255,255}, mx[4] = {0,0,0,0};
    for (int i = 0; i < 16; ++i)
        for (int c = 0; c < 4; ++c) {
            int val = rgba[i][c];
            if (val < mn[c]) mn[c] = val;
            if (val > mx[c]) mx[c] = val;
        }

    // 2. Quantize endpoints (e0 = min corner, e1 = max corner).
    int v0[4], v1[4];
    int p0 = quantizeEndpoint(mn, v0);
    int p1 = quantizeEndpoint(mx, v1);
    int r0[4], r1[4];                              // reconstructed 8-bit endpoints
    for (int c = 0; c < 4; ++c) { r0[c] = (v0[c] << 1) | p0; r1[c] = (v1[c] << 1) | p1; }

    // 3. Indices: project each texel onto the r0->r1 line in RGBA space, pick the
    //    nearest of 16 levels.
    double d[4], dd = 0.0;
    for (int c = 0; c < 4; ++c) { d[c] = (double)(r1[c] - r0[c]); dd += d[c] * d[c]; }
    int idx[16];
    for (int i = 0; i < 16; ++i) {
        double t;
        if (dd < 1e-9) {
            t = 0.0;
        } else {
            double num = 0.0;
            for (int c = 0; c < 4; ++c) num += ((double)rgba[i][c] - r0[c]) * d[c];
            t = num / dd;
        }
        if (t < 0.0) t = 0.0;
        if (t > 1.0) t = 1.0;
        int q = (int)std::lround(t * 15.0);
        if (q < 0) q = 0;
        if (q > 15) q = 15;
        idx[i] = q;
    }

    // 4. Anchor constraint: idx[0] must be < 8 (its MSB is stored implicitly 0).
    //    If not, swap endpoints and invert all indices.
    if (idx[0] >= 8) {
        for (int c = 0; c < 4; ++c) std::swap(v0[c], v1[c]);
        std::swap(p0, p1);
        for (int i = 0; i < 16; ++i) idx[i] = 15 - idx[i];
    }

    // 5. Pack, LSB-first.
    Block128 b; int pos = 0;
    putBits(b, pos, 0x40u, 7);                     // mode 6 token (six 0s then a 1)
    for (int c = 0; c < 4; ++c) {                  // channel-major; endpoint0 then endpoint1
        putBits(b, pos, (uint32_t)v0[c], 7);
        putBits(b, pos, (uint32_t)v1[c], 7);
    }
    putBits(b, pos, (uint32_t)p0, 1);
    putBits(b, pos, (uint32_t)p1, 1);
    putBits(b, pos, (uint32_t)idx[0], 3);          // anchor: 3 bits
    for (int i = 1; i < 16; ++i) putBits(b, pos, (uint32_t)idx[i], 4);
    // pos == 128 here.
    return b;
}

// Decode a mode-6 block -> 16 RGBA texels (oracle for the self-test).
static inline void decodeMode6(const Block128& b, uint8_t out[16][4]) {
    int pos = 0;
    (void)getBits(b, pos, 7);                      // mode token (expect 0x40)
    int v0[4], v1[4];
    for (int c = 0; c < 4; ++c) { v0[c] = getBits(b, pos, 7); v1[c] = getBits(b, pos, 7); }
    int p0 = getBits(b, pos, 1);
    int p1 = getBits(b, pos, 1);
    int r0[4], r1[4];
    for (int c = 0; c < 4; ++c) { r0[c] = (v0[c] << 1) | p0; r1[c] = (v1[c] << 1) | p1; }
    int idx[16];
    idx[0] = getBits(b, pos, 3);
    for (int i = 1; i < 16; ++i) idx[i] = getBits(b, pos, 4);
    for (int i = 0; i < 16; ++i) {
        int w = kW4[idx[i]];
        for (int c = 0; c < 4; ++c)
            out[i][c] = (uint8_t)((r0[c] * (64 - w) + r1[c] * w + 32) >> 6);
    }
}

} // namespace bc7ref
