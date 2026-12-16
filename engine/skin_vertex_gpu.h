// engine/skin_vertex_gpu.h -- THE GPU skinned-vertex format (VQUANT lane, 2026-09-22).
//
// ONE record on the CPU, ONE record on the GPU, ONE function between them.
//
//   * SkinnedPBRVertex (renderer_types.h, 84 B, all fp32 + u32 joints) stays the DECODED
//     record: mesh decode, the create blob, the Haskell Storable instance, the occlusion
//     worker, the decimator ladder and every CPU reader keep working on it unchanged.
//   * SkinnedVertexGpu (below) is what lives in the vertex atlas and what the four skinned
//     vertex shaders (gbuffer, gbuffer_xmat, forward, shadow) read, through
//     shaders/skin_vertex_input.glsl.
//   * packSkinnedVerticesForGpu() converts one to the other. It runs ONCE per upload, inside
//     ResourceManager::createSkinnedBuffer, writing straight into the upload destination in
//     place of the memcpy that used to be there: per-frame cost 0 by construction, and no
//     extra pass or temporary on the upload path. Anyone who uploads rigged vertices (the
//     decimator ladder included) calls Renderer_CreateSkinnedBuffer with decoded records.
//
// Every rigged VB must be created through Renderer_CreateSkinnedBuffer (or, from Haskell,
// renderer_create_buffer with type RENDERER_BUFFER_SKINNED_VERTEX = 2, which routes there).
// A rigged VB created with the plain Vertex type holds 84 B records and would be read at
// the wrong stride -- that is the one way to break this format.
//
// Format history (bump kSkinGpuFormat on every change; skin_vertex_input.glsl, the
// vertex-input description in skin_vertex_gpu_input.h and the CMake -DOPENGIRL_SKIN_VQ value
// change in the same commit):
//   0  legacy = SkinnedPBRVertex verbatim, 84 B. Still selectable: OPENGIRL_SKIN_VQ=0
//             (opt-OUT), and forced while the older OPENGIRL_SKIN_POS16=1 opt-in is set.
//   1  Q1     = joints u32x4 -> u8x4. Bit-exact. 72 B.                      (885a6d8a)
//   2  Q2     = + normal and tangent as octahedral snorm16x2, weights as unorm16 renormalised
//             to sum exactly 65535 (three stored, the fourth derived), handedness + flags in
//             the fourth weight slot. 44 B.
//   3  Q3     = + position as 3 x 19-bit signed integers at a per-vertex power-of-two scale
//             (pos = q * 2^(k-18), k the smallest integer with max|p| < 2^k, stored in 7 bits).
//             Identical positions give identical codes (seams stay watertight across meshes);
//             the shader dequantises exactly. No per-draw data, no fallback stride. 40 B.
//
// Layout v3 (byte offset, field, vertex location, VkFormat):
//    0  uint32   posQ[2]        loc 0  R32G32_UINT   lo bits [0,19) x, [19,32) y low 13;
//                                                    hi bits [0,6) y high 6, [6,25) z, [25,32) k+64
//    8  int16    normalOct[2]   loc 1  R16G16_SNORM
//   12  int16    tangentOct[2]  loc 3  R16G16_SNORM
//   16  float    texCoord[2]    loc 2  R32G32_SFLOAT
//   24  uint8    color[4]       loc 4  R8G8B8A8_UNORM
//   28  uint8    joints[4]      loc 5  R8G8B8A8_UINT
//   32  uint16   weights[3]     loc 6  R16G16B16A16_UINT  (.xyz weights, .w = flags)
//   38  uint16   flags
//   40
// Flags: 1 = tangent handedness negative (legacy tangent.w < 0), 2 = normal was zero or
// non-finite (decodes to 0, as the legacy shader saw it), 4 = tangent zero or non-finite
// (same), 8 = weights degenerate (sum <= 0 / negative / non-finite; packed as 1,0,0,0),
// 16 = position non-finite (packed at the origin).
//
// Bounds (measured by tests/skin_vertex_gpu_test.cpp): normal and tangent direction
// <= 0.0037 deg; each weight within 1 LSB (1.5e-5) of w_i / sum(w); position per axis within
// 2^(k-19) (<= 1.9 um for |p| < 1 m, <= 31 um for |p| < 16 m); uv, color and joints exact.
// The shader normalises the skinned normal and tangent, so the source vector's length never
// mattered and is not stored.
//
// PIN class: FREE (POD in, POD out, any lane). The enable switch is read once per process.
#pragma once

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "renderer_types.h"
#include <algorithm>
#include <atomic>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <cstring>

inline constexpr uint32_t kSkinGpuFormat = 3u;

struct SkinnedVertexGpu {
    uint32_t posQ[2];
    int16_t  normalOct[2];
    int16_t  tangentOct[2];
    float    texCoord[2];
    uint8_t  color[4];
    uint8_t  joints[4];
    uint16_t weights[3];
    uint16_t flags;
};
static_assert(sizeof(SkinnedVertexGpu) == 40, "SkinnedVertexGpu v3 is 40 bytes");
static_assert(offsetof(SkinnedVertexGpu, normalOct)  == 8);
static_assert(offsetof(SkinnedVertexGpu, tangentOct) == 12);
static_assert(offsetof(SkinnedVertexGpu, texCoord)   == 16);
static_assert(offsetof(SkinnedVertexGpu, color)      == 24);
static_assert(offsetof(SkinnedVertexGpu, joints)     == 28);
static_assert(offsetof(SkinnedVertexGpu, weights)    == 32);
static_assert(offsetof(SkinnedVertexGpu, flags)      == 38);
static_assert(offsetof(SkinnedPBRVertex, color) == 48 && offsetof(SkinnedPBRVertex, jointIndices) == 52 &&
              offsetof(SkinnedPBRVertex, jointWeights) == 68 && sizeof(SkinnedPBRVertex) == 84,
              "decoded SkinnedPBRVertex ABI drift");

enum SkinGpuFlags : uint16_t {
    SKIN_GPU_TANGENT_NEG      = 1u,
    SKIN_GPU_NORMAL_ZERO      = 2u,
    SKIN_GPU_TANGENT_ZERO     = 4u,
    SKIN_GPU_WEIGHTS_DEGEN    = 8u,
    SKIN_GPU_POS_NONFINITE    = 16u,
};

// Default ON. OPENGIRL_SKIN_VQ=0 is the opt-out (the legacy 84 B record, byte-identical to
// the pre-VQUANT engine). The position16 opt-in (OPENGIRL_SKIN_POS16=1) predates this lane
// and has its own 80 B record built from the legacy one, so it forces the legacy format.
inline bool skinVertexQuantEnabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_SKIN_VQ");
        if (e && e[0] == '0') return false;
        const char* p = og_getenv("OPENGIRL_SKIN_POS16");
        if (p && p[0] == '1') return false;
        return true;
    }();
    return on;
}

// Bytes per skinned vertex in GPU memory for this process.
inline uint32_t skinnedGpuStride() {
    return skinVertexQuantEnabled() ? static_cast<uint32_t>(sizeof(SkinnedVertexGpu))
                                    : static_cast<uint32_t>(sizeof(SkinnedPBRVertex));
}

// Process-wide pack witnesses, printed in the [SKIN-VQ] line. jointOverflow: an index > 255
// (the skeleton has 159 joints; every producer emits u8), packed as 0. The others count
// records whose legacy value the format represents by a flag rather than by value.
struct SkinPackCounters {
    std::atomic<uint64_t> jointOverflow{0}, normalZero{0}, tangentZero{0}, weightsDegenerate{0},
                          tangentWNonUnit{0}, posNonFinite{0};
};
inline SkinPackCounters& skinPackCounters() { static SkinPackCounters c; return c; }
inline std::atomic<uint64_t>& skinPackJointOverflow() { return skinPackCounters().jointOverflow; }

namespace skinvq {
// Round half away from zero with one truncating convert (no libm call on the upload path).
inline int32_t roundHalfAway(float x) { return static_cast<int32_t>(x + (x < 0.0f ? -0.5f : 0.5f)); }
// Octahedral unit-vector code, snorm16 x2. Encode projects onto the L1 octahedron and folds
// the lower hemisphere; the shader's skinOctDecode is the exact inverse (0 counts as
// positive on both sides). Returns false for a zero or non-finite vector.
inline bool octEncode(float x, float y, float z, int16_t out[2]) {
    out[0] = out[1] = 0;
    if (!std::isfinite(x) || !std::isfinite(y) || !std::isfinite(z)) return false;
    const float l1 = std::fabs(x) + std::fabs(y) + std::fabs(z);
    if (!(l1 > 0.0f)) return false;
    const float r = 1.0f / l1;
    float u = x * r, v = y * r;
    if (z < 0.0f) {
        const float fu = (1.0f - std::fabs(v)) * (u >= 0.0f ? 1.0f : -1.0f);
        const float fv = (1.0f - std::fabs(u)) * (v >= 0.0f ? 1.0f : -1.0f);
        u = fu; v = fv;
    }
    out[0] = static_cast<int16_t>(roundHalfAway(std::clamp(u, -1.0f, 1.0f) * 32767.0f));
    out[1] = static_cast<int16_t>(roundHalfAway(std::clamp(v, -1.0f, 1.0f) * 32767.0f));
    return true;
}
// The shader's decode (R16G16_SNORM then the fold), for tests and CPU readers.
inline void octDecode(const int16_t in[2], float out[3]) {
    float x = std::max(float(in[0]) / 32767.0f, -1.0f), y = std::max(float(in[1]) / 32767.0f, -1.0f);
    const float z = 1.0f - std::fabs(x) - std::fabs(y);
    const float t = std::max(-z, 0.0f);
    x += x >= 0.0f ? -t : t;
    y += y >= 0.0f ? -t : t;
    const float l = std::sqrt(x * x + y * y + z * z);
    out[0] = x / l; out[1] = y / l; out[2] = z / l;
}
// unorm16 weights renormalised to sum exactly 65535 (largest remainder: each within 1 LSB
// of w_i / sum; a zero weight stays exactly 0, a non-zero one never becomes 0 while it is
// >= 1/65535 of the sum). Returns false for a degenerate set, packed as (65535,0,0,0).
inline bool weightsEncode(const float w[4], uint16_t q[4]) {
    float s = 0.0f;
    for (int k = 0; k < 4; ++k) {
        if (!std::isfinite(w[k]) || w[k] < 0.0f) { q[0] = 65535; q[1] = q[2] = q[3] = 0; return false; }
        s += w[k];
    }
    if (!(s > 0.0f)) { q[0] = 65535; q[1] = q[2] = q[3] = 0; return false; }
    const float scale = 65535.0f / s;
    uint32_t fl[4]; float rem[4]; uint32_t tot = 0;
    for (int k = 0; k < 4; ++k) {
        const float x = w[k] * scale;
        fl[k] = std::min<uint32_t>(uint32_t(x), 65535u);
        rem[k] = w[k] > 0.0f ? x - float(fl[k]) : -2.0f;
        tot += fl[k];
    }
    for (uint32_t left = tot < 65535u ? 65535u - tot : 0u; left > 0; --left) {
        int best = 0;
        for (int k = 1; k < 4; ++k) if (rem[k] > rem[best]) best = k;
        ++fl[best]; rem[best] -= 1.0f;
    }
    for (int k = 0; k < 4; ++k) q[k] = uint16_t(std::min<uint32_t>(fl[k], 65535u));
    return true;
}
// Position: 3 x 19-bit signed at a per-vertex power-of-two scale (see the layout). k is the
// smallest integer with max|p| < 2^k (frexp), raised by one when the largest component would
// round to 2^18 (|p| within half a step of 2^k), so the error is always <= half a step,
// 2^(k-19), and never a clamp. q = round(p * 2^(18-k)), half away from zero.
// Returns false for a non-finite position (packed at the origin, flagged).
inline bool posEncode(const float p[3], uint32_t out[2]) {
    out[0] = out[1] = 0;
    if (!std::isfinite(p[0]) || !std::isfinite(p[1]) || !std::isfinite(p[2])) { out[1] = uint32_t(0) << 25; return false; }
    const float m = std::max({std::fabs(p[0]), std::fabs(p[1]), std::fabs(p[2])});
    // frexp exponent from the float bits (m normal => m < 2^(biased-126)); subnormal/0 -> k=-64.
    uint32_t mb; std::memcpy(&mb, &m, 4);
    const int biased = int(mb >> 23);
    int k = biased == 0 ? -64 : std::clamp(biased - 126, -64, 63);
    auto pow2 = [](int e) { const uint32_t b = uint32_t(e + 127) << 23; float f; std::memcpy(&f, &b, 4); return f; };
    float scale = pow2(18 - k);                         // 18-k in [-45, 82]: a normal float
    if (m * scale + 0.5f >= 262144.0f && k < 63) { ++k; scale *= 0.5f; }
    uint32_t u[3];
    for (int a = 0; a < 3; ++a) u[a] = uint32_t(std::clamp(roundHalfAway(p[a] * scale), -262143, 262143)) & 0x7FFFFu;
    out[0] = u[0] | (u[1] << 19);
    out[1] = (u[1] >> 13) | (u[2] << 6) | (uint32_t(k + 64) << 25);
    return true;
}
// The shader's exact dequantisation.
inline void posDecode(const uint32_t in[2], float out[3]) {
    auto sx = [](uint32_t v) { return int32_t(v << 13) >> 13; };
    const int32_t x = sx(in[0] & 0x7FFFFu);
    const int32_t y = sx(((in[0] >> 19) | ((in[1] & 0x3Fu) << 13)) & 0x7FFFFu);
    const int32_t z = sx((in[1] >> 6) & 0x7FFFFu);
    const float s = std::ldexp(1.0f, int(in[1] >> 25) - 64 - 18);   // decode side: tests/CPU readers only
    out[0] = float(x) * s; out[1] = float(y) * s; out[2] = float(z) * s;
}
} // namespace skinvq

// THE pack. Writes count * skinnedGpuStride() bytes to dst. dst may be write-combined
// upload memory: it is written strictly front to back and never read. src and dst must not
// overlap. Returns the number of joint indices that did not fit (0 for all real content).
inline uint32_t packSkinnedVerticesForGpu(const SkinnedPBRVertex* src, uint32_t count, void* dst) {
    if (!src || !dst || count == 0) return 0;
    if (!skinVertexQuantEnabled()) {
        std::memcpy(dst, src, static_cast<size_t>(count) * sizeof(SkinnedPBRVertex));
        return 0;
    }
    uint8_t* out = static_cast<uint8_t*>(dst);
    uint32_t overflow = 0, nZero = 0, tZero = 0, wDegen = 0, tW = 0, pBad = 0;
    for (uint32_t i = 0; i < count; ++i) {
        const SkinnedPBRVertex& v = src[i];
        SkinnedVertexGpu g;
        uint16_t flags = 0;
        if (!skinvq::posEncode(v.pos, g.posQ)) { flags |= SKIN_GPU_POS_NONFINITE; ++pBad; }
        if (!skinvq::octEncode(v.normal[0], v.normal[1], v.normal[2], g.normalOct)) { flags |= SKIN_GPU_NORMAL_ZERO; ++nZero; }
        if (!skinvq::octEncode(v.tangent[0], v.tangent[1], v.tangent[2], g.tangentOct)) { flags |= SKIN_GPU_TANGENT_ZERO; ++tZero; }
        if (v.tangent[3] < 0.0f) flags |= SKIN_GPU_TANGENT_NEG;
        if (v.tangent[3] != 1.0f && v.tangent[3] != -1.0f) ++tW;
        std::memcpy(g.texCoord, v.texCoord, sizeof(g.texCoord));
        std::memcpy(g.color, v.color, sizeof(g.color));
        for (int k = 0; k < 4; ++k) {
            const uint32_t j = v.jointIndices[k];
            if (j > 255u) { ++overflow; g.joints[k] = 0; }
            else g.joints[k] = static_cast<uint8_t>(j);
        }
        uint16_t q[4];
        if (!skinvq::weightsEncode(v.jointWeights, q)) { flags |= SKIN_GPU_WEIGHTS_DEGEN; ++wDegen; }
        g.weights[0] = q[0]; g.weights[1] = q[1]; g.weights[2] = q[2];
        g.flags = flags;
        std::memcpy(out + static_cast<size_t>(i) * sizeof(SkinnedVertexGpu), &g, sizeof(g));
    }
    auto& c = skinPackCounters();
    if (overflow) c.jointOverflow.fetch_add(overflow, std::memory_order_relaxed);
    if (nZero) c.normalZero.fetch_add(nZero, std::memory_order_relaxed);
    if (tZero) c.tangentZero.fetch_add(tZero, std::memory_order_relaxed);
    if (wDegen) c.weightsDegenerate.fetch_add(wDegen, std::memory_order_relaxed);
    if (tW) c.tangentWNonUnit.fetch_add(tW, std::memory_order_relaxed);
    if (pBad) c.posNonFinite.fetch_add(pBad, std::memory_order_relaxed);
    return overflow;
}

// ---- VQ pixel probe (DIAGNOSTIC, default OFF under CLAUDE.md's diagnostic exception) --------
// OPENGIRL_SKIN_VQ_PROBE=1: the probe keeps every live skinned VB's decoded 84 B records in
// CPU memory (a TWIN, never atlas bytes), and skin_vq_probe.inl re-renders one frozen frame
// with the production records and pipelines, then with the twins bound to legacy-input
// pipeline clones, and diffs the swapchain images. Same frame, same state, same process: the
// only difference is the vertex format. Forces OPENGIRL_VBMERGE=0 so a bind alone can select a
// twin; it never ships in a play kit.
inline bool skinVqProbeEnabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_SKIN_VQ_PROBE");
        return e && e[0] == '1' && skinVertexQuantEnabled();
    }();
    return on;
}
// Producers that can quantise off the render thread (the create-blob and async LOD decode
// workers) do so only when the quantised record is on and the probe does not need the
// originals for its twins; otherwise they hand decoded records to Renderer_CreateSkinnedBuffer.
inline bool skinPrepackOffThread() { return skinVertexQuantEnabled() && !skinVqProbeEnabled(); }

// Render-thread-only switch the probe flips around its re-renders. 1 = reference (legacy
// pipelines + twins); 2 = NEGCTL (twins bound to the production pipelines).
inline std::atomic<int>& skinVqProbeMode() { static std::atomic<int> m{0}; return m; }

// The shader's decode of one GPU record back to the decoded layout, for oracles, tests and
// any CPU reader that holds GPU records. Lossy by the bounds above; weights come back
// renormalised; a flagged zero vector comes back as zero.
inline void unpackSkinnedVertexGpu(const SkinnedVertexGpu& g, SkinnedPBRVertex& v) {
    skinvq::posDecode(g.posQ, v.pos);
    if (g.flags & SKIN_GPU_NORMAL_ZERO) v.normal[0] = v.normal[1] = v.normal[2] = 0.0f;
    else skinvq::octDecode(g.normalOct, v.normal);
    if (g.flags & SKIN_GPU_TANGENT_ZERO) v.tangent[0] = v.tangent[1] = v.tangent[2] = 0.0f;
    else skinvq::octDecode(g.tangentOct, v.tangent);
    v.tangent[3] = (g.flags & SKIN_GPU_TANGENT_NEG) ? -1.0f : 1.0f;
    std::memcpy(v.texCoord, g.texCoord, sizeof(v.texCoord));
    std::memcpy(v.color, g.color, sizeof(v.color));
    for (int k = 0; k < 4; ++k) v.jointIndices[k] = g.joints[k];
    const uint32_t w3 = 65535u - g.weights[0] - g.weights[1] - g.weights[2];
    v.jointWeights[0] = float(g.weights[0]) * (1.0f / 65535.0f);
    v.jointWeights[1] = float(g.weights[1]) * (1.0f / 65535.0f);
    v.jointWeights[2] = float(g.weights[2]) * (1.0f / 65535.0f);
    v.jointWeights[3] = float(w3) * (1.0f / 65535.0f);
}
