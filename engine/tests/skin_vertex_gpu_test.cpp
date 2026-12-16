// VQUANT selftest: the skinned GPU record (engine/skin_vertex_gpu.h), format 3 (Q3).
// Measures the format's bounds on realistic records and fails if any is exceeded:
//   position within 2^(k-19) per axis (k: max|p| < 2^k), identical inputs -> identical codes;
//   uv, color, joints exact; normal/tangent direction <= 0.004 deg; each weight within
//   1 LSB of w_i / sum(w) and the four summing to exactly 65535; handedness and zero flags.
// Plus a NEGCTL (a 0.01 deg normal error must be caught), the overflow rule, and the pack cost.
#include "skin_vertex_gpu.h"
#include <chrono>
#include <cstdio>
#include <cstring>
#include <random>
#include <vector>

static double angleDeg(const float a[3], const float b[3]) {
    const double dot = double(a[0]) * b[0] + double(a[1]) * b[1] + double(a[2]) * b[2];
    const double cx = double(a[1]) * b[2] - double(a[2]) * b[1], cy = double(a[2]) * b[0] - double(a[0]) * b[2],
                 cz = double(a[0]) * b[1] - double(a[1]) * b[0];
    return std::atan2(std::sqrt(cx * cx + cy * cy + cz * cz), dot) * 57.29577951308232;
}

int main() {
    if (!skinVertexQuantEnabled()) { std::printf("SKIP OPENGIRL_SKIN_VQ=0 in the environment\n"); return 0; }
    if (skinnedGpuStride() != 40u || kSkinGpuFormat != 3u) return 1;

    std::mt19937 rng(20260922);
    std::normal_distribution<float> nd(0.0f, 1.0f);
    std::uniform_real_distribution<float> ud(-2.0f, 2.0f), u01(0.001f, 0.999f);
    const uint32_t n = 200003;
    std::vector<SkinnedPBRVertex> src(n);
    for (uint32_t i = 0; i < n; ++i) {
        SkinnedPBRVertex& v = src[i];
        const float range = (i % 4 == 0) ? 0.25f : (i % 4 == 1 ? 1.0f : (i % 4 == 2 ? 2.0f : 40.0f));
        for (float& p : v.pos) p = ud(rng) * range;
        float nn[3] = {nd(rng), nd(rng), nd(rng)}, tt[3] = {nd(rng), nd(rng), nd(rng)};
        const float ln = std::sqrt(nn[0] * nn[0] + nn[1] * nn[1] + nn[2] * nn[2]);
        const float lt = std::sqrt(tt[0] * tt[0] + tt[1] * tt[1] + tt[2] * tt[2]);
        for (int k = 0; k < 3; ++k) { v.normal[k] = nn[k] / ln; v.tangent[k] = tt[k] / lt; }
        v.tangent[3] = (rng() & 1) ? 1.0f : -1.0f;
        v.texCoord[0] = ud(rng) * 3.0f; v.texCoord[1] = ud(rng) * 3.0f;
        for (auto& c : v.color) c = uint8_t(rng());
        const int cnt = 1 + int(rng() % 4); float s = 0.0f;
        for (int k = 0; k < 4; ++k) { v.jointIndices[k] = k < cnt ? rng() % 159u : 0u; v.jointWeights[k] = k < cnt ? u01(rng) : 0.0f; s += v.jointWeights[k]; }
        for (int k = 0; k < cnt; ++k) v.jointWeights[k] /= s;
    }
    // the decoder's real special cases
    src[0].normal[0] = src[0].normal[1] = src[0].normal[2] = 0.0f;                      // zero normal
    src[1].tangent[0] = src[1].tangent[1] = src[1].tangent[2] = 0.0f;                   // zero tangent (no UVs)
    src[2].normal[0] = 0.0f; src[2].normal[1] = 1.0f; src[2].normal[2] = 0.0f;          // the decode default
    src[3].normal[0] = 0.0f; src[3].normal[1] = 0.0f; src[3].normal[2] = -1.0f;         // octahedron pole
    src[4].jointWeights[0] = 1.0f; src[4].jointWeights[1] = src[4].jointWeights[2] = src[4].jointWeights[3] = 0.0f;

    std::vector<uint8_t> gpu(size_t(n) * skinnedGpuStride(), 0xCD);
    const auto t0 = std::chrono::steady_clock::now();
    if (packSkinnedVerticesForGpu(src.data(), n, gpu.data()) != 0) return 2;
    const double ns = std::chrono::duration<double, std::nano>(std::chrono::steady_clock::now() - t0).count() / n;

    double maxN = 0, maxT = 0, maxW = 0, maxPos1m = 0, maxPosRelToStep = 0;
    for (uint32_t i = 0; i < n; ++i) {
        SkinnedVertexGpu g; std::memcpy(&g, gpu.data() + size_t(i) * sizeof(g), sizeof(g));
        SkinnedPBRVertex d{}; unpackSkinnedVertexGpu(g, d);
        const SkinnedPBRVertex& v = src[i];
        if (std::memcmp(d.texCoord, v.texCoord, 8) || std::memcmp(d.color, v.color, 4)) return 3;
        {   // position: per-axis error within half a step, 2^(k-19)
            const float m = std::max({std::fabs(v.pos[0]), std::fabs(v.pos[1]), std::fabs(v.pos[2])});
            int e = 0; std::frexp(m, &e);
            const int k = int(g.posQ[1] >> 25) - 64;
            if (k != e && k != e + 1) return 16;                 // frexp exponent, or one above at the rim
            const double halfStep = std::ldexp(1.0, k - 19);
            for (int a = 0; a < 3; ++a) {
                const double err = std::fabs(double(d.pos[a]) - double(v.pos[a]));
                maxPosRelToStep = std::max(maxPosRelToStep, err / halfStep);
                if (m < 1.0f) maxPos1m = std::max(maxPos1m, err);
            }
            SkinnedVertexGpu again; packSkinnedVerticesForGpu(&v, 1, &again);
            if (again.posQ[0] != g.posQ[0] || again.posQ[1] != g.posQ[1]) return 14;   // deterministic
        }
        for (int k = 0; k < 4; ++k) if (d.jointIndices[k] != v.jointIndices[k]) return 4;
        if (d.tangent[3] != (v.tangent[3] < 0.0f ? -1.0f : 1.0f)) return 5;
        if (i == 0) { if (!(g.flags & SKIN_GPU_NORMAL_ZERO) || d.normal[0] != 0.0f || d.normal[1] != 0.0f || d.normal[2] != 0.0f) return 6; }
        else maxN = std::max(maxN, angleDeg(v.normal, d.normal));
        if (i == 1) { if (!(g.flags & SKIN_GPU_TANGENT_ZERO) || d.tangent[0] != 0.0f || d.tangent[1] != 0.0f || d.tangent[2] != 0.0f) return 7; }
        else maxT = std::max(maxT, angleDeg(v.tangent, d.tangent));
        uint32_t sum = uint32_t(g.weights[0]) + g.weights[1] + g.weights[2];
        if (sum > 65535u) return 8;
        double s = 0; for (float w : v.jointWeights) s += w;
        for (int k = 0; k < 4; ++k) {
            if (v.jointWeights[k] == 0.0f && d.jointWeights[k] != 0.0f) return 9;   // padding stays exactly 0
            maxW = std::max(maxW, std::fabs(double(d.jointWeights[k]) - double(v.jointWeights[k]) / s));
        }
    }
    if (maxN > 0.004 || maxT > 0.004 || maxW > 1.0 / 65535.0 + 1e-7 || maxPosRelToStep > 1.0001) {
        std::printf("FAIL bounds normal=%.6f tangent=%.6f weight=%.3g posErr/halfStep=%.4f\n", maxN, maxT, maxW, maxPosRelToStep); return 10;
    }
    // NEGCTL: the comparator must see a 0.01 deg normal error.
    SkinnedVertexGpu g0; std::memcpy(&g0, gpu.data() + sizeof(SkinnedVertexGpu) * 5, sizeof(g0));
    SkinnedPBRVertex d0{}; unpackSkinnedVertexGpu(g0, d0);
    const float c = std::cos(0.01f * 0.017453292f), sn = std::sin(0.01f * 0.017453292f);
    const float rot[3] = {d0.normal[0] * c - d0.normal[1] * sn, d0.normal[0] * sn + d0.normal[1] * c, d0.normal[2]};
    if (!(angleDeg(rot, d0.normal) > 0.004)) return 11;
    // Overflow and degenerate-weight rules.
    SkinnedPBRVertex bad = src[7]; bad.jointIndices[1] = 300; bad.jointWeights[0] = bad.jointWeights[1] = bad.jointWeights[2] = bad.jointWeights[3] = 0.0f;
    SkinnedVertexGpu out{};
    const uint64_t before = skinPackJointOverflow().load();
    if (packSkinnedVerticesForGpu(&bad, 1, &out) != 1 || out.joints[1] != 0 || skinPackJointOverflow().load() != before + 1) return 12;
    if (!(out.flags & SKIN_GPU_WEIGHTS_DEGEN) || out.weights[0] != 65535 || out.weights[1] || out.weights[2]) return 13;

    // Shared positions stay shared: two meshes meeting at a seam quantise identically.
    { SkinnedPBRVertex a = src[9], b = src[10]; std::memcpy(b.pos, a.pos, 12);
      SkinnedVertexGpu ga, gb; packSkinnedVerticesForGpu(&a, 1, &ga); packSkinnedVerticesForGpu(&b, 1, &gb);
      if (ga.posQ[0] != gb.posQ[0] || ga.posQ[1] != gb.posQ[1]) return 15; }
    std::printf("PASS format=%u stride=%u vertices=%u maxNormalDeg=%.6f maxTangentDeg=%.6f maxWeightErr=%.3g(<=1LSB) "
                "maxPosErr(|p|<1m)=%.3g m maxPosErr/halfStep=%.4f uvColorJointsExact=1 negctl=PASS overflowRule=PASS "
                "packNsPerVertex=%.1f bytesPerVertexSaved=%u\n",
                kSkinGpuFormat, skinnedGpuStride(), n, maxN, maxT, maxW, maxPos1m, maxPosRelToStep, ns,
                unsigned(sizeof(SkinnedPBRVertex) - skinnedGpuStride()));
    return 0;
}
