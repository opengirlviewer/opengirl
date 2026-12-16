// VQUANT census (tests/skin_vq_census.cpp): the skinned GPU record's error, measured on REAL
// content. Decodes every cached .mesh (the TestVenue population in LocalDir\cache\meshes) with the
// production decoder (decode_asset_to_cpu, HIGH LOD, the engine's 159-joint table), packs every
// rigged vertex with packSkinnedVerticesForGpu, decodes it the way the shader does, and reports:
//   * joint overflow (> 255), zero/non-finite normals and tangents, degenerate weight sets
//   * normal / tangent direction error (deg), max over all vertices
//   * weights: max per-weight error vs the source, max |sum(source) - 1|, and max L1 error per
//     vertex (sum |dw|), which bounds the posed displacement: |dp| <= L1 * (max bone travel)
//   * positions (format >= 3): max abs error, max error relative to |p|, the largest |p| seen,
//     and a histogram of per-vertex exponents k (max|p| < 2^k)
// Also a per-mesh TSV (uuid, verts, the maxima) for the worst-case list.
//   skin-vq-census <mesh-root> <out.tsv>
#include "mesh_decode.h"
#include "skin_vertex_gpu.h"
#include "tests/skin_vq_skeleton.h"
#include <cstdio>
#include <cstring>
#include <filesystem>
#include <fstream>
#include <string>
#include <vector>

static double angleDeg(const float a[3], const float b[3]) {
    const double dot = double(a[0]) * b[0] + double(a[1]) * b[1] + double(a[2]) * b[2];
    const double cx = double(a[1]) * b[2] - double(a[2]) * b[1], cy = double(a[2]) * b[0] - double(a[0]) * b[2],
                 cz = double(a[0]) * b[1] - double(a[1]) * b[0];
    return std::atan2(std::sqrt(cx * cx + cy * cy + cz * cz), dot) * 57.29577951308232;
}

int main(int argc, char** argv) {
    if (argc < 3) { std::fprintf(stderr, "usage: %s <mesh-root> <out.tsv>\n", argv[0]); return 2; }
    if (!skinVertexQuantEnabled()) { std::fprintf(stderr, "OPENGIRL_SKIN_VQ=0: nothing to measure\n"); return 2; }
    std::vector<const char*> names;
    for (unsigned i = 0; i < kVqSkeletonCount; ++i) names.push_back(kVqSkeleton[i].name);
    mesh_decode_set_skeleton_impl(names.data(), unsigned(names.size()));
    std::ofstream tsv(argv[2], std::ios::binary);
    tsv << "uuid\tverts\tmaxNormalDeg\tmaxTangentDeg\tmaxWeightErr\tmaxWeightL1\tmaxSumDev\tmaxPosErr\tmaxAbsPos\n";

    uint64_t files = 0, rigged = 0, statics = 0, failed = 0, verts = 0;
    uint64_t nZero = 0, tZero = 0, wDegen = 0, jOver = 0, tWOdd = 0;
    double maxN = 0, maxT = 0, maxW = 0, maxL1 = 0, maxSumDev = 0, maxPos = 0, maxPosRel = 0, maxAbsP = 0;
    std::vector<uint8_t> gpu;
    uint64_t kHist[128] = {};
    double maxPosUnder2m = 0;
    for (const auto& e : std::filesystem::recursive_directory_iterator(argv[1])) {
        if (!e.is_regular_file() || e.path().extension() != ".mesh") continue;
        ++files;
        std::ifstream f(e.path(), std::ios::binary);
        std::vector<unsigned char> bytes((std::istreambuf_iterator<char>(f)), std::istreambuf_iterator<char>());
        CpuMesh m;
        if (!decode_asset_to_cpu(bytes.data(), unsigned(bytes.size()), LOD_FIRST_AVAILABLE, 0, m)) { ++failed; continue; }
        if (!m.isRigged) { ++statics; continue; }
        ++rigged;
        const uint32_t n = uint32_t(m.rigVerts.size());
        verts += n;
        gpu.assign(size_t(n) * skinnedGpuStride(), 0);
        jOver += packSkinnedVerticesForGpu(m.rigVerts.data(), n, gpu.data());
        double mN = 0, mT = 0, mW = 0, mL1 = 0, mSD = 0, mP = 0, mAP = 0;
        for (uint32_t i = 0; i < n; ++i) {
            const SkinnedPBRVertex& v = m.rigVerts[i];
            SkinnedVertexGpu g; std::memcpy(&g, gpu.data() + size_t(i) * sizeof(g), sizeof(g));
            SkinnedPBRVertex d{}; unpackSkinnedVertexGpu(g, d);
            if (g.flags & SKIN_GPU_NORMAL_ZERO) ++nZero; else mN = std::max(mN, angleDeg(v.normal, d.normal));
            if (g.flags & SKIN_GPU_TANGENT_ZERO) ++tZero; else mT = std::max(mT, angleDeg(v.tangent, d.tangent));
            if (g.flags & SKIN_GPU_WEIGHTS_DEGEN) ++wDegen;
            if (kSkinGpuFormat >= 3) { const float m = std::max({std::fabs(v.pos[0]), std::fabs(v.pos[1]), std::fabs(v.pos[2])});
                int e = -64; if (m > 0.0f) std::frexp(m, &e); ++kHist[std::clamp(e, -64, 63) + 64]; }
            if (v.tangent[3] != 1.0f && v.tangent[3] != -1.0f) ++tWOdd;
            double s = 0, l1 = 0;
            for (float w : v.jointWeights) s += w;
            mSD = std::max(mSD, std::fabs(s - 1.0));
            for (int k = 0; k < 4; ++k) {
                const double dw = std::fabs(double(d.jointWeights[k]) - double(v.jointWeights[k]));
                mW = std::max(mW, dw); l1 += dw;
            }
            mL1 = std::max(mL1, l1);
            for (int a = 0; a < 3; ++a) {
                const double dp = std::fabs(double(d.pos[a]) - double(v.pos[a]));
                mP = std::max(mP, dp);
                mAP = std::max(mAP, double(std::fabs(v.pos[a])));
                const double ref = std::max({std::fabs(v.pos[0]), std::fabs(v.pos[1]), std::fabs(v.pos[2])});
                if (ref > 0) maxPosRel = std::max(maxPosRel, dp / ref);
                if (ref < 2.0) maxPosUnder2m = std::max(maxPosUnder2m, dp);
            }
        }
        maxN = std::max(maxN, mN); maxT = std::max(maxT, mT); maxW = std::max(maxW, mW); maxL1 = std::max(maxL1, mL1);
        maxSumDev = std::max(maxSumDev, mSD); maxPos = std::max(maxPos, mP); maxAbsP = std::max(maxAbsP, mAP);
        char row[512];
        std::snprintf(row, sizeof(row), "%s\t%u\t%.6f\t%.6f\t%.3g\t%.3g\t%.3g\t%.3g\t%.3f\n", e.path().stem().string().c_str(), n,
                      mN, mT, mW, mL1, mSD, mP, mAP);
        tsv << row;
    }
    std::printf("[VQ-CENSUS] format=%u stride=%u files=%llu rigged=%llu static=%llu decodeFailed=%llu rigVerts=%llu "
                "bytes84=%.1fMB bytesGpu=%.1fMB\n",
                kSkinGpuFormat, skinnedGpuStride(), (unsigned long long)files, (unsigned long long)rigged,
                (unsigned long long)statics, (unsigned long long)failed, (unsigned long long)verts,
                double(verts) * 84.0 / 1048576.0, double(verts) * skinnedGpuStride() / 1048576.0);
    std::printf("[VQ-CENSUS] maxNormalDeg=%.6f maxTangentDeg=%.6f normalZero=%llu tangentZero=%llu tangentWNonUnit=%llu\n",
                maxN, maxT, (unsigned long long)nZero, (unsigned long long)tZero, (unsigned long long)tWOdd);
    std::printf("[VQ-CENSUS] maxWeightErr=%.3g maxWeightL1=%.3g maxSourceSumDev=%.3g weightsDegenerate=%llu jointOverflow=%llu "
                "posedBound@0.37m=%.3g m\n",
                maxW, maxL1, maxSumDev, (unsigned long long)wDegen, (unsigned long long)jOver, maxL1 * 0.37);
    std::printf("[VQ-CENSUS] maxPosErr=%.3g m maxPosErr(|p|<2m)=%.3g m maxPosErrRel=%.3g maxAbsPos=%.3f m\n", maxPos, maxPosUnder2m, maxPosRel, maxAbsP);
    std::printf("[VQ-CENSUS] posExponentHistogram(k: verts with max|p| < 2^k):");
    for (int k = 0; k < 128; ++k) if (kHist[k]) std::printf(" %d:%llu", k - 64, (unsigned long long)kHist[k]);
    std::printf("\n");
    return 0;
}
