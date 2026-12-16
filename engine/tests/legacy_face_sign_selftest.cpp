// [LEGACY-FACE-SIGN] selftest ((b') NEON back-face fix, lane-MAT 2026-11-06). CPU only: no device, no GPU.
// (1) .w == 0 for every non-+-1 material: transmissionTextureFlags[3] (byte 316) stays 0 through the plain packer
//     for every params variant, and through the choke point ResourceManager::packMaterialGpuRecord for a material
//     whose s is 0 (byte-identical to the plain packer); a fresh and a reused pool slot start at s 0.
// (2) s survives updateMaterial: every UBO write (createMaterial, publishMaterialParams1179 = updateMaterial, the
//     rebind publish, the frame-boundary drain) calls the choke point, which re-applies the MATERIAL's own s after
//     a params replacement; every other byte equals the plain packer. updateMaterial itself also writes
//     descriptors (a device), so this drives the exact helper it calls, over the real pool's InternalMaterial.
#ifdef NDEBUG
#undef NDEBUG
#endif
#include "resource_manager.h"
#include <cassert>
#include <cstddef>
#include <cstdio>
#include <cstring>
#include <vector>

static_assert(sizeof(MaterialUBOData) == 368, "GPU UBO unchanged");
static_assert(offsetof(MaterialUBOData, transmissionTextureFlags) + 3 * sizeof(float) == 316, "s = byte 316");
static_assert(sizeof(MaterialTableRec) == 384, "xmat record unchanged");
static_assert(sizeof(MaterialParams) == 392, "material ABI unchanged");

struct AtlasGrowTest {   // ResourceManager's existing test friend (atlas_grow_test.cpp, atlas_preflight1159_test.cpp)
    static auto& materials(ResourceManager& r) { return r._materialPool; }
    template <class M>
    static void pack(const M& m, const MaterialParams& p, MaterialUBOData& u) { ResourceManager::packMaterialGpuRecord(m, p, u); }
};

static std::vector<MaterialParams> variants() {
    std::vector<MaterialParams> v;
    for (int bits = 0; bits < 128; ++bits) {
        MaterialParams p{};
        p.isPBR = (bits & 1) != 0;
        p.doubleSided = (bits & 2) != 0;
        p.fullbright = (bits & 4) != 0;
        p.hasTransmissionTexture = (bits & 8) != 0;
        p.hasThicknessTexture = (bits & 16) != 0;
        p.transmission = (bits & 32) != 0;
        p.legacyAuthored = (bits & 64) != 0;
        v.push_back(p);
    }
    return v;
}

static bool sameExceptW(const MaterialUBOData& a, const MaterialUBOData& b) {
    const size_t w = offsetof(MaterialUBOData, transmissionTextureFlags) + 3 * sizeof(float);
    const unsigned char* x = reinterpret_cast<const unsigned char*>(&a);
    const unsigned char* y = reinterpret_cast<const unsigned char*>(&b);
    return std::memcmp(x, y, w) == 0 && std::memcmp(x + w + 4, y + w + 4, sizeof(a) - w - 4) == 0;
}

int main() {
    ResourceManager rm;
    auto& pool = AtlasGrowTest::materials(rm);
    const auto params = variants();
    unsigned checks = 0;

    // (1) .w == 0 for every non-+-1 material.
    auto h = pool.allocate();
    auto* m = pool.get(h);
    assert(m && m->legacyFaceSign == 0.0f); ++checks;                  // fresh slot
    for (const MaterialParams& p : params) {
        MaterialUBOData plain, viaChoke;
        ResourceManager::packMaterialUBOData(p, plain);
        assert(plain.transmissionTextureFlags[3] == 0.0f); ++checks;
        m->params = p;
        AtlasGrowTest::pack(*m, p, viaChoke);
        assert(viaChoke.transmissionTextureFlags[3] == 0.0f); ++checks;
        assert(std::memcmp(&plain, &viaChoke, sizeof(plain)) == 0); ++checks;   // s 0 = byte-identical
    }
    m->legacyFaceSign = -1.0f;
    pool.free(h);
    auto h2 = pool.allocate();                                            // LIFO free list: the same slot, reused
    auto* m2 = pool.get(h2);
    assert(m2 && m2->legacyFaceSign == 0.0f); ++checks;                 // a reused slot never keeps a stale s

    // (2) s survives updateMaterial (and the rebind publish + the drain): params replaced, s re-applied.
    for (float s : {1.0f, -1.0f}) {
        m2->legacyFaceSign = s;                                          // as createMaterial stores it
        m2->params = params[0];
        MaterialUBOData created;
        AtlasGrowTest::pack(*m2, m2->params, created);                   // createMaterial's pack
        assert(created.transmissionTextureFlags[3] == s); ++checks;
        for (const MaterialParams& p : params) {
            m2->params = p;                                              // publishMaterialParams1179: mat->params = params
            MaterialUBOData updated, drained, plain;
            AtlasGrowTest::pack(*m2, p, updated);                        // updateMaterial / rebind publish
            AtlasGrowTest::pack(*m2, m2->params, drained);               // drainPendingDescriptorRewrites
            ResourceManager::packMaterialUBOData(p, plain);
            assert(updated.transmissionTextureFlags[3] == s); ++checks;
            assert(drained.transmissionTextureFlags[3] == s); ++checks;
            assert(sameExceptW(updated, plain)); ++checks;               // every other byte = the plain packer
            assert(updated.transmissionTextureFlags[2] == plain.transmissionTextureFlags[2]); ++checks;
        }
    }
    std::printf("[LEGACY-FACE-SIGN-SELFTEST] PASS checks=%u variants=%zu\n", checks, params.size());
    return 0;
}
