/* MATNCUT F2 C3 selftest (lane-MAT 2026-10-29): the pure D2 core in skguard_d2.h, no DLL.
 * Build: clang++ -std=c++17 -I engine engine/tests/skguard_d2_selftest.cpp -o skguard_d2_selftest.exe
 * Each case simulates a served build R, missed / on-time cut moves, and the guard build B (the "241"),
 * with a fake material cache that mints like the resolve does and a lookup that only finds. */
#include "skguard_d2.h"
#include <cstdio>
#include <cstring>
#include <map>
#include <vector>

namespace {

constexpr uint32_t kFaces = 4;
struct TRec {
    uint64_t vb = 7, ib = 9;
    uint32_t renderLayer = 1, jointCount = 159, paletteId = 3, meshIdBase = 0x100;
    uint8_t mode = 1;
    uint32_t nFaces = 2;
    uint32_t faceStart[kFaces] = {0, 30, 0, 0};
    uint32_t faceCount[kFaces] = {30, 60, 0, 0};
    uint8_t faceVisible[kFaces] = {1, 1, 0, 0};
    uint64_t faceMaterial[kFaces] = {};
    uint8_t faceLegacyRoute[kFaces] = {0, 1, 0, 0};
};

/* The guard fold's `h`, transcribed literally (draw_builder.cpp [SKDIRTY] fold), to pin recSig to it. */
uint64_t foldReference(const TRec& rec) {
    uint64_t h = 1469598103934665603ull;
    auto mix = [&h](uint64_t v) { h ^= v; h *= 1099511628211ull; };
    mix(rec.vb); mix(rec.ib);
    mix(((uint64_t)rec.renderLayer << 32) | rec.jointCount);
    mix(((uint64_t)rec.paletteId << 32) | rec.meshIdBase);
    mix(((uint64_t)rec.mode << 32) | rec.nFaces);
    for (uint32_t f = 0; f < rec.nFaces && f < kFaces; ++f) {
        mix(((uint64_t)rec.faceStart[f] << 32) | rec.faceCount[f]);
        mix(rec.faceMaterial[f] ^ ((uint64_t)rec.faceVisible[f] << 63));
        if (rec.faceLegacyRoute[f]) mix(rec.faceLegacyRoute[f]);
    }
    return h;
}

/* A face reads one legacy-normal cut: uuid id (byte 0) with the handle the build sees. */
struct FaceRead { uint8_t uuid[16] = {}; uint32_t handle = 0; };
FaceRead rd(uint8_t id, uint32_t h) { FaceRead r; r.uuid[0] = id; r.handle = h; return r; }

struct World {
    std::map<uint64_t, uint64_t> cache;   /* material key -> material handle */
    uint64_t nextMat = 1000;
    std::map<uint8_t, uint32_t> movedNow; /* uuid id -> PRE-build handle */
    static uint64_t key(uint32_t face, uint32_t nk, uint32_t sk) {
        return ((uint64_t)face << 48) ^ ((uint64_t)nk << 16) ^ sk ^ 0x5bd1e995ull;
    }
    uint64_t mint(uint32_t face, const FaceRead& n) {   /* what a resolve does: find, else mint */
        const uint64_t k = key(face, n.handle, 0);
        auto it = cache.find(k);
        if (it != cache.end()) return it->second;
        return cache[k] = nextMat++;
    }
    TRec build(const std::vector<FaceRead>& reads) {
        TRec r;
        for (uint32_t f = 0; f < r.nFaces; ++f) r.faceMaterial[f] = mint(f, reads[f]);
        return r;
    }
};

uint64_t body(const TRec& r) { return skguard::recSig(r, kFaces, [&](uint32_t f) { return r.faceMaterial[f]; }) | 1ull; }

/* D2 as production runs it: per face the counterfactual, then the re-keyed body hash, then the verdict. */
skguard::D2 runD2(World& w, const TRec& fresh, const std::vector<FaceRead>& freshReads, uint64_t servedBody,
                  bool partial = false) {
    bool cfMiss = false, anyMoved = false;
    uint64_t cfMat[kFaces] = {};
    for (uint32_t f = 0; f < fresh.nFaces; ++f) {
        auto moved = [&](const uint8_t* u, uint32_t* old) {
            auto it = w.movedNow.find(u[0]);
            if (it == w.movedNow.end()) return false;
            *old = it->second; return true;
        };
        auto keyOf = [&](uint32_t nk, uint32_t sk) { return World::key(f, nk, sk); };
        auto lookup = [&](uint64_t k, uint64_t* m) {
            auto it = w.cache.find(k);
            if (it == w.cache.end()) return false;
            *m = it->second; return true;
        };
        const size_t before = w.cache.size();
        const auto cf = skguard::faceCf<uint64_t, uint32_t>(true, freshReads[f].uuid, freshReads[f].handle,
                                                              false, nullptr, 0u, moved, keyOf, lookup);
        if (w.cache.size() != before) { std::printf("  lookup MUTATED the cache\n"); return (skguard::D2)255; }
        cfMat[f] = cf.moved ? cf.mat : fresh.faceMaterial[f];
        anyMoved = anyMoved || cf.moved;
        cfMiss = cfMiss || cf.miss;
    }
    const uint64_t cfBody = skguard::recSig(fresh, kFaces, [&](uint32_t f) { return cfMat[f]; }) | 1ull;
    const bool hashDrift = skguard::recSig(fresh, kFaces, [&](uint32_t f) { return fresh.faceMaterial[f]; })
                           != foldReference(fresh);
    return skguard::verdict(!w.movedNow.empty(), partial, hashDrift, cfMiss, anyMoved, cfBody, servedBody);
}

int g_pass = 0, g_total = 0;
void expect(const char* name, skguard::D2 got, skguard::D2 want) {
    ++g_total;
    const bool ok = got == want;
    if (ok) ++g_pass;
    std::printf("[SKGUARD-D2-SELFTEST] case=%s got=%u want=%u %s\n", name, (unsigned)got, (unsigned)want,
                ok ? "PASS" : "FAIL");
}

}  // namespace

int main() {
    using namespace skguard;
    /* 0. recSig with the record's own materials == the fold, on records with routes on / off. */
    {
        World w; TRec a = w.build({rd(1, 10), rd(2, 20)});
        TRec b = a; b.faceLegacyRoute[1] = 0; b.nFaces = 1;
        ++g_total;
        const bool ok = body(a) == (foldReference(a) | 1ull) && body(b) == (foldReference(b) | 1ull);
        if (ok) ++g_pass;
        std::printf("[SKGUARD-D2-SELFTEST] case=recSigEqualsFold %s\n", ok ? "PASS" : "FAIL");
    }
    /* 1. Pure on-time: cut B moved only at the guard build (20 -> 21). */
    {
        World w;
        const uint64_t served = body(w.build({rd(1, 10), rd(2, 20)}));
        w.movedNow = {{2, 20}};
        const std::vector<FaceRead> fr = {rd(1, 10), rd(2, 21)};
        expect("pureOnTime", runD2(w, w.build(fr), fr, served), D2_PASS);
    }
    /* 2. Mixed: cut A moved at 235 (missed, 10 -> 11), cut B moved at 241 (20 -> 21). */
    {
        World w;
        const uint64_t served = body(w.build({rd(1, 10), rd(2, 20)}));
        w.movedNow = {{2, 20}};
        const std::vector<FaceRead> fr = {rd(1, 11), rd(2, 21)};
        expect("mixed235_241", runD2(w, w.build(fr), fr, served), D2_FAIL_SIG);
    }
    /* 3a. Same uuid moved twice: 235 (missed, 20 -> 21) and 241 (21 -> 22); the 21 material exists. */
    {
        World w;
        const uint64_t served = body(w.build({rd(1, 10), rd(2, 20)}));
        w.mint(1, rd(2, 21));   /* another avatar minted the 235 material */
        w.movedNow = {{2, 21}};
        const std::vector<FaceRead> fr = {rd(1, 10), rd(2, 22)};
        expect("sameUuidTwice_cfFound", runD2(w, w.build(fr), fr, served), D2_FAIL_SIG);
    }
    /* 3b. Same, but nobody minted the 235 material: the lookup misses. */
    {
        World w;
        const uint64_t served = body(w.build({rd(1, 10), rd(2, 20)}));
        w.movedNow = {{2, 21}};
        const std::vector<FaceRead> fr = {rd(1, 10), rd(2, 22)};
        expect("sameUuidTwice_cfMiss", runD2(w, w.build(fr), fr, served), D2_FAIL_CFMISS);
    }
    /* 4. TE swap at 235 (missed): face 1 X(30) -> Y; Y moved at 241 (40 -> 41); the Y40 material exists. */
    {
        World w;
        const uint64_t served = body(w.build({rd(1, 10), rd(3, 30)}));
        w.mint(1, rd(4, 40));
        w.movedNow = {{4, 40}};
        const std::vector<FaceRead> fr = {rd(1, 10), rd(4, 41)};
        expect("teSwapOntoMovedUuid", runD2(w, w.build(fr), fr, served), D2_FAIL_SIG);
    }
    /* 5. Pure on-time, but the served material was evicted from the cache. */
    {
        World w;
        const uint64_t served = body(w.build({rd(1, 10), rd(2, 20)}));
        w.cache.erase(World::key(1, 20, 0));
        w.movedNow = {{2, 20}};
        const std::vector<FaceRead> fr = {rd(1, 10), rd(2, 21)};
        expect("cacheMiss", runD2(w, w.build(fr), fr, served), D2_FAIL_CFMISS);
    }
    /* 6. Pure on-time plus a non-material field change (face 0's index count). */
    {
        World w;
        const uint64_t served = body(w.build({rd(1, 10), rd(2, 20)}));
        w.movedNow = {{2, 20}};
        const std::vector<FaceRead> fr = {rd(1, 10), rd(2, 21)};
        TRec fresh = w.build(fr); fresh.faceCount[0] = 31;
        expect("nonMaterialField", runD2(w, fresh, fr, served), D2_FAIL_SIG);
    }
    /* 7. No cut moved at all this build. */
    {
        World w;
        const uint64_t served = body(w.build({rd(1, 10), rd(2, 20)}));
        const std::vector<FaceRead> fr = {rd(1, 11), rd(2, 20)};
        expect("noCutMoved", runD2(w, w.build(fr), fr, served), D2_FAIL_NOCUT);
    }
    /* 8. A cut moved, but on another avatar's uuid: this avatar's drift (A, 235) is unexplained. */
    {
        World w;
        const uint64_t served = body(w.build({rd(1, 10), rd(2, 20)}));
        w.movedNow = {{9, 90}};
        const std::vector<FaceRead> fr = {rd(1, 11), rd(2, 20)};
        expect("movedElsewhere", runD2(w, w.build(fr), fr, served), D2_FAIL_NOMOVE);
    }
    /* 9. Pure on-time, but the avatar assembled partially this build. */
    {
        World w;
        const uint64_t served = body(w.build({rd(1, 10), rd(2, 20)}));
        w.movedNow = {{2, 20}};
        const std::vector<FaceRead> fr = {rd(1, 10), rd(2, 21)};
        expect("partial", runD2(w, w.build(fr), fr, served, true), D2_FAIL_PARTIAL);
    }
    std::printf("[SKGUARD-D2-SELFTEST] pass=%d/%d %s\n", g_pass, g_total, g_pass == g_total ? "OK" : "FAILED");
    return g_pass == g_total ? 0 : 1;
}
