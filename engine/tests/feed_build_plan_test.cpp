/* FEEDBUILD-PLAN standalone cache correctness test. No Vulkan or job pool.
 * From the worktree root (ghcup clang on PATH):
 * clang++ -O2 -std=gnu++17 -ffp-contract=off -DRENDERER_DLL_EXPORT -Iengine engine/tests/feed_build_plan_test.cpp engine/feed_build_plan.cpp -o engine/build_clang/feed-build-plan-test.exe
 *
 * A cache has history independence in place of a worker partition property:
 * cold/warm/replaced/invalidated histories must give the same ordered bytes.
 * The independent fixture below transcribes only our draw_builder.cpp face
 * rules. The in-viewer oracle calls the ACTUAL legacy functions, including on
 * hits; this test cannot substitute for that integration gate.
 */
#include "../feed_build_plan.h"
#include <array>
#include <cstdio>
#include <cstring>
#include <map>
#include <vector>

static int failed = 0;
#define CHECK(x) do { if (!(x)) { std::fprintf(stderr, "FAIL line %d: %s\n", __LINE__, #x); ++failed; } } while (0)
using Id = std::array<uint8_t, 16>;
using Materials = std::map<Id, Id>;
static Id id(uint8_t x) { Id u{}; u[0] = x; return u; }
static Id load(const uint8_t* p) { Id u; std::memcpy(u.data(), p, 16); return u; }
static Id hex(const char* s) {
    Id u{};
    for (size_t i = 0; i < 16; ++i) {
        unsigned v = 0; std::sscanf(s + 2 * i, "%2x", &v); u[i] = static_cast<uint8_t>(v);
    }
    return u;
}
static const Id invisible[] = {
    hex("8dcd4a482d3749099f78f7a9eb4ef903"),
    hex("e97cf4108e617005ec06629eba4cd1fb"),
    hex("38b86f85257552a9a53123108d8da837")
};
static CSceneObject object(uint32_t lid) {
    CSceneObject o{}; o.localId = lid; o.faceCount = 16; o.texIdCount = 1;
    std::memcpy(o.textureIDs[0], id(7).data(), 16);
    for (auto& te : o.faceData) te.colorR = te.colorG = te.colorB = te.colorA = 1.0f;
    return o;
}

// Uncached fixture: sparse first-match semantics, raw-texture invisibility,
// alpha threshold, black RGB, and texIdCount==0's early visibility return.
static FeedBuildPlan legacy(const CSceneObject& o, const Materials& materials) {
    FeedBuildPlan p{};
    for (int f = 0; f < 16; ++f) {
        if (f < o.faceCount && o.faceData[f].colorA < 0.01f) continue;
        Id raw = o.texIdCount ? load(o.textureIDs[f < o.texIdCount ? f : 0]) : Id{};
        if (o.texIdCount) {
            if (raw == invisible[0] || raw == invisible[1] || raw == invisible[2]) continue;
            const auto& c = o.faceData[f];
            if (f < o.faceCount && c.colorR < 0.1f && c.colorG < 0.1f && c.colorB < 0.1f) continue;
        }
        p.visible[f] = 1;
        Id effective = raw;
        bool overrideFound = false;
        for (int i = 0; i < o.gltfOverrideCount; ++i) if (o.gltfOverrideFaces[i] == f) {
            effective = load(o.gltfOverrideUUIDs[i]); overrideFound = true; break;
        }
        if (!overrideFound) for (int i = 0; i < o.renderMaterialCount; ++i) {
            if (o.renderMaterialFaces[i] != f) continue;
            auto it = materials.find(load(o.renderMaterialUUIDs[i]));
            if (it != materials.end() && it->second != Id{}) effective = it->second;
            break;
        }
        std::memcpy(p.textures[f], effective.data(), 16);
    }
    return p;
}
static bool equal(const FeedBuildPlan& a, const FeedBuildPlan& b) {
    return std::memcmp(&a, &b, sizeof(a)) == 0;
}
static FeedBuildPlan cached(FeedBuildPlanCache& c, const CSceneObject& o, const Materials& m) {
    FeedBuildKey k; CHECK(feedBuildMakeKey(o, k));
    const auto* p = c.lookup(o.localId, k);
    return p ? *p : *c.insert(o.localId, k, legacy(o, m));
}

static void keyAndHistory() {
    FeedBuildPlanCache c;
    CSceneObject o = object(37);
    FeedBuildKey k; CHECK(feedBuildMakeKey(o, k));
    CHECK(!c.lookup(o.localId, k));
    FeedBuildPlan expected = legacy(o, {});
    CHECK(equal(*c.insert(o.localId, k, expected), expected));
    CHECK(equal(*c.lookup(o.localId, k), expected));
    // Any differing key byte is a miss, not a digest collision or epsilon hit.
    for (size_t i = 0; i < sizeof(k); ++i) {
        FeedBuildKey changed = k; reinterpret_cast<uint8_t*>(&changed)[i] ^= 1;
        CHECK(!c.lookup(o.localId, changed));
    }
    // Exercise the projection separately: all producer fields must enter the key.
    const auto projectedChange = [&](CSceneObject changed) {
        FeedBuildKey other; CHECK(feedBuildMakeKey(changed, other));
        CHECK(std::memcmp(&k, &other, sizeof(k)) != 0);
    };
    auto x = o; x.faceCount = 15; projectedChange(x);
    x = o; x.texIdCount = 45; projectedChange(x);
    x = o; x.gltfOverrideCount = 1; projectedChange(x);
    x = o; x.renderMaterialCount = 1; projectedChange(x);
    for (int f = 0; f < 16; ++f) {
        x = o; x.textureIDs[f][15] ^= 1; projectedChange(x);
        x = o; x.faceData[f].colorR = -0.0f; projectedChange(x);
        x = o; x.faceData[f].colorG = 0.0f; projectedChange(x);
        x = o; x.faceData[f].colorB = 0.0f; projectedChange(x);
        x = o; x.faceData[f].colorA = 0.0f; projectedChange(x);
        x = o; x.gltfOverrideFaces[f] = 15; projectedChange(x);
        x = o; x.gltfOverrideUUIDs[f][15] = 1; projectedChange(x);
        x = o; x.renderMaterialFaces[f] = 15; projectedChange(x);
        x = o; x.renderMaterialUUIDs[f][15] = 1; projectedChange(x);
    }
    x = o; x.posX = 100; x.rotW = 0.5f; x.scaleZ = 3; x.parentId = 9;
    FeedBuildKey moved; CHECK(feedBuildMakeKey(x, moved));
    CHECK(std::memcmp(&k, &moved, sizeof(k)) == 0);
    CHECK(equal(legacy(x, {}), expected));
    CHECK(c.lookup(x.localId, moved));
    // LID reuse is safe even without a clear: only equal producer bytes reuse.
    x = o; x.textureIDs[0][0] = 42;
    CHECK(equal(cached(c, x, {}), legacy(x, {})));
    CHECK(equal(cached(c, o, {}), expected));
    auto collision = object(o.localId + FeedBuildPlanCache::slotCount);
    cached(c, collision, {});
    CHECK(!c.lookup(o.localId, k));
    CHECK(equal(cached(c, o, {}), expected));
    // Deliberate corrupt cached bytes MUST be visible to the independent oracle.
    FeedBuildPlan bad = expected; bad.textures[0][0] ^= 1;
    c.insert(o.localId, k, bad);
    CHECK(!equal(*c.lookup(o.localId, k), legacy(o, {})));
    c.clear(); CHECK(!c.lookup(o.localId, k));

    // Reordering/interleaving replacements cannot change any object's output.
    for (uint32_t pass = 0; pass < 3; ++pass) for (uint32_t i = 0; i < 5003; ++i) {
        auto row = object(((i * 137u) % 5003u) + 1u);
        row.textureIDs[0][0] = static_cast<uint8_t>(row.localId);
        row.faceData[row.localId % 16].colorA = (pass & 1) ? 0.0f : 1.0f;
        CHECK(equal(cached(c, row, {}), legacy(row, {})));
    }
}

static void materialsAndGuards() {
    FeedBuildPlanCache c; Materials m;
    auto plain = object(1), mat = object(2);
    mat.renderMaterialCount = 2;
    mat.renderMaterialFaces[0] = mat.renderMaterialFaces[1] = 0;
    std::memcpy(mat.renderMaterialUUIDs[0], id(80).data(), 16);
    std::memcpy(mat.renderMaterialUUIDs[1], id(81).data(), 16);
    m[id(81)] = id(11);
    CHECK(cached(c, mat, m).textures[0][0] == 7); // first missing match -> raw
    cached(c, plain, m);
    m[id(80)] = id(12); c.invalidateMaterials();
    FeedBuildKey pk, mk; feedBuildMakeKey(plain, pk); feedBuildMakeKey(mat, mk);
    CHECK(c.lookup(plain.localId, pk)); CHECK(!c.lookup(mat.localId, mk));
    CHECK(cached(c, mat, m).textures[0][0] == 12);
    m[id(80)] = Id{}; c.invalidateMaterials();
    CHECK(cached(c, mat, m).textures[0][0] == 7);
    m.erase(id(80)); c.invalidateMaterials();
    CHECK(equal(cached(c, mat, m), legacy(mat, m)));
    mat.gltfOverrideCount = 2; // first override wins, including a null override
    CHECK(cached(c, mat, m).textures[0][0] == 0);
    mat.gltfOverrideUUIDs[0][0] = 13; mat.gltfOverrideUUIDs[1][0] = 14;
    CHECK(cached(c, mat, m).textures[0][0] == 13);
    for (const auto& u : invisible) {
        auto o = mat; std::memcpy(o.textureIDs[0], u.data(), 16);
        auto p = cached(c, o, m); CHECK(p.visible[0] == 0); CHECK(p.textures[0][0] == 0);
    }
    auto o = plain; o.faceData[0].colorA = 0.009f;
    CHECK(cached(c, o, m).visible[0] == 0);
    o.faceData[0].colorA = 0.01f; CHECK(cached(c, o, m).visible[0] == 1);
    o.faceData[0].colorR = o.faceData[0].colorG = o.faceData[0].colorB = 0;
    CHECK(cached(c, o, m).visible[0] == 0);
    o.texIdCount = 0; CHECK(cached(c, o, m).visible[0] == 1);
    o = plain; o.faceCount = 17; CHECK(!feedBuildMakeKey(o, pk));
    o = plain; o.texIdCount = 46; CHECK(!feedBuildMakeKey(o, pk));
    o = plain; o.renderMaterialCount = 17; CHECK(!feedBuildMakeKey(o, pk));
    o = plain; o.gltfOverrideCount = 17; CHECK(!feedBuildMakeKey(o, pk));
}

static void abiAndScope() {
    CHECK(feed_build_plan_abi() == 65536 + 276);
    uint32_t cfg[3] = {1, 1, 1};
    uint64_t st[FB_PLAN_STAT_COUNT]{};
    const uint8_t *got = nullptr, *ref = nullptr;
    uint32_t bytes = 99;
    CHECK(!feed_build_plan_begin(nullptr, 3));
    CHECK(!feed_build_plan_begin(cfg, 2));
    CHECK(feed_build_plan_begin(cfg, 3));
    CHECK(!feed_build_plan_begin(cfg, 3)); // no nested/reentrant scope
    CHECK(!feed_build_plan_end(st, 1, &got, &ref, &bytes));
    CHECK(bytes == 99);
    CHECK(feed_build_plan_end(st, FB_PLAN_STAT_COUNT, &got, &ref, &bytes));
    CHECK(bytes == 0 && st[FB_PLAN_ORACLE_ROWS] == 0);
    CHECK(feed_build_plan_begin(cfg, 3));
    FeedBuildPlan p{};
    feedBuildRecord(37, true, p, p);
    CHECK(feed_build_plan_end(st, FB_PLAN_STAT_COUNT, &got, &ref, &bytes));
    CHECK(bytes == 276 && std::memcmp(got, ref, bytes) == 0);
    CHECK(st[FB_PLAN_ORACLE_ROWS] == 1 && st[FB_PLAN_ORACLE_HITS] == 1);
    CHECK(feed_build_plan_begin(cfg, 3));
    feed_build_plan_cancel(); CHECK(!g_feedBuildScope.active);
}

int main() {
    keyAndHistory(); materialsAndGuards(); abiAndScope();
    std::printf("FEEDBUILD-PLAN: %d failed\n", failed);
    return failed ? 1 : 0;
}
