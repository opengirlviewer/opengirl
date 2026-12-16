#include "feed_build_plan.h"

#include <chrono>
#include <cstring>
#include <limits>
#include <type_traits>

static_assert(SCENE_MAX_FACES == 16, "FeedBuild ABI requires 16 faces");
static_assert(sizeof(FeedBuildKey) == 1060, "key must have no padding");
static_assert(sizeof(FeedBuildPlan) == 272, "plan must have no padding");
static_assert(sizeof(FeedBuildOracleRow) == 276, "Haskell copies 276-byte rows");
static_assert(std::is_trivially_copyable<FeedBuildPlan>::value, "byte identity");

FeedBuildPlanCache g_feedBuildPlanCache;
FeedBuildScope g_feedBuildScope;

bool feedBuildMakeKey(const CSceneObject& obj, FeedBuildKey& key) {
    if (obj.faceCount > SCENE_MAX_FACES || obj.texIdCount > SCENE_MAX_TEX_IDS
        || obj.gltfOverrideCount > SCENE_MAX_FACES
        || obj.renderMaterialCount > SCENE_MAX_FACES) return false;
    key.faceCount = obj.faceCount;
    key.texIdCount = obj.texIdCount;
    key.overrideCount = obj.gltfOverrideCount;
    key.materialCount = obj.renderMaterialCount;
    // fi is always [0,16), so texture slots 16..44 are never read by this plan.
    std::memcpy(key.textures, obj.textureIDs, sizeof(key.textures));
    for (size_t fi = 0; fi < SCENE_MAX_FACES; ++fi)
        std::memcpy(key.rgba[fi], &obj.faceData[fi].colorR, 16);
    std::memcpy(key.overrideFaces, obj.gltfOverrideFaces, sizeof(key.overrideFaces));
    std::memcpy(key.overrideIds, obj.gltfOverrideUUIDs, sizeof(key.overrideIds));
    std::memcpy(key.materialFaces, obj.renderMaterialFaces, sizeof(key.materialFaces));
    std::memcpy(key.materialIds, obj.renderMaterialUUIDs, sizeof(key.materialIds));
    return true;
}

const FeedBuildPlan* FeedBuildPlanCache::lookup(uint32_t lid, const FeedBuildKey& key) const {
    if (slots_.empty()) return nullptr;
    const Entry& e = slots_[slot(lid)];
    if (!e.valid || e.lid != lid || e.materialEpoch != epochFor(key)
        || std::memcmp(&e.key, &key, sizeof(key)) != 0) return nullptr;
    return &e.plan;
}

const FeedBuildPlan* FeedBuildPlanCache::insert(uint32_t lid, const FeedBuildKey& key,
                                              const FeedBuildPlan& plan) {
    if (slots_.empty()) slots_.resize(slotCount);
    Entry& e = slots_[slot(lid)];
    std::memcpy(&e.key, &key, sizeof(key));
    std::memcpy(&e.plan, &plan, sizeof(plan));
    e.lid = lid;
    e.materialEpoch = epochFor(key);
    e.valid = true;
    return &e.plan;
}

void FeedBuildPlanCache::invalidateMaterials() {
    // Called after both material-table mutators, including erase-to-TE fallback.
    if (++materialEpoch_ == 0) { clear(); materialEpoch_ = 1; }
}

void FeedBuildPlanCache::clear() {
    for (Entry& e : slots_) e.valid = false;
}

uint64_t feedBuildNowNs() {
    return static_cast<uint64_t>(std::chrono::duration_cast<std::chrono::nanoseconds>(
        std::chrono::steady_clock::now().time_since_epoch()).count());
}

void feedBuildRecord(uint32_t lid, bool hit, const FeedBuildPlan& got,
                     const FeedBuildPlan& reference) {
    FeedBuildOracleRow row;
    row.lid = lid;
    std::memcpy(&row.plan, &got, sizeof(got));
    g_feedBuildScope.got.push_back(row);
    std::memcpy(&row.plan, &reference, sizeof(reference));
    g_feedBuildScope.reference.push_back(row);
    ++g_feedBuildScope.stats[FB_PLAN_ORACLE_ROWS];
    if (hit) ++g_feedBuildScope.stats[FB_PLAN_ORACLE_HITS];
}

extern "C" {
SCENE_API uint32_t feed_build_plan_abi() { return (1u << 16) | sizeof(FeedBuildOracleRow); }

SCENE_API uint32_t feed_build_plan_begin(const uint32_t* config, uint32_t count) {
    if (!config || count != 3 || g_feedBuildScope.active) return 0;
    auto& s = g_feedBuildScope;
    s.enabled = config[0] != 0;
    s.oracle = s.enabled && config[1] != 0;
    s.profile = config[2] != 0;
    std::memset(s.stats, 0, sizeof(s.stats));
    s.stats[FB_PLAN_PROFILE] = s.profile ? 1 : 0;
    s.got.clear(); s.reference.clear();
    s.active = true;
    return 1;
}

SCENE_API uint32_t feed_build_plan_end(uint64_t* stats, uint32_t count,
    const uint8_t** got, const uint8_t** reference, uint32_t* bytes) {
    auto& s = g_feedBuildScope;
    if (!s.active || !stats || count != FB_PLAN_STAT_COUNT || !got || !reference || !bytes)
        return 0;
    const size_t n = s.got.size();
    if (n != s.reference.size()
        || n > std::numeric_limits<uint32_t>::max() / sizeof(FeedBuildOracleRow)) return 0;
    if (s.profile && s.stats[FB_PLAN_GATE_NS] < s.stats[FB_PLAN_ORACLE_NS]) return 0;
    std::memcpy(stats, s.stats, sizeof(s.stats));
    // Only oracle work inside the sampled gate is subtracted from that gate.
    if (s.profile) stats[FB_PLAN_GATE_NS] -= s.stats[FB_PLAN_ORACLE_NS];
    *got = reinterpret_cast<const uint8_t*>(s.got.data());
    *reference = reinterpret_cast<const uint8_t*>(s.reference.data());
    *bytes = static_cast<uint32_t>(n * sizeof(FeedBuildOracleRow));
    s.active = false;
    return 1;
}

SCENE_API void feed_build_plan_cancel() { g_feedBuildScope.active = false; }
}
