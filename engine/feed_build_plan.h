/* FEEDBUILD-PLAN (2026-09-05). Exact-key cache for the 16-face prefix of
 * draw_builder.cpp::skipUntextured, after face-data fallback. Our existing
 * isFaceInvisible/getFaceTextureUUID functions remain the only plan producer.
 * No texture handle, transform, draw, or residency verdict is cached.
 *
 * PIN contract (one class per node):
 *   key capture + cache access/invalidation: PIN_RENDER (render-owned state);
 *   legacy plan calculation: PIN_RENDER (reads the render-owned material table);
 *   plan consumption: PIN_RENDER (live texture lookups, credits, held requests);
 *   oracle capture + Haskell byte comparison/witness: PIN_RENDER.
 * No node moves threads, no pool dispatch, no Haskell thunk crosses a lane.
 * The downstream ordered draw/material/graph operations are unchanged.
 *
 * A key contains EVERY object byte read by the producer, including RGB (the
 * black-face rule), alpha, raw textures, sparse overrides and material IDs.
 * Inactive array tails may cause extra misses, never false hits. Geometry and
 * identity are not producer inputs. Material upsert/erase invalidate the epoch
 * for keys with render materials. Collisions replace a slot; memcmp, never a
 * digest, decides equality. Storage is bounded and contains no GPU resources.
 */
#ifndef FEED_BUILD_PLAN_H
#define FEED_BUILD_PLAN_H

#include "scene_object_manager.h"
#include <cstddef>
#include <cstdint>
#include <vector>

#pragma pack(push, 1)
struct FeedBuildKey {
    uint8_t faceCount, texIdCount, overrideCount, materialCount;
    uint8_t textures[SCENE_MAX_FACES][16];
    uint8_t rgba[SCENE_MAX_FACES][16]; // raw Float bits, R/G/B/A; no FP arithmetic
    uint8_t overrideFaces[SCENE_MAX_FACES], overrideIds[SCENE_MAX_FACES][16];
    uint8_t materialFaces[SCENE_MAX_FACES], materialIds[SCENE_MAX_FACES][16];
};
struct FeedBuildPlan {
    uint8_t visible[SCENE_MAX_FACES];
    uint8_t textures[SCENE_MAX_FACES][16]; // invisible slots are zero
};
struct FeedBuildOracleRow {
    uint32_t lid;
    FeedBuildPlan plan;
};
#pragma pack(pop)

bool feedBuildMakeKey(const CSceneObject& obj, FeedBuildKey& key);

class FeedBuildPlanCache {
public:
    static constexpr size_t slotCount = 4096;
    // PIN_RENDER: lookup never allocates. insert allocates the bounded arena once.
    const FeedBuildPlan* lookup(uint32_t lid, const FeedBuildKey& key) const;
    const FeedBuildPlan* insert(uint32_t lid, const FeedBuildKey& key,
                               const FeedBuildPlan& plan);
    void invalidateMaterials();
    void clear();
private:
    struct Entry {
        FeedBuildKey key;
        FeedBuildPlan plan;
        uint64_t materialEpoch = 0;
        uint32_t lid = 0;
        bool valid = false;
    };
    static size_t slot(uint32_t lid) { return (lid * 2654435761u) % slotCount; }
    uint64_t epochFor(const FeedBuildKey& key) const {
        return key.materialCount ? materialEpoch_ : 0;
    }
    std::vector<Entry> slots_;
    uint64_t materialEpoch_ = 1;
};

// PIN_RENDER: scope is one retained non-rigged build, armed by FeedBuildFFI.
enum {
    FB_PLAN_CALLS, FB_PLAN_HITS, FB_PLAN_MISSES, FB_PLAN_REFUSED,
    FB_PLAN_ORACLE_ROWS, FB_PLAN_ORACLE_HITS, FB_PLAN_GATE_NS,
    FB_PLAN_ORACLE_NS, FB_PLAN_PROFILE, FB_PLAN_STAT_COUNT
};
struct FeedBuildScope {
    bool active = false, enabled = false, oracle = false, profile = false;
    uint64_t stats[FB_PLAN_STAT_COUNT]{};
    std::vector<FeedBuildOracleRow> got, reference;
};
extern FeedBuildPlanCache g_feedBuildPlanCache;
extern FeedBuildScope g_feedBuildScope;
uint64_t feedBuildNowNs();
void feedBuildRecord(uint32_t lid, bool hit, const FeedBuildPlan& got,
                     const FeedBuildPlan& reference);

// Sampled WHOLE skipUntextured timing, identical bracket in ON and OFF arms.
// Oracle capture is timed separately and subtracted when the sample is read.
struct FeedBuildGateTimer {
    bool timed;
    uint64_t start;
    FeedBuildGateTimer() : timed(g_feedBuildScope.active && g_feedBuildScope.profile),
                          start(timed ? feedBuildNowNs() : 0) {}
    ~FeedBuildGateTimer() {
        if (timed) g_feedBuildScope.stats[FB_PLAN_GATE_NS] += feedBuildNowNs() - start;
    }
};

extern "C" {
// Versioned, length-checked ABI. Config words: enabled, oracle, profile.
SCENE_API uint32_t feed_build_plan_abi(); // version 1, sizeof oracle row in low 16 bits
SCENE_API uint32_t feed_build_plan_begin(const uint32_t* config, uint32_t count);
// Pointers stay valid until the next begin; caller copies before another build.
// Stats are copied only for the exact count; the output byte arrays are paired.
SCENE_API uint32_t feed_build_plan_end(uint64_t* stats, uint32_t count,
    const uint8_t** got, const uint8_t** reference, uint32_t* bytes);
SCENE_API void feed_build_plan_cancel();
}
#endif
