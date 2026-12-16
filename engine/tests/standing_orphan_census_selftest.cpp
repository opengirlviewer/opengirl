/* Synthetic proof and microbenchmark for scene_get_store_orphans.
 *
 * This executable never initializes Vulkan.  It inserts a child whose parent
 * is absent, checks that the authoritative-store counter moves 0 -> 1, then
 * inserts the parent and checks that it heals 1 -> 0 without another child
 * update.  The final dense-store loop publishes the instrument's raw call cost
 * and its amortized per-frame cost at the production 1/300-frame cadence. */

#include "scene_object_manager.h"

#include <chrono>
#include <cstdio>
#include <cstring>

static CSceneObject makeObject(uint32_t lid, uint32_t parent, uint8_t state) {
    CSceneObject obj{};
    obj.localId = lid;
    obj.pcode = 9;
    obj.state = state;
    obj.parentId = parent;
    obj.scaleX = obj.scaleY = obj.scaleZ = 1.0f;
    obj.rotW = 1.0f;
    obj.fullId[12] = static_cast<uint8_t>(lid >> 24);
    obj.fullId[13] = static_cast<uint8_t>(lid >> 16);
    obj.fullId[14] = static_cast<uint8_t>(lid >> 8);
    obj.fullId[15] = static_cast<uint8_t>(lid);
    return obj;
}

int main() {
    scene_clear();
    CSceneOrphan rows[4]{};
    const uint32_t before = scene_get_store_orphans(rows, 4);

    CSceneObject child = makeObject(2002, 9001, 5);
    child.hasMeshID = 1;
    child.meshID[15] = 0x2a;
    scene_insert(&child);
    const uint32_t afterChild = scene_get_store_orphans(rows, 4);
    const bool identityOk = afterChild == 1 && rows[0].childId == 2002 &&
                            rows[0].missingParentId == 9001 &&
                            rows[0].state == 5 && rows[0].hasMeshID == 1 &&
                            rows[0].meshID[15] == 0x2a;

    CSceneObject parent = makeObject(9001, 0, 0);
    scene_insert(&parent);
    const uint32_t afterParent = scene_get_store_orphans(rows, 4);

    std::printf("[STORE-ORPHAN-SELFTEST] before=%u afterChild=%u "
                "child=%u missingParent=%u afterParent=%u identity=%s\n",
                before, afterChild, rows[0].childId, rows[0].missingParentId,
                afterParent, identityOk ? "PASS" : "FAIL");

    if (before != 0 || !identityOk || afterParent != 0) return 1;

    scene_clear();
    constexpr uint32_t kObjects = 5000;
    constexpr uint32_t kOrphans = 64;
    constexpr uint32_t kIters = 2000;
    for (uint32_t i = 1; i <= kObjects; ++i) {
        CSceneObject obj = makeObject(i, i <= kOrphans ? 900000u + i : 0u,
                                      i <= kOrphans ? 5 : 0);
        scene_insert(&obj);
    }
    uint64_t observed = 0;
    const auto t0 = std::chrono::steady_clock::now();
    for (uint32_t i = 0; i < kIters; ++i) {
        observed += scene_get_store_orphans(nullptr, 0);
    }
    const auto t1 = std::chrono::steady_clock::now();
    const double totalUs =
        std::chrono::duration<double, std::micro>(t1 - t0).count();
    const double meanUs = totalUs / static_cast<double>(kIters);
    std::printf("[STORE-ORPHAN-BENCH] objects=%u orphans=%u iterations=%u "
                "observed=%llu meanCallUs=%.3f amortizedUsPerFrame=%.6f\n",
                kObjects, kOrphans, kIters,
                static_cast<unsigned long long>(observed), meanUs, meanUs / 300.0);
    return observed == static_cast<uint64_t>(kOrphans) * kIters ? 0 : 2;
}
