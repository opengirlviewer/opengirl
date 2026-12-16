/* [LIGHTDEPTH] lane-BUG 2026-11-26: attach-live depth selftest (Envy SCOPE GO 17:1x + 17:2x).
 * scene_attach_live_world_pos_batch ([GPLT] L1a) must equal the per-lid scene_attach_live_world_pos bit for bit at
 * every depth, and the per-lid call must compose exactly up to kAttachLiveMaxParents (scene_resolve.cpp, 16) levels
 * below the avatar. Drives the C API only (seat-keep-selftest's link set, no Vulkan, no renderer).
 *
 * Level L = parent hops from a lid up to its avatar (the attachment root is level 1). Cases (scene_clear() between):
 *   shared      one chain of 17 prims under one avatar; the batch asks every level 1..17, so its gather also holds
 *               the avatar for the level-17 lid (the per-lid gather does not).
 *   shared_rev  the same scene, the batch lids in reverse order.
 *   separate    17 chains under the same avatar, depths 1..17; only each chain's tip is asked.
 * Checks per case: per-lid ok at levels 1..16 and not at 17; batch row == per-lid row (ok flag + the 3 floats' bits)
 * at every level; batch return == per-lid ok count; per-lid ok count == 16; the composed positions are distinct.
 * --negctl-cap4: the batch rows at level > 4 are set to ok=0 after the call (the pre-fix '> 4' refusal), so the
 * batch == per-lid check must FAIL at levels 5..16. Exit: 0 = every check PASS; 1 = a check FAILED; 2 = harness. */

#include "scene_object_manager.h"
#include "scene_resolve.h"

#include <cstdio>
#include <cstring>
#include <vector>

static const uint8_t  kPrim = 9;
static const uint8_t  kAvatar = 47;
static const uint8_t  kStateSkull = 0x20;    /* attachment id 2 (state nibbles swapped); not a HUD point */
static const int      kMaxParents = 16;      /* scene_resolve.cpp kAttachLiveMaxParents (Haskell twin: 16 too) */
static const int      kLevels = kMaxParents + 1;
static const uint32_t kFrame = 7;
static const uint32_t kAv = 1000;

static int  g_pass = 0;
static int  g_fail = 0;
static bool g_harness = true;
static bool g_negctl = false;

static CSceneObject makeObject(uint32_t lid, uint8_t pcode, uint32_t parent, uint8_t state,
                               float x, float y, float z, float qz = 0.0f, float qw = 1.0f) {
    CSceneObject obj{};
    obj.localId = lid;
    obj.pcode = pcode;
    obj.state = state;
    obj.parentId = parent;
    obj.posX = x;
    obj.posY = y;
    obj.posZ = z;
    obj.rotZ = qz;
    obj.rotW = qw;
    obj.scaleX = obj.scaleY = obj.scaleZ = 1.0f;
    obj.fullId[0] = 0x1d;
    obj.fullId[1] = 0xe9;
    obj.fullId[12] = static_cast<uint8_t>(lid >> 24);
    obj.fullId[13] = static_cast<uint8_t>(lid >> 16);
    obj.fullId[14] = static_cast<uint8_t>(lid >> 8);
    obj.fullId[15] = static_cast<uint8_t>(lid);
    return obj;
}

static void check(const char* cs, const char* what, int level, bool ok) {
    if (level > 0) std::printf("[LIGHTDEPTH-T] case=%s check=%s level=%d %s\n", cs, what, level, ok ? "PASS" : "FAIL");
    else std::printf("[LIGHTDEPTH-T] case=%s check=%s %s\n", cs, what, ok ? "PASS" : "FAIL");
    if (ok) ++g_pass; else ++g_fail;
}

static void insertAll(const std::vector<CSceneObject>& objs, const char* cs) {
    for (const CSceneObject& o : objs) scene_insert(&o);
    for (const CSceneObject& o : objs) {
        CSceneObject got{};
        if (scene_get_object(o.localId, &got) == 0 || got.parentId != o.parentId) {
            std::printf("[LIGHTDEPTH-T] case=%s HARNESS lid=%u missing or wrong parent after insert\n", cs, o.localId);
            g_harness = false;
        }
    }
}

static void bindAvatar() {
    const float root7[7] = { 128.0f, 96.0f, 22.5f, 0.0f, 0.0f, 0.38268343f, 0.92387953f };  /* 45 deg about z */
    const uint32_t av = kAv;
    scene_attach_live_bind(kFrame, &av, root7, nullptr, 1);   /* no joint buffer: the pelvis-offset path */
}

/* A chain of `depth` prims under kAv: level 1 = the attachment root (state = skull), each child offset + turned. */
static void addChain(std::vector<CSceneObject>& objs, uint32_t lid0, int depth) {
    uint32_t parent = kAv;
    for (int lv = 1; lv <= depth; ++lv) {
        const uint32_t lid = lid0 + (uint32_t)lv;
        objs.push_back(makeObject(lid, kPrim, parent, lv == 1 ? kStateSkull : 0,
                                  0.05f, 0.02f * (float)lv, 0.10f, 0.08715574f, 0.99619470f));  /* 10 deg about z */
        parent = lid;
    }
}

/* lids[i] sits at levels[i]. */
static void runCase(const char* cs, const std::vector<uint32_t>& lids, const std::vector<int>& levels) {
    const uint32_t n = (uint32_t)lids.size();
    std::vector<uint8_t> okS(n, 0);
    std::vector<float>   posS(3 * (size_t)n, 0.0f);
    uint32_t nS = 0;
    for (uint32_t i = 0; i < n; ++i) {
        okS[i] = scene_attach_live_world_pos(kFrame, lids[i], &posS[3 * (size_t)i]) != 0 ? 1 : 0;
        nS += okS[i];
    }
    std::vector<uint8_t> okB(n, 0xEE);
    std::vector<float>   posB(3 * (size_t)n, 0.0f);
    uint32_t nB = scene_attach_live_world_pos_batch(kFrame, lids.data(), n, posB.data(), okB.data());
    if (g_negctl) {
        for (uint32_t i = 0; i < n; ++i)
            if (levels[i] > 4 && okB[i] == 1) { okB[i] = 0; --nB; }
    }
    for (uint32_t i = 0; i < n; ++i) {
        const int lv = levels[i];
        check(cs, "single_reach", lv, okS[i] == (lv <= kMaxParents ? 1 : 0));
        const bool same = okB[i] == okS[i]
                       && (okS[i] == 0
                           || std::memcmp(&posB[3 * (size_t)i], &posS[3 * (size_t)i], 3 * sizeof(float)) == 0);
        if (!same)
            std::printf("[LIGHTDEPTH-T] case=%s level=%d lid=%u single ok=%u (%.6f,%.6f,%.6f)"
                        " batch ok=%u (%.6f,%.6f,%.6f)\n",
                        cs, lv, lids[i], (unsigned)okS[i], posS[3 * i], posS[3 * i + 1], posS[3 * i + 2],
                        (unsigned)okB[i], posB[3 * i], posB[3 * i + 1], posB[3 * i + 2]);
        check(cs, "batch_eq_single", lv, same);
    }
    std::printf("[LIGHTDEPTH-T] case=%s rows=%u single_ok=%u batch_ok=%u\n", cs, n, nS, nB);
    check(cs, "batch_count_eq_single", 0, nB == nS);
    check(cs, "single_count_eq_cap", 0, nS == (uint32_t)kMaxParents);
    bool distinct = true;
    for (uint32_t i = 0; i < n; ++i)
        for (uint32_t j = i + 1; j < n; ++j)
            if (okS[i] && okS[j] && std::memcmp(&posS[3 * (size_t)i], &posS[3 * (size_t)j], 3 * sizeof(float)) == 0)
                distinct = false;
    check(cs, "distinct_positions", 0, distinct);
}

static void caseShared(bool reversed) {
    const char* cs = reversed ? "shared_rev" : "shared";
    scene_clear();
    std::vector<CSceneObject> objs;
    objs.push_back(makeObject(kAv, kAvatar, 0, 0, 128.0f, 96.0f, 22.5f));
    addChain(objs, 2000, kLevels);
    insertAll(objs, cs);
    bindAvatar();
    std::vector<uint32_t> lids;
    std::vector<int> levels;
    for (int lv = 1; lv <= kLevels; ++lv) { lids.push_back(2000u + (uint32_t)lv); levels.push_back(lv); }
    if (reversed) {
        std::vector<uint32_t> rl(lids.rbegin(), lids.rend());
        std::vector<int> rv(levels.rbegin(), levels.rend());
        lids.swap(rl);
        levels.swap(rv);
    }
    runCase(cs, lids, levels);
}

static void caseSeparate() {
    const char* cs = "separate";
    scene_clear();
    std::vector<CSceneObject> objs;
    objs.push_back(makeObject(kAv, kAvatar, 0, 0, 128.0f, 96.0f, 22.5f));
    std::vector<uint32_t> lids;
    std::vector<int> levels;
    for (int d = 1; d <= kLevels; ++d) {
        const uint32_t lid0 = 3000u + 100u * (uint32_t)d;
        addChain(objs, lid0, d);
        lids.push_back(lid0 + (uint32_t)d);
        levels.push_back(d);
    }
    insertAll(objs, cs);
    bindAvatar();
    runCase(cs, lids, levels);
}

int main(int argc, char** argv) {
    for (int i = 1; i < argc; ++i)
        if (std::strcmp(argv[i], "--negctl-cap4") == 0) g_negctl = true;
    caseShared(false);
    caseShared(true);
    caseSeparate();
    std::printf("[LIGHTDEPTH-T] SUMMARY pass=%d fail=%d harness=%s negctl=%d\n", g_pass, g_fail,
                g_harness ? "OK" : "FAIL", g_negctl ? 1 : 0);
    if (!g_harness) {
        std::printf("FAIL attach-live depth selftest: harness\n");
        std::fflush(stdout);
        return 2;
    }
    if (g_fail != 0) {
        std::printf("FAIL attach-live depth selftest%s: %d of %d checks failed\n", g_negctl ? " (--negctl-cap4)" : "",
                    g_fail, g_pass + g_fail);
        std::fflush(stdout);
        return 1;
    }
    std::printf("PASS attach-live depth selftest: %d checks, batch == per-lid at levels 1..%d, per-lid reach %d\n",
                g_pass, kLevels, kMaxParents);
    std::fflush(stdout);
    return 0;
}
