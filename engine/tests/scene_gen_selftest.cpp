/* scene-gen-selftest — lane A rung #2 step 1 (2026-09-24): the XformRec mirror + per-lid stamps.
 *
 * Drives the REAL scene store (scene_object_manager.cpp, no Vulkan) through randomized writer
 * sequences — new-lid insert, same-lid replace (incl. reparent), same-UUID-new-lid re-arrival
 * (orphan evict + child reparent), terse updates, content-only updates (textures, face data,
 * sound, gltf override), remove, removeBatch with the child CASCADE (the one writer that pushes
 * REMOVE before its erase), and clear — and after EVERY op checks, for every lid in range:
 *   presence(scene_get_xform) == presence(scene_get_object), and the row == projection of the
 *   live object, byte for byte;
 *   stamps: a terse on L moves only L's x; a content op on L moves L's c.
 * Every 50 ops it also runs the production oracle audit (mirror vs store + stamps vs rings)
 * and requires zero mismatches with non-vacuous coverage.
 *
 * `scene-gen-selftest negctl` arms OPENGIRL_SCENE_GEN_NEGCTL (victim at the 5th xform push)
 * and must see the oracle FIRE (mismatches > 0) — the anti-vacuity control. */
#include "scene_object_manager.h"
#include "scene_gen.h"

#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <random>
#include <vector>

static const uint32_t kLids = 160;
static std::mt19937 rng(20260924u);
static uint32_t g_fail = 0;
static uint64_t g_rowChecks = 0;

static uint32_t rnd(uint32_t n) { return (uint32_t)(rng() % n); }
static float rf() { return (float)(rng() % 20001) / 100.0f - 100.0f; }

static void makeUuid(uint32_t tag, uint8_t out[16]) {
    std::memset(out, 0, 16);
    std::memcpy(out, &tag, 4);
    out[15] = 0xA5;
}

/* uuid tag per lid (a re-arrival under a new lid moves the tag). */
static std::vector<uint32_t> g_tagOf(kLids + 1, 0);
static uint32_t g_nextTag = 1;

static void fillObj(CSceneObject& o, uint32_t lid, uint32_t tag) {
    std::memset(&o, 0, sizeof(o));
    o.localId = lid;
    makeUuid(tag, o.fullId);
    const uint32_t kind = rnd(10);
    o.pcode = kind == 0 ? 47 : 9;
    o.parentId = (kind >= 4 && lid > 1) ? 1 + rnd(kLids) : 0;
    if (o.parentId == lid) o.parentId = 0;
    o.state = (uint8_t)(o.parentId ? rnd(3) * 16 : 0);
    o.posX = rf(); o.posY = rf(); o.posZ = rf();
    o.rotX = rf(); o.rotY = rf(); o.rotZ = rf(); o.rotW = rf();
    o.scaleX = rf(); o.scaleY = rf(); o.scaleZ = rf();
    o.angVelX = rnd(3) == 0 ? rf() : 0.0f;
    o.faceCount = 1; o.texIdCount = 1;
    o.textureIDs[0][0] = (uint8_t)rnd(256);
}

static void project(const CSceneObject& o, SceneXformRec& r) {
    std::memset(&r, 0, sizeof(r));
    r.localId = o.localId; r.parentId = o.parentId; r.pcode = o.pcode; r.state = o.state;
    r._pad[0] = (uint8_t)((scene_animesh_marked(o.isSculpt, o.sculptType) ? SCENE_XF_ANIMESH : 0u) |
                          (scene_animesh_owner_draw(o.isSculpt, o.sculptType) ? SCENE_XF_ANIMESH_DRAW : 0u) |
                          ((o.gltfOverrideCount != 0 || o.renderMaterialCount != 0) ? SCENE_XF_MAYPBR : 0u));   /* ANIMESH mark + CLASS HIDE draw bit + LINKPBR-STEP2 may-PBR bit */
    r.posX = o.posX; r.posY = o.posY; r.posZ = o.posZ;
    r.rotX = o.rotX; r.rotY = o.rotY; r.rotZ = o.rotZ; r.rotW = o.rotW;
    r.scaleX = o.scaleX; r.scaleY = o.scaleY; r.scaleZ = o.scaleZ;
    r.angVelX = o.angVelX; r.angVelY = o.angVelY; r.angVelZ = o.angVelZ;
}

/* Step 2: the C3 content cache vs the aligned hydrate, same instant (single-threaded test). */
static SceneFatCache g_fc;
static uint64_t g_fcChecks = 0, g_fcMism = 0;
static void checkFatCache() {
    uint32_t ids[48];
    const uint32_t n = 1 + rnd(48);
    for (uint32_t i = 0; i < n; ++i) ids[i] = 1 + rnd(kLids + 64);   /* includes departed / never-seen lids */
    const CSceneObject* ptrs[48]; uint8_t fnd[48], fnd2[48];
    static CSceneObject fresh[48];
    g_fc.refresh(ids, n, ptrs, fnd);
    scene_hydrate_batch_aligned(ids, n, fresh, fnd2);
    for (uint32_t i = 0; i < n; ++i) {
        ++g_fcChecks;
        if (fnd[i] != fnd2[i] || std::memcmp(ptrs[i], &fresh[i], sizeof(CSceneObject)) != 0) ++g_fcMism;
    }
}

static void checkAll(const char* after, uint32_t step, bool quiet) {
    for (uint32_t lid = 1; lid <= kLids + 64; ++lid) {
        CSceneObject o; SceneXformRec x, p;
        const bool haveO = scene_get_object(lid, &o) != 0;
        const bool haveX = scene_get_xform(lid, &x, SC_GETOBJ_OTHER);
        ++g_rowChecks;
        if (haveO != haveX) {
            if (!quiet && g_fail < 10)
                std::printf("  MISM presence lid=%u store=%d mirror=%d after %s (step %u)\n", lid, haveO, haveX, after, step);
            ++g_fail; continue;
        }
        if (!haveO) continue;
        project(o, p);
        if (std::memcmp(&p, &x, sizeof(p)) != 0) {
            if (!quiet && g_fail < 10)
                std::printf("  MISM row lid=%u after %s (step %u)\n", lid, after, step);
            ++g_fail;
        }
    }
}

int main(int argc, char** argv) {
    const bool negctl = argc > 1 && std::strcmp(argv[1], "negctl") == 0;
    if (negctl) {
        _putenv("OPENGIRL_SCENE_GEN_NEGCTL=1");
        _putenv("OPENGIRL_SCENE_GEN_NEGCTL_AT=5");
    }
    if (!sceneXformEnabled()) { std::printf("[scene-gen] REFUSE: mirror disabled by env\n"); return 2; }
    sceneCopyWindowTick(0);   /* prints the witness banner: the switches this process sees */

    uint32_t nextNewLid = kLids + 1;   /* re-arrival lids above the base range */
    uint64_t audit[8] = {0};
    uint32_t stampFail = 0, ops[10] = {0};
    const uint32_t kSteps = negctl ? 3000 : 20000;
    for (uint32_t step = 0; step < kSteps; ++step) {
        const uint32_t op = rnd(100);
        const uint32_t lid = 1 + rnd(kLids);
        const char* name = "";
        if (op < 30) {                                   /* insert / same-lid replace */
            CSceneObject o;
            if (!g_tagOf[lid]) g_tagOf[lid] = g_nextTag++;
            fillObj(o, lid, g_tagOf[lid]);
            scene_insert(&o); name = "insert"; ops[0]++;
        } else if (op < 55) {                            /* terse */
            uint64_t c0 = 0, x0 = 0, c1 = 0, x1 = 0;
            const bool had = scene_get_lid_seq(lid, &c0, &x0);
            scene_update_terse(lid, rf(), rf(), rf(), 0, 0, 0, rf(), rf(), rf(), rf(),
                               rnd(2) ? rf() : 0.0f, 0.0f, 0.0f);
            if (had && !negctl) {
                scene_get_lid_seq(lid, &c1, &x1);
                if (!(x1 > x0 && c1 == c0)) ++stampFail;
            }
            name = "terse"; ops[1]++;
        } else if (op < 65) {                            /* content-only writers */
            CSceneObject o;
            if (scene_get_object(lid, &o)) {
                uint64_t c0 = 0, x0 = 0, c1 = 0, x1 = 0;
                const bool had = scene_get_lid_seq(lid, &c0, &x0);
                const uint32_t w = rnd(4);
                if (w == 0) { uint8_t t[32]; for (auto& b : t) b = (uint8_t)rnd(256); scene_update_texture_ids(o.fullId, t, 2); }
                else if (w == 1) { CTextureEntry te[2]; std::memset(te, 0, sizeof(te)); te[0].colorA = rf(); scene_update_face_data(o.fullId, te, 2); }
                else if (w == 2) { uint8_t s[16] = {1}; scene_update_sound(o.fullId, s, 0.5f, 1, 10.0f); }
                else { uint8_t g[16] = {2, (uint8_t)rnd(256)}; scene_update_gltf_override(lid, (uint8_t)rnd(3), g); }
                if (had && !negctl) {
                    scene_get_lid_seq(lid, &c1, &x1);
                    if (!(c1 >= c0 && x1 == x0)) ++stampFail;
                }
            }
            name = "content"; ops[2]++;
        } else if (op < 72) {                            /* same UUID, NEW lid: orphan evict + child reparent */
            if (g_tagOf[lid] && nextNewLid < kLids + 64) {
                CSceneObject o; fillObj(o, nextNewLid, g_tagOf[lid]);
                scene_insert(&o);
                g_tagOf[lid] = 0;
                ++nextNewLid;
            }
            name = "rearrive"; ops[3]++;
        } else if (op < 82) {                            /* remove */
            scene_remove(lid); name = "remove"; ops[4]++;
        } else if (op < 97) {                            /* removeBatch (cascade) */
            uint32_t ids[4]; for (auto& i : ids) i = 1 + rnd(kLids);
            scene_remove_batch(ids, 4); name = "removeBatch"; ops[5]++;
        } else if (op < 98) {
            scene_clear(); nextNewLid = kLids + 1; name = "clear"; ops[6]++;
        } else {
            name = "noop";
        }
        checkAll(name, step, negctl);
        checkFatCache();
        if (step % 50 == 49) sceneGenAuditNow(audit);
    }
    sceneGenAuditNow(audit);
    const uint64_t auditMism = audit[1] + audit[2] + audit[3] + audit[5];
    std::printf("[scene-gen] steps=%u ops(ins/terse/content/rearrive/rm/rmBatch/clear)=%u/%u/%u/%u/%u/%u/%u "
                "rowChecks=%llu rowMism=%u stampFail=%u audit rows=%llu mism=%llu missing=%llu extra=%llu "
                "stampCmp=%llu stampMism=%llu readCmp=%llu readMism=%llu\n",
                kSteps, ops[0], ops[1], ops[2], ops[3], ops[4], ops[5], ops[6],
                (unsigned long long)g_rowChecks, g_fail, stampFail,
                (unsigned long long)audit[0], (unsigned long long)audit[1], (unsigned long long)audit[2],
                (unsigned long long)audit[3], (unsigned long long)audit[4], (unsigned long long)audit[5],
                (unsigned long long)audit[6], (unsigned long long)audit[7]);
    std::printf("[scene-gen] fat cache: checks=%llu mism=%llu rows=%zu copies=%llu hits=%llu departed=%llu\n",
                (unsigned long long)g_fcChecks, (unsigned long long)g_fcMism, g_fc.rows(),
                (unsigned long long)g_fc.copiesCum, (unsigned long long)g_fc.hitsCum, (unsigned long long)g_fc.missCum);
    if (negctl) {
        const bool fired = g_fail > 0 && auditMism > 0;
        std::printf("[scene-gen] NEGCTL %s (row checks caught %u, audit caught %llu)\n",
                    fired ? "FIRES" : "DID NOT FIRE", g_fail, (unsigned long long)auditMism);
        return fired ? 0 : 1;
    }
    const bool vacuous = audit[0] == 0 || audit[4] == 0 || ops[5] == 0 || ops[1] == 0
                         || g_fc.hitsCum == 0 || g_fc.copiesCum == 0 || g_fc.missCum == 0;
    const bool pass = !vacuous && g_fail == 0 && stampFail == 0 && auditMism == 0 && g_fcMism == 0;
    std::printf("[scene-gen] %s\n", vacuous ? "REFUSE (no coverage)" : (pass ? "ALL PASS" : "FAIL"));
    return pass ? 0 : 1;
}
