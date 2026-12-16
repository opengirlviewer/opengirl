/* R2 (scSnap) Vulkan-free fixture for scene_snapshot_advance — INCLUDING the F1
 * crash-rail fixture at the view level.
 *
 * The harness carries a small C++ model of the Haskell application (blueprint §5.6):
 *   hsApply     = the OpenGirl.hs dispatcher: replaceAll ⇒ rebuild from empty; delta ⇒
 *                 delete outRemoved, then one row per lid (kind 3 patches transform
 *                 bytes into the cached record exactly as peekTransformUpdate does;
 *                 kinds 1/2/4 rebuild the record = "marshalSlot");
 *   legacyBlock = full marshal from the store (scene_get_nearby_objects) — what the
 *                 caller runs on refusal / mode 6.
 * F1 INVARIANT (checked after EVERY applied frame): sceneDirtyRef ⊇ {lids whose record
 * was rebuilt by marshalSlot this frame} OR Nothing. Mode 5 must yield Just emitSet
 * (never Just ∅): "mode 5 emits k rows ⇒ the dirty set names k lids".
 *
 * Also covered: modes 0/1/3/2/2'/4/5/6, overlap kinds (ADD+XFORM ⇒ one full row),
 * non-κ arrival rule (touched-only admission), drawDist as an anchor input (F3),
 * overflow ⇒ replaceAll, clear ⇒ epoch ⇒ replaceAll with nRows=0, the §3.8 refusal
 * sequence (transient entrant / legacy fallback / remove / replaceAll), mode-4 refusal
 * ⇒ mode 6 until clear, the owner-thread pin (F6), the seam protocol (a)-(e) via the
 * test-only seam hook, the parallel P2/P3 path with the R3 serial-shadow oracle, and
 * the A-S oracle (all mismatch counters must stay 0). */

#include "scene_object_manager.h"

#include <cstdint>
#include <algorithm>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <map>
#include <set>
#include <thread>
#include <vector>

static constexpr uint32_t CAP  = 4096;
static constexpr uint32_t RING = 32768;

static std::vector<CSceneObject> g_rows(CAP), g_oracle(CAP), g_whole(CAP);
static std::vector<uint8_t>      g_kinds(CAP);
static std::vector<uint32_t>     g_removed(CAP);
static uint64_t                  g_cnt[SCSNAP_COUNT];

static int g_fails = 0;
#define CHECK(cond, code) do { if (!(cond)) { \
        std::printf("[scsnap-r2] FAIL code %d (line %d)\n", (code), __LINE__); \
        ++g_fails; } } while (0)
#define REQUIRE(cond, code) do { if (!(cond)) { \
        std::printf("[scsnap-r2] FATAL code %d (line %d)\n", (code), __LINE__); \
        return (code); } } while (0)

static void readCnt() { scene_snapshot_counters(g_cnt, SCSNAP_COUNT); }

static CSceneObject makeObject(uint32_t lid, float x, uint32_t parent = 0, uint8_t pcode = 9) {
    CSceneObject obj{};
    obj.localId = lid;
    obj.fullId[12] = static_cast<uint8_t>(lid >> 24);
    obj.fullId[13] = static_cast<uint8_t>(lid >> 16);
    obj.fullId[14] = static_cast<uint8_t>(lid >> 8);
    obj.fullId[15] = static_cast<uint8_t>(lid);
    obj.pcode = pcode;
    obj.parentId = parent;
    obj.posX = x;
    obj.rotW = 1.0f;
    obj.scaleX = obj.scaleY = obj.scaleZ = 1.0f;
    return obj;
}
static void ins(uint32_t lid, float x, uint32_t parent = 0, uint8_t pcode = 9) {
    CSceneObject o = makeObject(lid, x, parent, pcode);
    scene_insert(&o);
}
static void terse(uint32_t lid, float x) {
    scene_update_terse(lid, x, 0.0f, 0.0f,  0.0f, 0.0f, 0.0f,  0.0f, 0.0f, 0.0f, 1.0f,  0.0f, 0.0f, 0.0f);
}
static void gain(uint32_t lid, float g) {
    CSceneObject o = makeObject(lid, 0.0f);
    scene_update_sound_gain(o.fullId, g);
}

/* ---- the Haskell-view model ---- */
struct HsView { std::map<uint32_t, CSceneObject> rec; };
struct Applied {
    bool legacy = false, dirtyNothing = false;
    std::set<uint32_t> dirty, rebuilt, arrived;
    uint32_t mode = 0; uint8_t rc = 0; CSceneSnapMeta meta{};
};

struct Cam { float x = 0.f, y = 0.f, z = 0.f, dd = 100.f; };
static Cam g_cam;
static std::vector<uint32_t> g_hud;
static bool g_oracleThis = false;

static void legacyBlock(HsView& v) {
    const uint32_t n = scene_get_nearby_objects(g_cam.x, g_cam.y, g_cam.z, g_cam.dd, g_whole.data(), CAP);
    v.rec.clear();
    for (uint32_t i = 0; i < n; ++i) v.rec[g_whole[i].localId] = g_whole[i];
}

static Applied advance(HsView& v, bool forceFull = false, uint32_t rowCap = CAP, uint32_t removeCap = CAP) {
    Applied a;
    a.rc = scene_snapshot_advance(g_cam.x, g_cam.y, g_cam.z, g_cam.dd,
                                  forceFull ? 1 : 0, /*slimObjects*/ 1,
                                  g_hud.empty() ? nullptr : g_hud.data(), (uint32_t)g_hud.size(),
                                  g_rows.data(), g_kinds.data(), rowCap,
                                  g_removed.data(), removeCap,
                                  g_oracleThis ? g_oracle.data() : nullptr, CAP, &a.meta);
    a.mode = a.meta.mode;
    if (a.rc == 0 || a.mode == 6) {
        a.legacy = true; a.dirtyNothing = true;
        legacyBlock(v);
        for (const auto& kv : v.rec) a.rebuilt.insert(kv.first);
        return a;
    }
    if (a.meta.replaceAll) {
        std::set<uint32_t> old; for (const auto& kv : v.rec) old.insert(kv.first);
        v.rec.clear();
        for (uint32_t i = 0; i < a.meta.nRows; ++i) {
            const uint32_t lid = g_rows[i].localId;
            v.rec[lid] = g_rows[i]; a.rebuilt.insert(lid);
            if (!old.count(lid)) a.arrived.insert(lid);
        }
        a.dirtyNothing = true;
        return a;
    }
    const bool kappa = (a.mode == 2 || a.mode == 7);
    for (uint32_t k = 0; k < a.meta.nRemoved; ++k) v.rec.erase(g_removed[k]);
    for (uint32_t i = 0; i < a.meta.nRows; ++i) {
        const uint32_t lid = g_rows[i].localId;
        const uint8_t kind = g_kinds[i];
        if (kind == 3) {
            auto it = v.rec.find(lid);
            if (it == v.rec.end()) { v.rec[lid] = g_rows[i]; a.rebuilt.insert(lid); }   /* F4: xformMissing ⇒ full */
            else {
                uint8_t* d = reinterpret_cast<uint8_t*>(&it->second);
                const uint8_t* s = reinterpret_cast<const uint8_t*>(&g_rows[i]);
                std::memcpy(d + 32, s + 32, 28);   /* pos + rot  (peekTransformUpdate) */
                std::memcpy(d + 72, s + 72, 24);   /* vel + angvel */
            }
        } else {
            v.rec[lid] = g_rows[i]; a.rebuilt.insert(lid);
            if (kind == 1) a.arrived.insert(lid);
            if (kind == 1 || kind == 2) a.dirty.insert(lid);
        }
    }
    a.dirtyNothing = kappa;   /* κ frames publish Nothing until R4 */
    return a;
}

/* F1: every marshalSlot-rebuilt lid is in the dirty set, or the dirty set is Nothing. */
static bool f1Holds(const Applied& a) {
    if (a.dirtyNothing) return true;
    for (uint32_t l : a.rebuilt) if (!a.dirty.count(l)) return false;
    return true;
}

static bool viewEqualsWholesale(const HsView& v) {
    const uint32_t n = scene_get_nearby_objects(g_cam.x, g_cam.y, g_cam.z, g_cam.dd, g_whole.data(), CAP);
    if (n != v.rec.size()) { std::printf("  view=%zu wholesale=%u\n", v.rec.size(), n); return false; }
    for (uint32_t i = 0; i < n; ++i) {
        auto it = v.rec.find(g_whole[i].localId);
        if (it == v.rec.end()) { std::printf("  missing lid %u\n", g_whole[i].localId); return false; }
        if (std::memcmp(&it->second, &g_whole[i], sizeof(CSceneObject)) != 0) { std::printf("  bytes differ lid %u\n", g_whole[i].localId); return false; }
    }
    return true;
}
static bool viewIs(const HsView& v, std::set<uint32_t> want) {
    std::set<uint32_t> have; for (const auto& kv : v.rec) have.insert(kv.first);
    if (have != want) { std::printf("  view {"); for (uint32_t l : have) std::printf("%u ", l); std::printf("} want {"); for (uint32_t l : want) std::printf("%u ", l); std::printf("}\n"); return false; }
    for (const auto& kv : v.rec) {
        CSceneObject o{};
        if (!scene_get_object(kv.first, &o)) { std::printf("  lid %u not in store\n", kv.first); return false; }
        if (std::memcmp(&o, &kv.second, sizeof(CSceneObject)) != 0) { std::printf("  stale bytes lid %u\n", kv.first); return false; }
    }
    return true;
}
static bool oracleMatchesView(const HsView& v, const Applied& a) {
    if (a.meta.oracleFrame != 1) { std::printf("  oracleFrame=%u\n", a.meta.oracleFrame); return false; }
    if (a.meta.nOracle != v.rec.size()) { std::printf("  nOracle=%u view=%zu\n", a.meta.nOracle, v.rec.size()); return false; }
    uint32_t k = 0;
    for (const auto& kv : v.rec) {
        if (g_oracle[k].localId != kv.first) return false;
        if (std::memcmp(&g_oracle[k], &kv.second, sizeof(CSceneObject)) != 0) return false;
        ++k;
    }
    return true;
}
static bool oraclesClean() {
    readCnt();
    const bool ok = g_cnt[SCSNAP_MEMBER_MISMATCH] == 0 && g_cnt[SCSNAP_ROW_MISMATCH] == 0
                 && g_cnt[SCSNAP_COMMITTED_MISMATCH] == 0 && g_cnt[SCSNAP_EXPORT_MISMATCH] == 0
                 && g_cnt[SCSNAP_TRANSITION_MISMATCH] == 0 && g_cnt[SCSNAP_KAPPA_MEMBER_MISMATCH] == 0
                 && g_cnt[SCSNAP_SEAM_ACCEPT_DISAGREEMENT] == 0 && g_cnt[SCSNAP_MODE4_CLOSURE_MISMATCH] == 0
                 && g_cnt[SCSNAP_PAR_MISMATCH] == 0 && g_cnt[SCSNAP_ENTRANT_ABSENT] == 0
                 && g_cnt[SCSNAP_TOUCHED_ABSENT] == 0;
    if (!ok) std::printf("  member=%llu row=%llu committed=%llu export=%llu transition=%llu kappa=%llu seamDis=%llu mode4=%llu par=%llu entrantAbs=%llu touchedAbs=%llu\n",
        (unsigned long long)g_cnt[SCSNAP_MEMBER_MISMATCH], (unsigned long long)g_cnt[SCSNAP_ROW_MISMATCH],
        (unsigned long long)g_cnt[SCSNAP_COMMITTED_MISMATCH], (unsigned long long)g_cnt[SCSNAP_EXPORT_MISMATCH],
        (unsigned long long)g_cnt[SCSNAP_TRANSITION_MISMATCH], (unsigned long long)g_cnt[SCSNAP_KAPPA_MEMBER_MISMATCH],
        (unsigned long long)g_cnt[SCSNAP_SEAM_ACCEPT_DISAGREEMENT], (unsigned long long)g_cnt[SCSNAP_MODE4_CLOSURE_MISMATCH],
        (unsigned long long)g_cnt[SCSNAP_PAR_MISMATCH], (unsigned long long)g_cnt[SCSNAP_ENTRANT_ABSENT],
        (unsigned long long)g_cnt[SCSNAP_TOUCHED_ABSENT]);
    return ok;
}

/* seam hooks (TEST ONLY) */
static void hookTerse202Out() { terse(202, 300.0f); }
static void hookRemove203()   { scene_remove(203); }
static void hookTerse203()    { terse(203, 1.5f); }
static void hookInsert205()   { ins(205, 40.0f); }
static void hookGain201()     { gain(201, 0.77f); }

/* A separate process keeps the diagnostic's cached env switch and cumulative
 * witnesses out of the positive fixture. Perturb the exported transform delta;
 * both the engine byte oracle and the applied-view oracle must reject it. */
static int negctlFixture() {
    _putenv("OPENGIRL_SCSNAP_NEGCTL=1");
    scene_clear();
    ins(901, 10.f);
    HsView v;
    g_oracleThis = true;
    Applied a = advance(v, true);
    REQUIRE(a.rc == 1 && a.mode == 4 && oracleMatchesView(v, a), 201);
    terse(901, 11.f);
    g_cam.x = 5.f;
    a = advance(v);
    REQUIRE(a.rc == 1 && a.mode == 2 && a.meta.nXform == 1, 202);
    readCnt();
    CHECK(g_cnt[SCSNAP_NEGCTL_INJECTED] == 1, 203);
    CHECK(g_cnt[SCSNAP_EXPORT_MISMATCH] == 1, 204);
    CHECK(g_cnt[SCSNAP_ROW_MISMATCH] == 0 && g_cnt[SCSNAP_COMMITTED_MISMATCH] == 0, 205);
    CHECK(!oracleMatchesView(v, a) && !viewEqualsWholesale(v), 206);
    CHECK(f1Holds(a), 207);
    if (g_fails) return 1;
    std::printf("[scsnap-r2-negctl] PASS injected=1 exportMismatch=1 viewMismatch=1 (expected)\n");
    return 0;
}

int main(int argc, char** argv) {
    /* Shadow the parallel lanes on EVERY frame in this fixture (R3 oracle cadence 1). */
    _putenv("OPENGIRL_SCSNAP_PAR_ORACLE=1");
    if (argc == 2 && std::strcmp(argv[1], "--negctl") == 0) return negctlFixture();
    _putenv("OPENGIRL_SCSNAP_NEGCTL=0");
    HsView v;
    Applied a;

    /* ---------------------------------------------------------------- A: empty store */
    scene_clear();
    a = advance(v, true);
    REQUIRE(a.rc == 1 && a.mode == 4 && a.meta.replaceAll == 1 && a.meta.nRows == 0, 1);
    CHECK(v.rec.empty(), 2);
    a = advance(v);                                   /* empty is a valid mirror/cursor base */
    CHECK(a.rc == 1 && a.mode == 0 && a.meta.nRows == 0, 3);

    /* ---------------------------------------------------------------- B: base case */
    ins(101, 10.f); ins(102, 20.f); ins(103, 500.f); ins(104, 0.f, 101); ins(105, 0.f, 103);
    a = advance(v);
    REQUIRE(a.rc == 1 && a.mode == 7 && a.meta.replaceAll == 0, 4);
    CHECK(a.meta.nRows == 3 && a.meta.nArrived == 3, 5);
    CHECK(viewEqualsWholesale(v) && viewIs(v, {101, 102, 104}), 6);
    CHECK(f1Holds(a), 7);
    readCnt(); CHECK(g_cnt[SCSNAP_MODE4_CLOSURE_MISMATCH] == 0, 8);

    /* ---------------------------------------------------------------- C: quiet */
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 0 && a.meta.nRows == 0 && a.meta.nRemoved == 0, 9);
    CHECK(f1Holds(a) && !a.dirtyNothing && a.dirty.empty(), 10);

    /* ---------------------------------------------------------------- D: xform-only window */
    terse(101, 11.f);
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 1, 11);
    CHECK(a.meta.nRows == 1 && g_kinds[0] == 3 && g_rows[0].localId == 101 && a.meta.nXform == 1, 12);
    CHECK(viewIs(v, {101, 102, 104}), 13);
    CHECK(f1Holds(a) && a.rebuilt.empty() && a.dirty.empty(), 14);   /* kind 3 ⇒ no rebuild ⇒ not dirty */

    /* ---------------------------------------------------------------- E: content window */
    gain(101, 0.5f);
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 3 && a.meta.nRows == 1 && g_kinds[0] == 2 && a.meta.nFull == 1, 15);
    CHECK(viewIs(v, {101, 102, 104}), 16);
    CHECK(f1Holds(a) && a.dirty == std::set<uint32_t>{101} && a.rebuilt == a.dirty, 17);

    /* ---------------------------------------------------------------- F: ADD+XFORM overlap ⇒ ONE full row */
    gain(101, 0.6f); terse(101, 12.f);
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 3 && a.meta.nRows == 1 && g_kinds[0] == 2, 18);
    CHECK(viewIs(v, {101, 102, 104}), 19);

    /* ---------------------------------------------------------------- G: arrival (new root in range) */
    ins(106, 30.f);
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 3 && a.meta.nRows == 1 && g_kinds[0] == 1 && a.meta.nArrived == 1, 20);
    CHECK(a.arrived == std::set<uint32_t>{106} && a.dirty == std::set<uint32_t>{106} && f1Holds(a), 21);
    CHECK(viewIs(v, {101, 102, 104, 106}), 22);

    /* ---------------------------------------------------------------- H: removal */
    scene_remove(102);
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 3 && a.meta.nRemoved == 1 && g_removed[0] == 102 && a.meta.nRows == 0, 23);
    CHECK(viewIs(v, {101, 104, 106}), 24);

    /* ---------------------------------------------------------------- I: non-κ arrival rule is touched-only; κ recomputes */
    terse(103, 50.f);                                 /* out-of-range root moves INTO range */
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 1 && a.meta.nRows == 1 && g_kinds[0] == 1 && g_rows[0].localId == 103, 25);
    CHECK(viewIs(v, {101, 103, 104, 106}), 26);       /* child 105 NOT admitted on a non-κ frame (legacy rule) */
    g_cam.x = 5.f;                                    /* camDist² = 25 ≥ 16 ⇒ κ */
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 2 && a.meta.seamClass == 0, 27);
    CHECK(a.meta.nRows == 1 && g_kinds[0] == 1 && g_rows[0].localId == 105, 28);
    CHECK(viewEqualsWholesale(v) && viewIs(v, {101, 103, 104, 105, 106}), 29);
    CHECK(a.dirtyNothing && f1Holds(a), 30);
    CHECK(a.meta.anchorX == 5.f, 31);

    /* ---------------------------------------------------------------- J: mode 5 — THE F1 FIXTURE */
    g_hud = {101};
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 5 && a.meta.nRows == 1 && g_kinds[0] == 2 && g_rows[0].localId == 101, 32);
    CHECK(!a.dirtyNothing, 33);                                       /* mode 5 ⇒ Just emitSet, never Nothing */
    CHECK(a.dirty.size() == a.meta.nRows && a.dirty == std::set<uint32_t>{101}, 34);   /* k rows ⇒ k lids */
    CHECK(a.rebuilt == a.dirty && f1Holds(a), 35);
    CHECK(a.meta.gen == 0 || viewIs(v, {101, 103, 104, 105, 106}), 36);
    g_hud = {};
    a = advance(v);                                   /* leaving the policy set is φ too */
    CHECK(a.rc == 1 && a.mode == 5 && a.meta.nRows == 1 && g_rows[0].localId == 101 && a.dirty.size() == 1, 37);
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 0, 38);
    g_hud = {999};                                    /* policy names a lid not in the store: mode 5, nothing emitted */
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 5 && a.meta.nRows == 0 && !a.dirtyNothing && a.dirty.empty(), 39);
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 0, 40);
    g_hud = {};
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 5 && a.meta.nRows == 0, 41);

    /* ---------------------------------------------------------------- R: drawDist is an anchor input (F3) */
    g_cam.dd = 60.f;                                  /* 103 @50 stays in; nothing else changes */
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 2, 42);
    CHECK(viewEqualsWholesale(v), 43);
    g_cam.dd = 100.f;
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 2 && viewEqualsWholesale(v), 44);

    /* ---------------------------------------------------------------- Q: A-S oracle frames (non-κ, κ, mode 5) */
    g_oracleThis = true;
    gain(104, 0.3f);
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 3 && oracleMatchesView(v, a), 45);
    g_cam.x = 0.f;
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 2 && oracleMatchesView(v, a) && viewEqualsWholesale(v), 46);
    g_hud = {104};
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 5 && a.meta.nRows == 1 && oracleMatchesView(v, a), 47);
    g_hud = {};
    g_oracleThis = false;
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 5, 48);
    CHECK(oraclesClean(), 49);
    readCnt(); CHECK(g_cnt[SCSNAP_ORACLE_FRAMES] == 3, 50);

    /* ---------------------------------------------------------------- K: ring overflow ⇒ replaceAll under lock #1 */
    readCnt(); const uint64_t ovBefore = g_cnt[SCSNAP_OVERFLOW_REPLACEALL];
    for (uint32_t j = 0; j < RING + 5; ++j) gain(101, (float)j);
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 4 && a.meta.replaceAll == 1 && viewEqualsWholesale(v), 51);
    readCnt(); CHECK(g_cnt[SCSNAP_OVERFLOW_REPLACEALL] == ovBefore + 1, 52);

    /* ---------------------------------------------------------------- L: clear ⇒ epoch ⇒ replaceAll with nRows=0 */
    scene_clear();
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 4 && a.meta.replaceAll == 1 && a.meta.nRows == 0 && v.rec.empty(), 53);
    ins(101, 10.f); ins(104, 0.f, 101);
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 7 && viewEqualsWholesale(v) && viewIs(v, {101, 104}), 54);

    /* ---------------------------------------------------------------- M: the seam protocol (a)-(e) */
    scene_clear();
    ins(201, 10.f); ins(202, 90.f); ins(203, 0.f, 201); ins(204, 150.f);
    g_cam = Cam{};
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 4 && viewIs(v, {201, 202, 203}), 55);
    readCnt();
    const uint64_t accBefore = g_cnt[SCSNAP_SEAM_ACCEPTS], rejBefore = g_cnt[SCSNAP_SEAM_REJECTS], mutBefore = g_cnt[SCSNAP_SEAM_MUTATIONS];
    /* (a) seam XFORM flips a member root out of range ⇒ REJECT(flip) */
    scene_snapshot_set_seam_hook(hookTerse202Out);
    g_cam.x = 5.f;
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 2 && a.meta.seamClass == 5, 56);
    CHECK(viewEqualsWholesale(v) && viewIs(v, {201, 203}), 57);
    /* (b) seam REMOVE ⇒ REJECT(existence) */
    scene_snapshot_set_seam_hook(hookRemove203);
    g_cam.x = 0.f;
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 2 && a.meta.seamClass == 3, 58);
    CHECK(viewEqualsWholesale(v) && viewIs(v, {201}), 59);
    /* (c) seam XFORM on a CHILD (closure-irrelevant) ⇒ ACCEPT, row re-hydrated at Σ2 */
    scene_snapshot_set_seam_hook(nullptr);
    ins(203, 0.f, 201);
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 3 && viewIs(v, {201, 203}), 60);
    scene_snapshot_set_seam_hook(hookTerse203);
    g_cam.x = 5.f;
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 2 && a.meta.seamClass == 0, 61);
    CHECK(viewEqualsWholesale(v) && viewIs(v, {201, 203}) && v.rec[203].posX == 1.5f, 62);
    /* (d) seam new INSERT of an in-range root ⇒ REJECT(existence), present in the view */
    scene_snapshot_set_seam_hook(hookInsert205);
    g_cam.x = 0.f;
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 2 && a.meta.seamClass == 3, 63);
    CHECK(viewEqualsWholesale(v) && viewIs(v, {201, 203, 205}), 64);
    /* (e) seam CONTENT update on a member root ⇒ ACCEPT, bytes re-hydrated */
    scene_snapshot_set_seam_hook(hookGain201);
    g_cam.x = 5.f;
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 2 && a.meta.seamClass == 0, 65);
    CHECK(viewEqualsWholesale(v) && v.rec[201].soundGain == 0.77f, 66);
    scene_snapshot_set_seam_hook(nullptr);
    readCnt();
    CHECK(g_cnt[SCSNAP_SEAM_ACCEPTS] == accBefore + 2 && g_cnt[SCSNAP_SEAM_REJECTS] == rejBefore + 3, 67);
    CHECK(g_cnt[SCSNAP_SEAM_MUTATIONS] == mutBefore + 5, 68);
    CHECK(g_cnt[SCSNAP_REJ_FLIP] >= 1 && g_cnt[SCSNAP_REJ_EXISTENCE] >= 2, 69);
    CHECK(oraclesClean(), 70);

    /* ---------------------------------------------------------------- N: parallel P2/P3 (≥64 rows/roots) + R3 shadow */
    scene_clear();
    for (uint32_t i = 0; i < 300; ++i) { ins(1000 + i, 0.3f * (float)i); ins(2000 + i, 0.f, 1000 + i); }
    g_cam = Cam{};
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 4 && a.meta.nRows == 600 && viewEqualsWholesale(v), 71);
    g_cam.x = 5.f;
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 2 && viewEqualsWholesale(v), 72);
    CHECK((a.meta.parallelMask & 3u) == 3u, 73);
    /* 2' : ≥200 unique touched lids on a stationary camera ⇒ κ from the 3-branch */
    for (uint32_t i = 0; i < 250; ++i) gain(1000 + i, 0.1f);
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 7 && viewEqualsWholesale(v), 74);
    CHECK(a.meta.nRows == 250 && a.meta.nFull == 250, 75);
    CHECK((a.meta.parallelMask & 4u) == 4u, 76);     /* P6 over 250 candidates dispatched */
    /* removal of a root cascades in the store; κ frame must drop the subtree */
    scene_remove(1000);
    g_cam.x = 0.f;
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 2 && viewEqualsWholesale(v), 77);
    readCnt(); CHECK(g_cnt[SCSNAP_PAR_ORACLE_FRAMES] >= 3 && g_cnt[SCSNAP_PAR_MISMATCH] == 0, 78);
    CHECK(oraclesClean(), 79);

    /* Camera journal regression: >512 changed/removed rows, no-change movement,
     * exit to empty, empty-to-empty, stationary refill, and repeated re-entry.
     * Every κ frame compares the APPLIED bytes to frozen truth and the wholesale
     * query. No mode-4 / overflow / refusal is allowed after the initial base. */
    scene_clear();
    g_cam = Cam{};
    g_oracleThis = true;
    for (uint32_t i = 0; i < 700; ++i) ins(4000 + i, 0.f);
    ins(6000, 200.f); ins(6001, 0.f, 6000);
    a = advance(v);
    REQUIRE(a.rc == 1 && a.mode == 4 && a.meta.nRows == 700, 101);
    CHECK(oracleMatchesView(v, a) && viewEqualsWholesale(v), 102);
    readCnt();
    const uint64_t cameraMode4 = g_cnt[SCSNAP_MODE4];
    const uint64_t cameraOverflow = g_cnt[SCSNAP_OVERFLOW_REPLACEALL];
    const uint64_t cameraRefused = g_cnt[SCSNAP_REFUSALS];
    auto checkCamera = [&](const Applied& ca) {
        CHECK(ca.rc == 1 && !ca.legacy && ca.mode == 2 && !ca.meta.replaceAll, 103);
        CHECK(oracleMatchesView(v, ca) && viewEqualsWholesale(v) && f1Holds(ca), 104);
    };
    uint64_t since = scene_get_generation();
    for (uint32_t i = 0; i < 700; ++i) gain(4000 + i, 0.25f);
    std::vector<uint32_t> adds(RING, 0xFFFFFFFFu), rems(RING, 0xFFFFFFFFu);
    uint32_t na = 99, nr = 99;
    CHECK(scene_get_changes_since(since, adds.data(), rems.data(), 512, &na, &nr) == 0, 105);
    CHECK(na == 0 && nr == 0 && adds[0] == 0xFFFFFFFFu && rems[0] == 0xFFFFFFFFu, 106);
    CHECK(scene_get_changes_since(since, adds.data(), rems.data(), 700, &na, &nr) == 1, 107);
    CHECK(na == 700 && nr == 0, 108);   /* exactly-full is a COMPLETE delta */
    std::sort(adds.begin(), adds.begin() + na);
    for (uint32_t i = 0; i < na; ++i) CHECK(adds[i] == 4000 + i, 109);
    g_cam.x = 5.f;
    a = advance(v); checkCamera(a);
    CHECK(a.meta.nRows == 700 && a.meta.nFull == 700, 110);
    g_cam.x = 10.f;
    a = advance(v); checkCamera(a);
    CHECK(a.meta.nRows == 0 && a.meta.nRemoved == 0, 111);   /* stable scene, moving camera */
    g_cam.x = 200.f;
    a = advance(v); checkCamera(a);
    CHECK(a.meta.nArrived == 2 && a.meta.nRemoved == 700, 112);
    g_cam.x = 500.f;
    a = advance(v); checkCamera(a);
    CHECK(v.rec.empty() && a.meta.nRemoved == 2, 113);
    g_cam.x = 505.f;
    a = advance(v); checkCamera(a);
    CHECK(v.rec.empty() && a.meta.nRows == 0, 114);
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 0 && v.rec.empty(), 115);
    /* Refill at rest: the off-range child must NOT take the touched-child shortcut. */
    ins(7000, 505.f); ins(7001, 0.f, 7000);
    ins(7002, 0.f); ins(7003, 0.f, 7002);
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 7 && !a.meta.replaceAll && a.meta.nArrived == 2, 116);
    CHECK(oracleMatchesView(v, a) && viewEqualsWholesale(v) && f1Holds(a), 117);
    g_cam.x = 0.f;
    a = advance(v); checkCamera(a);
    CHECK(a.meta.nArrived == 702 && a.meta.nRemoved == 2, 118);
    since = scene_get_generation();
    for (uint32_t i = 0; i < 700; ++i) scene_remove(4000 + i);
    std::fill(adds.begin(), adds.end(), 0xFFFFFFFFu);
    std::fill(rems.begin(), rems.end(), 0xFFFFFFFFu);
    CHECK(scene_get_changes_since(since, adds.data(), rems.data(), 512, &na, &nr) == 0, 119);
    CHECK(na == 0 && nr == 0 && adds[0] == 0xFFFFFFFFu && rems[0] == 0xFFFFFFFFu, 120);
    CHECK(scene_get_changes_since(since, adds.data(), rems.data(), RING, &na, &nr) == 1, 121);
    CHECK(na == 0 && nr == 700, 122);
    std::sort(rems.begin(), rems.begin() + nr);
    for (uint32_t i = 0; i < nr; ++i) CHECK(rems[i] == 4000 + i, 123);
    g_cam.x = 5.f;
    a = advance(v); checkCamera(a);
    CHECK(a.meta.nRemoved == 700, 124);
    for (uint32_t i = 0; i < 12; ++i) {
        g_cam.x = (i & 1) ? 0.f : 200.f;
        a = advance(v); checkCamera(a);
        CHECK(a.meta.nArrived == 2 && a.meta.nRemoved == 2, 125);
    }
    readCnt();
    CHECK(g_cnt[SCSNAP_MODE4] == cameraMode4 && g_cnt[SCSNAP_OVERFLOW_REPLACEALL] == cameraOverflow
          && g_cnt[SCSNAP_REFUSALS] == cameraRefused, 126);
    CHECK(g_cnt[SCSNAP_EMPTY_BASE_DELTAS] >= 2, 128);
    CHECK(oraclesClean(), 127);
    g_oracleThis = false;

    /* ---------------------------------------------------------------- O: §3.8 refusal sequence (three views) */
    scene_clear();
    ins(301, 10.f);
    g_cam = Cam{};
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 4 && viewIs(v, {301}), 80);
    ins(302, 20.f); ins(303, 30.f);                   /* two transient entrants */
    readCnt(); const uint64_t capBefore = g_cnt[SCSNAP_REFUSAL_CAP];
    a = advance(v, false, /*rowCap*/ 1);              /* COUNT refuses: 2 rows > cap 1 */
    CHECK(a.rc == 0 && a.legacy, 81);
    CHECK(viewIs(v, {301, 302, 303}), 82);            /* legacy view = store truth */
    readCnt(); CHECK(g_cnt[SCSNAP_REFUSAL_CAP] == capBefore + 1, 83);
    scene_remove(302);
    a = advance(v);                                   /* base invalidated ⇒ replaceAll, no delta across the divergence */
    CHECK(a.rc == 1 && a.mode == 4 && a.meta.replaceAll == 1 && a.meta.nRows == 2 && viewIs(v, {301, 303}), 84);
    /* κ-frame refusal */
    ins(304, 40.f);
    g_cam.x = 5.f;
    a = advance(v, false, 0xFFFFFFFFu, /*removeCap*/ 0);
    CHECK(a.rc == 1 || a.rc == 0, 85);                /* no removals pending ⇒ may pass; either way the next frame is consistent */
    a = advance(v);
    CHECK(a.rc == 1 && viewEqualsWholesale(v), 86);
    /* mode-4 capacity refusal ⇒ mode 6 until clear */
    readCnt(); const uint64_t m4Before = g_cnt[SCSNAP_REFUSAL_MODE4CAP];
    a = advance(v, true, /*rowCap*/ 1);
    CHECK(a.rc == 0 && a.legacy && viewEqualsWholesale(v), 87);
    readCnt(); CHECK(g_cnt[SCSNAP_REFUSAL_MODE4CAP] == m4Before + 1, 88);
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 6 && a.legacy, 89);
    readCnt(); CHECK(g_cnt[SCSNAP_DISABLED_FRAMES] >= 1, 90);
    scene_clear(); ins(301, 10.f);
    a = advance(v);
    CHECK(a.rc == 1 && a.mode == 4 && viewIs(v, {301}), 91);

    /* ---------------------------------------------------------------- P: owner-thread pin (F6) */
    {
        uint8_t rcT = 9; CSceneSnapMeta mT{};
        std::thread t([&]() {
            rcT = scene_snapshot_advance(0.f, 0.f, 0.f, 100.f, 0, 1, nullptr, 0,
                                         g_rows.data(), g_kinds.data(), CAP, g_removed.data(), CAP,
                                         nullptr, 0, &mT);
        });
        t.join();
        CHECK(rcT == 0, 92);
        readCnt(); CHECK(g_cnt[SCSNAP_REFUSAL_THREAD] == 1, 93);
        a = advance(v);                               /* invalidated by the refusal ⇒ replaceAll */
        CHECK(a.rc == 1 && a.mode == 4 && viewIs(v, {301}), 94);
    }

    /* ---------------------------------------------------------------- sizes */
    CHECK(scene_sizeof_snap_meta() == sizeof(CSceneSnapMeta) && sizeof(CSceneSnapMeta) == 132, 95);
    CHECK(oraclesClean(), 96);

    if (g_fails) { std::printf("[scsnap-r2] %d FAILURES\n", g_fails); return 100 + g_fails; }
    std::printf("[scsnap-r2] ALL PASS (F1, camera journal, empty-base and cap fixtures)\n");
    return 0;
}
