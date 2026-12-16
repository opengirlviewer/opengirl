/* [SEATKEEP] lane-BUG 2026-11-17: fixture for the removeBatch seated-avatar keep
 * (Envy READ 45bf0c64 on the 4a RESULT 8F2F794D: fix (ii), WORLD transform kept, plus two
 * added assertions). Sibling of the 4a proof fixture; drives the C API only.
 *
 * Cases (scene_clear() between them):
 *   root_seat        a seat (root, rotated) is killed: the seated avatar is KEPT at its world
 *                    transform with parent 0; its 2 attachments + HUD stay on it; the seat's
 *                    plain child is still erased (exposure floor); a standing avatar is untouched.
 *   parent0_update   (added assertion b) a later update for the kept avatar with parent 0 lands
 *                    on the SAME row: no new row, no new-lid insert, same UUID -> same lid.
 *   nested_root_kill a seat that is a child prim of a rotated root; the ROOT is killed: the avatar
 *                    on the child seat and one on the root are both kept, world through the chain.
 *   nested_seat_kill same scene, only the child seat is killed: its avatar is kept; the root and
 *                    the avatar seated on the root are untouched.
 *   own_lid_kill     a kill naming the avatar's OWN lid still erases it and its attachment.
 *   same_batch_*     (added assertion a) avatar lid + its seat in ONE batch, both orders: the
 *                    avatar goes, its attachment too.
 *   prior_totals     [SEATKEEP-CNT] ledger after the cases above: kept 4 (1002, 2003 + 2005,
 *                    2003), full 1 (1002's parent-0 update), clearDropped 3 (the clears that
 *                    started the next cases), nothing else, unresolved 0, enabled 1.
 *   cnt_*            one avatar kept by a seat-only kill, then exactly one write: own terse /
 *                    own full / own kill (batch and single) / same UUID on a new lid (its
 *                    attachment follows) / a different UUID on the lid / a terse for another
 *                    live row / a scene clear. Exactly one ledger field moves, by 1.
 *
 * Bar + prediction hashed before the build: ops/lane-BUG.SEATKEEP_FIX_BAR_2026-11-17.txt.
 * Exit: 0 = every check PASS; 1 = a check FAILED; 2 = harness (a row missing before a kill). */

#include "scene_object_manager.h"

#include <cmath>
#include <cstdio>
#include <cstdlib>

static const uint8_t kPrim = 9;
static const uint8_t kAvatar = 47;
static const float kS = 0.70710678f;   /* sin 45 = cos 45 */

static int g_pass = 0;
static int g_fail = 0;
static bool g_harness = true;

static CSceneObject makeObject(uint32_t lid, uint8_t pcode, uint32_t parent, uint8_t state,
                               float x, float y, float z,
                               float qx = 0.0f, float qy = 0.0f, float qz = 0.0f, float qw = 1.0f) {
    CSceneObject obj{};
    obj.localId = lid;
    obj.pcode = pcode;
    obj.state = state;
    obj.parentId = parent;
    obj.posX = x;
    obj.posY = y;
    obj.posZ = z;
    obj.rotX = qx;
    obj.rotY = qy;
    obj.rotZ = qz;
    obj.rotW = qw;
    obj.scaleX = obj.scaleY = obj.scaleZ = 1.0f;
    obj.fullId[0] = 0x5e;
    obj.fullId[1] = 0xa8;
    obj.fullId[12] = static_cast<uint8_t>(lid >> 24);
    obj.fullId[13] = static_cast<uint8_t>(lid >> 16);
    obj.fullId[14] = static_cast<uint8_t>(lid >> 8);
    obj.fullId[15] = static_cast<uint8_t>(lid);
    return obj;
}

static void check(const char* cs, const char* what, bool ok) {
    std::printf("[SEATKEEP-T] case=%s check=%s %s\n", cs, what, ok ? "PASS" : "FAIL");
    if (ok) ++g_pass; else ++g_fail;
}

static bool present(uint32_t lid) {
    CSceneObject o{};
    return scene_get_object(lid, &o) != 0;
}

static bool parentIs(uint32_t lid, uint32_t parent) {
    CSceneObject o{};
    return scene_get_object(lid, &o) != 0 && o.parentId == parent;
}

static bool close4(float a, float b) { return std::fabs(a - b) <= 1e-4f; }

/* Row is a root at world (x,y,z) with rotation q or -q (same rotation). */
static bool rootAt(uint32_t lid, float x, float y, float z,
                   float qx, float qy, float qz, float qw) {
    CSceneObject o{};
    if (scene_get_object(lid, &o) == 0 || o.parentId != 0) return false;
    if (!close4(o.posX, x) || !close4(o.posY, y) || !close4(o.posZ, z)) return false;
    const bool same = close4(o.rotX, qx) && close4(o.rotY, qy) && close4(o.rotZ, qz) && close4(o.rotW, qw);
    const bool neg = close4(o.rotX, -qx) && close4(o.rotY, -qy) && close4(o.rotZ, -qz) && close4(o.rotW, -qw);
    if (!same && !neg) {
        std::printf("[SEATKEEP-T] lid=%u pos=(%.6f,%.6f,%.6f) rot=(%.6f,%.6f,%.6f,%.6f)\n", lid,
                    o.posX, o.posY, o.posZ, o.rotX, o.rotY, o.rotZ, o.rotW);
    }
    return same || neg;
}

static void insertAll(const CSceneObject* objs, int n, const char* cs) {
    for (int i = 0; i < n; ++i) scene_insert(&objs[i]);
    for (int i = 0; i < n; ++i) {
        if (!present(objs[i].localId)) {
            std::printf("[SEATKEEP-T] case=%s HARNESS lid=%u missing before the kill\n", cs,
                        objs[i].localId);
            g_harness = false;
        }
    }
}

struct Gens {
    uint64_t sg, insNew, repRe, repQuiet, rem, clr;
};

static Gens gens() {
    Gens g{};
    g.sg = scene_get_struct_generation();
    scene_get_struct_gen_counters(&g.insNew, &g.repRe, &g.repQuiet, &g.rem, &g.clr);
    return g;
}

static CSeatKeepCensus census() {
    CSeatKeepCensus c{};
    scene_seat_keep_census(&c);
    return c;
}

typedef uint64_t CSeatKeepCensus::*SkField;

/* b - a: exactly `moved` (null = none) went up by 1, every other ledger field held, and b's
 * unresolved count is `unresolved`. */
static bool ledgerDelta(const char* cs, const CSeatKeepCensus& a, const CSeatKeepCensus& b,
                        SkField moved, uint32_t unresolved) {
    static const SkField all[] = {&CSeatKeepCensus::kept, &CSeatKeepCensus::full,
                                  &CSeatKeepCensus::terse, &CSeatKeepCensus::kill,
                                  &CSeatKeepCensus::replace, &CSeatKeepCensus::lidReuse,
                                  &CSeatKeepCensus::goneOther, &CSeatKeepCensus::clearDropped};
    bool ok = b.unresolved == unresolved;
    for (SkField f : all) ok = ok && (b.*f - a.*f) == (f == moved ? 1u : 0u);
    if (!ok) {
        std::printf("[SEATKEEP-T] case=%s ledger kept=%llu full=%llu terse=%llu kill=%llu "
                    "replace=%llu lidReuse=%llu goneOther=%llu clearDropped=%llu unresolved=%u\n", cs,
                    (unsigned long long)b.kept, (unsigned long long)b.full, (unsigned long long)b.terse,
                    (unsigned long long)b.kill, (unsigned long long)b.replace,
                    (unsigned long long)b.lidReuse, (unsigned long long)b.goneOther,
                    (unsigned long long)b.clearDropped, b.unresolved);
    }
    return ok;
}

static void caseRootSeat() {
    const char* cs = "root_seat";
    scene_clear();
    const CSceneObject objs[] = {
        makeObject(1001, kPrim, 0, 0, 128.0f, 128.0f, 25.0f, 0.0f, 0.0f, kS, kS),  /* seat, Rz90 */
        makeObject(1002, kAvatar, 1001, 0, 0.3f, 0.0f, 0.6f),                       /* seated */
        makeObject(1003, kPrim, 1002, 2, 0.0f, 0.0f, 0.1f),
        makeObject(1004, kPrim, 1002, 6, 0.1f, 0.0f, 0.0f),
        makeObject(1005, kPrim, 1002, 35, 0.0f, 0.0f, 0.0f),                        /* HUD */
        makeObject(1006, kPrim, 1001, 0, 0.0f, 0.5f, 0.0f),                         /* plain */
        makeObject(1007, kAvatar, 0, 0, 132.0f, 128.0f, 25.0f),                     /* standing */
        makeObject(1008, kPrim, 1007, 2, 0.0f, 0.0f, 0.1f),
    };
    insertAll(objs, 8, cs);
    const Gens g0 = gens();

    const uint32_t kill = 1001;
    scene_remove_batch(&kill, 1);

    const Gens g1 = gens();
    check(cs, "seat_erased", !present(1001));
    check(cs, "floor_plain_child_erased", !present(1006));
    check(cs, "avatar_kept_world", rootAt(1002, 128.0f, 128.3f, 25.6f, 0.0f, 0.0f, kS, kS));
    check(cs, "atts_and_hud_kept",
          parentIs(1003, 1002) && parentIs(1004, 1002) && parentIs(1005, 1002));
    CSceneObject buf[8];
    check(cs, "children_api_3", scene_get_children(1002, buf, 8) == 3);
    check(cs, "control_standing_kept", rootAt(1007, 132.0f, 128.0f, 25.0f, 0, 0, 0, 1) &&
                                       parentIs(1008, 1007));
    check(cs, "count_6", scene_get_count() == 6);
    check(cs, "one_struct_bump", g1.sg - g0.sg == 1 && g1.rem - g0.rem == 1 &&
                                 g1.repRe == g0.repRe && g1.insNew == g0.insNew);

    /* Added assertion (b): the simulator's later parent-0 update for the kept avatar. */
    const char* cb = "parent0_update";
    const uint32_t countBefore = scene_get_count();
    const Gens g2 = gens();
    const CSceneObject upd = makeObject(1002, kAvatar, 0, 0, 128.0f, 128.3f, 25.6f, 0.0f, 0.0f, kS, kS);
    scene_insert(&upd);
    const Gens g3 = gens();
    check(cb, "count_unchanged", scene_get_count() == countBefore);
    check(cb, "uuid_same_lid", scene_find_by_uuid(upd.fullId) == 1002);
    check(cb, "no_new_lid_insert", g3.insNew == g2.insNew);
    check(cb, "row_root_at_update", rootAt(1002, 128.0f, 128.3f, 25.6f, 0.0f, 0.0f, kS, kS));
    check(cb, "atts_still_on_it", parentIs(1003, 1002) && parentIs(1004, 1002) &&
                                  parentIs(1005, 1002) && scene_get_children(1002, buf, 8) == 3);
}

/* root 2001 at (50,60,30) Rz90; child seat 2002 rel (1,0,0) Rz90 -> world (50,61,30) Rz180.
 * avatar 2003 on 2002 rel (0.5,0,0.2) -> world (49.5,61,30.2) rot Rz180 = (0,0,1,0).
 * avatar 2005 on 2001 rel (0,0,1)     -> world (50,60,31)     rot Rz90. */
static void insertNested(const char* cs) {
    scene_clear();
    const CSceneObject objs[] = {
        makeObject(2001, kPrim, 0, 0, 50.0f, 60.0f, 30.0f, 0.0f, 0.0f, kS, kS),
        makeObject(2002, kPrim, 2001, 0, 1.0f, 0.0f, 0.0f, 0.0f, 0.0f, kS, kS),
        makeObject(2003, kAvatar, 2002, 0, 0.5f, 0.0f, 0.2f),
        makeObject(2004, kPrim, 2003, 2, 0.0f, 0.0f, 0.1f),
        makeObject(2005, kAvatar, 2001, 0, 0.0f, 0.0f, 1.0f),
        makeObject(2006, kPrim, 2005, 2, 0.0f, 0.0f, 0.1f),
    };
    insertAll(objs, 6, cs);
}

static void caseNestedRootKill() {
    const char* cs = "nested_root_kill";
    insertNested(cs);
    const uint32_t kill = 2001;
    scene_remove_batch(&kill, 1);
    check(cs, "root_and_child_seat_erased", !present(2001) && !present(2002));
    check(cs, "avatar_on_child_seat_world", rootAt(2003, 49.5f, 61.0f, 30.2f, 0.0f, 0.0f, 1.0f, 0.0f));
    check(cs, "avatar_on_root_world", rootAt(2005, 50.0f, 60.0f, 31.0f, 0.0f, 0.0f, kS, kS));
    check(cs, "atts_kept", parentIs(2004, 2003) && parentIs(2006, 2005));
    check(cs, "count_4", scene_get_count() == 4);
}

static void caseNestedSeatKill() {
    const char* cs = "nested_seat_kill";
    insertNested(cs);
    const uint32_t kill = 2002;
    scene_remove_batch(&kill, 1);
    check(cs, "child_seat_erased_root_kept", !present(2002) && present(2001));
    check(cs, "avatar_on_child_seat_world", rootAt(2003, 49.5f, 61.0f, 30.2f, 0.0f, 0.0f, 1.0f, 0.0f));
    check(cs, "att_kept", parentIs(2004, 2003));
    CSceneObject o{};
    const bool untouched = scene_get_object(2005, &o) != 0 && o.parentId == 2001 &&
                           close4(o.posX, 0.0f) && close4(o.posY, 0.0f) && close4(o.posZ, 1.0f);
    check(cs, "avatar_on_root_untouched", untouched && parentIs(2006, 2005));
    check(cs, "count_5", scene_get_count() == 5);
}

static void insertSimple(const char* cs) {
    scene_clear();
    const CSceneObject objs[] = {
        makeObject(3001, kPrim, 0, 0, 10.0f, 10.0f, 10.0f),
        makeObject(3002, kAvatar, 3001, 0, 0.0f, 0.0f, 1.0f),
        makeObject(3003, kPrim, 3002, 2, 0.0f, 0.0f, 0.1f),
    };
    insertAll(objs, 3, cs);
}

static void caseOwnLidKill() {
    const char* cs = "own_lid_kill";
    insertSimple(cs);
    const uint32_t kill = 3002;
    scene_remove_batch(&kill, 1);
    check(cs, "avatar_and_att_erased", !present(3002) && !present(3003));
    check(cs, "seat_kept", present(3001));
}

static void caseSameBatch(const char* cs, uint32_t first, uint32_t second) {
    insertSimple(cs);
    const uint32_t kills[2] = {first, second};
    scene_remove_batch(kills, 2);
    check(cs, "avatar_att_seat_erased", !present(3001) && !present(3002) && !present(3003));
    check(cs, "count_0", scene_get_count() == 0);
}

static void casePriorTotals() {
    const CSeatKeepCensus c = census();
    check("prior_totals", "kept4_full1_cleared3_only",
          c.enabled == 1u && c.kept == 4u && c.full == 1u && c.terse == 0u && c.kill == 0u &&
          c.replace == 0u && c.lidReuse == 0u && c.goneOther == 0u && c.clearDropped == 3u &&
          c.unresolved == 0u);
}

/* insertSimple + a kill naming only the seat 3001: avatar 3002 kept with 3003, one unresolved. */
static CSeatKeepCensus keepSimple(const char* cs) {
    insertSimple(cs);
    const CSeatKeepCensus a = census();
    const uint32_t kill = 3001;
    scene_remove_batch(&kill, 1);
    const CSeatKeepCensus b = census();
    check(cs, "kept_one_unresolved", rootAt(3002, 10.0f, 10.0f, 11.0f, 0, 0, 0, 1) &&
                                     parentIs(3003, 3002) &&
                                     ledgerDelta(cs, a, b, &CSeatKeepCensus::kept, 1u));
    return b;
}

static void caseCntTerse() {
    const char* cs = "cnt_terse";
    const CSeatKeepCensus a = keepSimple(cs);
    scene_update_terse(3002, 10.0f, 10.0f, 11.0f, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0);
    check(cs, "terse_resolves", ledgerDelta(cs, a, census(), &CSeatKeepCensus::terse, 0u));
}

static void caseCntFull() {
    const char* cs = "cnt_full";
    const CSeatKeepCensus a = keepSimple(cs);
    const CSceneObject upd = makeObject(3002, kAvatar, 0, 0, 10.0f, 10.0f, 11.0f);
    scene_insert(&upd);
    check(cs, "full_resolves", ledgerDelta(cs, a, census(), &CSeatKeepCensus::full, 0u));
}

static void caseCntKillBatch() {
    const char* cs = "cnt_kill_batch";
    const CSeatKeepCensus a = keepSimple(cs);
    const uint32_t kill = 3002;
    scene_remove_batch(&kill, 1);
    check(cs, "kill_resolves_att_gone", !present(3002) && !present(3003) &&
                                        ledgerDelta(cs, a, census(), &CSeatKeepCensus::kill, 0u));
}

static void caseCntKillSingle() {
    const char* cs = "cnt_kill_single";
    const CSeatKeepCensus a = keepSimple(cs);
    scene_remove(3002);
    check(cs, "kill_resolves", !present(3002) &&
                               ledgerDelta(cs, a, census(), &CSeatKeepCensus::kill, 0u));
}

static void caseCntReplace() {
    const char* cs = "cnt_replace";
    const CSeatKeepCensus a = keepSimple(cs);
    CSceneObject upd = makeObject(3012, kAvatar, 0, 0, 10.0f, 10.0f, 11.0f);
    const CSceneObject old = makeObject(3002, kAvatar, 0, 0, 0, 0, 0);
    for (int i = 0; i < 16; ++i) upd.fullId[i] = old.fullId[i];
    scene_insert(&upd);
    check(cs, "replace_resolves", !present(3002) && present(3012) &&
                                  ledgerDelta(cs, a, census(), &CSeatKeepCensus::replace, 0u));
    check(cs, "att_moved_to_new_lid", parentIs(3003, 3012));
}

static void caseCntLidReuse() {
    const char* cs = "cnt_lid_reuse";
    const CSeatKeepCensus a = keepSimple(cs);
    CSceneObject other = makeObject(3002, kPrim, 0, 0, 20.0f, 20.0f, 20.0f);
    other.fullId[0] = 0x77;   /* a different UUID on the kept lid */
    scene_insert(&other);
    check(cs, "reuse_not_resolved", ledgerDelta(cs, a, census(), &CSeatKeepCensus::lidReuse, 0u));
}

static void caseCntUnrelated() {
    const char* cs = "cnt_unrelated";
    const CSeatKeepCensus a = keepSimple(cs);
    scene_update_terse(3003, 0.0f, 0.0f, 0.1f, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0);
    check(cs, "other_terse_holds", ledgerDelta(cs, a, census(), nullptr, 1u));
}

static void caseCntClear() {
    const char* cs = "cnt_clear";
    const CSeatKeepCensus a = keepSimple(cs);
    scene_clear();
    check(cs, "clear_drops", ledgerDelta(cs, a, census(), &CSeatKeepCensus::clearDropped, 0u));
}

int main() {
    /* Must precede the first store call: watchLid() caches the variable on first use. */
#ifdef _WIN32
    _putenv_s("OPENGIRL_WATCH_LID", "1002");
#else
    setenv("OPENGIRL_WATCH_LID", "1002", 1);
#endif
    caseRootSeat();
    caseNestedRootKill();
    caseNestedSeatKill();
    caseOwnLidKill();
    caseSameBatch("same_batch_seat_first", 3001, 3002);
    caseSameBatch("same_batch_avatar_first", 3002, 3001);
    casePriorTotals();
    caseCntTerse();
    caseCntFull();
    caseCntKillBatch();
    caseCntKillSingle();
    caseCntReplace();
    caseCntLidReuse();
    caseCntUnrelated();
    caseCntClear();

    std::printf("[SEATKEEP-T] SUMMARY pass=%d fail=%d harness=%s\n", g_pass, g_fail,
                g_harness ? "OK" : "FAIL");
    std::fflush(stdout);
    if (!g_harness) return 2;
    return g_fail == 0 ? 0 : 1;
}
