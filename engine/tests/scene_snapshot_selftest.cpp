/* R1 (scSnap) Vulkan-free correctness fixture for the seq-ordered journal drains
 * scene_journal_drain / scene_xform_drain.
 *
 * Covers, from CLAUDE.md + blueprint §5.6:
 *   - content drain: oldest-first ascending-ordinal window, contiguous seq
 *   - R1b updateSoundGain content-journaling (default ON)
 *   - epoch REFUSAL across clear() — a pre-clear cursor must NOT return a plausible
 *     partial (F2: the epoch test precedes any window read)
 *   - XFORM ring found-vs-not-found push rule (W8: found-and-written only)
 *   - ordinal->slot mapping across ring wrap, INCLUDING the modular boundary
 *   - overflow refusal (pushed - sinceOrd > SIZE) on both rings
 *   - cap refusal (cap < ring size)
 *
 * The API is drain-based (scene_journal_drain / scene_xform_drain); this file does
 * NOT use scene_snapshot_build (that is the parked R2 rip). makeObject is borrowed
 * from the rip's scene_snapshot_selftest.cpp. */

#include "scene_object_manager.h"

#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <vector>

/* Must match scene_object_manager.cpp's DRAIN_* codes and ring sizes. */
static constexpr uint8_t  DR_OK = 1, DR_CAP = 0, DR_EPOCH = 2, DR_OVERFLOW = 3;
static constexpr uint32_t RING = 32768;   /* CHANGE_LOG_SIZE == XFORM_LOG_SIZE */

static CSceneObject makeObject(uint32_t lid, float x, uint8_t pcode = 9) {
    CSceneObject obj{};
    obj.localId = lid;
    obj.fullId[12] = static_cast<uint8_t>(lid >> 24);
    obj.fullId[13] = static_cast<uint8_t>(lid >> 16);
    obj.fullId[14] = static_cast<uint8_t>(lid >> 8);
    obj.fullId[15] = static_cast<uint8_t>(lid);
    obj.pcode = pcode;
    obj.posX = x;
    obj.rotW = 1.0f;
    obj.scaleX = obj.scaleY = obj.scaleZ = 1.0f;
    return obj;
}

static void terse(uint32_t lid, float x) {
    scene_update_terse(lid, x, 0.0f, 0.0f,
                       0.0f, 0.0f, 0.0f,
                       0.0f, 0.0f, 0.0f, 1.0f,
                       0.0f, 0.0f, 0.0f);
}

#define CHECK(cond, code) do { if (!(cond)) { \
        std::printf("[scsnap-r1] FAIL code %d (line %d)\n", (code), __LINE__); \
        return (code); } } while (0)

int main() {
    const uint32_t CAP = RING + 8;
    std::vector<uint64_t> seq(CAP);
    std::vector<uint32_t> lid(CAP);
    std::vector<uint8_t>  act(CAP);
    uint32_t nOut = 0;
    uint64_t pushed = 0, epoch = 0;
    uint8_t rc;

    /* ---------------------------------------------------------------------
     * CASE 1 — content drain ordering + R1b gain journaling + epoch REFUSAL. */
    scene_clear();
    /* Baseline: learn current (epoch, cursor). This call may return DR_EPOCH
     * (sinceEpoch=0 != post-clear epoch); epochNow/pushedNow are set regardless. */
    scene_journal_drain(0, 0, CAP, seq.data(), lid.data(), act.data(),
                        &nOut, &pushed, &epoch);
    uint64_t e0 = epoch, c0 = pushed;

    CSceneObject o1 = makeObject(101, 0.0f);
    CSceneObject o2 = makeObject(102, 0.0f);
    CSceneObject o3 = makeObject(103, 0.0f);
    scene_insert(&o1);
    scene_insert(&o2);
    scene_insert(&o3);   /* 3 content ADDs (W1) */

    rc = scene_journal_drain(c0, e0, CAP, seq.data(), lid.data(), act.data(),
                             &nOut, &pushed, &epoch);
    CHECK(rc == DR_OK, 1);
    CHECK(nOut == 3, 2);
    CHECK(lid[0] == 101 && lid[1] == 102 && lid[2] == 103, 3);   /* oldest-first */
    CHECK(seq[1] == seq[0] + 1 && seq[2] == seq[1] + 1, 4);      /* contiguous seq */
    CHECK(act[0] == 0 && act[1] == 0 && act[2] == 0, 5);         /* 0 == CHANGE_ADD */

    /* R1b: updateSoundGain journals a content ADD (default ON). */
    uint64_t c1 = pushed, e1 = epoch;
    scene_update_sound_gain(o1.fullId, 0.5f);
    rc = scene_journal_drain(c1, e1, CAP, seq.data(), lid.data(), act.data(),
                             &nOut, &pushed, &epoch);
    CHECK(rc == DR_OK, 6);
    CHECK(nOut == 1 && lid[0] == 101, 7);

    /* Epoch refusal: clear() between cursor-set and drain must REFUSE, not partial. */
    uint64_t c2 = pushed, ePre = epoch;
    scene_clear();
    rc = scene_journal_drain(c2, ePre, CAP, seq.data(), lid.data(), act.data(),
                             &nOut, &pushed, &epoch);
    CHECK(rc == DR_EPOCH, 8);
    CHECK(epoch != ePre, 9);   /* epoch advanced across the clear */

    /* ---------------------------------------------------------------------
     * CASE 2 — XFORM ring: found write pushes, not-found does not. */
    scene_clear();
    scene_xform_drain(0, 0, CAP, seq.data(), lid.data(), &nOut, &pushed, &epoch);
    uint64_t ex = epoch, cx = pushed;
    CSceneObject a = makeObject(201, 0.0f);
    scene_insert(&a);
    terse(201, 5.0f);               /* found -> pushes one xform entry */
    rc = scene_xform_drain(cx, ex, CAP, seq.data(), lid.data(), &nOut, &pushed, &epoch);
    CHECK(rc == DR_OK && nOut == 1 && lid[0] == 201, 10);
    uint64_t cx2 = pushed;
    terse(999, 1.0f);               /* absent lid -> pushes nothing */
    rc = scene_xform_drain(cx2, ex, CAP, seq.data(), lid.data(), &nOut, &pushed, &epoch);
    CHECK(rc == DR_OK && nOut == 0, 11);

    /* ---------------------------------------------------------------------
     * CASE 3 — ordinal->slot mapping across ring wrap (incl. modular boundary). */
    scene_clear();
    scene_xform_drain(0, 0, CAP, seq.data(), lid.data(), &nOut, &pushed, &epoch);
    uint64_t ew = epoch, p0 = pushed;
    const uint32_t NLID = 8;
    for (uint32_t k = 0; k < NLID; ++k) {
        CSceneObject b = makeObject(700 + k, 0.0f);
        scene_insert(&b);           /* content pushes only — xform ordinal untouched */
    }
    const uint64_t NP = static_cast<uint64_t>(RING) + 20;   /* wrap the ring */
    std::vector<uint32_t> shadow(NP);
    for (uint64_t j = 0; j < NP; ++j) {
        uint32_t which = 700 + static_cast<uint32_t>(j % NLID);
        shadow[j] = which;
        terse(which, static_cast<float>(j));
    }
    /* Request the last 30 — with RING+20 pushes into a freshly-reset ring, head==20,
     * so a 30-deep window spans slots 19..0 then RING-1..RING-10 (crosses the
     * modular boundary — exercises the % SIZE in the slot map). */
    const uint64_t W = 30;
    rc = scene_xform_drain(p0 + NP - W, ew, CAP, seq.data(), lid.data(),
                           &nOut, &pushed, &epoch);
    CHECK(rc == DR_OK, 12);
    CHECK(nOut == W, 13);
    CHECK(pushed == p0 + NP, 14);
    for (uint64_t k = 0; k < W; ++k) {
        uint64_t sidx = NP - W + k;   /* shadow index of the k-th (oldest-first) row */
        CHECK(lid[k] == shadow[sidx], 15);
        if (k > 0) CHECK(seq[k] == seq[k - 1] + 1, 16);   /* contiguous ascending seq */
    }

    /* CASE 4 — overflow refusal: ask for RING+5 (> RING) within the same epoch. */
    rc = scene_xform_drain(p0 + NP - (RING + 5), ew, CAP, seq.data(), lid.data(),
                           &nOut, &pushed, &epoch);
    CHECK(rc == DR_OVERFLOW, 17);

    /* CASE 5 — cap refusal: cap below the ring size refuses without advancing. */
    rc = scene_xform_drain(p0 + NP, ew, RING - 1, seq.data(), lid.data(),
                           &nOut, &pushed, &epoch);
    CHECK(rc == DR_CAP, 18);

    /* CASE 6 — content ring also enforces overflow. 1 insert + RING+3 gain journals
     * since the baseline cursor is RING+4 pushes (> RING). */
    scene_clear();
    scene_journal_drain(0, 0, CAP, seq.data(), lid.data(), act.data(),
                        &nOut, &pushed, &epoch);
    uint64_t ec = epoch, pc0 = pushed;
    CSceneObject g = makeObject(801, 0.0f);
    scene_insert(&g);
    for (uint64_t j = 0; j < static_cast<uint64_t>(RING) + 3; ++j)
        scene_update_sound_gain(g.fullId, static_cast<float>(j));
    rc = scene_journal_drain(pc0, ec, CAP, seq.data(), lid.data(), act.data(),
                             &nOut, &pushed, &epoch);
    CHECK(rc == DR_OVERFLOW, 19);

    std::printf("[scsnap-r1] ALL PASS (6 cases, 19 checks)\n");
    return 0;
}
