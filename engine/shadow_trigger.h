#pragma once
/* =====================================================================
 * shadow_trigger.h — V1-b / V1-e pure decision logic (2026-08-10)
 * =====================================================================
 * The `_shadowDirty` count-trigger comparison and the shadow-VP oracle's
 * comparison, extracted as PURE functions with no engine state, for one
 * reason: **the NEGCTLs have to be witnessed before the bench**, and a
 * decision buried inside drawFrame() cannot be. `tests/shadow_trigger_
 * selftest.cpp` exercises every arm of everything in this header,
 * including both NEGCTLs, with zero Vulkan and zero linking against the
 * engine. (R2 precedent: 42/42 stitch checks witnessed pre-bench.)
 *
 * Board _NEXTRUNG_BOARD_2026-08-10.md 4.1 row V1-e / 4.4 / 4.5.
 * -------------------------------------------------------------------- */

#include <cstdint>
#include <cstring>

namespace shadowtrig {

/* Which arm the count triggers are running under THIS frame. The arms differ
 * ONLY in the two threshold numbers handed to countTriggerFires() -- the
 * comparison itself, the counters, and every other line of the frame are
 * identical, which is the both-arms-pay property 4.1 requires. */
enum class HystArm : int {
    Off    = 0,   /* OPENGIRL_SHADOW_HYST=0 -- master #5 behaviour, bit-identical */
    On     = 1,   /* default -- ship-default-on */
    NegCtl = 2    /* OPENGIRL_SHADOW_HYST_NEGCTL=1 -- threshold UINT32_MAX */
};

inline const char* armName(HystArm a) {
    switch (a) {
        case HystArm::Off:    return "off";
        case HystArm::NegCtl: return "NEGCTL";
        default:              return "on";
    }
}

/* Thresholds are INTEGER (parts-per-10 000 for the relative term) on purpose.
 * The first cut used `float relFrac = 0.02f` and the selftest caught it: 0.02f
 * is 0.019999999552 as a double, so a +80-of-4000 change (exactly 2 %) landed
 * on the FIRING side of a bar that was supposed to damp it. A threshold whose
 * behaviour at its own boundary depends on binary32 rounding is not a
 * threshold two arms can be compared across. Integers make the bar exact. */
struct HystParams {
    uint32_t absFloor;      /* absolute draw-count delta floor */
    uint32_t relPermyriad;  /* relative delta, parts per 10 000 (200 = 2 %) */
};

/* NOTE ON A SPEC AMBIGUITY, resolved here and flagged in the build report.
 * 4.1 proposes the threshold as ">2 % or >32 draws". "or" admits two readings:
 * bar = min(rel, abs) (fire if EITHER is exceeded) or bar = max(rel, abs)
 * (32 is a FLOOR under the 2 %). This ships the max/floor reading -- at the
 * observed opaque count (~4 000) 2 % is 80 draws, so the floor only binds on
 * small lists, where a 2 % bar would otherwise be hypersensitive. Both numbers
 * are env-overridable (OPENGIRL_SHADOW_HYST_ABS / _REL) so the desk can move
 * the bar for an arm without a rebuild. */
inline HystParams paramsFor(HystArm arm, uint32_t absCfg, uint32_t relCfg) {
    switch (arm) {
        /* Off: any change at all fires -- bit-identical to `cur != prev`,
         * and it falls out of the general comparison with no special case. */
        case HystArm::Off:    return HystParams{ 0u, 0u };
        /* NEGCTL: 4.5's deliberate over-application. UINT32_MAX means the
         * count triggers can NEVER fire (no delta can exceed it), so the map
         * rebuilds only on sunChanged / camMoved / the 60-frame backstop. If
         * the dirty rate does not move under this arm, camMoved dominates and
         * G2 is dead -- which is the outcome 2.1 explicitly holds open. */
        case HystArm::NegCtl: return HystParams{ UINT32_MAX, 0u };
        default:              return HystParams{ absCfg, relCfg };
    }
}

/* Does a draw-count change dirty the shadow map?
 *
 *   Off     -> cur != prev                    (master #5)
 *   On      -> |cur-prev| > max(absFloor, relFrac*prev)
 *   NEGCTL  -> false, always                  (by construction, witnessed)
 *
 * Deliberately total: prev == 0 (cold start / post-TP empty list) with any
 * cur > 0 must fire on every arm except NEGCTL, else the first populated
 * frame would render against an empty shadow map until the backstop. */
inline bool countTriggerFires(uint32_t cur, uint32_t prev, const HystParams& p) {
    if (cur == prev) return false;
    if (p.absFloor == UINT32_MAX) return false;   /* NEGCTL: no delta can exceed it */
    if (prev == 0u) return true;                  /* cold start / post-TP repopulate */
    const uint32_t delta = (cur > prev) ? (cur - prev) : (prev - cur);
    /* delta > max(absFloor, relPermyriad*prev/10000), in exact integers.
     * `> max(A,B)` == `> A && > B`, so no division and no rounding. */
    return (delta > p.absFloor)
        && (static_cast<uint64_t>(delta) * 10000ull
              > static_cast<uint64_t>(p.relPermyriad) * static_cast<uint64_t>(prev));
}

/* [SHADOW-VP] oracle comparison. Bit-exact over 16 floats -- memcmp, not
 * epsilon: the property under test is "the lighting shader samples the map
 * with the SAME matrix the map was drawn with", and a matrix that is merely
 * close is a sliding shadow. -0.0f != 0.0f and NaN != NaN under memcmp, both
 * of which are the answer we want from an oracle. */
inline bool vpMatches(const float* live16, const float* drawn16) {
    return std::memcmp(live16, drawn16, sizeof(float) * 16) == 0;
}

/* 4.5 second NEGCTL: on a reuse frame, force the cached VP to the LIVE VP.
 * Applied in updateSceneUBO(); factored here so the selftest can witness that
 * it always breaks vpMatches() for any VP pair that actually differs. */
inline void vpNegCtlApply(float* cached16, const float* live16) {
    std::memcpy(cached16, live16, sizeof(float) * 16);
}

/* V1-b census. Seven independently-evaluated triggers -- evaluated and counted
 * BEFORE the OR short-circuits, which is the whole point: the OR would hide
 * every trigger past the first true one, and the question the census exists to
 * settle ( 2.1: does camMoved dominate, or do the count triggers? ) is exactly
 * the question a short-circuited OR destroys the evidence for. */
struct TriggerSet {
    bool invalid;     /* !_shadowMapValid */
    bool sun;         /* sunChanged */
    bool cam;         /* camMoved (>1 m XZ) */
    bool draw;        /* opaque count, post-hysteresis */
    bool skinned;     /* skinned count, post-hysteresis */
    bool transparent; /* transparent count, post-hysteresis */
    bool backstop;    /* _shadowSkipCount >= 60 */

    bool any() const {
        return invalid || sun || cam || draw || skinned || transparent || backstop;
    }
    /* How many of the seven fired. Sum over frames >= dirtyFrames is bar P3's
     * non-vacuity check: a census that summed to LESS than dirtyFrames would
     * mean a rebuild happened for a reason no counter names. */
    int count() const {
        return (invalid ? 1 : 0) + (sun ? 1 : 0) + (cam ? 1 : 0) + (draw ? 1 : 0)
             + (skinned ? 1 : 0) + (transparent ? 1 : 0) + (backstop ? 1 : 0);
    }
    /* True when the count triggers are the ONLY reason this frame is dirty --
     * i.e. the population G2's whole hypothesis is about. */
    bool countsOnly() const {
        return (draw || skinned || transparent) && !invalid && !sun && !cam && !backstop;
    }
};

} // namespace shadowtrig
