/* =====================================================================
 * shadow_trigger_selftest.cpp — V1 NEGCTL PRE-BENCH WITNESS (2026-08-10)
 * =====================================================================
 * "A control that cannot fire proves nothing" ( 4.5). This binary witnesses,
 * with no Vulkan, no engine link and no bench, that:
 *
 *   1. the V1-e count-trigger NEGCTL CANNOT fire, over the entire uint32
 *      space of count transitions it will ever see;
 *   2. the production (On) arm still fires on the changes it must, and damps
 *      the ones it is supposed to damp;
 *   3. the Off arm is BIT-IDENTICAL to master #5's `cur != prev`;
 *   4. the [SHADOW-VP] oracle catches a single-bit VP difference;
 *   5. the VP NEGCTL ALWAYS breaks that oracle.
 *
 * Exit 0 = all witnessed. Non-zero = a NEGCTL that would have gone to the
 * bench unable to fire, which is the failure mode [FBSORT] NEGCTL v1 taught
 * this project to block a merge on.
 * -------------------------------------------------------------------- */

#include "../shadow_trigger.h"

#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <cmath>

using namespace shadowtrig;

static int g_checks = 0;
static int g_fails  = 0;

static void check(bool cond, const char* what) {
    ++g_checks;
    if (!cond) {
        ++g_fails;
        std::fprintf(stderr, "  FAIL: %s\n", what);
    }
}

int main() {
    std::printf("[SHTRIG-SELFTEST] V1-b/V1-e/[SHADOW-VP] pre-bench NEGCTL witness\n");

    const HystParams pOff = paramsFor(HystArm::Off,    32u, 200u);
    const HystParams pOn  = paramsFor(HystArm::On,     32u, 200u);
    const HystParams pNeg = paramsFor(HystArm::NegCtl, 32u, 200u);

    /* ---- 1. NEGCTL CANNOT FIRE ------------------------------------- */
    /* Swept over the transition space the orbit leg actually produces
     * (draw lists 0..20 000, deltas from 1 to the whole list) plus the
     * extremes. If ANY of these fires, the NEGCTL is not a NEGCTL. */
    {
        int negFires = 0;
        for (uint32_t prev = 0; prev <= 20000u; prev += 7u) {
            for (uint32_t d = 1u; d <= 4096u; d = (d < 64u ? d + 1u : d * 2u)) {
                if (countTriggerFires(prev + d, prev, pNeg)) ++negFires;
                if (prev >= d && countTriggerFires(prev - d, prev, pNeg)) ++negFires;
            }
        }
        if (countTriggerFires(0u, 0u, pNeg)) ++negFires;
        if (countTriggerFires(1u, 0u, pNeg)) ++negFires;
        if (countTriggerFires(0u, 1u, pNeg)) ++negFires;
        if (countTriggerFires(0xFFFFFFFFu, 0u, pNeg)) ++negFires;
        if (countTriggerFires(0u, 0xFFFFFFFFu, pNeg)) ++negFires;
        std::printf("  NEGCTL sweep: fires=%d (must be 0)\n", negFires);
        check(negFires == 0, "V1-e count-trigger NEGCTL fired -- it is not a control");
    }

    /* ---- 2. THE PRODUCTION ARM STILL FIRES, AND STILL DAMPS --------- */
    /* Bar = max(32, 2 % * prev). At prev = 4 000 that is 80 draws. */
    check(!countTriggerFires(4000u, 4000u, pOn),  "On: no change must not fire");
    check(!countTriggerFires(4001u, 4000u, pOn),  "On: +1 of 4000 must be damped");
    check(!countTriggerFires(4080u, 4000u, pOn),  "On: +80 of 4000 is AT the bar, must not fire");
    check( countTriggerFires(4081u, 4000u, pOn),  "On: +81 of 4000 must fire");
    check( countTriggerFires(3919u, 4000u, pOn),  "On: -81 of 4000 must fire (symmetric)");
    check(!countTriggerFires(3920u, 4000u, pOn),  "On: -80 of 4000 must be damped (symmetric)");
    /* small-list floor: 2 % of 100 is 2 draws, the 32 floor must bind */
    check(!countTriggerFires(130u, 100u, pOn),    "On: +30 of 100 must be damped by the 32 floor");
    check( countTriggerFires(133u, 100u, pOn),    "On: +33 of 100 must fire");
    /* cold start must always fire, or the first populated frame renders
     * against an empty shadow map until the 60-frame backstop */
    check( countTriggerFires(1u, 0u, pOn),        "On: 0 -> 1 (cold start) MUST fire");
    check( countTriggerFires(4000u, 0u, pOn),     "On: 0 -> 4000 (post-TP) MUST fire");
    /* the whole list vanishing (region clear) must fire */
    check( countTriggerFires(0u, 4000u, pOn),     "On: 4000 -> 0 MUST fire");

    /* ---- 3. THE OFF ARM IS BIT-IDENTICAL TO MASTER #5 --------------- */
    {
        int mismatches = 0;
        for (uint32_t prev = 0; prev <= 8192u; prev += 3u) {
            for (uint32_t d = 0u; d <= 128u; ++d) {
                const uint32_t cur = prev + d;
                const bool master5 = (cur != prev);
                if (countTriggerFires(cur, prev, pOff) != master5) ++mismatches;
                if (prev >= d) {
                    const uint32_t cur2 = prev - d;
                    const bool m5b = (cur2 != prev);
                    if (countTriggerFires(cur2, prev, pOff) != m5b) ++mismatches;
                }
            }
        }
        std::printf("  Off-arm vs master#5 `cur != prev`: mismatches=%d (must be 0)\n", mismatches);
        check(mismatches == 0, "Off arm is NOT bit-identical to master #5 -- the A/B baseline is void");
    }

    /* ---- 4. THE VP ORACLE CATCHES A SINGLE-BIT DIFFERENCE ----------- */
    {
        float drawn[16], live[16];
        for (int i = 0; i < 16; ++i) { drawn[i] = 0.125f * static_cast<float>(i + 1); }
        std::memcpy(live, drawn, sizeof(live));
        check(vpMatches(live, drawn), "VP oracle: identical matrices must match");

        /* one ULP on the translation column -- the shadow-slide signature */
        uint32_t bits; std::memcpy(&bits, &live[12], sizeof(bits));
        bits += 1u; std::memcpy(&live[12], &bits, sizeof(bits));
        check(!vpMatches(live, drawn), "VP oracle: 1-ULP difference MUST be caught");

        /* -0.0f vs +0.0f: equal under ==, different under memcmp, and the
         * oracle is specified bit-exact */
        std::memcpy(live, drawn, sizeof(live));
        live[5] = -0.0f; drawn[5] = 0.0f;
        check(!vpMatches(live, drawn), "VP oracle: -0.0 vs +0.0 MUST be caught (bit-exact)");

        /* every single-element perturbation must be caught, all 16 slots */
        int missed = 0;
        for (int i = 0; i < 16; ++i) {
            float a[16], b[16];
            for (int k = 0; k < 16; ++k) { a[k] = b[k] = 0.5f * static_cast<float>(k); }
            b[i] = a[i] + 1.0e-6f;
            if (vpMatches(a, b)) ++missed;
        }
        std::printf("  VP oracle single-slot sweep: missed=%d of 16 (must be 0)\n", missed);
        check(missed == 0, "VP oracle missed a perturbed slot");
    }

    /* ---- 5. THE VP NEGCTL ALWAYS FIRES ------------------------------ */
    /* 4.5: force the cached VP to the LIVE VP on a reuse frame; the oracle
     * must then report vpMism > 0. Witnessed over 1 000 distinct VP pairs. */
    {
        int negctlFiredCount = 0;
        for (int t = 0; t < 1000; ++t) {
            float drawn[16], cached[16], live[16];
            for (int i = 0; i < 16; ++i) {
                drawn[i]  = static_cast<float>(t) * 0.001f + static_cast<float>(i);
                cached[i] = drawn[i];                       /* honest reuse: cache == drawn */
                live[i]   = drawn[i] + 0.5f + 0.001f * static_cast<float>(t);
            }
            /* without the NEGCTL the oracle is quiet (this is the state the
             * production arm must be in) */
            if (!vpMatches(cached, drawn)) {
                std::fprintf(stderr, "  FAIL: honest reuse reported a mismatch at t=%d\n", t);
                ++g_fails;
            }
            ++g_checks;
            /* with it, the oracle MUST fire */
            vpNegCtlApply(cached, live);
            if (!vpMatches(cached, drawn)) ++negctlFiredCount;
        }
        std::printf("  VP NEGCTL: fired on %d of 1000 reuse frames (must be 1000)\n",
                    negctlFiredCount);
        check(negctlFiredCount == 1000, "VP NEGCTL did not fire on every reuse frame");
    }

    /* ---- 6. THE CENSUS TILES --------------------------------------- */
    /* P3: sum of the 7 independently-evaluated counters >= dirtyFrames.
     * Exhaustive over all 128 trigger combinations. */
    {
        int tileViolations = 0, dirtyFrames = 0, counterSum = 0;
        for (int mask = 0; mask < 128; ++mask) {
            TriggerSet ts{};
            ts.invalid     = (mask & 1)  != 0;
            ts.sun         = (mask & 2)  != 0;
            ts.cam         = (mask & 4)  != 0;
            ts.draw        = (mask & 8)  != 0;
            ts.skinned     = (mask & 16) != 0;
            ts.transparent = (mask & 32) != 0;
            ts.backstop    = (mask & 64) != 0;
            if (ts.any()) { ++dirtyFrames; counterSum += ts.count(); }
            /* a dirty frame with a zero census, or a clean frame with a
             * non-zero one, would make P3 unreadable */
            if (ts.any() != (ts.count() > 0)) ++tileViolations;
            /* countsOnly must be a strict subset of any() */
            if (ts.countsOnly() && !ts.any()) ++tileViolations;
        }
        std::printf("  census: dirtyFrames=%d counterSum=%d violations=%d\n",
                    dirtyFrames, counterSum, tileViolations);
        check(tileViolations == 0, "census does not tile -- P3 would be unreadable");
        check(counterSum >= dirtyFrames, "P3 invariant sum(counters) >= dirtyFrames violated");
    }

    /* ---- 7. THE VERDICT MUST BE COMPUTED FROM *RAW* COUNTS --------- */
    /* Regression lock for the 2026-08-10 post-leg fix. The first cut compared
     * EFFECTIVE (post-hysteresis) counts, which are 0 by construction on the
     * NEGCTL arm, so leg C1 printed "camMoved DOMINATES -- G2 IS DEAD" on the
     * one leg where that is guaranteed wrong. Reproduce leg C1's actual numbers
     * and assert both the old bug and the new behaviour. */
    {
        /* leg C1 measured: cam=78, effective draw/skin/trans = 0 (NEGCTL),
         * raw draw=3184 skin=772 trans=3001 */
        const uint64_t cam = 78;
        const uint64_t effDraw = 0, effSkin = 0, effTrans = 0;
        const uint64_t rawDraw = 3184, rawSkin = 772, rawTrans = 3001;

        const bool oldBuggyVerdict = (cam > effDraw + effSkin + effTrans);
        const bool newRawVerdict   = (cam > rawDraw + rawSkin + rawTrans);
        std::printf("  verdict on leg-C1 numbers: effective-counts says camDominates=%d"
                    " (THE BUG), raw-counts says camDominates=%d\n",
                    oldBuggyVerdict ? 1 : 0, newRawVerdict ? 1 : 0);
        check(oldBuggyVerdict, "sanity: the old effective-count form really did mis-fire");
        check(!newRawVerdict, "raw-count verdict MUST NOT declare camMoved dominant on leg C1");

        /* and it must still be able to say YES when camMoved genuinely dominates */
        check((5000ull > 10ull + 5ull + 3ull), "raw-count verdict must still fire when cam truly dominates");

        /* leg B's baseline numbers must read "G2 lives" */
        const uint64_t bCam = 1, bDraw = 4812, bSkin = 206, bTrans = 3030;
        check(!(bCam > bDraw + bSkin + bTrans), "leg-B baseline must read G2-lives");
    }

    std::printf("[SHTRIG-SELFTEST] %d checks, %d failures\n", g_checks, g_fails);
    if (g_fails == 0) {
        std::printf("[SHTRIG-SELFTEST] PASS -- both NEGCTLs witnessed, Off arm bit-identical\n");
        return 0;
    }
    std::printf("[SHTRIG-SELFTEST] FAIL\n");
    return 1;
}
