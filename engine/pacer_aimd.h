/* pacer_aimd.h -- [P1b lane M 2026-10-11] the CPU-token controller's core: AIMD on k by a PROBE DIFFERENTIAL (prereg
 * lanes/lane-M_PACER_PREREG_2026-10-11.md §P1b + Envy's 03:4x ruling). Pure: no clock, no gate, no globals. The owner
 * (ladder_pool's tokFrame, PIN_RENDER) feeds one sample per tick and applies k to the gate. Header-only so a selftest can
 * drive it with a synthetic plant.
 *  - A sample is the interval between successive ticks; a tick that skips d frame numbers contributes interval / d.
 *  - A cycle is 8 frames: 2 settle + 6 measured; m = the median of the 6. m_old = the previous cycle's m (the 6 frames just
 *    before any change made at its end); delta = m - m_old; limit = max(1 ms, 3 % of m_old).
 *  - The last step raised k and delta > limit: k - 1, and no raise for 4 cycles (the knee was found).
 *  - Else delta <= limit and a token request queued during the cycle: k + 1. Nothing queued = nothing to learn: k stays.
 *  - Any frame longer than 2 x m_old: k = max(k_min, k / 2) at once, and the cycle restarts (multiplicative decrease).
 *  - A tick that skips more than 8 frame numbers (a stall, a TP) voids the cycle: no step.
 *  - The load level drifts as the scene arrives, so no frame is ever compared to a fixed target: only to the frames just
 *    before. k stays in [k_min, k_max]; forceK > 0 pins k and steps nothing (the CPU NEG arm). */
#pragma once

#include <algorithm>
#include <cstdint>
#include <cstring>

namespace pacer {

struct AimdK {
    static constexpr int kCycle = 8, kSettle = 2, kFreeze = 4;
    enum Act : int { kNone = 0, kVoid, kSpike, kRef, kHold, kKnee, kFrozen, kRaise, kForced };
    struct Out { int act = kNone; int kPrev = 0; double mOld = 0.0, mNew = 0.0, delta = 0.0, limit = 0.0; bool waited = false; };

    int kMin = 2;
    int k = 3;
    double per[kCycle] = {};
    int n = 0;
    double mOld = 0.0;   /* 0 = no reference yet */
    bool lastRaised = false;
    int freeze = 0;
    bool started = false;
    uint32_t lastFrame = 0;
    double lastT = 0.0;

    static const char* name(int a) {
        static const char* const s[] = { "none", "void", "spike", "ref", "hold", "knee", "frozen", "raise", "forced" };
        return (a >= 0 && a <= kForced) ? s[a] : "?";
    }
    /* a new load: start conservative and re-learn the reference */
    void restart(int kStart) { k = kStart; n = 0; mOld = 0.0; lastRaised = false; freeze = 0; }

    /* One tick. kMax = the ceiling now; forceK > 0 pins k. takeWaited() is called once per completed or voided cycle (and
     * on a spike): did a token request queue since its last call? The caller applies k when out.kPrev != k. */
    template <class F> Out tick(uint32_t frame, double tMs, int kMax, int forceK, F&& takeWaited) {
        Out o;
        o.kPrev = k;
        o.mOld = mOld;
        kMax = std::max(kMin, kMax);
        if (forceK > 0) k = forceK;
        if (!started) { started = true; lastFrame = frame; lastT = tMs; return o; }
        if (frame <= lastFrame) return o;   /* no new frame number */
        const uint32_t d = frame - lastFrame;
        const double sample = (tMs - lastT) / (double)d;
        lastFrame = frame; lastT = tMs;
        if (d > (uint32_t)kCycle) {   /* a stall or a TP: this cycle is void */
            o.act = n ? kVoid : kNone;
            n = 0;
            (void)takeWaited();
            return o;
        }
        if (forceK <= 0 && mOld > 0.0 && sample > 2.0 * mOld) {
            o.act = kSpike;
            o.mNew = sample; o.delta = sample - mOld; o.limit = std::max(1.0, 0.03 * mOld);
            k = std::max(kMin, k / 2);
            lastRaised = false; n = 0;
            (void)takeWaited();
            return o;
        }
        per[n++] = sample;
        if (n < kCycle) return o;
        n = 0;
        double a[kCycle - kSettle];
        std::memcpy(a, per + kSettle, sizeof a);
        std::sort(a, a + (kCycle - kSettle));
        const double m = 0.5 * (a[2] + a[3]);
        o.mNew = m;
        o.waited = takeWaited();
        bool raised = false;
        if (forceK > 0) o.act = kForced;
        else if (mOld <= 0.0) o.act = kRef;
        else {
            o.delta = m - mOld;
            o.limit = std::max(1.0, 0.03 * mOld);
            if (lastRaised && o.delta > o.limit) { k = std::max(kMin, k - 1); freeze = kFreeze; o.act = kKnee; }
            else if (freeze > 0) { --freeze; o.act = kFrozen; }
            else if (o.delta <= o.limit && o.waited && k < kMax) { ++k; raised = true; o.act = kRaise; }
            else o.act = kHold;
        }
        if (forceK <= 0 && k > kMax) k = kMax;
        lastRaised = raised;
        mOld = m;
        return o;
    }
};

}  // namespace pacer
