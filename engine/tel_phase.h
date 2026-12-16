// tel_phase.h -- [TELPHASE 2026-09-14, rung R5b] the ENGINE twin of
// src/Viewer/Frame/TelPhase.hs. De-cluster the periodic diagnostic/oracle
// cadence so 60-75 independent subsystems stop firing on the same frame.
//
// == The measurement that motivated this ==
//
// Pooled over six independent BoxName TestVenue 60-av replay legs (two bases,
// 26 455 frames, LIVE+STEADY), bucketing every frame by its residue:
//
//   f % 120 == 0    n=218   totalMs 112.45   (+60.90 vs every other frame)
//   f % 120 == 1    n=224   totalMs  97.12   (+45.57)   <-- THIS FILE'S TARGET
//   f % 120 == 60   n=219   totalMs  74.41   (+22.86)
//   everything else n=25455 totalMs  51.55
//
// Frame 1920 carries 63 distinct telemetry tags and f1921 another 20; a normal
// frame carries one or two. Excluding just those three residues (2.5 % of
// frames) moves p99 by -8 to -21 ms across eight legs and removes 50-100 % of
// the >150 ms frames.
//
// The `% 120 == 1` residue is the ENGINE's: `_frameCount` is one behind the
// Haskell/CSV frame number, so an engine gate written `_frameCount % 120 == 0`
// lands on CSV frame 1. `ssboUpdateMs` alone is +29.86 ms of that +45.57.
// Full analysis: memory/_R5_LIVE_TAIL_RESULT_2026-09-14.md (SS1.3, SS2, SS2.1).
//
// == What this changes, and what it does NOT change ==
//
// It changes only WHICH frame a periodic site fires on. Every site keeps its
// period, so every site fires exactly as often, prints exactly the same lines
// and computes exactly the same thing. Nothing is gated off, nothing is
// throttled, no work is removed. The total work per 120 frames is identical; it
// is spread over the window instead of landing on one frame.
//
// That is deliberate: the arc is CPU-driven VARIANCE, not the mean
// (feedback-cpu-arc-is-variance-not-gpu-deflection-2026-09-07). Expect the tail
// to move and the mean to be ~flat. A large mean win would mean something was
// silently switched off, and the emission-count oracle must be believed over
// the timing.
//
// == PIN class: PIN_ENGINE ==
//
// Every call site in this header's consumers is already on the engine's own
// record/submit/present lane or on hs-render inside an FFI call. Nothing moves
// between threads; no thunk domain changes owner; no sole-forcer claim is
// needed or made. The only thing that moves is an integer comparison's
// right-hand side (CLAUDE.md PIN TAXONOMY).
//
// == Default-ON, opt-OUT ==
//
// OPENGIRL_TELPHASE=0 (or =false) restores residue 0 at every site, i.e.
// exactly the pre-rung behaviour, so the OFF arm IS the production path
// (feedback-off-arm-must-be-the-production-path-2026-09-08). It is the SAME env
// var the Haskell half reads, so one switch moves both halves together, and
// both arms are the SAME binary. The OFF arm pays one already-initialised
// static bool load plus the same `%` it paid before.
//
// == Site id allocation -- READ BEFORE ADDING A CALL ==
//
//   0 - 58    Haskell, the mod-120 / mod-60 family   (src/Viewer/Frame/TelPhase.hs)
//   59        reserved
//   60 - 89   ENGINE (this file's consumers)
//   90 - 101  Haskell, the mod-600 family
//
// 13 is coprime with 60, 120, 240, 300, 600 and 1200, and every id is < 120 <=
// the smallest period in use, so s -> (13s+7) mod P is INJECTIVE on the whole id
// space at every period: two distinct ids can never share a residue, and no
// engine id can ever collide with a Haskell one. No id in 60..89 maps to
// residue 0 at any period used here (that would need s = 101 at P=120,
// s = 221 at P=240, s = 161 at P=300).
//
// == Coupling rule -- READ BEFORE ADDING A CALL ==
//
// Two sites that MUST fire on the SAME frame (one arms or enables what the
// other reads) must be given the SAME site id. Two sites that merely happen to
// share a period must be given DIFFERENT ids. A coupled pair that stops firing
// together is a silent wrong-value bug, not a perf bug.
//
// NESTED PERIODS are the sharp edge. If an inner gate of period Q sits inside
// an outer gate of period P with P | Q, giving BOTH the same id preserves the
// nesting exactly, because ((13s+7) mod Q) mod P == (13s+7) mod P whenever
// P divides Q. Giving them different ids silences the inner gate FOREVER.
// Live instances: vk_engine.cpp INVBIND-IMMUT (240 outer / 1200 inner, id 64)
// and draw_builder.cpp REFEED (the mod-120 forceFull at :9067 is what lets
// execution reach the [REFEED-OWN] print at :9293 -- both id 77).
//
#ifndef OPENGIRL_ENGINE_TEL_PHASE_H
#define OPENGIRL_ENGINE_TEL_PHASE_H

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include <cstdint>
#include <cstdlib>
#include <cstring>

namespace telphase {

// The residue site `s` fires on within period `p`, ignoring the env switch.
// Pure, constexpr, no allocation.
constexpr uint64_t residue(uint64_t p, uint64_t s) {
    return p <= 1 ? 0ull : (s * 13ull + 7ull) % p;
}

// Read once, cached for the process. Cannot be constexpr: it reads the
// environment. The function-local static in an inline function is a single
// shared object across every translation unit (no ODR problem) and its
// initialisation is thread-safe (C++11 magic statics); after initialisation a
// call is a load and a predictable branch.
inline bool enabled() {
    static const bool k = []() -> bool {
        const char* v = og_getenv("OPENGIRL_TELPHASE");
        if (v == nullptr) return true;
        if (std::strcmp(v, "0") == 0) return false;
        if (std::strcmp(v, "false") == 0) return false;
        return true;
    }();
    return k;
}

// The residue site `s` actually fires on: `residue(p, s)` when phasing is on,
// 0 when OPENGIRL_TELPHASE=0 (the production path).
inline uint64_t phase(uint64_t p, uint64_t s) {
    if (p <= 1) return 0ull;
    if (!enabled()) return 0ull;
    return residue(p, s);
}

// The phased replacement for `frame % period == 0`.
//   before:  if ((frameCount % 120) == 0) { ... }
//   after:   if (telphase::due(120, 70, frameCount)) { ... }
// `f` is widened from whatever the call site's counter is (uint32_t frame
// params, uint64_t counters, std::atomic<uint64_t> via its implicit
// conversion). Same single `%` and compare the site paid before.
inline bool due(uint64_t p, uint64_t s, uint64_t f) {
    if (p <= 1) return true;
    return (f % p) == phase(p, s);
}

} // namespace telphase

#endif // OPENGIRL_ENGINE_TEL_PHASE_H
