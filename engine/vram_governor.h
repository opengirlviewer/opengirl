#pragma once
// ============================================================================
// [VRAM-GOV] shared thresholds (2026-09-13). DEFAULT-ON; these are TUNING knobs, not
// an opt-in — there is no value that disables the governor, only values that move it.
// Shared by texture_manager.cpp (texture residency + admission) and
// resource_manager.cpp (atlas grow / shrink), so the two tenants of device memory
// steer on ONE ceiling instead of two.
//
//   OPENGIRL_VRAM_TARGET_PCT  (default 90) steady-state ceiling on device `used`.
//                             THE HARD RULE (owner, 2026-09-13): `used` must never
//                             exceed this. Every allocation that would cross it —
//                             texture upload, atlas growth, atlas recommit — is
//                             refused, and residency is shed until it holds.
//   OPENGIRL_VRAM_SHED_PCT    (default 93) arm the corrective shed above this.
//   OPENGIRL_VRAM_TEX_FLOOR_MB(default 384) the texture allowance never falls below
//                             this, so a non-texture blowout (atlas + 4K framebuffers
//                             alone over target) degrades to a small resident set
//                             instead of evicting the crowd to zero and losing the
//                             device. It is the ONE place `used` may sit above target
//                             — and the atlas shrink exists to make it stop.
// Both percentages are read as PERCENT (0-100) and clamped; shed is clamped to >= target
// so the latch can never invert into the single-threshold oscillator.
// ============================================================================
#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include <cstdlib>

inline float vramGovTargetPct() {
    static const float v = []() {
        const char* e = og_getenv("OPENGIRL_VRAM_TARGET_PCT");
        float p = e ? (float)std::atof(e) : 90.0f;
        if (p < 50.0f) p = 50.0f;
        if (p > 99.0f) p = 99.0f;
        return p / 100.0f;
    }();
    return v;
}
inline float vramGovShedPct() {
    static const float v = []() {
        const char* e = og_getenv("OPENGIRL_VRAM_SHED_PCT");
        float p = e ? (float)std::atof(e) : 93.0f;
        if (p < 50.0f) p = 50.0f;
        if (p > 100.0f) p = 100.0f;
        float f = p / 100.0f;
        return (f < vramGovTargetPct()) ? vramGovTargetPct() : f;
    }();
    return v;
}
inline float vramGovTexFloorMB() {
    static const float v = []() {
        const char* e = og_getenv("OPENGIRL_VRAM_TEX_FLOOR_MB");
        float m = e ? (float)std::atof(e) : 384.0f;
        return (m < 0.0f) ? 0.0f : m;
    }();
    return v;
}
