#pragma once
// ===========================================================================
// [AVDEMAND] F2 of Muddy's fix (lane-GUI 2026-12-20; owner ruling "avatar demand owns room; textures give in distance
// bands"). Header-only so engine/tests/atlas_va_policy_test.cpp drives the same arithmetic the governor runs.
//
// THE TRIGGER (avDemandNow): >= 1 avatar whose census wait reason is atlasPause or atlasFull (avatar_wait.cpp) AND the
// atlas refused a growth since the previous driver reading. Neither half alone is demand: a refusal alone was measured
// to buy no room (FIX12 Amendment 3), and an avatar waiting with no refusal is not waiting on room.
// THE LATCH: arms on the first reading with avDemandNow, releases after kReleaseReadings consecutive readings without it.
// THE BANDS, in order. Each band runs only on readings with avDemandNow true; it opens only after the band before it has
// nothing droppable left above its floor, or has run kBandReadings readings:
//   B0  off-frustum, through the governor's existing stages (+ the Haskell refit's buffer steps = 0) -- not on screen
//   B1  in-frustum >= 48 m      floor  64 px
//   B2  in-frustum 24 - 48 m    floor 256 px
//   B3  in-frustum  8 - 24 m    floor 512 px (= VRAM_SHED_IN_TIER_MIN)
//   NEVER: < 8 m, and any texture with NO distance key (it may be right in front of the camera), bakes, pinned.
// Edges: 24 / 48 m are computeDiscardLevel's cuts (TextureCache.hs), 8 m is the governor's in-frustum near tier.
// After B3: kExhausted, the [AVDEMAND] bands-exhausted witness (F3's trigger; F3 is not built).
// Opt-out OPENGIRL_TEX_AVDEMAND=0 (read in texture_manager.cpp): no trigger, no bands, no B0 flag.
// ===========================================================================
#include <cstdint>

namespace texband {

enum Band : uint8_t { kB0 = 0, kB1Far = 1, kB2Medium = 2, kB3MedClose = 3, kExhausted = 4, kNever = 5 };

inline constexpr float kNearM = 8.0f, kMedM = 24.0f, kFarM = 48.0f;
inline constexpr float kNoDistSq = 1.0e11f;          // at or above = no distance key (the governor's default is 1e12)
inline constexpr uint32_t kBandReadings = 2;          // a band that still has work opens the next after this many
inline constexpr uint32_t kReleaseReadings = 3;       // consecutive readings without demand end the episode
inline constexpr float kAimMarginMB = 64.0f;          // one pool block past the grow limit

inline const char* bandName(uint8_t b) {
    static const char* const k[6] = {"B0", "B1far", "B2medium", "B3medclose", "exhausted", "never"};
    return b < 6 ? k[b] : "?";
}

// The in-frustum band of a texture at camera distance^2 `distSq`. No key (or NaN) is NEVER, not FAR.
inline Band bandOf(float distSq) {
    if (!(distSq >= 0.0f) || distSq >= kNoDistSq) return kNever;
    if (distSq >= kFarM * kFarM) return kB1Far;
    if (distSq >= kMedM * kMedM) return kB2Medium;
    if (distSq >= kNearM * kNearM) return kB3MedClose;
    return kNever;
}

inline uint32_t bandFloorPx(uint8_t b) {
    switch (b) {
        case kB1Far: return 64u;
        case kB2Medium: return 256u;
        case kB3MedClose: return 512u;
        default: return UINT32_MAX;   // B0 / exhausted / never: the banded stage drops nothing
    }
}

// May the banded stage drop ONE mip of a texture in band `b`? Never below the band's floor.
inline bool canDrop(uint8_t b, uint32_t maxDim, uint32_t mipLevels) {
    if (b < kB1Far || b > kB3MedClose || mipLevels <= 1) return false;
    return (maxDim >> 1) >= bandFloorPx(b);
}

inline Band nextBand(uint8_t b) {
    switch (b) {
        case kB0: return kB1Far;
        case kB1Far: return kB2Medium;
        case kB2Medium: return kB3MedClose;
        case kB3MedClose: return kExhausted;
        default: return static_cast<Band>(b);
    }
}

inline bool avDemandNow(uint32_t heldAv, uint64_t refusedSinceLastReading) {
    return heldAv > 0 && refusedSinceLastReading > 0;
}

// One driver reading of the latch. armedEdge / releasedEdge report the transition this reading made.
struct Latch { bool armed = false; uint32_t falseRun = 0; };
inline void latchStep(Latch& l, bool now, bool& armedEdge, bool& releasedEdge) {
    armedEdge = releasedEdge = false;
    if (now) {
        if (!l.armed) { l.armed = true; armedEdge = true; }
        l.falseRun = 0;
    } else if (l.armed && ++l.falseRun >= kReleaseReadings) {
        l.armed = false; l.falseRun = 0; releasedEdge = true;
    }
}

// Band progress, stepped once per reading the band ran (avDemandNow true), AFTER its drops. `left` = candidates in the
// band still droppable above its floor. Returns true when the next band opened.
struct BandState { uint8_t band = kB0; uint32_t readings = 0; };
inline bool afterReading(BandState& s, uint32_t left) {
    if (s.band >= kExhausted) return false;
    ++s.readings;
    if (left == 0 || s.readings >= kBandReadings) { s.band = nextBand(s.band); s.readings = 0; return true; }
    return false;
}

// The per-reading aim: what `used` must lose for the refused pool's next growth to bind, plus one block. growLimitMB
// <= 0 (no refused pool) gives the margin alone.
inline float aimMB(float usedMB, float growLimitMB) {
    const float need = growLimitMB > 0.0f ? usedMB - growLimitMB + kAimMarginMB : kAimMarginMB;
    return need > kAimMarginMB ? need : kAimMarginMB;
}

}  // namespace texband
