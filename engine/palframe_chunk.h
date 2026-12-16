#pragma once

#include <cstdint>

// Pure decision shared by the render-thread batch driver and its standalone
// selftest. A probe-bearing ES3c slice must fit the slots visible at its PASS A
// boundary. Once the feed is full, every probe refuses and an ordinary-width
// slice is safe because every avatar takes the complete CPU lane.
struct PalFrameChunkDecision {
    uint32_t count;
    bool capacityTail;
    bool capacityFull;
};

inline bool PalFrame_ShouldChunk(uint32_t count, uint32_t ordinaryWidth,
                                 bool featureEnabled, bool mtEnabled,
                                 bool shadowArmed, uint32_t fanOutThreshold) {
    return featureEnabled && mtEnabled && !shadowArmed
        && count >= fanOutThreshold && count > ordinaryWidth;
}

inline PalFrameChunkDecision PalFrame_ChooseChunk(uint32_t remainingItems,
                                                   uint32_t ordinaryWidth,
                                                   bool es3cActive,
                                                   uint32_t feedSlotsRemaining) {
    if (remainingItems == 0u || ordinaryWidth == 0u)
        return { 0u, false, false };

    uint32_t take = remainingItems < ordinaryWidth ? remainingItems : ordinaryWidth;
    if (!es3cActive)
        return { take, false, false };
    if (feedSlotsRemaining == 0u)
        return { take, false, true };
    if (take > feedSlotsRemaining)
        return { feedSlotsRemaining, true, false };
    return { take, false, false };
}
