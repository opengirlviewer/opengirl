#pragma once
// When to empty the pool of inverse bind matrices (VulkanEngine::_invBindResident / _invBindPoolUsed).
//
// The pool keeps one place per worn (rigged) mesh for as long as the viewer runs, and nothing gives a place back:
// after 13,189 different meshes (a long evening in clubs) it was full for good, and every mesh not seen before was
// skipped: people who came later had no clothes, hair or body until the viewer was restarted.
//
// The rule, asked once per frame BEFORE the first mesh is placed (PIN_ENGINE, no lock, no Vulkan here):
//   - a teleport, and more than half is used: empty it (the wait hides behind the teleport screen);
//   - the last frame had to skip a mesh: empty it, what is in view is put back in the same frame;
//   - the last frame handed out places and never reached the card: empty it, or those meshes would be drawn with what
//     the places held before (nothing, or after an emptying another mesh's matrices) until the next emptying.
// No loop: the frame after an emptying shows how much the view alone needs. When that is more than three quarters of
// the pool, emptying it buys little, so the next one waits kTightPauseS.
#include <cstdint>

struct InvBindRefill {
    enum class Why : uint8_t { No, Teleport, Full, Lost };
    static constexpr double kTightPauseS = 60.0;

    bool     tight = false;      // the view alone needs more than three quarters of the pool
    bool     measure = false;    // the last frame was the first one after an emptying: `used` is what the view needs
    double   lastAt = 0.0;
    uint32_t count = 0;

    // nowS: seconds, any clock that only goes forward. used / capacity: places. skipped: the last frame had no room for a
    // mesh. teleported: a teleport emptied the scene since the last call. lost: the last frame's new places were never sent.
    Why decide(double nowS, uint32_t used, uint32_t capacity, bool skipped, bool teleported, bool lost = false) {
        if (measure) {
            tight = skipped || used > capacity - capacity / 4;
            measure = false;
        }
        Why why = Why::No;
        if (lost) why = Why::Lost;
        else if (teleported && used > capacity / 2) why = Why::Teleport;
        else if (skipped && (!tight || nowS - lastAt >= kTightPauseS)) why = Why::Full;
        if (why == Why::No) return why;
        // After a teleport the next frame is almost empty: that says nothing about the new place.
        measure = why != Why::Teleport;
        if (why == Why::Teleport) tight = false;
        lastAt = nowS;
        ++count;
        return why;
    }
};
