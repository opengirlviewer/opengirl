#pragma once
// The size the scene is drawn at when a render resolution is chosen (Preferences > Graphics): that height, with the window's own
// proportions (2560x1440 and 1920x1080 in a 16:9 window, and right on wide screens too).
// A very flat window asks for more width than a card can make (1920x40 at 1080p = 51,840; cards stop at 16,384 or 32,768), and a little
// less flat for more memory than it has (1920x85 at 1440p = 47 million pixels). So the width stops at the card's limit and at 8 times
// the chosen height (three 16:9 screens side by side need 5.3); the height follows, so the proportions stay. maxSide 0 = no limit known.
#include <cstdint>

struct RenderExtent { uint32_t width, height; };

inline RenderExtent renderExtentFor(uint32_t windowWidth, uint32_t windowHeight, uint32_t chosenHeight, uint32_t maxSide) {
    if (chosenHeight == 0 || windowHeight == 0) return {windowWidth, windowHeight};
    const uint64_t width = (static_cast<uint64_t>(windowWidth) * chosenHeight + windowHeight / 2u) / windowHeight;
    const uint32_t widest = maxSide != 0 && maxSide < 8u * chosenHeight ? maxSide : 8u * chosenHeight;
    if (width > widest) {
        const uint64_t height = (static_cast<uint64_t>(widest) * windowHeight + windowWidth / 2u) / windowWidth;
        return {widest, static_cast<uint32_t>(height > 0 ? height : 1u)};
    }
    return {static_cast<uint32_t>(width > 0 ? width : 1u), chosenHeight};
}
