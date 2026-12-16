#pragma once
#include <cmath>
namespace UiFrost {
// Owner 12-05 (alpha 5): integer percent 0..20, default 10 (no file / unreadable). Rounds half away from zero,
// matching the Haskell clampUiFrost, so an old fractional ui_frost.txt loads to the same integer on both sides.
inline constexpr float kDefaultPercent=10;
inline float clampPercent(float value){return std::isfinite(value)?std::round(value<0?0:value>20?20:value):0;}
inline bool schedule(float percent,bool hasPanels){return clampPercent(percent)>0&&hasPanels;}
}
