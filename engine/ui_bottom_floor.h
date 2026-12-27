#pragma once
#include <cmath>
// BOTTOM-DOCK FLOOR (owner 12-05, alpha 5; Envy rulings: SHIFT y only, r1 = DockBL / DockBR only).
// Owner words: "the new bottom position for panels should be all-the-way to the bottom... when they go past
// the horizontal position... sit above the buttons", and "it needs to readjust when it gets resized. It
// can't store the value". So: stateless, evaluated every frame from the window's CURRENT rect and the
// island's CURRENT rect. Two floors: floorLo = the screen's bottom edge, the island top = above the
// centred toolbar. A rect whose bottom sits within 2 px of either floor goes to floorLo, or to the island
// top when its x-span overlaps the island's (half-open: touching edges do not overlap). A rect on neither
// floor is left alone (the user dragged it off: never snap back), and it re-engages when dropped back on a
// floor. No island (toolbar closed) = floorLo for every rect. The height never changes (SHIFT, not grow).
// Pure: no ImGui, no state; renderer_c_api.cpp feeds it, ui_bottom_floor_selftest.cpp proves it (and the
// island width / centring below).
namespace UiFloor {
struct Island { bool valid; float x0, x1, top; };
constexpr float kSnapPx = 2.0f;
// true = the window sits on a floor; *outY = the y that puts its bottom on the floor it belongs to.
inline bool place(float x, float y, float w, float h, float floorLo, const Island& isl, float* outY) {
  const float bottom = y + h;
  const bool onLo = std::fabs(bottom - floorLo) <= kSnapPx;
  const bool onHi = isl.valid && std::fabs(bottom - isl.top) <= kSnapPx;
  if (!onLo && !onHi) return false;
  const bool overlap = isl.valid && x < isl.x1 && x + w > isl.x0;
  *outY = (overlap ? isl.top : floorLo) - h;
  return true;
}

// BOTTOM BAR ISLAND (owner 12-05, alpha 5 D1): the ##toolbar window is only as wide as its centred button
// row, so the world renders to the window's bottom edge left and right of it. Both halves are pure so the
// CPU selftest proves them; renderer_c_api.cpp feeds them (the row measure, then the next frame's Begin).
// islandWidth: the natural row (fixedW = button frames + spacing, textW = labels unshrunk) + both window
// paddings, ceil'd, + kIslandMarginPx (keeps the row's own shrink test clear of ImGui's whole-pixel window
// size). No buttons = 0 = no island (the plain full-width strip).
constexpr float kIslandMarginPx = 2.0f;
inline float islandWidth(int buttons, float fixedW, float textW, float padX) {
  return buttons > 0 ? std::ceil(fixedW + textW + 2.0f * padX) + kIslandMarginPx : 0.0f;
}
// fitRow: a row wider than its window. The labels shrink first, to 0.60 as since 12-05; then the room inside and between
// the buttons goes, evenly, down to 6 and 2 px; only then do the labels shrink further, to 0.40. fits = all words in sight.
struct Row { float padX, gapX, k; bool fits; };
inline Row fitRow(int buttons, float textW, float avail, float padX, float gapX) {
  Row r{padX, gapX, 1.0f, true};
  const float fixed = buttons * 2.0f * padX + (buttons - 1) * gapX;
  if (buttons <= 0 || !(textW > 0.0f) || fixed + textW <= avail) return r;
  const float room = avail - buttons;   // each label is rounded up to a whole pixel
  constexpr float soft = 0.60f, hard = 0.40f;
  r.k = (room - fixed) / textW;
  if (r.k >= soft) return r;
  const float minPad = padX < 6.0f ? padX : 6.0f, minGap = gapX < 2.0f ? gapX : 2.0f;
  const float least = buttons * 2.0f * minPad + (buttons - 1) * minGap, over = fixed + soft * textW - room;
  const float t = over < fixed - least ? over / (fixed - least) : 1.0f;
  r.padX = padX - t * (padX - minPad);
  r.gapX = gapX - t * (gapX - minGap);
  r.k = t < 1.0f ? soft : (room - least) / textW;
  if (r.k < hard) { r.k = hard; r.fits = false; }
  return r;
}
// narrowToIsland: the strip the panel sent (*x, *w) -> the island, centred in it (floor of the half gap).
// false = left alone: no island yet (0), or a row not narrower than the strip (it keeps the full strip and
// its labels shrink inside it, the 12-05 centred-row rule). y and height are never touched.
inline bool narrowToIsland(float islandW, float* x, float* w) {
  if (!(islandW > 0.0f) || !(islandW < *w)) return false;
  *x += std::floor((*w - islandW) * 0.5f);
  *w = islandW;
  return true;
}
}
