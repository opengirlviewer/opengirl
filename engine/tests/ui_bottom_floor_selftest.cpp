// BOTTOM-DOCK FLOOR + BOTTOM BAR ISLAND selftest (alpha 5, owner 12-05): ui_bottom_floor.h. CPU only: no ImGui, no Vulkan.
#include "ui_bottom_floor.h"
#include <cstdio>
#include <cstdlib>

static int failures = 0;
static void check(bool ok, const char* message) {
    std::printf("%s %s\n", ok ? "PASS" : "FAIL", message);
    if (!ok) ++failures;
}

int main() {
    // 3840x2160 screen, toolbar island x 1600..2240, top 2125 (35 px bar).
    const float lo = 2160.f;
    const UiFloor::Island isl{true, 1600.f, 2240.f, 2125.f};
    const UiFloor::Island none{false, 0.f, 0.f, 0.f};
    float y = -1.f;

    // A bottom-left slot window, 700 x 500, placed by the panel with its bottom on the bar top (the island top).
    check(UiFloor::place(0, 2125 - 500, 700, 500, lo, isl, &y) && y == lo - 500, "off the island -> the screen bottom");
    check(UiFloor::place(0, lo - 500, 700, 500, lo, isl, &y) && y == lo - 500, "off the island, already at the bottom: stays");
    // Drag-resize its right edge across the island's left edge (x + w > 1600) and back.
    check(UiFloor::place(0, lo - 500, 1700, 500, lo, isl, &y) && y == 2125 - 500, "resized across the island edge -> above the island");
    check(UiFloor::place(0, 2125 - 500, 1700, 500, lo, isl, &y) && y == 2125 - 500, "overlapping, already above: stays");
    check(UiFloor::place(0, 2125 - 500, 1500, 500, lo, isl, &y) && y == lo - 500, "resized back off the island -> the screen bottom");
    // Half-open: touching the island's left edge is not an overlap; one pixel more is.
    check(UiFloor::place(0, lo - 500, 1600, 500, lo, isl, &y) && y == lo - 500, "edge touch (x + w == island x0) is off the island");
    check(UiFloor::place(0, lo - 500, 1601, 500, lo, isl, &y) && y == 2125 - 500, "one pixel over the edge is on the island");
    check(UiFloor::place(2240, lo - 500, 700, 500, lo, isl, &y) && y == lo - 500, "right side: x == island x1 is off the island");
    // Snap band: within 2 px engages, 3 px does not.
    check(UiFloor::place(0, lo - 500 - 2, 700, 500, lo, isl, &y) && y == lo - 500, "2 px above the floor engages");
    check(!UiFloor::place(0, lo - 500 - 3, 700, 500, lo, isl, &y), "3 px off the floor: left alone");
    // A window the user dragged up off the floor is never snapped back.
    check(!UiFloor::place(100, 900, 700, 500, lo, isl, &y), "dragged off the floor: left alone");
    // The height never changes: only y is returned (SHIFT, not grow). Toolbar closed: the screen bottom for all.
    check(UiFloor::place(1700, lo - 300 - 1, 400, 300, lo, none, &y) && y == lo - 300, "no island -> the screen bottom even under the centre");
    check(!UiFloor::place(1700, 2125 - 300, 400, 300, lo, none, &y), "no island: the old bar top is not a floor");

    // BOTTOM BAR ISLAND (alpha 5 D1): islandWidth + narrowToIsland. These were planted in
    // strip_layout_selftest.cpp, which no CMake target builds (unwired since 2026-09-12); proven here instead.
    // 3 buttons, FramePadding.x 15, ItemSpacing.x 12 -> fixed 3*2*15 + 2*12 = 114; labels 60; WindowPadding.x 18.
    check(UiFloor::islandWidth(3, 114.f, 60.f, 18.f) == 212.f, "island = natural row + 2 paddings + 2 px margin");
    check(UiFloor::islandWidth(2, 100.25f, 50.5f, 10.f) == 173.f, "a fractional row is ceil'd before the margin");
    check(UiFloor::islandWidth(0, 0.f, 0.f, 18.f) == 0.f, "no buttons = no island");
    float sx = 0.f, sw = 3840.f;
    check(UiFloor::narrowToIsland(212.f, &sx, &sw) && sx == 1814.f && sw == 212.f && sx + sw * .5f == 1920.f,
          "full 3840 strip -> a 212 px island centred on 1920");
    sx = 0.f; sw = 3840.f;
    check(UiFloor::narrowToIsland(213.f, &sx, &sw) && sx == 1813.f && sw == 213.f,
          "odd gap: x = floor of the half gap (centre within 1 px)");
    sx = 100.f; sw = 1000.f;
    check(UiFloor::narrowToIsland(200.f, &sx, &sw) && sx == 500.f && sw == 200.f, "centred in the strip the panel sent, not the screen");
    sx = 100.f; sw = 120.f;
    check(!UiFloor::narrowToIsland(500.f, &sx, &sw) && sx == 100.f && sw == 120.f,
          "a row wider than its strip keeps the full strip (labels shrink inside it)");
    sx = 100.f; sw = 212.f;
    check(!UiFloor::narrowToIsland(212.f, &sx, &sw) && sx == 100.f && sw == 212.f, "a row exactly the strip width keeps the strip");
    sx = 0.f; sw = 3840.f;
    check(!UiFloor::narrowToIsland(0.f, &sx, &sw) && sx == 0.f && sw == 3840.f, "no island yet (0) = the plain full-width strip");

    // fitRow: the thirteen buttons of the real bar at text size 2.0 (labels 1566 px, FramePadding.x 12, ItemSpacing.x 8, window padding 8).
    auto width = [](const UiFloor::Row& r, int n, float text) { return n * 2 * r.padX + (n - 1) * r.gapX + r.k * text + n; };
    UiFloor::Row r = UiFloor::fitRow(13, 1566.f, 1904.f, 12.f, 8.f);
    check(r.k < 1.f && r.k >= .6f && r.padX == 12.f && r.gapX == 8.f && width(r, 13, 1566.f) <= 1904.1f, "1920 px: smaller labels are enough");
    r = UiFloor::fitRow(13, 1566.f, 2000.f, 12.f, 8.f);
    check(r.k == 1.f && r.padX == 12.f && r.gapX == 8.f, "a row that fits is left alone");
    check(13 * 24.f + 12 * 8.f + .6f * 1566.f > 1264.f, "1280 px: with 0.60 alone words were cut off");
    r = UiFloor::fitRow(13, 1566.f, 1264.f, 12.f, 8.f);
    check(r.fits && r.k == .6f && r.padX > 6.f && r.padX < 12.f && r.gapX > 2.f && r.gapX < 8.f && width(r, 13, 1566.f) <= 1264.1f, "1280 px: every word fits, less room around them");
    r = UiFloor::fitRow(13, 1566.f, 1008.f, 12.f, 8.f);
    check(r.fits && r.k < .6f && r.k >= .4f && r.padX == 6.f && r.gapX == 2.f && width(r, 13, 1566.f) <= 1008.1f, "1024 px: every word fits, smaller labels");
    r = UiFloor::fitRow(13, 1566.f, 640.f, 12.f, 8.f);
    check(!r.fits && r.k == .4f, "far too narrow: not below 0.40, and it says so");
    r = UiFloor::fitRow(13, 1566.f, 1008.f, 4.f, 1.f);
    check(r.padX == 4.f && r.gapX == 1.f, "padding already below the floor is never made larger");
    r = UiFloor::fitRow(0, 0.f, 100.f, 12.f, 8.f);
    check(r.k == 1.f && r.fits, "no buttons: nothing to fit");

    std::printf("UI-BOTTOM-FLOOR: %s (%d failures)\n", failures ? "FAIL" : "PASS", failures);
    return failures ? EXIT_FAILURE : EXIT_SUCCESS;
}
