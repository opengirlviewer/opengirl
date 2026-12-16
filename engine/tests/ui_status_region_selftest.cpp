// Status-bar region width + name fit (lane-ALPHA 2026-10-25): FREE, CPU-only, no ImGui.
// shots8: a 1 px overflow clamped the region to its 60 px minimum and kept it there after the
// lower-priority groups were dropped, so "Dore" was cut beside ~70 px of free space.
//   L1  a region whose natural width fits after the drops is drawn at its natural width (whole);
//   L2  with no drop needed it shrinks by exactly the overflow (never below its minimum); after
//       drops it gets min(natural, its width + the freed slack);
//   L3  every room width: no overlap, everything inside [left,right], the menu at the right edge,
//       every visible width >= its minimum, nothing wider than its natural width;
//   E   fitWithEllipsis: unchanged when the (ink) measure fits, else the longest whole-codepoint
//       prefix + U+2026 that fits, no trailing space, never a cut codepoint;
//   INK a name whose ink fits but whose advance does not is drawn unchanged.
// NEGCTL: the legacy clamp (layoutStatus(..., true)) must violate L1/L2; the old pass-through draw
// must violate E.
#include "ui_status_layout.h"
#include <cstdio>
#include <string>
#include <vector>

using UiKit::StatusMeasure;
using UiKit::layoutStatus;

static int failures = 0;
static bool quiet = false;   // NEGCTL passes count violations without printing them
static void check(bool ok, const char* what, float room) {
    if (!ok) { if (++failures <= 12 && !quiet) std::fprintf(stderr, "  FAIL %s (room=%.1f)\n", what, room); }
}

// A bar shaped like the live one at scale 1: brand, region (min 60), coordinates (prio 3),
// session (prio 2), clock (prio 7), fps/sim/obj/nearby metrics, DD group, HUD/Text/location
// buttons, music, IM, alerts, menu.
static std::vector<StatusMeasure> bar(float regionNatural) {
    auto m = [](float w, int prio, int group = 0, bool metric = false, bool menu = false, float minimum = 0) {
        StatusMeasure s; s.width = w; s.priority = prio; s.group = group; s.metric = metric; s.menu = menu; s.minimum = minimum; return s; };
    return {
        m(80, 1),                              // brand
        m(regionNatural, 90, 0, false, false, 60), // region
        m(120, 3),                             // coordinates
        m(26, 9),                              // maturity
        m(50, 8),                              // balance
        m(70, 7),                              // clock
        m(95, 2),                              // session
        m(60, 40, 0, true),                    // fps
        m(55, 6, 0, true),                     // sim
        m(80, 5, 0, true),                     // obj
        m(70, 4, 0, true),                     // nearby
        m(30, 50, 1, true), m(26, 50, 1, true), m(55, 50, 1, true), m(26, 50, 1, true), // DD group
        m(70, 20), m(60, 20), m(50, 20), m(60, 20), m(70, 20), // HUDs Text LM+ SLURL Home
        m(40, 60), m(50, 70), m(45, 80),       // music IM alerts
        m(26, 100, 0, false, true),            // menu
    };
}

static float usedWidth(const UiKit::StatusLayout& L, const std::vector<StatusMeasure>& in, float scale) {
    float total = 0; int prev = -1;
    for (unsigned i = 0; i < L.count; ++i) if (L.items[i].visible) {
        if (prev >= 0) {
            const bool same = in[prev].group && in[prev].group == in[i].group;
            total += ((!same && (in[prev].metric || in[i].metric)) ? 10.f : 3.f) * scale;
        }
        total += L.items[i].width; prev = int(i);
    }
    return total;
}

// Runs L1/L2/L3 over rooms 300..2600 px for a set of natural region widths; returns violations.
static int layoutViolations(bool legacy) {
    const int before = failures;
    for (float natural : {58.f, 61.f, 75.f, 123.f, 240.f}) {
        const auto in = bar(natural);
        // The same bar with the region at its natural width but no minimum: what fits without shrinking.
        for (int r = 300; r <= 2600; r += 1) {
            const float room = float(r), scale = 1;
            const auto L = layoutStatus(room, scale, in.data(), unsigned(in.size()), legacy);
            const float left = std::min(14 * scale, room * .1f), right = std::max(left, room - 10 * scale);
            const auto& region = L.items[1];
            // L3
            float prevEnd = -1; int menu = int(in.size()) - 1;
            for (unsigned i = 0; i < L.count; ++i) {
                const auto& p = L.items[i];
                if (!p.visible) continue;
                check(p.x >= left - .01f && p.x + p.width <= right + .01f, "L3 inside [left,right]", room);
                check(p.width <= (in[i].width) + .01f, "L3 never wider than natural", room);
                if (in[i].minimum > 0) check(p.width >= std::min(in[i].width, in[i].minimum) - .01f, "L3 >= min(natural, minimum)", room);
                if (int(i) != menu) { check(p.x >= prevEnd - .01f, "L3 no overlap", room); prevEnd = p.x + p.width; }
            }
            check(L.items[menu].visible && std::abs(L.items[menu].x + L.items[menu].width - right) < .01f, "L3 menu at right edge", room);
            check(prevEnd <= L.items[menu].x + .01f, "L3 nothing under the menu", room);
            if (!region.visible) continue;
            // L1 / L2: the slack left after the layout is used by the region before anything else.
            const float slack = (right - left) - usedWidth(L, in, scale);
            check(slack > -.01f, "L3 total fits", room);
            if (region.width < natural - .01f)
                check(slack < .01f, "L1/L2 region short of natural while space is free", room);
        }
    }
    return failures - before;
}

static const std::string kDots = "\xE2\x80\xA6";
static float cps(const std::string& s) { int n = 0; for (unsigned char c : s) if ((c & 0xC0) != 0x80) ++n; return float(n); }
static bool boundary(const std::string& s, size_t i) { return i == 0 || i >= s.size() || (static_cast<unsigned char>(s[i]) & 0xC0) != 0x80; }

// Ellipsis rules over names x rooms, with a fixed-pitch INK measure (7 px per codepoint, minus 2 px
// of trailing side bearing that an advance measure would count).
template<class Fit> static int fitViolations(Fit fit) {
    const int before = failures;
    auto ink = [](const std::string& s) { return s.empty() ? 0.f : 7 * cps(s) - 2; };
    const std::vector<std::string> names = { "Dore", "Blue Moon Bay", "Welcome Area", "A", "Blue Moon Bay ",
        "\xC3\x9Cnicode Regi\xC3\xB6n", "\xE6\x9D\xB1\xE4\xBA\xAC Tokyo Sim", "Long Region Name For The Status Bar" };
    for (const auto& name : names) for (int r = 0; r <= 300; ++r) {
        const float room = float(r);
        const std::string got = fit(name, room, ink);
        if (ink(name) <= room) { check(got == name, "E fits -> unchanged", room); continue; }
        const bool dotted = got.size() >= kDots.size() && got.compare(got.size() - kDots.size(), kDots.size(), kDots) == 0;
        check(dotted, "E ends in the ellipsis", room);
        if (!dotted) continue;
        const std::string head = got.substr(0, got.size() - kDots.size());
        check(name.compare(0, head.size(), head) == 0, "E prefix", room);
        check(boundary(name, head.size()), "E codepoint boundary", room);
        check(head.empty() || head.back() != ' ', "E no trailing space", room);
        if (!head.empty()) check(ink(got) <= room, "E fits the room", room);
        size_t next = head.size();
        while (next < name.size() && name[next] == ' ') ++next;
        do { ++next; } while (next < name.size() && !boundary(name, next));
        if (next < name.size()) check(ink(name.substr(0, next) + kDots) > room, "E longest prefix", room);
    }
    return failures - before;
}

int main() {
    // L1-L3 with the new layout: 0 violations.
    const int now = layoutViolations(false);
    // NEGCTL: the legacy clamp must leave the region short of natural while space is free.
    const int saved = failures;
    quiet = true;
    const int legacy = layoutViolations(true);
    failures = saved;
    quiet = false;
    // Ellipsis rules: 0 violations; NEGCTL pass-through must violate.
    const int fitNow = fitViolations([](const std::string& s, float room, auto ink) { return UiKit::fitWithEllipsis(s, room, ink); });
    const int saved2 = failures;
    quiet = true;
    const int fitOld = fitViolations([](const std::string& s, float, auto) { return s; });
    failures = saved2;
    quiet = false;
    // INK: "Dore" = 4 codepoints, ink 26 px, advance 28 px; a 27 px room draws it whole.
    auto ink = [](const std::string& s) { return s.empty() ? 0.f : 7 * cps(s) - 2; };
    const bool inkWhole = UiKit::fitWithEllipsis(std::string("Dore"), 27, ink) == "Dore";
    const bool advanceCut = UiKit::fitWithEllipsis(std::string("Dore"), 27, [](const std::string& s) { return 7 * cps(s); }) != "Dore";
    // L2 exact: one overflow, no drop: the region shrinks by exactly the overflow.
    std::vector<StatusMeasure> two(3);
    two[0].width = 100; two[0].priority = 1;
    two[1].width = 200; two[1].priority = 90; two[1].minimum = 60;
    two[2].width = 26; two[2].priority = 100; two[2].menu = true;
    const float room = 14 + 10 + 100 + 3 + 200 + 3 + 26 - 25;   // 25 px over
    const auto L2 = layoutStatus(room, 1, two.data(), 3);
    const auto L2old = layoutStatus(room, 1, two.data(), 3, true);
    const bool l2exact = std::abs(L2.items[1].width - 175) < .01f && L2.items[0].visible;
    const bool l2oldClamped = std::abs(L2old.items[1].width - 60) < .01f;
    if (now || fitNow || !inkWhole || !advanceCut || !l2exact || !l2oldClamped || legacy == 0 || fitOld == 0) {
        std::fprintf(stderr, "FAIL ui-status-region: layout=%d fit=%d inkWhole=%d advanceCut=%d l2exact=%d(%.1f) l2oldClamped=%d negLayout=%d negFit=%d\n",
                     now, fitNow, inkWhole, advanceCut, l2exact, L2.items[1].width, l2oldClamped, legacy, fitOld);
        return 1;
    }
    std::printf("PASS ui-status-region: L1-L3 0 violations over 5 region widths x 2301 rooms; L2 exact (200 -> 175 for a 25 px overflow); "
                "ink fit keeps 'Dore' whole where advance would cut; ellipsis rules 0 violations; NEGCTL legacy clamp %d, pass-through %d\n",
                legacy, fitOld);
    return 0;
}
