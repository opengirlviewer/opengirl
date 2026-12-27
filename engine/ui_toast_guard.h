#pragma once
// A toast's buttons must not land under a click that was meant for something else.
//   INERT: a toast ignores clicks for kArmS after it appears and after every move. It looks faded meanwhile.
//   HOLD:  while the pointer is over a toast and the hand is moving, a NEW toast waits; it would take the top place and
//          push the one being aimed at down. A pointer that rests kRestS lets it in (inert at first, like any other).
//
// PIN_RENDER: one instance, used inside renderer_submit_ui only. Keys are the toasts' window names (they hold the id).

#include "imgui.h"
#include "renderer_c_api.h"
#include <string>
#include <unordered_map>

namespace UiToastGuard {

constexpr double kArmS = 0.7, kRestS = 1.5;

struct Guard {
    struct Seen { float y = 0; double since = 0; int frame = -1; ImVec2 lo, hi; };
    std::unordered_map<std::string, Seen> seen;
    ImVec2 mouse = ImVec2(-1, -1);
    double movedAt = -1e9;
    bool holding = false;

    // Once per submit, before the first toast.
    void beginFrame(ImVec2 pointer, bool pressed, double now, int frame) {
        if (pointer.x != mouse.x || pointer.y != mouse.y || pressed) { mouse = pointer; movedAt = now; }
        bool over = false;
        for (auto it = seen.begin(); it != seen.end();) {
            if (it->second.frame < frame - 1) { it = seen.erase(it); continue; }
            const Seen& s = it->second;
            over = over || (pointer.x >= s.lo.x && pointer.x < s.hi.x && pointer.y >= s.lo.y && pointer.y < s.hi.y);
            ++it;
        }
        holding = over && now - movedAt < kRestS;
    }

    // A toast not on screen yet waits while the hold lasts: the caller skips its commands.
    bool waits(const char* name) const { return holding && seen.find(name) == seen.end(); }

    // After the toast's Begin(). True = its widgets are inert this frame.
    bool inert(const char* name, ImVec2 pos, ImVec2 size, double now, int frame) {
        auto [it, fresh] = seen.try_emplace(name);
        Seen& s = it->second;
        const float d = pos.y - s.y;
        if (fresh || d > 1.0f || d < -1.0f) s.since = now;
        s.y = pos.y; s.frame = frame; s.lo = pos; s.hi = ImVec2(pos.x + size.x, pos.y + size.y);
        return now - s.since < kArmS;
    }
};

// at = a toast's UI_SET_WINDOW_POS. Its UI_END_WINDOW if the toast has to wait, else at.
inline uint32_t skipTo(const Guard& guard, const UICommand_C* cmds, uint32_t count, uint32_t at) {
    uint32_t b = at + 1;
    while (b < count && cmds[b].type != UI_BEGIN_WINDOW && cmds[b].type != UI_END_WINDOW) ++b;
    if (b >= count || cmds[b].type != UI_BEGIN_WINDOW || !guard.waits(cmds[b].text)) return at;
    while (b < count && cmds[b].type != UI_END_WINDOW) ++b;
    return b < count ? b : at;
}

}  // namespace UiToastGuard
