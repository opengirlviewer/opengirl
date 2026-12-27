#pragma once
// Buttons that only the mouse presses.
//
// In the right-click menu the arrows and Enter choose from the moment it opens (renderer_c_api.cpp, nav_in_viewer_menu),
// and an arrow is also the key that walks on. These buttons act at once, on somebody else or on an object, and we cannot
// take it back. The arrows and Tab pass over them, and a key does not press one that was just clicked either.
// The windows that spend L$ take no Space, Enter or arrows at all (ui_unasked_window.h).
//
// PIN_RENDER: around one button of the UI command loop; no state of its own.

#include "imgui.h"
#include <cstdint>

namespace UiMouseOnly {

struct Entry { uint32_t id; const char* label; };
// Viewer.GUI.Panels.renderContextMenu; tests/ui_command_loop_selftest.cpp fails when one is no longer there.
inline constexpr Entry kButtons[] = {
    {4312, "Eject"},
    {4313, "Ban"},
    {4316, "Return"},
    {4325, "Delete"},
    {4328, "Drop"},
};

inline bool is(uint32_t id) {
    for (const Entry& e : kButtons)
        if (e.id == id) return true;
    return false;
}

// ImGui::Button for any id of the command loop.
inline bool button(uint32_t id, const char* label, const ImVec2& size) {
    if (!is(id)) return ImGui::Button(label, size);
    ImGui::PushItemFlag(ImGuiItemFlags_NoNav, true);
    const bool pressed = ImGui::Button(label, size);
    ImGui::PopItemFlag();
    return pressed && ImGui::GetIO().MouseReleased[ImGuiMouseButton_Left];
}

}  // namespace UiMouseOnly
