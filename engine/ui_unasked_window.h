#pragma once
// Windows that open by themselves because somebody else did something: a teleport, friendship, group or object offer,
// and a script's menu, link or map destination. The person may be typing at that moment.
//
// ImGui gives a window the keyboard when it appears: the text box being typed in is closed and the window's first
// button (Accept, Teleport, Open) becomes the current item, so the next Space or Enter presses it. These windows
// appear without taking the keyboard, as the toasts and the LIVE badge already do. A click still focuses them.
// Focusing also brought them to the front, so frontOnAppear() does that part alone.
//
// Windows that can spend the person's L$ (kMoney) are here too, asked for or not, and take no Space / Enter / arrow keys
// at all, also after a click in them: only the mouse presses a button that pays. Typing an amount still works.
//
// A window that appears later in the same list takes the focus and goes in front (all of them appear at once when a hidden
// UI comes back), so frontAfterList() brings these windows to the front once more after the last one.
//
// PIN_RENDER: called around Begin() of UI_BEGIN_WINDOW and at the end of the list, on the render thread.

#include "imgui.h"
#include "imgui_internal.h"
#include <cstring>
#include <vector>

namespace UiUnasked {

// Matched on the title's "##" part. The titles are Viewer.GUI.PanelSpec's; tests/unasked_window_selftest.cpp fails
// when one of these is no longer there. "Script Dialog##hs" is matched whole: "##hs" is every panel's.
inline const char* const kTitles[] = {
    "##hs_notif_modal",     // offers and requests (the visible title names which)
    "Script Dialog##hs",    // llDialog, llTextBox
    "##hs_loadurl",         // llLoadURL
    "##hs_scripttp",        // llMapDestination
    "##restart_warn",       // the region restarts in a minute
};
inline const char* const kMoney[] = {
    "##hs_pay",             // pay a person or an object
    "##hs_groupjoin",       // join a group, with its fee
    "##hs_debitask",        // let an object take L$
};

template <size_t N>
inline bool endsWithOneOf(const char* title, const char* const (&ends)[N]) {
    const size_t n = std::strlen(title);
    for (const char* t : ends) {
        const size_t k = std::strlen(t);
        if (n >= k && std::strcmp(title + n - k, t) == 0) return true;
    }
    return false;
}

inline bool spendsMoney(const char* title) { return endsWithOneOf(title, kMoney); }
inline bool opensUnasked(const char* title) { return endsWithOneOf(title, kTitles) || spendsMoney(title); }

inline ImGuiWindowFlags flags(const char* title) {
    return (opensUnasked(title) ? ImGuiWindowFlags_NoFocusOnAppearing : ImGuiWindowFlags_None)
         | (spendsMoney(title) ? ImGuiWindowFlags_NoNavInputs : ImGuiWindowFlags_None);
}

inline std::vector<ImGuiID> appeared;   // in this list, in its order

inline void popupsToFront() {
    for (ImGuiPopupData& popup : ImGui::GetCurrentContext()->OpenPopupStack)
        if (popup.Window) ImGui::BringWindowToDisplayFront(popup.Window);
}

// Right after Begin(): on the frame such a window appears, put it in front of the other windows. Open menus and
// popups stay above it, as they do above toasts.
inline void frontOnAppear(const char* title) {
    ImGuiWindow* w = ImGui::GetCurrentWindow();
    if (!w->Appearing || w->DockIsActive || !opensUnasked(title)) return;
    ImGui::BringWindowToDisplayFront(w);
    popupsToFront();
    appeared.push_back(w->ID);
}

inline void frontAfterList() {
    if (appeared.empty()) return;
    for (ImGuiID id : appeared)
        if (ImGuiWindow* w = ImGui::FindWindowByID(id)) ImGui::BringWindowToDisplayFront(w);
    popupsToFront();
    appeared.clear();
}

}  // namespace UiUnasked
