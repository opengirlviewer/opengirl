#pragma once
// ===========================================================================
// WINDOW CHROME: MINIMIZE + MAXIMIZE / RESTORE AT THE TOP-RIGHT (lane-DEVFIX 2026-12-07, bug 2 W3)
// ===========================================================================
// The owner (12-05, Ellie hour): a window "doesn't have minimize type tools on it like a window should have
// at the top-right corner"; "the triangle doesn't really allow us proper resize function. it started as a
// maximized window so it was just tricky to get it to a correct size."
//
// Every titled FLOATING window gets two buttons left of its X, in the Windows MDI convention:
//     expanded            [_] [ ] [X]      _ = minimize (collapse to the title bar), [ ] = maximize
//     maximized           [_] [=] [X]      [=] = restore (two overlapping squares)
//     minimized           [=] [ ] [X]      restore (expand), or maximize straight from the title bar
// ImGui's own top-left collapse triangle is switched off for floating windows (style.WindowMenuButtonPosition
// = ImGuiDir_None, overlay_system.cpp theme block); the title-bar double-click (GUI-4) still minimizes.
//
// MAXIMIZE fills the work band (UiKit::workBand: below the menu / status bar, above the toolbar) and keeps
// following it if the band changes; RESTORE returns the exact rect the window had. A window that is already
// band-sized without a recorded restore rect (a big size saved in imgui_panels.ini, a window just pulled off
// a dock node) shows RESTORE too, and restores to the panel's DECLARED default size (GUI-4's record), centred
// in the band. Moving or resizing a maximized window by hand ends "maximized" (the window stays where the
// owner put it). The maximized state is in memory only; the ini keeps the size, as for any other window.
//
// Not drawn on: docked windows (the dock node owns the rect; its tab bar has its own controls), '##' chrome
// (no title bar), fit / auto-resize windows (menus, toasts, the status strip), NoCollapse (no minimize) and
// NoResize windows (no maximize).
//
// PIN_RENDER: called inside UI_BEGIN_WINDOW right after Begin() on the render thread; the one map below is
// written and read only there.

#include "imgui.h"
#include "imgui_internal.h"
#include "ui_pick_theme.h"
#include <unordered_map>

namespace UiChrome {

struct MaxRec { bool on = false; ImRect restore; ImRect applied; };
inline std::unordered_map<ImGuiID, MaxRec> maxRecs;

inline bool nearRect(const ImRect& a, const ImRect& b, float tol = 1.5f) {
    return ImFabs(a.Min.x - b.Min.x) <= tol && ImFabs(a.Min.y - b.Min.y) <= tol
        && ImFabs(a.Max.x - b.Max.x) <= tol && ImFabs(a.Max.y - b.Max.y) <= tol;
}

// The full (expanded) rect of a window, collapsed or not.
// ImVec2 arithmetic is spelled out in this header: ImGui's operators exist only when imgui_internal.h was
// included before the first imgui.h, and this header must not depend on its includer's order.
inline ImRect fullRect(const ImGuiWindow* w) {
    return ImRect(w->Pos.x, w->Pos.y, w->Pos.x + w->SizeFull.x, w->Pos.y + w->SizeFull.y);
}

inline void placeRect(ImGuiWindow* w, const ImRect& r) {
    ImGui::SetWindowPos(w, r.Min, ImGuiCond_Always);
    ImGui::SetWindowSize(w, r.GetSize(), ImGuiCond_Always);
}

enum class Icon { Minimize, Maximize, Restore };

inline void drawIcon(ImDrawList* dl, const ImRect& bb, Icon icon, ImU32 col) {
    const float s = bb.GetWidth();
    const float t = ImMax(1.0f, IM_TRUNC(s / 14.0f));
    const ImVec2 c = bb.GetCenter();
    const float e = IM_TRUNC(s * 0.30f);           // half extent of the glyph
    switch (icon) {
    case Icon::Minimize:
        dl->AddLine(ImVec2(c.x - e, c.y + e * 0.6f), ImVec2(c.x + e, c.y + e * 0.6f), col, t);
        break;
    case Icon::Maximize:
        dl->AddRect(ImVec2(c.x - e, c.y - e), ImVec2(c.x + e, c.y + e), col, 0.0f, 0, t);
        break;
    case Icon::Restore: {
        const float o = IM_TRUNC(e * 0.45f);         // offset of the back square
        dl->AddLine(ImVec2(c.x - e + o, c.y - e), ImVec2(c.x + e, c.y - e), col, t);       // back square: top
        dl->AddLine(ImVec2(c.x + e, c.y - e), ImVec2(c.x + e, c.y + e - o), col, t);       //              right
        dl->AddRect(ImVec2(c.x - e, c.y - e + o), ImVec2(c.x + e - o, c.y + e), col, 0.0f, 0, t);  // front
        break;
    }
    }
}

inline bool button(ImGuiWindow* w, const char* idStr, const ImRect& bb, Icon icon) {
    const ImGuiID id = w->GetID(idStr);
    if (!ImGui::ItemAdd(bb, id)) return false;
    bool hovered = false, held = false;
    const bool pressed = ImGui::ButtonBehavior(bb, id, &hovered, &held);
    const ImGuiCol plate = held ? ImGuiCol_ButtonActive : ImGuiCol_ButtonHovered;
    if (hovered)
        w->DrawList->AddRectFilled(bb.Min, bb.Max, ImGui::GetColorU32(plate));
    // The title's own ink, as the X beside them has: the page ink on Cottage's red bar was 2.1:1.
    drawIcon(w->DrawList, bb, icon,
        ImGui::GetColorU32(UiPick::MarkInk(UiPick::TitleInk(), hovered, ImGui::GetStyleColorVec4(plate))));
    return pressed;
}

// Call right after Begin() for the current window.
//   titleFontSize / titlePad: the font size and FramePadding in effect DURING Begin (the title font and a kit
//   window's padding are popped right after it), so the buttons line up with ImGui's own X.
//   titleTextW: the visible title's width in that font. hasClose: the window has an X.
//   declared / haveDeclared: the panel's declared default size (GUI-4's record).
//   band: the work band; an empty band falls back to the main viewport's work area.
inline void titleButtons(ImGuiWindowFlags flags, bool hasClose, float titleFontSize, ImVec2 titlePad,
                         float titleTextW, ImVec2 declared, bool haveDeclared, ImRect band) {
    ImGuiWindow* w = ImGui::GetCurrentWindow();
    if (!w || (flags & ImGuiWindowFlags_NoTitleBar) || w->DockIsActive) return;
    if (flags & (ImGuiWindowFlags_AlwaysAutoResize | ImGuiWindowFlags_ChildWindow | ImGuiWindowFlags_Popup)) return;
    const bool canMin = !(flags & ImGuiWindowFlags_NoCollapse);
    const bool canMax = !(flags & ImGuiWindowFlags_NoResize);
    if (!canMin && !canMax) return;
    if (band.GetWidth() < 64.0f || band.GetHeight() < 64.0f) {
        const ImGuiViewport* vp = ImGui::GetMainViewport();
        band = ImRect(vp->WorkPos.x, vp->WorkPos.y, vp->WorkPos.x + vp->WorkSize.x, vp->WorkPos.y + vp->WorkSize.y);
    }

    ImGuiContext& g = *GImGui;
    const ImRect tb = w->TitleBarRect();
    const float sz = titleFontSize;
    const float gap = g.Style.ItemInnerSpacing.x;
    float right = tb.Max.x - titlePad.x;                 // ImGui's X sits at [right - sz, right]
    if (hasClose) right -= sz + gap;
    const float y = tb.Min.y + titlePad.y - UiLook::TitleLift(w->Collapsed);
    ImRect bbMax, bbMin;
    if (canMax) { bbMax = ImRect(right - sz, y, right, y + sz); right -= sz + gap; }
    if (canMin) { bbMin = ImRect(right - sz, y, right, y + sz); right -= sz + gap; }

    // State. A maximized window that the owner moved / resized is no longer maximized; one that still sits
    // on the band it was given follows the band if the band moved (viewport resize, toolbar toggled).
    MaxRec& rec = maxRecs[w->ID];
    const ImRect now = fullRect(w);
    if (rec.on) {
        if (!nearRect(now, rec.applied)) rec.on = false;
        else if (!nearRect(rec.applied, band)) { placeRect(w, band); rec.applied = band; }
    }
    const bool bandSized = now.GetWidth() >= band.GetWidth() * 0.9f && now.GetHeight() >= band.GetHeight() * 0.9f;
    const bool showRestore = rec.on || bandSized;

    ImGui::PushClipRect(tb.Min, tb.Max, false);
    // A long title running under the buttons: cover it with the title-bar colour from the first button on.
    const float textEnd = tb.Min.x + titlePad.x + titleTextW
        + (UiPick::lookOn ? UiLook::MarkWidth(tb.GetWidth(), tb.GetHeight()) + gap : 0.0f);
    if (textEnd > right + gap) {
        const bool focused = g.NavWindow && g.NavWindow->RootWindowDockTree == w->RootWindowDockTree;
        const ImGuiCol bg = w->Collapsed ? ImGuiCol_TitleBgCollapsed : focused ? ImGuiCol_TitleBgActive : ImGuiCol_TitleBg;
        const ImVec2 lo(right + gap * 0.5f, tb.Min.y + 1.0f), hi(tb.Max.x - titlePad.x - (hasClose ? sz + gap : 0.0f), tb.Max.y - 1.0f);
        if (UiPick::lookOn) UiLook::TitleCover(w->DrawList, lo, hi, w->Collapsed);
        else w->DrawList->AddRectFilled(lo, hi, ImGui::GetColorU32(bg));
    }
    const ImGuiNavLayer navBackup = w->DC.NavLayerCurrent;
    const ImGuiItemFlags itemBackup = g.CurrentItemFlags;
    w->DC.NavLayerCurrent = ImGuiNavLayer_Menu;
    g.CurrentItemFlags |= ImGuiItemFlags_NoNavDefaultFocus;

    if (canMin && button(w, "#BG_MINIMIZE", bbMin, w->Collapsed ? Icon::Restore : Icon::Minimize))
        w->WantCollapseToggle = true;                    // exactly ImGui's own collapse button, applied next Begin
    if (canMax && button(w, "#BG_MAXIMIZE", bbMax, (showRestore && !w->Collapsed) ? Icon::Restore : Icon::Maximize)) {
        if (w->Collapsed) ImGui::SetWindowCollapsed(w, false, ImGuiCond_Always);
        if (showRestore && !w->Collapsed) {
            ImRect target;
            if (rec.on) {
                target = rec.restore;
            } else {
                const ImVec2 sizeDef = haveDeclared && declared.x > 1.0f && declared.y > 1.0f
                    ? ImMin(declared, band.GetSize()) : ImVec2(band.GetWidth() * 0.6f, band.GetHeight() * 0.6f);
                const ImVec2 mid = band.GetCenter();
                const ImVec2 min(mid.x - sizeDef.x * 0.5f, mid.y - sizeDef.y * 0.5f);
                target = ImRect(min.x, min.y, min.x + sizeDef.x, min.y + sizeDef.y);
            }
            placeRect(w, target);
            rec.on = false;
        } else {
            rec.restore = now;
            rec.applied = band;
            rec.on = true;
            placeRect(w, band);
        }
    }

    g.CurrentItemFlags = itemBackup;
    w->DC.NavLayerCurrent = navBackup;
    ImGui::PopClipRect();
}

// ---------------------------------------------------------------------------
// W2 (bug 2): A WINDOW SAVED IN THE WORLD'S DOCK NODE COMES BACK FLOATING.
// NoDockingOverCentralNode (ui_dockspace_policy.h) stops new drops, but a layout file written before it can
// still carry `DockId=<central node>` for a window, and ImGui re-docks it there on its first Begin (repro r0,
// scenario E: 1478x895 of a 1920x895 band with the flag alone). Called every frame right after DockSpace():
// any window found in the central node is undocked and given its DECLARED default size (noteDeclared, fed by
// renderer_c_api.cpp's GUI-4 record), centred on the world view. A window never drawn by the panel code has no
// declared size and gets half the node. Returns how many it floated. PIN_RENDER (overlay_system.cpp, render
// thread); the map is written and read only on that thread.
inline std::unordered_map<ImGuiID, ImVec2> declaredSizes;
inline void noteDeclared(ImGuiID id, ImVec2 size) {
    ImVec2& slot = declaredSizes[id];
    if (slot.x != size.x || slot.y != size.y) slot = size;
}
inline int evictCentralNode(ImGuiID dockspaceId) {
    ImGuiDockNode* central = ImGui::DockBuilderGetCentralNode(dockspaceId);
    if (!central || central->Windows.Size == 0) return 0;
    const ImVec2 area = central->Size;
    const ImVec2 mid(central->Pos.x + area.x * 0.5f, central->Pos.y + area.y * 0.5f);
    int floated = 0;
    for (int i = central->Windows.Size - 1; i >= 0; --i) {
        ImGuiWindow* w = central->Windows[i];
        const auto it = declaredSizes.find(w->ID);
        ImVec2 size = it != declaredSizes.end() ? it->second : ImVec2(area.x * 0.5f, area.y * 0.5f);
        size = ImMin(size, area);
        ImGui::DockBuilderDockWindow(w->Name, 0);
        ImGui::SetWindowSize(w, size, ImGuiCond_Always);
        ImGui::SetWindowPos(w, ImVec2(mid.x - size.x * 0.5f, mid.y - size.y * 0.5f), ImGuiCond_Always);
        ++floated;
    }
    return floated;
}

// ---------------------------------------------------------------------------
// W4 (lane-DEVFIX 2026-12-07, Panels pull-out at launch): A POSITION THE PANEL CODE SENDS NEVER TAKES A WINDOW
// OUT OF ITS DOCK NODE.
// ImGui's SetNextWindowPos() arms PosUndock, and BeginDocked() then undocks any docked window whose pending
// position its condition allows (imgui.cpp, "Calling SetNextWindowPos() undock windows by default"). The panel
// code sends placement for windows it treats as floating (Panels.panelsChromeDock forces the chrome's launch
// rect once per session and on every band change), so a window the owner -- or the shipped layout,
// config/panel_layout_default.ini: Panels##hs in node 0x4 -- had docked into a node was pulled out at every
// launch. Called right before Begin in UI_BEGIN_WINDOW: if the window is docked in a real node (its live DockId,
// or its saved DockId when it has not been created yet this session), the pending position stops undocking it;
// BeginDocked then gives the window its node's rect and the position is dropped, as for any docked window.
// Explicit undocks are unchanged: FloatWindow (opcode 56) and W2 call DockBuilderDockWindow(name, 0), which
// clears DockId before Begin, and drags undock through ImGui's own request queue. The world's (central) node is
// left to W2. Returns true when it kept a window docked. PIN_RENDER (render thread, inside UI_BEGIN_WINDOW).
inline bool keepDockedOnPos(const char* name) {
    ImGuiContext& g = *GImGui;
    ImGuiNextWindowData& next = g.NextWindowData;
    if (!(next.HasFlags & ImGuiNextWindowDataFlags_HasPos) || !next.PosUndock) return false;
    ImGuiID dockId = 0;
    if (const ImGuiWindow* w = ImGui::FindWindowByName(name)) dockId = w->DockId;
    else if (const ImGuiWindowSettings* s = ImGui::FindWindowSettingsByID(ImHashStr(name))) dockId = s->DockId;
    if (dockId == 0) return false;
    const ImGuiDockNode* node = ImGui::DockBuilderGetNode(dockId);
    if (!node || node->IsCentralNode()) return false;
    next.PosUndock = false;
    return true;
}

} // namespace UiChrome
