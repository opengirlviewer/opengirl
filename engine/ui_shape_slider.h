#pragma once
// UiKit op 66, KitShapeSlider: one slider row of the window "My avatar" (lane-AVATAR, 2026-12-22). PIN_RENDER.
// Included by ui_components.h, which routes the op here. What a number means and what is done with it stays in
// Haskell (Viewer.GUI.AvatarWindow); nothing here outlives a frame except what ImGui keeps for a drag or typing.
//
// Payload: id = the first of the row's three ids, text = name US word at the low end US word at the high end,
//   f1 = the number now, f2 = the saved number (both 0..100), f3 = Changed | Locked.
// Events: id+0 SliderChanged while the knob moves; id+1 SliderChanged with the last number of a drag, and with a
//   typed number (Enter, Tab or a click elsewhere; Escape puts the old one back); id+2 ButtonClicked = the arrow
//   back to the saved number.
// f3 = Hold: no row but a button that works only while it is held ("Hold to see before"): text = its words,
//   f1 = what Haskell believes (1 held), f2 = its width. Event: id SliderChanged 1 / 0 whenever that is not the
//   truth, so a release that got lost is told again in the next frame. Drawn by Context::dispatch.
#include "ui_pick_theme.h"
#include <cstdio>
#include <cstdlib>
#include <string>

namespace UiShape {
enum Flag { Changed = 1, Locked = 2, Hold = 4 };
constexpr float RowHeight = 62, Knob = 16;

struct Fonts { ImFont* body; ImFont* bold; float bodyEm, boldEm; };

// Where the pieces of a row were drawn (read by the selftest only).
struct Row { ImRect whole, box, arrow, track; float knobX = 0, tickX = 0, nameRight = 0; };

// Where a number sits on the track, by the rule of ImGui::SliderBehavior (2 px and half a knob in from both ends),
// so that the tick of the saved number lies under the knob when both numbers are the same.
inline float trackX(const ImRect& track, float knob, int value) {
    const float lo = track.Min.x + 2 + knob * .5f, hi = track.Max.x - 2 - knob * .5f;
    return lo + (hi - lo) * float(ImClamp(value, 0, 100)) / 100.f;
}

// A typed number, rounded into 0..100. False = the text holds none.
inline bool typedNumber(const char* text, int& number) {
    char* end = nullptr;
    const double v = std::strtod(text, &end);
    if (end == text || !(v == v)) return false;
    number = int(ImClamp(v, 0.0, 100.0) + .5);
    return true;
}

inline void smallText(const ImVec2& at, float right, ImGuiCol ink, const std::string& text) {
    if (right <= at.x) return;
    const float h = ImGui::GetFontSize();
    ImGui::PushStyleColor(ImGuiCol_Text, ImGui::GetStyleColorVec4(ink));
    ImGui::RenderTextEllipsis(ImGui::GetWindowDrawList(), at, ImVec2(right + 1, at.y + h), right + 1, // + 1: rounding
                              text.c_str(), text.c_str() + text.size(), nullptr);
    ImGui::PopStyleColor();
}

// The arrow that turns back, drawn: the fonts have no such glyph. `k` = the size of one of its 24 units.
inline void backArrow(const ImVec2& center, float k, ImU32 ink) {
    ImDrawList* dl = ImGui::GetWindowDrawList();
    const auto at = [&](float x, float y) { return ImVec2(center.x + (x - 12) * k, center.y + (y - 12) * k); };
    dl->PathArcTo(center, 9 * k, IM_PI, -2.394f);
    dl->PathLineTo(at(3, 8));
    dl->PathStroke(ink, 0, 2.4f * k);
    dl->PathLineTo(at(3, 3));
    dl->PathLineTo(at(3, 8));
    dl->PathLineTo(at(8, 8));
    dl->PathStroke(ink, 0, 2.4f * k);
}

inline Row row(const UICommand_C& c, const char* textBeg, const char* textEnd, float s, const Fonts& f,
               UIEvent_C* out, uint32_t& n, uint32_t cap) {
    const auto emit = [&](uint32_t type, uint32_t part, float value) {
        if (n >= cap) return;
        out[n] = {}; out[n].type = type; out[n].id = c.id + part; out[n].f[0] = value; ++n;
    };
    std::string word[3];
    for (int k = 0; textBeg < textEnd; ++textBeg) {
        if (*textBeg != '\x1f') word[k] += *textBeg;
        else if (++k > 2) break;
    }
    const bool changed = (int(c.f[3]) & Changed) != 0, locked = (int(c.f[3]) & Locked) != 0;
    const int now = int(ImClamp(c.f[1], 0.f, 100.f) + .5f), saved = int(ImClamp(c.f[2], 0.f, 100.f) + .5f);

    ImGuiContext& g = *ImGui::GetCurrentContext();
    ImGuiWindow* window = ImGui::GetCurrentWindow();
    ImDrawList* dl = window->DrawList;
    const ImVec2 at = ImGui::GetCursorScreenPos();
    const float w = ImMax(140 * s, ImGui::GetContentRegionAvail().x), right = at.x + w;
    Row r;
    r.whole = ImRect(at, ImVec2(right, at.y + RowHeight * s));
    r.box = ImRect(ImVec2(right - 46 * s, at.y), ImVec2(right, at.y + 24 * s));
    r.arrow = ImRect(ImVec2(r.box.Min.x - 28 * s, at.y), ImVec2(r.box.Min.x - 6 * s, r.box.Max.y));
    r.track = ImRect(ImVec2(at.x, at.y + 25 * s), ImVec2(right, at.y + 45 * s));
    const auto lineY = [&]() { return at.y + (24 * s - ImGui::GetFontSize()) * .5f; };

    ImGui::PushID(int(c.id));
    if (locked) ImGui::BeginDisabled();

    // "was 50" and its arrow. Their place is kept when they are not there, so the name never jumps.
    ImGui::PushFont(f.body, 13 * f.bodyEm);
    r.nameRight = r.arrow.Min.x - s - ImGui::CalcTextSize("was 100").x - 8 * s;
    if (changed && !locked) {
        char was[16];
        std::snprintf(was, sizeof(was), "was %d", saved);
        const float x = r.arrow.Min.x - s - ImGui::CalcTextSize(was).x;
        dl->AddText(ImVec2(x, lineY()), ImGui::GetColorU32(ImGuiCol_TextDisabled), was);
        ImGui::SetCursorScreenPos(r.arrow.Min);
        if (ImGui::InvisibleButton("##back", r.arrow.GetSize())) emit(EVT_BUTTON_CLICKED, 2, 0);
        if (ImGui::IsItemHovered()) {
            dl->AddRectFilled(r.arrow.Min, r.arrow.Max, ImGui::GetColorU32(ImGuiCol_ButtonHovered), 5 * s);
            ImGui::SetTooltip("Back to %d", saved);
        }
        backArrow(r.arrow.GetCenter(), 14 * s / 24,
                  ImGui::GetColorU32(UiPick::TextColor(UiPick::Hex(UiPick::P().accent))));
    }
    ImGui::PopFont();

    // The name, cut with "..." in a narrow window. The number is never cut.
    ImGui::PushFont(f.body, 14 * f.bodyEm);
    smallText(ImVec2(at.x, lineY()), r.nameRight, ImGuiCol_Text, word[0]);
    if (at.x + ImGui::CalcTextSize(word[0].c_str()).x > r.nameRight && ImGui::IsWindowHovered() &&
        ImGui::IsMouseHoveringRect(at, ImVec2(r.nameRight, r.box.Max.y)))
        ImGui::SetTooltip("%s", word[0].c_str());
    ImGui::PopFont();

    // The number. ImGui keeps the text while it is typed; it counts when the field is left.
    ImGui::PushFont(f.bold, 14 * f.boldEm);
    char digits[16];
    std::snprintf(digits, sizeof(digits), "%d", now);
    const bool typing = g.ActiveId == ImGui::GetID("##number");
    ImGui::PushStyleVar(ImGuiStyleVar_FramePadding, ImVec2(6 * s, ImMax(0.f, (24 * s - ImGui::GetFontSize()) * .5f)));
    ImGui::PushStyleVar(ImGuiStyleVar_FrameRounding, 6 * s);
    ImGui::PushStyleVar(ImGuiStyleVar_FrameBorderSize, s);
    ImGui::PushStyleColor(ImGuiCol_Border, UiPick::Hex(UiPick::P().border));
    ImGui::PushStyleColor(ImGuiCol_Text, typing ? ImGui::GetStyleColorVec4(ImGuiCol_Text) : ImVec4(0, 0, 0, 0));
    ImGui::SetCursorScreenPos(r.box.Min);
    ImGui::SetNextItemWidth(r.box.GetWidth());
    ImGui::InputText("##number", digits, sizeof(digits),
                     ImGuiInputTextFlags_CharsDecimal | ImGuiInputTextFlags_AutoSelectAll);
    int typed = now;
    if (ImGui::IsItemDeactivatedAfterEdit() && typedNumber(digits, typed) && typed != now)
        emit(EVT_SLIDER_CHANGED, 1, float(typed));
    ImGui::PopStyleColor(2);
    ImGui::PopStyleVar(3);
    if (!typing) { // ImGui's field has no centred text
        const ImVec2 size = ImGui::CalcTextSize(digits);
        dl->AddText(ImVec2(r.box.GetCenter().x - size.x * .5f, lineY()), ImGui::GetColorU32(ImGuiCol_Text), digits);
    }
    ImGui::PopFont();

    // The track. ImGui's own slider rules for mouse and keyboard (arrow = 1, Shift + arrow = 10), our own picture.
    const ImGuiID id = ImGui::GetID("##track");
    const float knob = ImMax(Knob * s, (w - 4) / 101);
    ImGui::SetCursorScreenPos(r.track.Min);
    ImGui::ItemSize(r.track);
    int v = now;
    r.knobX = trackX(r.track, knob, now);
    r.tickX = trackX(r.track, knob, saved);
    if (ImGui::ItemAdd(r.track, id, nullptr, ImGuiItemFlags_Inputable)) { // Inputable: Tab takes the knob at once
        const bool hovered = ImGui::ItemHoverable(r.track, id, g.LastItemData.ItemFlags);
        const bool clicked = hovered && ImGui::IsMouseClicked(0, ImGuiInputFlags_None, id);
        if (clicked) ImGui::SetKeyOwner(ImGuiKey_MouseLeft, id);
        if (clicked || g.NavActivateId == id) {
            ImGui::SetActiveID(id, window);
            ImGui::SetFocusID(id, window);
            ImGui::FocusWindow(window);
            g.ActiveIdUsingNavDirMask |= (1 << ImGuiDir_Left) | (1 << ImGuiDir_Right);
        } else if (g.ActiveId == id && g.ActiveIdSource != ImGuiInputSource_Mouse && ImGui::IsMouseClicked(0)) {
            ImGui::ClearActiveID(); // taken with the keyboard: a click elsewhere lets go, or walking stays dead
        }
        const int lo = 0, hi = 100;
        ImRect grab;
        ImGui::PushStyleVar(ImGuiStyleVar_GrabMinSize, Knob * s);
        const bool moved = ImGui::SliderBehavior(r.track, id, ImGuiDataType_S32, &v, &lo, &hi, "%d", 0, &grab);
        ImGui::PopStyleVar();
        if (moved) { ImGui::MarkItemEdited(id); emit(EVT_SLIDER_CHANGED, 0, float(v)); }
        if (ImGui::IsItemDeactivatedAfterEdit()) emit(EVT_SLIDER_CHANGED, 1, float(v));
        r.knobX = grab.GetCenter().x;

        const ImVec4 dim = ImGui::GetStyleColorVec4(ImGuiCol_TextDisabled);
        const float y = r.track.GetCenter().y;
        const ImU32 empty = ImGui::GetColorU32(ImLerp(UiPick::Hex(UiPick::P().border), dim, .2f));
        dl->AddRectFilled(ImVec2(r.track.Min.x, y - 2 * s), ImVec2(r.track.Max.x, y + 2 * s), empty, 2 * s);
        dl->AddRectFilled(ImVec2(r.track.Min.x, y - 2 * s), ImVec2(r.knobX, y + 2 * s), ImGui::GetColorU32(dim), 2 * s);
        if (changed)
            dl->AddRectFilled(ImVec2(r.tickX - s, y - 7 * s), ImVec2(r.tickX + s, y + 7 * s), ImGui::GetColorU32(dim));
        dl->AddCircleFilled(ImVec2(r.knobX, y), Knob * .5f * s, ImGui::GetColorU32(ImGuiCol_Text));
        if (hovered || g.ActiveId == id)
            dl->AddCircle(ImVec2(r.knobX, y), (Knob * .5f + 2) * s, ImGui::GetColorU32(ImGuiCol_Text, .4f), 0, 2 * s);
        ImGui::RenderNavCursor(r.track, id);
    }

    // The words at both ends.
    ImGui::PushFont(f.body, 12 * f.bodyEm);
    const float middle = at.x + w * .5f, y = at.y + 46 * s;
    smallText(ImVec2(at.x, y), middle - 4 * s, ImGuiCol_TextDisabled, word[1]);
    smallText(ImVec2(ImMax(middle + 4 * s, right - ImGui::CalcTextSize(word[2].c_str()).x), y), right,
              ImGuiCol_TextDisabled, word[2]);
    ImGui::PopFont();

    if (locked) ImGui::EndDisabled();
    ImGui::PopID();
    ImGui::SetCursorScreenPos(at);
    ImGui::Dummy(r.whole.GetSize());
    return r;
}
} // namespace UiShape
