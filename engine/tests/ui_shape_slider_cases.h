#pragma once
// KitShapeSlider (ui_shape_slider.h), the slider row of "My avatar", driven with mouse and keys in a real ImGui window
// without a screen (lane-AVATAR, 2026-12-22). Included by ui_components_selftest.cpp after its helpers.
// Every case is a question to a Route: the kit itself must answer yes, a kit with a planted fault no.
#include <cmath>
#include <string>
#include <vector>

namespace shape {
struct Got { uint32_t type, part; float value; };
struct Stage;
using Route = void (*)(Stage&, UiKit::Context&, UICommand_C, UIEvent_C*, uint32_t&);

struct Stage {
    Route route; float scale; float width; int now = 40, saved = 40; int flags = 0; bool hold = false, believed = false;
    ImFont* body = nullptr; ImFont* bold = nullptr; UiShape::Row row; float below = 0; ImVec2 above{}, elsewhere{};
    ImRect inner, item; std::vector<Got> got;
    Stage(Route r, int theme = 2, float s = 1, float w = 452) : route(r), scale(s), width(w * s) {
        ImGui::CreateContext(); auto& io = ImGui::GetIO(); io.DisplaySize = ImVec2(1600, 1200); io.DeltaTime = 1.f / 60;
        io.IniFilename = nullptr; io.LogFilename = nullptr; io.BackendFlags |= ImGuiBackendFlags_RendererHasTextures;
        io.ConfigFlags |= ImGuiConfigFlags_NavEnableKeyboard; // as OverlaySystem sets it
        auto* probe = std::fopen("C:/Windows/Fonts/segoeui.ttf", "rb"); if (probe) std::fclose(probe);
        body = probe ? io.Fonts->AddFontFromFileTTF("C:/Windows/Fonts/segoeui.ttf", 20) : io.Fonts->AddFontDefault();
        bold = probe ? io.Fonts->AddFontFromFileTTF("C:/Windows/Fonts/seguisb.ttf", 20) : body;
        UiPick::Apply(theme); ImGui::GetStyle().ScaleAllSizes(s); ImGui::GetStyle().FontScaleMain = s;
        io.AddMousePosEvent(-100, -100); frame(); frame();
    }
    ~Stage() { UiPick::ForgetMaterials(); ImGui::DestroyContext(); }
    // One frame. What comes back is applied as Viewer.GUI.AvatarWindow does it.
    void frame() {
        ImGui::NewFrame(); UiKit::Context k; UIEvent_C ev[8]{}; uint32_t n = 0; char last[256]{};
        k.dispatch(cmd(UiKit::KitStyleBegin, 0, "", scale), body, bold, nullptr, last, ev, n, 8);
        ImGui::SetNextWindowPos(ImVec2(20, 20)); ImGui::SetNextWindowSize(ImVec2(width, 500 * scale));
        ImGui::Begin("shape rows", nullptr, ImGuiWindowFlags_NoSavedSettings);
        inner = ImGui::GetCurrentWindow()->InnerRect;
        ImGui::Button("above"); above = ImRect(ImGui::GetItemRectMin(), ImGui::GetItemRectMax()).GetCenter();
        const float top = ImGui::GetCursorScreenPos().y;
        route(*this, k, hold ? cmd(UiKit::KitShapeSlider, 50000, "Hold to see before", believed, 150, UiShape::Hold)
                             : cmd(UiKit::KitShapeSlider, 50000, "Shoulders\x1fNarrow Shoulders\x1f" "Broad Shoulders",
                                   float(now), float(saved), float(flags | (now != saved ? UiShape::Changed : 0))), ev, n);
        item = ImRect(ImGui::GetItemRectMin(), ImGui::GetItemRectMax());
        below = ImGui::GetCursorScreenPos().y - top; row = k.shapeRow;
        ImGui::Button("elsewhere"); elsewhere = ImRect(ImGui::GetItemRectMin(), ImGui::GetItemRectMax()).GetCenter();
        ImGui::End();
        uint32_t ignored = n; k.dispatch(cmd(UiKit::KitStyleEnd), body, bold, nullptr, last, ev, ignored, 8);
        ImGui::Render();
        for (auto* t : ImGui::GetPlatformIO().Textures)
            if (t->Status == ImTextureStatus_WantCreate || t->Status == ImTextureStatus_WantUpdates) { t->SetTexID(1); t->SetStatus(ImTextureStatus_OK); }
        for (uint32_t i = 0; i < n; ++i) {
            const Got g{ev[i].type, ev[i].id - 50000, ev[i].f[0]}; got.push_back(g);
            if (hold) believed = g.value > .5f;
            else if (g.type == EVT_SLIDER_CHANGED && g.part < 2) now = int(g.value + .5f);
            else if (g.type == EVT_BUTTON_CLICKED && g.part == 2) now = saved;
        }
    }
    void mouse(const ImVec2& p) { ImGui::GetIO().AddMousePosEvent(p.x, p.y); frame(); }
    void button(bool down) { ImGui::GetIO().AddMouseButtonEvent(0, down); frame(); }
    void click(const ImVec2& p) { mouse(p); button(true); button(false); frame(); }
    void key(ImGuiKey k, bool shift = false) {
        auto& io = ImGui::GetIO();
        if (shift) { io.AddKeyEvent(ImGuiMod_Shift, true); frame(); }
        io.AddKeyEvent(k, true); frame(); io.AddKeyEvent(k, false); frame();
        if (shift) { io.AddKeyEvent(ImGuiMod_Shift, false); frame(); }
        frame();
    }
    void type(const char* digits) { for (; *digits; ++digits) { ImGui::GetIO().AddInputCharacter(unsigned(*digits)); frame(); } }
    void drag(int steps) {
        const float y = row.track.GetCenter().y, x = row.knobX;
        mouse(ImVec2(x, y)); button(true);
        for (int i = 1; i <= steps; ++i) mouse(ImVec2(x + i * 20 * scale, y));
        button(false); frame();
    }
    // Exactly one number, told by id+1.
    bool oneNumber(int value) const {
        return got.size() == 1 && got[0].type == EVT_SLIDER_CHANGED && got[0].part == 1 && got[0].value == float(value) && now == value;
    }
};

inline void real(Stage& t, UiKit::Context& k, UICommand_C c, UIEvent_C* ev, uint32_t& n) {
    char last[256]{}; k.dispatch(c, t.body, t.bold, nullptr, last, ev, n, 8);
}

inline bool dragged(Route r) { // it tells every step, and at the end the last number once more by id+1
    Stage t(r); t.drag(4);
    if (t.got.size() < 3 || t.got.back().part != 1 || t.got.back().value != float(t.now) || std::abs(t.now - 60) > 1) return false;
    for (size_t i = 0; i + 1 < t.got.size(); ++i)
        if (t.got[i].type != EVT_SLIDER_CHANGED || t.got[i].part != 0 || (i && t.got[i].value <= t.got[i - 1].value)) return false;
    return true;
}
inline bool typedCounts(Route r) { // a typed number counts when the field is left, not before
    const auto start = [](Stage& t, const char* digits) { t.click(t.row.box.GetCenter()); t.type(digits); return t.got.empty(); };
    { Stage t(r); if (!start(t, "72")) return false; t.key(ImGuiKey_Enter); if (!t.oneNumber(72)) return false; }
    { Stage t(r); if (!start(t, "15")) return false; t.click(t.elsewhere); if (!t.oneNumber(15)) return false; }
    { Stage t(r); if (!start(t, "16")) return false; t.click(t.above); if (!t.oneNumber(16)) return false; }
    { Stage t(r); if (!start(t, "250")) return false; t.key(ImGuiKey_Enter); if (!t.oneNumber(100)) return false; }
    { Stage t(r); if (!start(t, "7")) return false; t.key(ImGuiKey_Escape); return t.got.empty() && t.now == 40; }
}
inline bool arrowBack(Route r) { // the arrow is there when the number has changed, and only then
    Stage t(r); t.now = 72; t.frame(); t.click(t.row.arrow.GetCenter());
    if (t.got.size() != 1 || t.got[0].type != EVT_BUTTON_CLICKED || t.got[0].part != 2 || t.now != 40) return false;
    t.click(t.row.arrow.GetCenter()); return t.got.size() == 1;
}
inline bool lockedIsDead(Route r) {
    Stage t(r); t.flags = UiShape::Locked; t.now = 72; t.frame(); t.drag(3); t.click(t.row.arrow.GetCenter());
    t.click(t.row.box.GetCenter()); t.type("15"); t.key(ImGuiKey_Enter); return t.got.empty();
}
inline bool keyboard(Route r) { // Tab goes on to the knob; arrow 1, Shift + arrow 10; a click elsewhere lets it go
    Stage t(r); t.click(t.row.box.GetCenter()); t.key(ImGuiKey_Tab); t.key(ImGuiKey_RightArrow);
    if (t.now != 41) return false;
    t.key(ImGuiKey_RightArrow, true); if (t.now != 51) return false;
    t.key(ImGuiKey_LeftArrow); if (t.now != 50) return false;
    t.click(ImVec2(1500, 1100)); return ImGui::GetActiveID() == 0;
}
inline bool layout(Route r) { // no jump, nothing outside, tick and knob of the same number in one place
    for (int theme = 0; theme < 3; ++theme) for (float s : {1.f, 1.5f, 2.f}) for (float w : {452.f, 360.f}) {
        Stage t(r, theme, s, w); const float before = t.below, name = t.row.nameRight;
        if (std::fabs(t.row.knobX - t.row.tickX) > 1) return false;
        t.now = 90; t.frame();
        if (t.below != before || t.row.nameRight != name || t.row.tickX >= t.row.knobX) return false;
        if (t.row.box.Max.x > t.inner.Max.x + .5f || name > t.row.arrow.Min.x || name < t.row.whole.Min.x + 100 * s) return false;
        if (t.below < UiShape::RowHeight * s) return false;
    }
    return true;
}
inline bool held(Route r) { // told once when it goes down and once when it is up; a lost release is told again
    Stage t(r); t.hold = true; t.frame();
    t.mouse(t.item.GetCenter()); t.button(true); t.frame(); t.frame();
    if (t.got.size() != 1 || t.got[0].type != EVT_SLIDER_CHANGED || t.got[0].part != 0 || t.got[0].value != 1) return false;
    t.button(false); t.frame(); if (t.got.size() != 2 || t.got[1].value != 0) return false;
    t.believed = true; t.frame(); t.frame(); return t.got.size() == 3 && t.got[2].value == 0;
}

inline void run() {
    struct Case { const char* name; bool (*ask)(Route); const char* fault; Route broken; };
    const Case cases[] = {
        {"a drag tells every step and its end", dragged, "the end is not told",
         [](Stage& t, UiKit::Context& k, UICommand_C c, UIEvent_C* ev, uint32_t& n) { real(t, k, c, ev, n); if (n && ev[n - 1].id == 50001) --n; }},
        {"a typed number counts when the field is left", typedCounts, "every key counts",
         [](Stage& t, UiKit::Context& k, UICommand_C c, UIEvent_C* ev, uint32_t& n) {
             real(t, k, c, ev, n); auto* st = ImGui::GetInputTextState(ImGui::GetActiveID()); int v = t.now;
             if (st && UiShape::typedNumber(st->TextA.Data, v) && v != t.now) { ev[n] = {}; ev[n].type = EVT_SLIDER_CHANGED; ev[n].id = 50001; ev[n++].f[0] = float(v); } }},
        {"the arrow goes back to the saved number", arrowBack, "it has the id of the end of a drag",
         [](Stage& t, UiKit::Context& k, UICommand_C c, UIEvent_C* ev, uint32_t& n) { real(t, k, c, ev, n); for (uint32_t i = 0; i < n; ++i) if (ev[i].id == 50002) ev[i].id = 50001; }},
        {"a locked row does nothing", lockedIsDead, "the lock is only told",
         [](Stage& t, UiKit::Context& k, UICommand_C c, UIEvent_C* ev, uint32_t& n) { c.f[3] = float(int(c.f[3]) & ~int(UiShape::Locked)); real(t, k, c, ev, n); }},
        {"Tab, arrows and Shift + arrows", keyboard, "the arrow keys are not told",
         [](Stage& t, UiKit::Context& k, UICommand_C c, UIEvent_C* ev, uint32_t& n) { real(t, k, c, ev, n); if (ImGui::IsKeyDown(ImGuiKey_RightArrow)) n = 0; }},
        {"no jump, nothing outside the window", layout, "the row grows when it changes",
         [](Stage& t, UiKit::Context& k, UICommand_C c, UIEvent_C* ev, uint32_t& n) { real(t, k, c, ev, n); if (t.now != t.saved) ImGui::Text("was"); }},
        {"a held button tells down and up", held, "a lost release stays lost",
         [](Stage& t, UiKit::Context& k, UICommand_C c, UIEvent_C* ev, uint32_t& n) { real(t, k, c, ev, n); if (n && ev[0].f[0] == 0 && !ImGui::IsMouseReleased(0)) n = 0; }},
    };
    int faults = 0;
    for (const auto& c : cases) {
        check(c.ask(real), c.name);
        check(!c.ask(c.broken), (std::string("NEG passed: ") + c.fault).c_str()); ++faults;
    }
    std::printf("shape slider: %d cases, %d planted faults rejected\n", int(sizeof(cases) / sizeof(cases[0])), faults);
}
} // namespace shape
