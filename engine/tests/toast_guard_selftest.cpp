// A click on its way to one toast must not press a button of another (engine/ui_toast_guard.h). Real ImGui, CPU only.
//
// Toasts are drawn as the viewer draws them: newest on top, the others below it, each named by its own id.
//   AIM    the pointer is on its way to Accept of the only toast, a new toast with Grant arrives, the click comes:
//          Accept is pressed, Grant is not, and the new toast is shown once the hand is away.
//   REST   a pointer that lies still over a toast does not keep a new toast out for good.
//   ARM    a toast just drawn, or just moved, takes no click for 0.7 s and takes one after that.
//   CLOSE  the top toast goes, the one below moves up under the pointer: the click of that moment presses nothing.
//   SKIP   skipTo() leaves out exactly the waiting toast's commands.
//   NEG    --old draws without the guard: the same checks must FAIL (exit 2).
//   PIN    renderer_c_api.cpp uses the guard.
#include "imgui.h"
#include "ui_toast_guard.h"
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <map>
#include <sstream>
#include <string>
#include <vector>

static int g_fail = 0;
static void check(bool ok, const char* what) {
    std::printf("%s %s\n", ok ? "ok  " : "FAIL", what);
    if (!ok) ++g_fail;
}
static void refuse(bool ok, const char* what) {
    if (!ok) { std::printf("REFUSE %s\n", what); std::exit(3); }
}

struct Scene {
    bool old;
    UiToastGuard::Guard guard;
    std::vector<std::string> toasts;             // newest first
    std::map<std::string, int> pressed;
    std::map<std::string, ImVec2> button;        // centre of each toast's button, last frame it was drawn
    std::map<std::string, bool> shown;

    explicit Scene(bool o) : old(o) {
        ImGui::CreateContext();
        ImGuiIO& io = ImGui::GetIO();
        io.DisplaySize = ImVec2(1440, 1080);
        io.IniFilename = nullptr; io.LogFilename = nullptr;
        io.BackendFlags |= ImGuiBackendFlags_RendererHasTextures;
        io.Fonts->AddFontDefault();
        io.AddMousePosEvent(5, 5);
    }
    ~Scene() { ImGui::DestroyContext(); }

    void frame() {
        ImGuiIO& io = ImGui::GetIO();
        io.DeltaTime = 1.f / 60;
        ImGui::NewFrame();
        const double now = ImGui::GetTime(); const int fc = ImGui::GetFrameCount();
        guard.beginFrame(io.MousePos, io.MouseDown[0], now, fc);
        float y = 60; shown.clear();
        for (const std::string& t : toasts) {
            if (!old && guard.waits(t.c_str())) continue;
            ImGui::SetNextWindowPos(ImVec2(1000, y), ImGuiCond_Always);
            ImGui::SetNextWindowSize(ImVec2(370, 120), ImGuiCond_Always);
            ImGui::Begin(t.c_str(), nullptr, ImGuiWindowFlags_NoFocusOnAppearing | ImGuiWindowFlags_NoSavedSettings);
            const bool inert = !old && guard.inert(t.c_str(), ImGui::GetWindowPos(), ImGui::GetWindowSize(), now, fc);
            if (inert) ImGui::BeginDisabled();
            if (ImGui::Button("Yes", ImVec2(120, 30))) ++pressed[t];
            const ImVec2 lo = ImGui::GetItemRectMin(), hi = ImGui::GetItemRectMax();
            button[t] = ImVec2((lo.x + hi.x) / 2, (lo.y + hi.y) / 2);
            if (inert) ImGui::EndDisabled();
            ImGui::End();
            shown[t] = true;
            y += 124;
        }
        ImGui::Render();
        for (auto* tex : ImGui::GetPlatformIO().Textures)
            if (tex->Status == ImTextureStatus_WantCreate || tex->Status == ImTextureStatus_WantUpdates) {
                tex->SetTexID(1); tex->SetStatus(ImTextureStatus_OK);
            }
    }
    void frames(int n) { while (n-- > 0) frame(); }
    void seconds(double s) { frames(int(s * 60 + 0.5)); }
    void move(ImVec2 p) { ImGui::GetIO().AddMousePosEvent(p.x, p.y); }
    void click() {
        ImGui::GetIO().AddMouseButtonEvent(0, true);  frames(3);
        ImGui::GetIO().AddMouseButtonEvent(0, false); frames(3);
    }
    void toward(ImVec2 p, int n) {
        const ImVec2 a = ImGui::GetIO().MousePos;
        for (int k = 1; k <= n; ++k) { move(ImVec2(a.x + (p.x - a.x) * k / n, a.y + (p.y - a.y) * k / n)); frame(); }
    }
};

static const char* const kAccept = "Friendship##toast_1";
static const char* const kGrant = "Script Permission##toast_2";

static std::string slurp(const char* path) {
    std::ifstream f(path, std::ios::binary);
    std::stringstream s; s << f.rdbuf();
    refuse(!s.str().empty(), path);
    return s.str();
}

static UICommand_C cmd(int type, uint32_t id, const char* text) {
    UICommand_C c; std::memset(&c, 0, sizeof c);
    c.type = static_cast<decltype(c.type)>(type); c.id = id;
    std::snprintf(c.text, sizeof c.text, "%s", text);
    return c;
}

int main(int argc, char** argv) {
    const bool old = argc > 1 && std::strcmp(argv[1], "--old") == 0;
    refuse(argc == 1 || old, "expected no argument or --old");
    {   // AIM
        Scene s(old);
        s.toasts = { kAccept }; s.seconds(2);
        const ImVec2 at = s.button[kAccept];
        s.toward(ImVec2(at.x + 40, at.y + 40), 10);
        s.toasts = { kGrant, kAccept };
        s.toward(at, 10);
        s.click();
        check(s.pressed[kAccept] == 1, "AIM: the toast aimed at gets the click");
        check(s.pressed[kGrant] == 0, "AIM: the new toast does not");
        s.move(ImVec2(5, 5)); s.seconds(1);
        check(s.shown[kGrant], "AIM: the new toast is shown once the hand is away");
        check(s.button[kAccept].y > at.y + 60, "AIM: and takes the top place");
    }
    {   // REST
        Scene s(old);
        s.toasts = { kAccept }; s.seconds(2);
        const ImVec2 at = s.button[kAccept];
        s.move(at); s.frames(3);
        s.toasts = { kGrant, kAccept }; s.frames(3);
        check(!s.shown[kGrant], "REST: the new toast waits while the hand has just moved");
        s.seconds(2);
        check(s.shown[kGrant], "REST: a pointer at rest lets it in");
    }
    {   // REST, the click right after it came in
        Scene s(old);
        s.toasts = { kAccept }; s.seconds(2);
        const ImVec2 at = s.button[kAccept];
        s.move(at); s.seconds(2);
        s.toasts = { kGrant, kAccept }; s.frames(6);
        refuse(s.shown[kGrant], "the new toast came in under a pointer at rest");
        s.click();
        check(s.pressed[kGrant] == 0 && s.pressed[kAccept] == 0, "REST: a click right after presses nothing");
        s.seconds(1); s.click();
        check(s.pressed[kGrant] == 1, "ARM: 0.7 s later the toast under the pointer takes the click");
    }
    {   // CLOSE
        Scene s(old);
        s.toasts = { kGrant, kAccept }; s.seconds(2);
        s.move(s.button[kGrant]); s.frames(3);
        s.click();
        refuse(s.pressed[kGrant] == 1, "a toast that has been there for 2 s takes a click");
        s.toasts = { kAccept }; s.frames(2);
        s.click();
        check(s.pressed[kAccept] == 0, "CLOSE: the toast that moved up under the pointer is not pressed at once");
        s.seconds(1); s.click();
        check(s.pressed[kAccept] == 1, "CLOSE: it is after 0.7 s");
    }
    if (!old) {
        UiToastGuard::Guard g;
        g.beginFrame(ImVec2(1100, 100), false, 10.0, 1);
        g.inert(kAccept, ImVec2(1000, 60), ImVec2(370, 120), 10.0, 1);
        g.beginFrame(ImVec2(1101, 100), false, 10.1, 2);
        const std::vector<UICommand_C> c = {
            cmd(UI_SET_WINDOW_POS, 2, ""), cmd(UI_BEGIN_WINDOW, 0, kGrant), cmd(UI_BUTTON, 7, "Grant"), cmd(UI_END_WINDOW, 0, ""),
            cmd(UI_SET_WINDOW_POS, 2, ""), cmd(UI_BEGIN_WINDOW, 0, kAccept), cmd(UI_BUTTON, 8, "Accept"), cmd(UI_END_WINDOW, 0, "") };
        check(UiToastGuard::skipTo(g, c.data(), uint32_t(c.size()), 0) == 3, "SKIP: the waiting toast is left out up to its end");
        check(UiToastGuard::skipTo(g, c.data(), uint32_t(c.size()), 4) == 4, "SKIP: the toast on screen is drawn");
        check(UiToastGuard::skipTo(g, c.data(), 3, 0) == 0, "SKIP: a list cut short is not skipped");
        const std::string engine = slurp(OG_RENDERER_SRC);
        for (const char* t : { "s_toast_guard.beginFrame(", "s_toast_guard.inert(c.text,", "UiToastGuard::skipTo(s_toast_guard, cmds, cmd_count, i)" })
            check(engine.find(t) != std::string::npos, t);
    }
    if (g_fail) { std::printf("FAIL toast-guard: %d\n", g_fail); return 2; }
    std::printf("PASS toast-guard: a click meant for one toast never presses another\n");
    return 0;
}
