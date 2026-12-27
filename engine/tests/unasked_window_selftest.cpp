// An offer that opens while you type must not take the keyboard (engine/ui_unasked_window.h). Real ImGui, CPU only.
//
// The scene is the one a person has: a line was sent with Enter, the chat box took the keyboard back by itself
// (UI_INPUT_TEXT, InputTextChat), the next line is being typed, an offer opens, and the next key is Space.
//   POS  the offer's button is not pressed, the box keeps the keyboard and gets the space, the offer is in front.
//   MONEY  a window that can spend L$ is not pressed by Space or Enter, also after a click in it.
//   IM   a popped-out conversation gets a message while its own box is typed in: the box keeps the keyboard, the window
//        keeps its place and size. The unread count is in the title for one frame, so it must not be in the id.
//   BACK a hidden UI comes back: the offer and the windows after it in the list appear in one frame, the offer is in front.
//   DOCKED  a list without a window (the line of text of a hidden UI) forgets no docked window (ui_docked_ids.h).
//   NEG  --old draws the offer with the flags it had before (none): the same checks must FAIL (exit 2).
//   PIN  renderer_c_api.cpp uses the header around Begin, and every title in it is a PanelSpec window title.
#include "imgui.h"
#include "imgui_internal.h"
#include "ui_docked_ids.h"
#include "ui_unasked_window.h"
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <sstream>
#include <string>
#include <vector>

static int g_fail = 0;
static void check(bool ok, const char* what, const char* title = "") {
    std::printf("%s %s%s%s\n", ok ? "ok  " : "FAIL", what, *title ? ": " : "", title);
    if (!ok) ++g_fail;
}
// A scene that did not come about is not evidence: exit 3, never a pass.
static void refuse(bool ok, const char* what) {
    if (!ok) { std::printf("REFUSE %s\n", what); std::exit(3); }
}

struct Seen { bool pressed = false, boxKeeps = false, inFront = false; std::string text; };

static Seen typeThroughOffer(const char* title, bool old) {
    ImGui::CreateContext();
    ImGuiIO& io = ImGui::GetIO();
    io.DisplaySize = ImVec2(1440, 1080); io.DeltaTime = 1.f / 60;
    io.IniFilename = nullptr; io.LogFilename = nullptr;
    io.BackendFlags |= ImGuiBackendFlags_RendererHasTextures;
    io.ConfigFlags |= ImGuiConfigFlags_NavEnableKeyboard;   // overlay_system.cpp
    io.Fonts->AddFontDefault();
    char buf[64] = "";
    bool sent = false; Seen r; ImGuiID box = 0;
    for (int frame = 0; frame < 24; ++frame) {
        if (frame == 4) io.AddInputCharactersUTF8("hi");
        if (frame == 6) io.AddKeyEvent(ImGuiKey_Enter, true);
        if (frame == 7) io.AddKeyEvent(ImGuiKey_Enter, false);
        if (frame == 11) io.AddInputCharactersUTF8("two");
        if (frame == 18) { io.AddKeyEvent(ImGuiKey_Space, true); io.AddInputCharacter(' '); }
        if (frame == 19) io.AddKeyEvent(ImGuiKey_Space, false);
        ImGui::NewFrame();
        ImGui::SetNextWindowPos(ImVec2(20, 600), ImGuiCond_Always);
        ImGui::SetNextWindowSize(ImVec2(600, 300), ImGuiCond_Always);
        ImGui::Begin("Chat##chat_panel", nullptr, ImGuiWindowFlags_NoSavedSettings);
        if (frame == 1) ImGui::SetKeyboardFocusHere();
        if (ImGui::InputText("##input_1001", buf, sizeof buf, ImGuiInputTextFlags_EnterReturnsTrue)) {
            sent = true; buf[0] = '\0';
            ImGui::SetKeyboardFocusHere(-1);
        }
        box = ImGui::GetItemID();
        ImGui::End();
        if (frame == 14) {
            refuse(sent, "the first line was sent with Enter");
            refuse(ImGui::GetActiveID() == box, "the box took the keyboard back after Enter");
            refuse(std::strcmp(buf, "two") == 0, "the second line is being typed");
            refuse(GImGui->NavCursorVisible, "the keyboard cursor is on, so Space presses the current item");
        }
        if (frame >= 15) {
            ImGui::SetNextWindowPos(ImVec2(200, 500), ImGuiCond_Always);
            ImGui::SetNextWindowSize(ImVec2(350, 200), ImGuiCond_Always);
            ImGui::Begin(title, nullptr, old ? ImGuiWindowFlags_None : UiUnasked::flags(title));
            if (!old) UiUnasked::frontOnAppear(title);
            if (ImGui::Button("Accept")) r.pressed = true;
            ImGui::End();
            if (!old) UiUnasked::frontAfterList();
        }
        if (frame == 17) r.inFront = GImGui->Windows.back() == ImGui::FindWindowByName(title);
        ImGui::Render();
        for (auto* tex : ImGui::GetPlatformIO().Textures)
            if (tex->Status == ImTextureStatus_WantCreate || tex->Status == ImTextureStatus_WantUpdates) {
                tex->SetTexID(1); tex->SetStatus(ImTextureStatus_OK);
            }
    }
    r.boxKeeps = ImGui::GetActiveID() == box;
    r.text = buf;
    ImGui::DestroyContext();
    return r;
}

// The person clicks in the window (its empty part, then its harmless button) and then presses Space and Enter. The mouse
// must still press the button; the keys must not.
struct Keys { int byMouse = 0, byKey = 0; };
static Keys keysAfterClick(const char* title, bool old) {
    ImGui::CreateContext();
    ImGuiIO& io = ImGui::GetIO();
    io.DisplaySize = ImVec2(1440, 1080); io.DeltaTime = 1.f / 60;
    io.IniFilename = nullptr; io.LogFilename = nullptr;
    io.BackendFlags |= ImGuiBackendFlags_RendererHasTextures;
    io.ConfigFlags |= ImGuiConfigFlags_NavEnableKeyboard;
    io.Fonts->AddFontDefault();
    Keys r; ImVec2 at(0, 0);
    for (int frame = 0; frame < 60; ++frame) {
        if (frame == 4) io.AddMousePosEvent(at.x, at.y);
        if (frame == 6) io.AddMouseButtonEvent(0, true);
        if (frame == 8) io.AddMouseButtonEvent(0, false);
        if (frame == 14) io.AddKeyEvent(ImGuiKey_DownArrow, true);
        if (frame == 16) io.AddKeyEvent(ImGuiKey_DownArrow, false);
        if (frame == 20) io.AddKeyEvent(ImGuiKey_Space, true);
        if (frame == 22) io.AddKeyEvent(ImGuiKey_Space, false);
        if (frame == 28) io.AddKeyEvent(ImGuiKey_Enter, true);
        if (frame == 30) io.AddKeyEvent(ImGuiKey_Enter, false);
        ImGui::NewFrame();
        ImGui::SetNextWindowPos(ImVec2(200, 500), ImGuiCond_Always);
        ImGui::SetNextWindowSize(ImVec2(350, 200), ImGuiCond_Always);
        ImGui::Begin(title, nullptr, old ? ImGuiWindowFlags_None : UiUnasked::flags(title));
        const bool a = ImGui::Button("Cancel");
        const ImVec2 lo = ImGui::GetItemRectMin(), hi = ImGui::GetItemRectMax();
        at = ImVec2((lo.x + hi.x) / 2, (lo.y + hi.y) / 2);
        const bool b = ImGui::Button("Pay L$500");
        if (a || b) ++(frame < 14 ? r.byMouse : r.byKey);
        ImGui::End();
        ImGui::Render();
        for (auto* tex : ImGui::GetPlatformIO().Textures)
            if (tex->Status == ImTextureStatus_WantCreate || tex->Status == ImTextureStatus_WantUpdates) {
                tex->SetTexID(1); tex->SetStatus(ImTextureStatus_OK);
            }
    }
    ImGui::DestroyContext();
    return r;
}

struct Popout { bool keeps = false, stays = true, one = true; std::string text; };
static Popout typeInPopout(bool old) {
    ImGui::CreateContext();
    ImGuiIO& io = ImGui::GetIO();
    io.DisplaySize = ImVec2(1440, 1080); io.DeltaTime = 1.f / 60;
    io.IniFilename = nullptr; io.LogFilename = nullptr;
    io.BackendFlags |= ImGuiBackendFlags_RendererHasTextures;
    io.ConfigFlags |= ImGuiConfigFlags_NavEnableKeyboard;
    io.Fonts->AddFontDefault();
    Popout r; char buf[64] = ""; ImGuiID box = 0, first = 0;
    for (int frame = 0; frame < 40; ++frame) {
        const int unread = frame == 14 ? 1 : frame == 20 || frame == 21 ? 2 : 0;
        if (frame == 6) io.AddInputCharactersUTF8("hel");
        if (frame == 24) io.AddInputCharactersUTF8("lo");
        const std::string count = unread ? " (" + std::to_string(unread) + ")" : "";
        const std::string title = "Ann Example" + count + (old ? "##im_0" : "###im_000000a1-0000-4000-8000-000000000001");
        ImGui::NewFrame();
        ImGui::SetNextWindowPos(ImVec2(520, 100), ImGuiCond_FirstUseEver);
        ImGui::SetNextWindowSize(ImVec2(380, 280), ImGuiCond_FirstUseEver);
        ImGui::Begin(title.c_str(), nullptr, ImGuiWindowFlags_NoSavedSettings);
        if (frame == 2) { ImGui::SetWindowPos(ImVec2(40, 600)); ImGui::SetWindowSize(ImVec2(500, 300)); }
        if (frame == 3) ImGui::SetKeyboardFocusHere();
        ImGui::InputText("##input_1100", buf, sizeof buf);
        if (frame == 4) { box = ImGui::GetItemID(); first = ImGui::GetCurrentWindow()->ID; }
        if (frame == 12) refuse(box && ImGui::GetActiveID() == box && std::strcmp(buf, "hel") == 0, "the pop-out's box is being typed in");
        if (frame > 4) {
            const ImVec2 p = ImGui::GetWindowPos(), z = ImGui::GetWindowSize();
            r.stays = r.stays && p.x == 40 && p.y == 600 && z.x == 500 && z.y == 300;
            r.one = r.one && ImGui::GetCurrentWindow()->ID == first;
        }
        ImGui::End();
        ImGui::Render();
        for (auto* tex : ImGui::GetPlatformIO().Textures)
            if (tex->Status == ImTextureStatus_WantCreate || tex->Status == ImTextureStatus_WantUpdates) {
                tex->SetTexID(1); tex->SetStatus(ImTextureStatus_OK);
            }
    }
    r.keeps = ImGui::GetActiveID() == box; r.text = buf;
    ImGui::DestroyContext();
    return r;
}

// The offer stands before Preferences in the list. Both are there, away for ten frames, and there again.
static bool frontWhenBack(const char* title, bool old) {
    ImGui::CreateContext();
    ImGuiIO& io = ImGui::GetIO();
    io.DisplaySize = ImVec2(1440, 1080); io.DeltaTime = 1.f / 60;
    io.IniFilename = nullptr; io.LogFilename = nullptr;
    io.BackendFlags |= ImGuiBackendFlags_RendererHasTextures;
    io.Fonts->AddFontDefault();
    bool front = true;
    for (int frame = 0; frame < 24; ++frame) {
        ImGui::NewFrame();
        if (frame < 7 || frame > 16) {
            ImGui::Begin(title, nullptr, UiUnasked::flags(title) | ImGuiWindowFlags_NoSavedSettings);
            UiUnasked::frontOnAppear(title);
            ImGui::End();
            for (const char* later : { "World Map##hs", "Preferences##hs_prefs" }) {
                ImGui::Begin(later, nullptr, ImGuiWindowFlags_NoSavedSettings);
                ImGui::End();
            }
            if (!old) UiUnasked::frontAfterList();
            front = front && GImGui->Windows.back() == ImGui::FindWindowByName(title);
        }
        ImGui::Render();
        for (auto* tex : ImGui::GetPlatformIO().Textures)
            if (tex->Status == ImTextureStatus_WantCreate || tex->Status == ImTextureStatus_WantUpdates) {
                tex->SetTexID(1); tex->SetStatus(ImTextureStatus_OK);
            }
    }
    UiUnasked::appeared.clear();
    ImGui::DestroyContext();
    return front;
}

static bool dockedAfter(std::initializer_list<uint32_t> types, bool old) {
    std::vector<UICommand_C> list;
    for (uint32_t t : types) { UICommand_C c{}; c.type = t; list.push_back(c); }
    UiDocked::ids = {41};
    if (old) UiDocked::ids.clear();
    else UiDocked::beginList(list.data(), uint32_t(list.size()));
    return UiDocked::ids.count(41) != 0;
}

static std::string slurp(const char* path) {
    std::ifstream f(path, std::ios::binary);
    std::stringstream s; s << f.rdbuf();
    refuse(!s.str().empty(), path);
    return s.str();
}

int main(int argc, char** argv) {
    const bool old = argc > 1 && std::strcmp(argv[1], "--old") == 0;
    refuse(argc == 1 || old, "expected no argument or --old");
    for (const char* title : { "Teleport Offer##hs_notif_modal", "Friendship Request##hs_notif_modal", "Script Dialog##hs",
                               "Load URL##hs_loadurl", "Map destination##hs_scripttp", "##restart_warn",
                               "Pay##hs_pay", "Join group##hs_groupjoin", "Take L$##hs_debitask" }) {
        const Seen r = typeThroughOffer(title, old);
        check(!r.pressed, "the space did not press the offer's button", title);
        check(r.boxKeeps && r.text == "two ", "the text box keeps the keyboard and gets the space", title);
        check(r.inFront, "the offer is in front", title);
    }
    for (const char* title : { "Pay##hs_pay", "Join group##hs_groupjoin", "Take L$##hs_debitask" }) {
        const Keys k = keysAfterClick(title, old);
        refuse(k.byMouse == 1, "the mouse presses the button");
        check(k.byKey == 0, "Space and Enter press nothing in a window that spends L$", title);
    }
    for (const char* title : { "Teleport Offer##hs_notif_modal", "Script Dialog##hs", "Pay##hs_pay" })
        check(frontWhenBack(title, old), "a hidden UI comes back: the offer is in front of the windows after it", title);
    check(dockedAfter({UI_DRAW_TEXT_AT}, old), "the line of a hidden UI forgets no docked window");
    check(!dockedAfter({UI_DRAW_TEXT_AT, UI_BEGIN_WINDOW, UI_END_WINDOW}, old), "a list with a window starts the set anew");
    const Popout im = typeInPopout(old);
    check(im.keeps && im.text == "hello", "IM: the pop-out's box keeps the keyboard while messages arrive");
    check(im.stays, "IM: the pop-out keeps its place and size");
    check(im.one, "IM: it stays one window");
    if (!old) {
        for (const char* title : { "Friends##hs", "Chat  [Ctrl+H]##chat_panel", "Search  [Ctrl+F]##hs", "##ctx_menu" })
            check(!UiUnasked::opensUnasked(title), "a window the person opened still gets the keyboard", title);
        const std::string engine = slurp(OG_RENDERER_SRC), spec = slurp(OG_PANELSPEC_SRC);
        check(engine.find("flags |= UiUnasked::flags(c.text);") != std::string::npos, "the renderer uses the flags");
        check(engine.find("UiUnasked::frontOnAppear(c.text);") != std::string::npos, "the renderer brings the window to the front");
        check(engine.find("UiUnasked::frontAfterList();") != std::string::npos, "the renderer does it again after the list");
        check(engine.find("UiDocked::beginList(cmds, cmd_count);") != std::string::npos, "the renderer keeps the docked windows");
        for (const char* t : UiUnasked::kTitles)
            check(spec.find(std::string(t) + "\")") != std::string::npos, "the title is in PanelSpec", t);
        check(spec.find("\"Resident###im_") != std::string::npos, "a pop-out's id in PanelSpec starts at ###");
        for (const char* t : UiUnasked::kMoney)
            check(spec.find(std::string(t) + "\")") != std::string::npos, "the title is in PanelSpec", t);
    }
    if (g_fail) { std::printf("FAIL unasked-window: %d\n", g_fail); return 2; }
    std::printf("PASS unasked-window: an offer that opens while you type does not take the keyboard\n");
    return 0;
}
