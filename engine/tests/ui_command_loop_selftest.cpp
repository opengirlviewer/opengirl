// The real renderer_submit_ui loop with real ImGui, no window and no GPU.
//
// TREE: the panels send a list as UI_TREE_PUSH, its rows, UI_TREE_POP, whether the node is open or closed (Group Chat's
// participants, both RLV lists). A closed node must hide its rows, leave no ImGui error and move nothing below it.
//
// SPACE: the viewer lets the avatar jump only when renderer_imgui_wants_keyboard() is 0 (WndProc.hs). It must be 0 when
// a panel was merely clicked and after the chat box is left; Space must still type in a box and still press a button
// reached with Tab or an arrow.
//
// WALK: the arrows, Page Up / Down and Home also walk. After a click they must not move a cursor in the panel; they still
// work in a text box, an open list and after Tab.
//
// CLOSED: ImGui shows its keyboard cursor in the window that gets the focus when the one it stood in closes. Space must be
// the avatar's then, unless the cursor was shown there before or the window has just opened.
// HIDDEN: a picture key takes the UI away (Viewer/UiHidden.hs): no window in the list any more. The keyboard and the mouse
// must be free at once, and everything must be as it was when the UI comes back.
//
// MOUSE ONLY: in the right-click menu the arrows and Enter choose. Eject, Ban, Return, Delete and Drop act at once and we
// cannot take them back: only the mouse presses them (ui_mouse_only.h). The same keys press an ordinary button there.
#include "renderer_c_api.h"
#include "imgui.h"
#include "imgui_internal.h"
#include "ui_mouse_only.h"
#include <cstdio>
#include <cstring>
#include <fstream>
#include <sstream>
#include <string>
#include <vector>

namespace {

int g_checks = 0, g_failed = 0;
uint32_t g_button = 0;   // the button pressed in the last frame, 0 = none
uint32_t g_choice = 0;   // the list entry chosen last

void check(bool ok, const char* what) {
    ++g_checks;
    if (!ok) ++g_failed;
    std::printf("%s  %s\n", ok ? "ok  " : "FAIL", what);
}

UICommand_C cmd(unsigned type, uint32_t id = 0, const char* text = "") {
    UICommand_C c{};
    c.type = type;
    c.id = id;
    std::strncpy(c.text, text, sizeof(c.text) - 1);
    return c;
}

const char* const kWindow = "Group Chat###grp_chat";
const char* const kBar = "Bar###bar";

std::vector<UICommand_C> window(std::vector<UICommand_C> body, const char* name = kWindow, float y = 100) {
    UICommand_C pos = cmd(UI_SET_WINDOW_POS), size = cmd(UI_SET_WINDOW_SIZE);
    pos.f[0] = 100; pos.f[1] = y; pos.f[2] = 1;
    size.f[0] = 600; size.f[1] = 500; size.f[2] = 1;
    std::vector<UICommand_C> all{pos, size, cmd(UI_BEGIN_WINDOW, 0, name)};
    all.insert(all.end(), body.begin(), body.end());
    all.push_back(cmd(UI_END_WINDOW));
    return all;
}

struct Seen {
    int errors = 0;       // ImGui usage errors in the frame: each one puts an error box at the mouse
    float indent = 0;     // where the next line would start
    float height = 0;     // of everything submitted
    ImVec2 first;         // top left of the first item
    bool minimised = false;
};

Seen frame(const std::vector<UICommand_C>& cmds) {
    ImGui::NewFrame();
    UIEvent_C events[16]{};
    const uint32_t count = renderer_submit_ui(cmds.data(), static_cast<uint32_t>(cmds.size()), events, 16);
    g_button = 0;
    for (uint32_t i = 0; i < count; ++i)
        if (events[i].type == EVT_BUTTON_CLICKED) g_button = events[i].id;
        else if (events[i].type == EVT_COMBO_SELECTED) g_choice = events[i].id;
    Seen s;
    s.errors = GImGui->ErrorCountCurrentFrame;
    if (const ImGuiWindow* w = ImGui::FindWindowByName(kWindow)) {
        s.indent = w->DC.Indent.x;
        s.height = w->DC.CursorMaxPos.y - w->DC.CursorStartPos.y;
        s.first = w->DC.CursorStartPos;
        s.minimised = w->Collapsed;
    }
    ImGui::Render();
    for (ImTextureData* t : ImGui::GetPlatformIO().Textures)
        if (t->Status == ImTextureStatus_WantCreate || t->Status == ImTextureStatus_WantUpdates) {
            t->SetTexID(1);
            t->SetStatus(ImTextureStatus_OK);
        }
    return s;
}

Seen frames(const std::vector<UICommand_C>& cmds, int count) {
    Seen s;
    for (int i = 0; i < count; ++i) s = frame(cmds);
    return s;
}

void clickAt(const std::vector<UICommand_C>& cmds, ImVec2 p) {
    ImGuiIO& io = ImGui::GetIO();
    io.AddMousePosEvent(p.x, p.y);
    frame(cmds);
    io.AddMouseButtonEvent(0, true);
    frame(cmds);
    io.AddMouseButtonEvent(0, false);
    frame(cmds);
}

std::vector<UICommand_C> participants(const char* label) {
    return window({cmd(UI_TREE_PUSH, 9390, label), cmd(UI_BUTTON, 501, "Mute##pm0"), cmd(UI_BUTTON, 502, "Mute##pm1"),
                   cmd(UI_TREE_POP), cmd(UI_BUTTON, 503, "Send")});
}

void treeCases() {
    const Seen plain = frames(window({cmd(UI_BUTTON, 500, "Participants (2)"), cmd(UI_BUTTON, 503, "Send")}), 3);

    const auto two = participants("Participants (2)");
    const Seen closed = frames(two, 3);
    check(closed.errors == 0, "closed list: no ImGui error");
    check(closed.indent == plain.indent, "closed list: nothing below it moves");
    check(closed.height <= plain.height, "closed list: its rows are not shown");

    clickAt(two, ImVec2(closed.first.x + 8, closed.first.y + 8));
    const Seen open = frames(two, 2);
    check(open.height > closed.height + 20, "a click opens it and shows the rows");
    check(open.errors == 0 && open.indent == plain.indent, "open list: no ImGui error, nothing below it moves");

    const Seen joined = frames(participants("Participants (3)"), 2);
    check(joined.height == open.height, "it stays open when the number in its label changes");

    clickAt(two, ImVec2(closed.first.x + 8, closed.first.y + 8));
    const Seen again = frames(two, 2);
    check(again.height == closed.height && again.errors == 0 && again.indent == plain.indent,
          "a second click closes it again");

    const Seen nested = frames(window({cmd(UI_TREE_PUSH, 601, "Outer"), cmd(UI_TREE_PUSH, 602, "Inner"),
                                       cmd(UI_BUTTON, 603, "Row"), cmd(UI_TREE_POP), cmd(UI_BUTTON, 604, "Row 2"),
                                       cmd(UI_TREE_POP), cmd(UI_BUTTON, 503, "Send")}), 3);
    check(nested.errors == 0 && nested.indent == plain.indent && nested.height <= plain.height,
          "a closed list with a list inside");

    ImGui::SetWindowCollapsed(kWindow, true);
    const Seen minimised = frames(two, 3);
    check(minimised.minimised && minimised.errors == 0, "minimised window: no ImGui error");
    ImGui::SetWindowCollapsed(kWindow, false);
}

// One frame with a key going down, one with it going up. Returns the id of the button it pressed, or 0.
uint32_t tap(const std::vector<UICommand_C>& cmds, ImGuiKey key, unsigned ch = 0) {
    ImGuiIO& io = ImGui::GetIO();
    uint32_t pressed = 0;
    for (const bool down : {true, false}) {
        io.AddKeyEvent(key, down);
        if (down && ch) io.AddInputCharacter(ch);
        for (int i = 0; i < 2; ++i) {
            frame(cmds);
            if (g_button) pressed = g_button;
        }
    }
    return pressed;
}

std::vector<UICommand_C> chatPanel() {
    UICommand_C chat = cmd(UI_INPUT_TEXT, 1001);
    chat.f[0] = 4;   // up to 4 rows
    chat.f[1] = 1;   // Enter keeps the box open (InputTextChat)
    return window({chat, cmd(UI_BUTTON, 701, "First"), cmd(UI_BUTTON, 702, "Second")});
}

std::vector<UICommand_C> bar() {
    return window({cmd(UI_BUTTON, 801, "Chat"), cmd(UI_BUTTON, 802, "Map")}, kBar, 700);
}

// Inside the first item of a window.
ImVec2 firstItem(const char* name) {
    const ImVec2 p = ImGui::FindWindowByName(name)->DC.CursorStartPos;
    return ImVec2(p.x + 12, p.y + 10);
}

void spaceCases() {
    const auto panel = chatPanel();
    const Seen at = frames(panel, 3);
    const ImVec2 inBox(at.first.x + 20, at.first.y + 10);
    const ImVec2 empty(at.first.x + 300, at.first.y + 300);
    const ImGuiIO& io = ImGui::GetIO();

    clickAt(panel, empty);
    frame(panel);
    check(io.WantCaptureKeyboard, "witness: after a click on a panel ImGui says it wants the keyboard");
    check(!renderer_imgui_wants_keyboard(), "panel clicked: Space is the avatar's");
    check(tap(panel, ImGuiKey_Space, ' ') == 0, "panel clicked: Space presses nothing");

    clickAt(panel, inBox);
    frame(panel);
    check(renderer_imgui_wants_keyboard() && io.WantTextInput, "chat box clicked: the keyboard is the box's");
    tap(panel, ImGuiKey_A, 'a');
    tap(panel, ImGuiKey_Space, ' ');
    tap(panel, ImGuiKey_B, 'b');
    char text[64]{};
    renderer_get_input_buf(1001, text, sizeof text);
    check(std::strcmp(text, "a b") == 0, "Space types in the chat box");

    tap(panel, ImGuiKey_Enter);
    frame(panel);
    check(io.WantTextInput, "witness: Enter sends the line and the box stays open");
    tap(panel, ImGuiKey_Escape);
    frame(panel);
    check(!io.WantTextInput && !renderer_imgui_wants_keyboard(), "a line sent, then Esc: Space is the avatar's");
    tap(panel, ImGuiKey_Space, ' ');
    frame(panel);
    check(!io.WantTextInput, "a line sent, then Esc: Space does not open the box again");

    auto both = bar();
    both.insert(both.end(), panel.begin(), panel.end());
    frames(both, 3);
    clickAt(both, firstItem(kBar));
    check(g_button == 801, "witness: the click presses the bar's button");
    clickAt(both, inBox);
    tap(both, ImGuiKey_A, 'a');
    tap(both, ImGuiKey_Enter);
    check(io.WantTextInput, "witness: the box is open again after Enter");
    frames(bar(), 3);
    check(!renderer_imgui_wants_keyboard(), "a line sent, then the chat closes: Space is the avatar's");
    check(tap(bar(), ImGuiKey_Space, ' ') == 0, "a line sent, then the chat closes: Space presses nothing");
    frames(panel, 3);

    for (const ImGuiKey key : {ImGuiKey_Tab, ImGuiKey_DownArrow}) {
        clickAt(panel, empty);
        uint32_t pressed = 0;
        bool asked = false;
        for (int i = 0; i < 6 && pressed == 0; ++i) {
            tap(panel, key);
            if (io.WantTextInput) continue;   // Tab passes the chat box first
            asked = renderer_imgui_wants_keyboard() != 0;
            pressed = tap(panel, ImGuiKey_Space, ' ');
        }
        check(asked && pressed != 0, key == ImGuiKey_Tab ? "Space presses a button reached with Tab"
                                                         : "Space presses a button reached with an arrow");
    }

    clickAt(panel, empty);
    ImGui::GetIO().AddMouseButtonEvent(0, true);
    frames(panel, 2);
    check(renderer_imgui_wants_keyboard() != 0, "a panel held with the mouse keeps the keyboard");
    ImGui::GetIO().AddMouseButtonEvent(0, false);
    frame(panel);
}

// A key that also walks, passed on as WndProc.hs does (keptFromPanels): only while the panels use a key.
void walk(const std::vector<UICommand_C>& cmds, ImGuiKey key) {
    if (renderer_imgui_wants_keyboard()) tap(cmds, key);
    else frames(cmds, 4);
}

void walkCases() {
    const ImVec2 world(1500, 900);
    const auto low = bar();
    frames(low, 3);
    clickAt(low, firstItem(kBar));
    check(g_button == 801, "witness: the click presses the button");
    for (const ImGuiKey key : {ImGuiKey_UpArrow, ImGuiKey_LeftArrow, ImGuiKey_RightArrow, ImGuiKey_DownArrow, ImGuiKey_PageUp,
                               ImGuiKey_PageDown, ImGuiKey_Home})
        walk(low, key);
    check(!renderer_imgui_wants_keyboard(), "a button clicked, then a walk with the arrows: Space is the avatar's");
    check(tap(low, ImGuiKey_Space, ' ') == 0, "a button clicked, then a walk with the arrows: Space presses nothing");

    tap(low, ImGuiKey_Tab);
    walk(low, ImGuiKey_DownArrow);
    check(renderer_imgui_wants_keyboard() && tap(low, ImGuiKey_Space, ' ') == 802, "Tab, an arrow, Space presses the button");

    tap(low, ImGuiKey_Escape);
    walk(low, ImGuiKey_DownArrow);
    check(!renderer_imgui_wants_keyboard() && tap(low, ImGuiKey_Space, ' ') == 0, "after Esc the arrows only walk again");
    tap(low, ImGuiKey_Tab);
    check(renderer_imgui_wants_keyboard() != 0, "after Esc, Tab shows the cursor again");
    clickAt(low, world);
    walk(low, ImGuiKey_DownArrow);
    check(!renderer_imgui_wants_keyboard() && tap(low, ImGuiKey_Space, ' ') == 0,
          "after a click in the world the arrows only walk again");

    // After a click in a scroll area, ImGui's Esc goes back to the window and shows the cursor there.
    UICommand_C area = cmd(UI_BEGIN_CHILD, 0, "##rows");
    area.f[1] = 200;
    const auto scrolled = window({area, cmd(UI_BUTTON, 811, "Row"), cmd(UI_END_CHILD), cmd(UI_BUTTON, 812, "Below")});
    const ImVec2 inArea(200, 250);
    frames(scrolled, 3);
    clickAt(scrolled, inArea);
    walk(scrolled, ImGuiKey_Escape);
    check(!renderer_imgui_wants_keyboard() && tap(scrolled, ImGuiKey_Space, ' ') == 0,
          "a scroll area clicked, then Esc: Space is the avatar's");
    clickAt(scrolled, inArea);
    tap(scrolled, ImGuiKey_Escape);
    check(renderer_imgui_wants_keyboard() != 0, "witness: Esc passed on shows the cursor");
    clickAt(scrolled, world);

    for (const char* title : {"Menu##hs_gamemenu", "##ctx_menu"}) {
        auto menu = window({cmd(UI_BUTTON, 821, "Resume"), cmd(UI_BUTTON, 822, "Log Out")}, title);
        menu.insert(menu.begin(), low.begin(), low.end());
        frames(low, 2);
        clickAt(low, firstItem(kBar));   // hides the cursor the step before left on; a click in the world does not
        clickAt(low, world);
        frames(menu, 3);
        check(!ImGui::GetIO().NavVisible, "witness: that menu opens without the cursor");
        walk(menu, ImGuiKey_DownArrow);
        const uint32_t chosen = tap(menu, ImGuiKey_Enter);
        check(chosen == 821 || chosen == 822, "the arrows and Enter choose in a menu of the viewer as soon as it opens");
        clickAt(menu, world);
        check(!renderer_imgui_wants_keyboard(), "a click in the world beside that menu: Space is the avatar's");
    }

    const auto panel = chatPanel();
    frames(panel, 3);
    clickAt(panel, firstItem(kWindow));
    tap(panel, ImGuiKey_A, 'a');
    tap(panel, ImGuiKey_B, 'b');
    walk(panel, ImGuiKey_LeftArrow);
    tap(panel, ImGuiKey_C, 'c');
    walk(panel, ImGuiKey_Home);
    tap(panel, ImGuiKey_D, 'd');
    char text[64]{};
    renderer_get_input_buf(1001, text, sizeof text);
    check(std::strcmp(text, "dacb") == 0, "arrows and Home work in a text box");
    clickAt(panel, world);

    const auto list = window({cmd(UI_COMBO_BEGIN, 900, "Pick"), cmd(UI_COMBO_ITEM, 901, "One"), cmd(UI_COMBO_ITEM, 902, "Two"),
                              cmd(UI_COMBO_ITEM, 903, "Three"), cmd(UI_COMBO_END)});
    frames(list, 3);
    clickAt(list, firstItem(kWindow));
    frames(list, 2);
    check(renderer_imgui_wants_keyboard() != 0, "an open list keeps the keyboard");
    g_choice = 0;
    walk(list, ImGuiKey_DownArrow);
    walk(list, ImGuiKey_DownArrow);
    tap(list, ImGuiKey_Space, ' ');
    check(g_choice == 902 || g_choice == 903, "the arrows choose in an open list");
}

// CLOSED (see above). A button of the bar was used last, by mouse; then a menu, a list or a panel is used by keyboard.
void closedCases() {
    const ImVec2 world(1500, 900);
    ImGuiIO& io = ImGui::GetIO();
    const auto low = bar();
    const auto over = [&low](std::vector<UICommand_C> top) {
        top.insert(top.begin(), low.begin(), low.end());
        return top;
    };
    const auto start = [&] {
        frames(low, 3);
        clickAt(low, firstItem(kBar));
        clickAt(low, world);
    };

    for (const char* title : {"Menu##hs_gamemenu", "##ctx_menu"}) {
        const auto menu = over(window({cmd(UI_BUTTON, 821, "Resume"), cmd(UI_BUTTON, 822, "Log Out")}, title));
        start();
        frames(menu, 3);
        walk(menu, ImGuiKey_DownArrow);
        check(io.NavVisible, "witness: an arrow shows the cursor in that menu");
        frames(low, 3);
        check(!renderer_imgui_wants_keyboard() && tap(low, ImGuiKey_Space, ' ') == 0,
              "a menu used by keyboard closes: Space is the avatar's and presses nothing in the bar");
    }

    const auto pay = over(window({cmd(UI_BUTTON, 841, "Go")}, "Asked##hs_asked"));
    start();
    frames(pay, 3);
    tap(pay, ImGuiKey_Tab);
    check(tap(pay, ImGuiKey_Space, ' ') == 841, "witness: Tab and Space press that panel's button");
    frames(low, 3);
    check(!renderer_imgui_wants_keyboard() && tap(low, ImGuiKey_Space, ' ') == 0,
          "a panel used by keyboard closes: Space is the avatar's and presses nothing in the bar");

    const auto menu = over(window({cmd(UI_BUTTON, 821, "Resume"), cmd(UI_BUTTON, 822, "Preferences")}, "Menu##hs_gamemenu"));
    start();
    clickAt(low, firstItem(kBar));
    tap(low, ImGuiKey_Tab);
    check(io.NavVisible, "witness: Tab shows the cursor in the bar");
    clickAt(low, world);
    frames(menu, 3);
    walk(menu, ImGuiKey_DownArrow);
    check(io.NavVisible, "witness: an arrow shows the cursor in the menu");
    frames(low, 3);
    check(!renderer_imgui_wants_keyboard() && tap(low, ImGuiKey_Space, ' ') == 0,
          "the bar was used by keyboard before a click on the world: Space presses nothing there after a menu");

    start();
    frames(pay, 3);
    tap(pay, ImGuiKey_Tab);
    check(io.NavVisible, "witness: Tab shows the cursor in that panel");
    clickAt(pay, firstItem(kBar));
    clickAt(pay, world);
    auto payAndMenu = pay;
    for (const UICommand_C& c : window({cmd(UI_BUTTON, 821, "Resume"), cmd(UI_BUTTON, 822, "Log Out")}, "Menu##hs_gamemenu"))
        payAndMenu.push_back(c);
    frames(payAndMenu, 3);
    walk(payAndMenu, ImGuiKey_DownArrow);
    check(io.NavVisible, "witness: an arrow shows the cursor in the menu above that panel");
    const auto payAlone = window({cmd(UI_BUTTON, 841, "Go")}, "Asked##hs_asked");
    frames(payAlone, 3);
    check(GImGui->NavWindow && GImGui->NavWindow->RootWindow == ImGui::FindWindowByName("Asked##hs_asked"),
          "witness: the focus falls to that panel");
    check(!renderer_imgui_wants_keyboard() && tap(payAlone, ImGuiKey_Space, ' ') == 0,
          "a click on the world ends it for the panels that did not have the focus, too");
    frames(low, 3);

    const auto prefs = over(window({cmd(UI_BUTTON, 831, "Save")}, "Preferences##hs"));
    start();
    frames(menu, 3);
    walk(menu, ImGuiKey_DownArrow);
    frames(prefs, 3);
    check(renderer_imgui_wants_keyboard() && tap(prefs, ImGuiKey_Space, ' ') == 831,
          "a panel chosen in the menu by keyboard opens with the cursor on it");

    const auto list = over(window({cmd(UI_COMBO_BEGIN, 900, "Pick"), cmd(UI_COMBO_ITEM, 901, "One"),
                                   cmd(UI_COMBO_ITEM, 902, "Two"), cmd(UI_COMBO_END)}));
    const auto choose = [&] {
        frames(list, 2);
        check(GImGui->OpenPopupStack.Size == 1, "witness: the list is open");
        g_choice = 0;
        walk(list, ImGuiKey_DownArrow);
        tap(list, ImGuiKey_Space, ' ');
        frames(list, 2);
        check(g_choice != 0 && GImGui->OpenPopupStack.Size == 0, "witness: chosen by keyboard, the list is closed");
    };
    start();
    frames(list, 3);
    clickAt(list, firstItem(kWindow));
    choose();
    check(!renderer_imgui_wants_keyboard(), "a list opened by mouse closes: Space is the avatar's");
    tap(list, ImGuiKey_Space, ' ');
    check(GImGui->OpenPopupStack.Size == 0, "a list opened by mouse closes: Space does not open it again");
    tap(list, ImGuiKey_Tab);
    tap(list, ImGuiKey_Space, ' ');
    choose();
    check(renderer_imgui_wants_keyboard() != 0, "a list opened by keyboard closes: the cursor is still on it");

    start();
    frames(list, 3);
    clickAt(list, firstItem(kBar));
    io.AddKeyEvent(ImGuiMod_Ctrl, true);
    io.AddKeyEvent(ImGuiKey_LeftCtrl, true);
    frame(list);
    tap(list, ImGuiKey_Tab);
    io.AddKeyEvent(ImGuiMod_Ctrl, false);
    io.AddKeyEvent(ImGuiKey_LeftCtrl, false);
    frames(list, 3);
    check(GImGui->NavWindow && GImGui->NavWindow->RootWindow == ImGui::FindWindowByName(kWindow),
          "witness: Ctrl+Tab goes to the other panel");
    check(renderer_imgui_wants_keyboard() != 0, "Ctrl+Tab to a panel shows the cursor there");
}

// What the viewer does with the UI hidden: for two seconds its list holds one line of text and no window, then the list is
// empty and isn't submitted at all; the engine ends such a frame without drawing (OverlaySystem::endFrameNoRender).
void hiddenFrames(int count) {
    for (int i = 0; i < count; ++i) {
        ImGui::NewFrame();
        ImGui::EndFrame();
    }
}

void hiddenCases() {
    const char* const kMoved = "Friends###friends";
    auto friends = window({cmd(UI_BUTTON, 811, "Offer")}, kMoved);
    friends[0].f[0] = 900;
    friends[0].f[2] = 0;   // only a first place: the person moves it
    friends[1].f[0] = 300;
    friends[1].f[1] = 200;
    auto ui = chatPanel();
    ui.insert(ui.end(), friends.begin(), friends.end());
    const std::vector<UICommand_C> line{cmd(UI_DRAW_TEXT_AT, 0, "UI hidden, F5 or Esc brings it back")};
    ImGuiIO& io = ImGui::GetIO();
    const auto place = [&] { return ImGui::FindWindowByName(kMoved)->Pos; };
    const auto title = [&] { return ImVec2(place().x + 150, place().y + 8); };
    const auto hold = [&](ImVec2 p) {
        io.AddMousePosEvent(p.x, p.y);
        frame(ui);
        io.AddMouseButtonEvent(0, true);
        frames(ui, 2);
    };
    const auto pressedIn = [&](int count) {
        uint32_t pressed = 0;
        for (int i = 0; i < count; ++i) {
            frame(ui);
            if (g_button) pressed = g_button;
        }
        return pressed;
    };

    renderer_set_input_buf(1001, "");
    frames(ui, 3);
    const ImVec2 start = place();
    hold(title());
    io.AddMousePosEvent(start.x + 270, start.y + 158);
    frames(ui, 2);
    io.AddMouseButtonEvent(0, false);
    frames(ui, 2);
    const ImVec2 moved = place();
    check(moved.x == start.x + 120 && moved.y == start.y + 150, "witness: a window was moved by its title");
    const auto stands = [&] { return place().x == moved.x && place().y == moved.y; };

    const ImVec2 inBox(firstItem(kWindow).x + 8, firstItem(kWindow).y);
    clickAt(ui, inBox);
    frame(ui);
    for (const char* c = "half a li"; *c; ++c) {
        io.AddInputCharacter(*c);
        frame(ui);
    }
    char text[64]{};
    renderer_get_input_buf(1001, text, sizeof text);
    check(renderer_imgui_wants_text_input() && std::strcmp(text, "half a li") == 0, "witness: a line is half typed");

    frames(line, 2);
    check(!renderer_imgui_wants_text_input() && !renderer_imgui_wants_keyboard(), "hidden: the keyboard is free at once");
    check(!renderer_imgui_wants_mouse(), "hidden: the mouse is free where a window stood");
    frames(line, 30);
    hiddenFrames(30);
    for (const char* c = "wasd"; *c; ++c) {
        io.AddInputCharacter(*c);
        hiddenFrames(2);
    }
    io.AddMouseButtonEvent(0, true);
    hiddenFrames(2);
    check(!renderer_imgui_wants_mouse() && !renderer_imgui_wants_keyboard(), "hidden: a click there is the world's");
    io.AddMouseButtonEvent(0, false);
    hiddenFrames(2);

    const Seen back = frames(ui, 3);
    renderer_get_input_buf(1001, text, sizeof text);
    check(std::strcmp(text, "half a li") == 0, "back: the half-typed line is there, nothing typed meanwhile is in it");
    check(back.errors == 0 && stands(), "back: the windows stand where they stood");
    check(!renderer_imgui_wants_text_input() && !renderer_imgui_wants_keyboard(), "back: nothing takes the keyboard");
    frames(ui, 30);   // else it is a double click, which marks a word
    clickAt(ui, inBox);
    io.AddInputCharacter('n');
    frames(ui, 2);
    renderer_get_input_buf(1001, text, sizeof text);
    check(std::strlen(text) == 10, "back: a click in the box and typing goes on");
    tap(ui, ImGuiKey_Escape);

    hold(firstItem(kMoved));
    check(renderer_imgui_wants_keyboard() != 0, "witness: a button is held down");
    frames(line, 2);
    io.AddMouseButtonEvent(0, false);
    hiddenFrames(2);
    check(!renderer_imgui_wants_mouse(), "a button held at the hide, then let go: the mouse is free");
    check(pressedIn(3) == 0 && !renderer_imgui_wants_keyboard(), "a button held at the hide, then let go: nothing was pressed");
    hold(firstItem(kMoved));
    hiddenFrames(3);
    uint32_t pressed = pressedIn(3);
    io.AddMouseButtonEvent(0, false);
    pressed += pressedIn(3);
    check(pressed == 0, "a button held until the UI is back: nothing is pressed");

    hold(title());
    frames(line, 2);
    io.AddMousePosEvent(moved.x + 350, moved.y + 208);
    hiddenFrames(2);
    frames(ui, 2);
    io.AddMousePosEvent(moved.x + 400, moved.y + 258);
    frames(ui, 2);
    io.AddMouseButtonEvent(0, false);
    frames(ui, 2);
    check(stands(), "a window held by its title at the hide stays where it was");

    const auto list = window({cmd(UI_COMBO_BEGIN, 900, "Pick"), cmd(UI_COMBO_ITEM, 901, "One"), cmd(UI_COMBO_ITEM, 902, "Two"),
                              cmd(UI_COMBO_END)});
    frames(list, 3);
    clickAt(list, firstItem(kWindow));
    frame(list);
    check(GImGui->OpenPopupStack.Size == 1, "witness: a list is open");
    io.AddMousePosEvent(1700, 900);
    hiddenFrames(3);
    check(!renderer_imgui_wants_mouse() && !renderer_imgui_wants_keyboard(), "a list open at the hide: keyboard and mouse are free");
    check(frames(list, 3).errors == 0, "a list open at the hide: no ImGui error when the UI is back");

    // The keyboard cursor stood on a button: Space must not press one of another window, back at once or later.
    for (const bool later : {false, true}) {
        frames(ui, 3);
        clickAt(ui, ImVec2(400, 500));
        for (int i = 0; i < 4; ++i) {
            tap(ui, ImGuiKey_Tab);
            if (io.NavVisible && !io.WantTextInput) break;
        }
        check(io.NavVisible && !io.WantTextInput, "witness: the keyboard cursor stands on a button");
        frames(line, 3);
        if (later) hiddenFrames(3);
        check(!renderer_imgui_wants_keyboard(), "a keyboard cursor at the hide: Space is the avatar's");
        frames(ui, 3);
        check(!renderer_imgui_wants_keyboard() && tap(ui, ImGuiKey_Space, ' ') == 0,
              later ? "a keyboard cursor at the hide, back later: Space presses nothing"
                    : "a keyboard cursor at the hide, back at once: Space presses nothing");
    }

    // Which of two windows is in front after the way back (a note: a click changes it).
    clickAt(ui, ImVec2(400, 500));
    const char* front = GImGui->NavWindow ? GImGui->NavWindow->Name : "none";
    hiddenFrames(3);
    frames(ui, 3);
    std::printf("note  in front before the hide: %s, after: %s\n", front, GImGui->NavWindow ? GImGui->NavWindow->Name : "none");
}

// The right-click menu with one button between two ordinary ones: does any key press it, and does the mouse?
struct Presses { bool byKey = false, afterClick = false, others = false, byMouse = false; };
Presses pressInMenu(uint32_t id, unsigned type) {
    Presses r;
    UICommand_C middle = cmd(type, id, ("Middle##" + std::to_string(id)).c_str());
    if (type == UI_COLOR_BUTTON) middle.f[0] = 0.8f;
    const auto menu = window({cmd(UI_BUTTON, 841, "Inspect"), middle, cmd(UI_BUTTON, 842, "Close")}, "##ctx_menu");
    const auto keys = [&](bool& pressed) {
        for (const ImGuiKey way : {ImGuiKey_DownArrow, ImGuiKey_UpArrow, ImGuiKey_Tab})
            for (int i = 0; i < 4; ++i) {
                walk(menu, way);
                for (const ImGuiKey press : {ImGuiKey_Enter, ImGuiKey_Space}) {
                    const uint32_t hit = tap(menu, press);
                    pressed = pressed || hit == id;
                    r.others = r.others || hit == 841 || hit == 842;
                }
            }
    };
    ImGui::GetIO().AddMousePosEvent(1500, 900);   // after a key press ImGui sees a click only where the mouse has moved to
    frames(window({}, "##other_menu"), 3);
    frames(menu, 3);
    keys(r.byKey);
    const ImGuiWindow* w = ImGui::FindWindowByName("##ctx_menu");   // three rows of one height: its middle is the button
    clickAt(menu, ImVec2(w->DC.CursorStartPos.x + 12, (w->DC.CursorStartPos.y + w->DC.CursorMaxPos.y) / 2));
    r.byMouse = g_button == id;
    frame(menu);
    walk(menu, ImGuiKey_LeftArrow);   // nothing lies that way: the cursor shows where the click left it
    for (const ImGuiKey press : {ImGuiKey_Enter, ImGuiKey_Space}) r.afterClick = r.afterClick || tap(menu, press) == id;
    return r;
}

void mouseOnlyCases() {
    for (const unsigned type : {unsigned(UI_BUTTON), unsigned(UI_COLOR_BUTTON)}) {
        const Presses usual = pressInMenu(840, type);
        check(usual.byKey && usual.afterClick && usual.byMouse, "witness: these keys press an ordinary button in that place");
        for (const UiMouseOnly::Entry& e : UiMouseOnly::kButtons) {
            const Presses p = pressInMenu(e.id, type);
            const std::string name = std::string(e.label) + " in the right-click menu: ";
            check(p.byMouse, (name + "the mouse presses it").c_str());
            check(!p.byKey, (name + "the arrows, Tab, Enter and Space do not").c_str());
            check(!p.afterClick, (name + "nor do they right after a click on it").c_str());
            check(p.others, (name + "they still press the buttons around it").c_str());
        }
    }
    std::ifstream file(OG_PANELS_SRC, std::ios::binary);
    std::stringstream panels;
    panels << file.rdbuf();
    for (const UiMouseOnly::Entry& e : UiMouseOnly::kButtons)
        check(panels.str().find("Button " + std::to_string(e.id) + " \"" + e.label + "\"") != std::string::npos,
              (std::string("Panels.hs still draws ") + e.label).c_str());
}

// Two docked windows, an offer and Preferences, then the UI is hidden and comes back.
void backCases() {
    const char* const kOffer = "Teleport Offer##hs_notif_modal";
    const char* const kPrefs = "Preferences###prefs_test";
    std::vector<UICommand_C> ui;
    const auto add = [&](uint32_t id, const char* name) {
        ui.push_back(cmd(UI_BEGIN_WINDOW, id, name));
        ui.push_back(cmd(UI_BUTTON, 0, "A button"));
        ui.push_back(cmd(UI_END_WINDOW));
    };
    add(701, "Map##dock_a");
    add(702, "Notes##dock_b");
    add(703, kOffer);
    add(704, kPrefs);
    const std::vector<UICommand_C> line{cmd(UI_DRAW_TEXT_AT, 0, "UI hidden, F5 or Esc brings it back")};
    ImGui::NewFrame();
    const ImGuiID node = ImGui::DockBuilderAddNode();
    ImGui::DockBuilderSetNodePos(node, ImVec2(1200, 100));
    ImGui::DockBuilderSetNodeSize(node, ImVec2(300, 300));
    ImGui::DockBuilderDockWindow("Map##dock_a", node);
    ImGui::DockBuilderDockWindow("Notes##dock_b", node);
    ImGui::DockBuilderFinish(node);
    ImGui::EndFrame();
    const auto docked = [] {
        uint32_t ids[16], both = 0;
        const uint32_t count = renderer_get_docked_ids(ids, 16);
        for (uint32_t i = 0; i < count; ++i) both += ids[i] == 701 || ids[i] == 702;
        return count == 2 && both == 2;
    };
    const auto offerInFront = [&] {
        const auto& all = GImGui->Windows;
        return all.index_from_ptr(all.find(ImGui::FindWindowByName(kOffer))) >
               all.index_from_ptr(all.find(ImGui::FindWindowByName(kPrefs)));
    };
    frame(ui);
    check(offerInFront(), "an offer and Preferences open in one frame: the offer is in front");
    frames(ui, 4);
    check(docked(), "witness: two windows are docked");
    frames(line, 3);
    check(docked(), "hidden: the docked windows are still told, so they are saved as open");
    hiddenFrames(3);
    check(docked(), "hidden for longer: the same");
    frame(ui);
    check(offerInFront(), "back: the offer is in front of Preferences");
    frames(ui, 3);
    check(docked() && offerInFront(), "back: docked as before, the offer still in front");
}

}  // namespace

int main() {
    ImGui::CreateContext();
    ImGuiIO& io = ImGui::GetIO();
    io.IniFilename = nullptr;
    io.DisplaySize = ImVec2(1920, 1080);
    io.DeltaTime = 1.0f / 60;
    io.BackendFlags |= ImGuiBackendFlags_RendererHasTextures;
    io.ConfigFlags |= ImGuiConfigFlags_NavEnableKeyboard | ImGuiConfigFlags_DockingEnable;   // as overlay_system.cpp
    io.Fonts->AddFontDefault();

    treeCases();
    spaceCases();
    walkCases();
    closedCases();
    hiddenCases();
    backCases();

    mouseOnlyCases();

    ImGui::DestroyContext();
    std::printf("UI-COMMAND-LOOP: %s %d/%d\n", g_failed ? "FAIL" : "PASS", g_checks - g_failed, g_checks);
    return g_failed ? 1 : 0;
}
