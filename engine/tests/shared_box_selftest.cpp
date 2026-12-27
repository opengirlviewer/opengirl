// One group's chat drawn twice at the same time: its tab in Messages and the Group Chat panel. Both show the
// conversation's one text box ([CHATBOX], src/Viewer/GUI/ChatPanel.hs). Real ImGui, CPU only; drawBox() makes the calls
// UI_INPUT_TEXT makes (renderer_c_api.cpp), with the same flags.
//   POS  what is typed in one window is in the other one too, no letter is lost when the person goes on in the other
//        window, one Enter sends one line and empties both, and the tab's box has the height of its text in every frame.
//        Both drawing orders.
//   NEG  --two-texts gives each window a text of its own, as it was before: the same checks must FAIL (exit 2).
//   BACK a line the viewer refuses is written back into the box after Enter (EventHandlers.hs, [LINE-START]): the keyboard stays
//        in the box and the next letter goes on behind the line. Without writing it back only that letter is sent.
//   PIN  renderer_c_api.cpp still has the calls that drawBox() repeats.
#include "imgui.h"
#include "imgui_internal.h"
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <sstream>
#include <string>
#include <vector>

static int g_fail = 0;
static void check(bool ok, const char* what, const char* how = "") {
    std::printf("%s %s%s%s\n", ok ? "ok  " : "FAIL", what, *how ? ": " : "", how);
    if (!ok) ++g_fail;
}
// A scene that did not come about is not evidence: exit 3, never a pass.
static void refuse(bool ok, const char* what) {
    if (!ok) { std::printf("REFUSE %s\n", what); std::exit(3); }
}

struct Box { ImGuiID id = 0; ImVec2 firstRow; float height = 0; };

// maxRows 4 = a tab in Messages, 0 = the Group Chat panel.
static Box drawBox(char* buf, size_t cap, int maxRows, std::vector<std::string>& sent) {
    const char* label = "##input_1101";
    bool submitted = false;
    Box b;
    if (maxRows >= 2) {
        const float availW = ImGui::GetContentRegionAvail().x;
        const ImGuiStyle& st = ImGui::GetStyle();
        const float wrapW = ImMax(1.0f, availW - st.FramePadding.x - st.ScrollbarSize);
        int rows = 1;
        const char* end = buf + std::strlen(buf);
        for (const char* p = buf; p < end && rows < maxRows; ) {
            const char* next = ImFontCalcWordWrapPositionEx(ImGui::GetFont(), ImGui::GetFontSize(), p, end, wrapW,
                                                            ImDrawTextFlags_WrapKeepBlanks);
            if (next == end) break;
            ++rows;
            p = *next == '\n' ? next + 1 : next;
        }
        b.height = rows * ImGui::GetTextLineHeight() + st.FramePadding.y * 2.0f;
        ImGuiInputTextFlags flags = ImGuiInputTextFlags_EnterReturnsTrue
                                  | ImGuiInputTextFlags_CtrlEnterForNewLine
                                  | ImGuiInputTextFlags_WordWrap;
        submitted = ImGui::InputTextMultiline(label, buf, cap, ImVec2(availW, b.height), flags);
    } else {
        submitted = ImGui::InputText(label, buf, cap, ImGuiInputTextFlags_EnterReturnsTrue);
    }
    b.id = ImGui::GetItemID();
    const ImVec2 lo = ImGui::GetItemRectMin();
    b.firstRow = ImVec2(lo.x + 40, lo.y + ImGui::GetTextLineHeight() * 0.5f + 3);
    if (submitted) {
        sent.push_back(buf);
        buf[0] = '\0';
        ImGui::SetKeyboardFocusHere(-1);
    }
    return b;
}

struct Seen {
    std::vector<std::string> sent;
    std::string inPanelAfterTab, inTabAfterPanel;
    bool emptied = false, keeps = false, grows = false, steady = true, small = false;
};

static ImGuiIO& newScene() {
    ImGui::CreateContext();
    ImGuiIO& io = ImGui::GetIO();
    io.DisplaySize = ImVec2(1440, 1080); io.DeltaTime = 1.f / 60;
    io.IniFilename = nullptr; io.LogFilename = nullptr;
    io.BackendFlags |= ImGuiBackendFlags_RendererHasTextures;
    io.ConfigFlags |= ImGuiConfigFlags_NavEnableKeyboard;
    io.Fonts->AddFontDefault();
    return io;
}

static void endFrame() {
    ImGui::Render();
    for (auto* tex : ImGui::GetPlatformIO().Textures)
        if (tex->Status == ImTextureStatus_WantCreate || tex->Status == ImTextureStatus_WantUpdates) {
            tex->SetTexID(1); tex->SetStatus(ImTextureStatus_OK);
        }
}

// One box: "//tex" and Enter, then "t" and Enter. What the second Enter sends.
static std::string afterRefusal(int maxRows, bool writeBack) {
    ImGuiIO& io = newScene();
    char text[1024] = "";
    std::vector<std::string> sent;
    Box box;
    for (int frame = 0; frame < 50; ++frame) {
        if (frame == 5) io.AddMousePosEvent(box.firstRow.x, box.firstRow.y);
        if (frame == 6) io.AddMouseButtonEvent(0, true);
        if (frame == 7) io.AddMouseButtonEvent(0, false);
        if (frame == 10) io.AddInputCharactersUTF8("//tex");
        if (frame == 30) io.AddInputCharactersUTF8("t");
        if (frame == 20 || frame == 40) io.AddKeyEvent(ImGuiKey_Enter, true);
        if (frame == 21 || frame == 41) io.AddKeyEvent(ImGuiKey_Enter, false);
        const size_t before = sent.size();
        ImGui::NewFrame();
        ImGui::SetNextWindowPos(ImVec2(40, 40), ImGuiCond_Always);
        ImGui::SetNextWindowSize(ImVec2(400, 400), ImGuiCond_Always);
        ImGui::Begin("Chat##hs", nullptr, ImGuiWindowFlags_NoSavedSettings);
        box = drawBox(text, sizeof text, maxRows, sent);
        ImGui::End();
        endFrame();
        if (writeBack && before == 0 && sent.size() == 1) std::strcpy(text, sent[0].c_str());   // the viewer's event handler
        if (frame == 28) {
            refuse(sent.size() == 1 && sent[0] == "//tex", "the first Enter hands the line over");
            check(ImGui::GetActiveID() == box.id, "the keyboard stays in the box after a refused line");
            check(!writeBack || std::strcmp(text, "//tex") == 0, "a refused line stands in the box again");
        }
    }
    refuse(sent.size() == 2, "the second Enter hands a line over");
    ImGui::DestroyContext();
    return sent[1];
}

static Seen run(bool tabFirst, bool twoTexts, const std::string& longLine) {
    ImGuiIO& io = newScene();

    char texts[2][1024] = { "", "" };
    char* inTab = texts[0];
    char* inPanel = twoTexts ? texts[1] : texts[0];
    Seen r; Box tab, panel; float oneRow = 0, grown = 0;
    auto click = [&](int frame, int at, const Box& b) {
        if (frame == at) io.AddMousePosEvent(b.firstRow.x, b.firstRow.y);
        if (frame == at + 1) io.AddMouseButtonEvent(0, true);
        if (frame == at + 2) io.AddMouseButtonEvent(0, false);
    };
    auto enter = [&](int frame, int at) {
        if (frame == at) io.AddKeyEvent(ImGuiKey_Enter, true);
        if (frame == at + 1) io.AddKeyEvent(ImGuiKey_Enter, false);
    };
    for (int frame = 0; frame < 80; ++frame) {
        click(frame, 5, tab);
        if (frame == 10) io.AddInputCharactersUTF8("hel");
        click(frame, 16, panel);
        if (frame == 20) io.AddKeyEvent(ImGuiKey_End, true);
        if (frame == 21) io.AddKeyEvent(ImGuiKey_End, false);
        if (frame == 23) io.AddInputCharactersUTF8("lo");
        enter(frame, 28);
        if (frame == 36) io.AddInputCharactersUTF8(longLine.c_str());
        click(frame, 48, tab);
        if (frame == 53) io.AddInputCharactersUTF8("!");
        enter(frame, 58);

        ImGui::NewFrame();
        for (int i = 0; i < 2; ++i) {
            const bool messages = (i == 0) == tabFirst;
            ImGui::SetNextWindowPos(messages ? ImVec2(40, 40) : ImVec2(700, 40), ImGuiCond_Always);
            ImGui::SetNextWindowSize(ImVec2(messages ? 400.f : 500.f, 400), ImGuiCond_Always);
            ImGui::Begin(messages ? "Messages##hs" : "Group Chat##hs", nullptr, ImGuiWindowFlags_NoSavedSettings);
            if (messages) tab = drawBox(inTab, sizeof texts[0], 4, r.sent);
            else panel = drawBox(inPanel, sizeof texts[0], 0, r.sent);
            ImGui::End();
        }
        endFrame();

        const ImGuiID active = ImGui::GetActiveID();
        if (frame == 4) oneRow = tab.height;
        if (frame == 14) {
            refuse(active == tab.id && std::strcmp(inTab, "hel") == 0, "the tab's box is being typed in");
            r.inPanelAfterTab = inPanel;
        }
        if (frame == 22) refuse(active == panel.id && panel.id != tab.id, "the click moved the keyboard to the panel's box");
        if (frame == 26) r.inTabAfterPanel = inTab;
        if (frame == 34) { r.emptied = !*inTab && !*inPanel; r.keeps = active == panel.id; }
        if (frame == 40) {
            refuse(longLine == inPanel, "the long line is typed in the panel");
            grown = tab.height; r.grows = grown > oneRow * 1.5f;
        }
        if (frame > 40 && frame < 58) r.steady = r.steady && tab.height == grown;
        if (frame == 52) refuse(active == tab.id, "the click moved the keyboard back to the tab's box");
    }
    r.emptied = r.emptied && !*inTab && !*inPanel;
    r.small = tab.height == oneRow;
    ImGui::DestroyContext();
    return r;
}

int main(int argc, char** argv) {
    const bool two = argc > 1 && std::strcmp(argv[1], "--two-texts") == 0;
    refuse(argc == 1 || two, "expected no argument or --two-texts");
    std::string longLine;
    for (int i = 0; i < 12; ++i) longLine += "abcdefghi ";
    longLine += "end";
    for (const bool tabFirst : { true, false }) {
        const char* order = tabFirst ? "Messages drawn first" : "Group Chat drawn first";
        const Seen r = run(tabFirst, two, longLine);
        check(r.inPanelAfterTab == "hel", "what is typed in the tab is in the panel too", order);
        check(r.inTabAfterPanel == "hello", "going on in the panel loses no letter, and the tab shows it", order);
        check(r.sent.size() == 2, "two Enters, two lines", order);
        check(!r.sent.empty() && r.sent[0] == "hello", "the first line is whole", order);
        std::string second = r.sent.size() == 2 ? r.sent[1] : "";
        const size_t bang = second.find('!');
        if (bang != std::string::npos) second.erase(bang, 1);     // the click put the cursor somewhere in the line
        check(bang != std::string::npos && second == longLine, "the line begun in the panel and ended in the tab is whole", order);
        check(r.emptied, "Enter empties both", order);
        check(r.keeps, "the keyboard stays where Enter was pressed", order);
        check(r.grows && r.steady, "the tab's box grows with a line typed in the panel and keeps its height", order);
        check(r.small, "after Enter the tab's box has one row again", order);
    }
    if (!two) {
        for (const int maxRows : { 4, 0 }) {   // the Chat window's box, the chat bar's box
            const char* which = maxRows ? "Chat window" : "chat bar";
            check(afterRefusal(maxRows, true) == "//text", "a refused line can be finished: the letter goes on behind it", which);
            check(afterRefusal(maxRows, false) == "t", "control: not written back, only the letter is sent", which);
        }
        std::ifstream f(OG_RENDERER_SRC, std::ios::binary);
        std::stringstream s; s << f.rdbuf();
        const std::string src = s.str();
        refuse(!src.empty(), OG_RENDERER_SRC);
        for (const char* line : {
                 "char* buf = g_input_buffers.get(c.id);",
                 "snprintf(label, sizeof(label), \"##input_%u\", c.id);",
                 "ImGui::InputTextMultiline(label, buf, UiInputs::Buffers::capacity(c.id), ImVec2(availW, h), flags)",
                 "ImGui::InputText(label, buf, UiInputs::Buffers::capacity(c.id),",
                 "float h = rows * lineH + st.FramePadding.y * 2.0f;",
                 "buf[0] = '\\0';",
                 "g_input_buffers.set(widgetId, text);",
                 "ImGui::SetKeyboardFocusHere(-1);" })
            check(src.find(line) != std::string::npos, "the renderer still has", line);
    }
    if (g_fail) { std::printf("FAIL shared-box: %d\n", g_fail); return 2; }
    std::printf("PASS shared-box: one conversation in two windows is one text box\n");
    return 0;
}
