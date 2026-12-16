// window_chrome_selftest.cpp -- bug 2 (lane-DEVFIX 2026-12-07): the main dockspace never takes a window over
// the world (W1, ui_dockspace_policy.h) and every titled floating window has minimize + maximize / restore at
// the top-right (W3, ui_window_chrome.h). Headless: the vendored ImGui core, no backend, no Vulkan, real mouse
// events. Drives the SAME constant and the SAME header the engine compiles.
//
// Build (from engine/):  clang++ -std=c++20 -O1 -Ivendor/imgui -I. tests/window_chrome_selftest.cpp
//     vendor/imgui/imgui.cpp vendor/imgui/imgui_draw.cpp vendor/imgui/imgui_widgets.cpp
//     vendor/imgui/imgui_tables.cpp -o window_chrome_selftest.exe
// Run (from the repo root):  window_chrome_selftest.exe config/panel_layout_default.ini
//     --neg : the pre-fix dockspace flags (PassthruCentralNode only). The drop-on-world check must FAIL there,
//             which shows it discriminates; --neg exits 0 only if it did.
//     --neg-dockpos : W4 without UiChrome::keepDockedOnPos. The launch force must pull the docked window out
//             there, in the seed's left rail AND in the other layout's right rail; and the floating check's NEG (no
//             forced rect: the rule never touches a floating window) must miss the launch rect. Exits 0 only if all
//             three discriminate.
// Prints one PASS / FAIL line per check; exit 1 on any FAIL.

#include "imgui_internal.h"          // ImVec2 arithmetic is spelled out below (no ImGui operators)
#include "ui_dockspace_policy.h"
#include "ui_window_chrome.h"
#include <cfloat>
#include <cstdio>
#include <cstring>
#include <fstream>
#include <sstream>
#include <string>

static const char* kWin = "Ellie  [Ctrl+E]##ellie";        // a real panel title (PanelSpec.hs)
static const ImVec2 kDisplay(1920.0f, 1080.0f);
static const ImVec2 kDeclared(430.0f, 520.0f);              // renderElliePanel's SetWindowSize
static ImRect g_band(0.0f, 62.0f, 1920.0f, 957.0f);         // the seed ini's dockspace rect = the work band
static ImGuiDockNodeFlags g_dockFlags = UiDockspace::kMainFlags;
static bool g_neg = false;                                  // --neg: the pre-fix dockspace (flags and no W2)
static bool g_open = false;
static ImGuiID g_dockspace = 0;
static int g_fail = 0;

// W4 (Panels pull-out at launch): the chrome window, saved docked in the left rail's tab node, and the rect the
// panel code forces on it (Panels.panelsChromeDock: SetWindowPosAlways + SetWindowSizeAlways, once per session and
// on every band change). Submitted as renderer_c_api.cpp does: an explicit float first (opcode 56,
// renderer_apply_window_float), then the pending rect, then UiChrome::keepDockedOnPos, then Begin.
static const char* kPanels = "Panels##hs";                  // the real chrome title (Panels.hs)
static const ImGuiID kRailNode = 0x00000003;                // the seed's left-rail tab node (W1 docks there too)
static bool g_panels = false;
static ImGuiCond g_panelsCond = 0;                          // one-shot: the cond of the rect sent next frame (0 = none)
static ImRect g_panelsRect(0.0f, 62.0f, 440.0f, 957.0f);    // the launch rect: (0, band top, slot width, band height)
static bool g_panelsFloat = false;                          // one-shot: DockBuilderDockWindow(name, 0) first (opcode 56)
static bool g_noRule = false;                               // --neg-dockpos: Begin without keepDockedOnPos
static int g_kept = 0;                                      // frames keepDockedOnPos kept the window docked

static void check(bool ok, const char* what) {
    std::printf("%s %s\n", ok ? "PASS" : "FAIL", what);
    if (!ok) ++g_fail;
}
static bool near1(float a, float b) { return ImFabs(a - b) <= 1.5f; }
static bool nearV(ImVec2 a, ImVec2 b) { return near1(a.x, b.x) && near1(a.y, b.y); }

static void newContext(const std::string& ini) {
    if (ImGui::GetCurrentContext()) ImGui::DestroyContext();
    ImGui::CreateContext();
    ImGuiIO& io = ImGui::GetIO();
    io.IniFilename = nullptr;
    io.DisplaySize = kDisplay;
    io.DeltaTime = 1.0f / 60.0f;
    io.ConfigFlags |= ImGuiConfigFlags_DockingEnable;
    io.BackendFlags |= ImGuiBackendFlags_RendererHasTextures;
    io.Fonts->AddFontDefault();
    ImGui::GetStyle().WindowMenuButtonPosition = ImGuiDir_None;   // as overlay_system.cpp's theme block
    if (!ini.empty()) ImGui::LoadIniSettingsFromMemory(ini.c_str(), ini.size());
    UiChrome::maxRecs.clear();
    g_open = false;
    g_panels = false; g_panelsCond = 0; g_panelsFloat = false;
}

// mouseDown: -1 no change, 0 release, 1 press. 'resize' is applied inside the frame before the window's Begin.
static ImVec2 g_pendingSize(0, 0);
static void frame(ImVec2 mouse = ImVec2(-FLT_MAX, -FLT_MAX), int mouseDown = -1) {
    ImGuiIO& io = ImGui::GetIO();
    if (mouse.x != -FLT_MAX) io.AddMousePosEvent(mouse.x, mouse.y);
    if (mouseDown >= 0) io.AddMouseButtonEvent(0, mouseDown == 1);
    ImGui::NewFrame();
    ImGuiViewport* vp = ImGui::GetMainViewport();
    ImGui::SetNextWindowPos(g_band.Min);
    ImGui::SetNextWindowSize(g_band.GetSize());
    ImGui::SetNextWindowViewport(vp->ID);
    char label[40];
    ImFormatString(label, IM_COUNTOF(label), "WindowOverViewport_%08X", vp->ID);
    ImGui::PushStyleVar(ImGuiStyleVar_WindowRounding, 0.0f);
    ImGui::PushStyleVar(ImGuiStyleVar_WindowBorderSize, 0.0f);
    ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding, ImVec2(0.0f, 0.0f));
    ImGui::Begin(label, nullptr,
        ImGuiWindowFlags_NoTitleBar | ImGuiWindowFlags_NoCollapse | ImGuiWindowFlags_NoResize | ImGuiWindowFlags_NoMove
        | ImGuiWindowFlags_NoDocking | ImGuiWindowFlags_NoBringToFrontOnFocus | ImGuiWindowFlags_NoNavFocus
        | ImGuiWindowFlags_NoBackground);
    ImGui::PopStyleVar(3);
    g_dockspace = ImGui::GetID("DockSpace");
    ImGui::DockSpace(g_dockspace, ImVec2(0.0f, 0.0f), g_dockFlags);
    ImGui::End();
    if (!g_neg) UiChrome::evictCentralNode(g_dockspace);   // as overlay_system.cpp, right after DockSpace (W2)
    // The seed docks "Engine" in the left rail (node 0x00000003); drawing it keeps that node alive, as in the viewer.
    ImGui::Begin("Engine"); ImGui::Text("rail"); ImGui::End();
    if (g_panels) {
        if (g_panelsFloat) {                                // as renderer_apply_window_float (opcode 56)
            ImGui::DockBuilderDockWindow(kPanels, 0);
            ImGui::SetWindowPos(kPanels, ImVec2(345.0f, 151.0f), ImGuiCond_Always);
            g_panelsFloat = false;
        }
        if (g_panelsCond) {
            ImGui::SetNextWindowPos(g_panelsRect.Min, g_panelsCond);
            ImGui::SetNextWindowSize(g_panelsRect.GetSize(), g_panelsCond);
            g_panelsCond = 0;
        }
        if (!g_noRule && UiChrome::keepDockedOnPos(kPanels)) ++g_kept;
        ImGui::Begin(kPanels); ImGui::Text("PANELS"); ImGui::End();
    }
    if (g_pendingSize.x > 0) { ImGui::SetWindowSize(kWin, g_pendingSize, ImGuiCond_Always); g_pendingSize = ImVec2(0, 0); }
    if (g_open) {
        ImGui::SetNextWindowSize(kDeclared, ImGuiCond_FirstUseEver);
        bool open = true;
        ImGui::Begin(kWin, &open, 0);
        UiChrome::noteDeclared(ImGui::GetCurrentWindow()->ID, kDeclared);   // as the engine's GUI-4 record (W2)
        // As renderer_c_api.cpp UI_BEGIN_WINDOW, after Begin -- called even when docked, so the header's OWN
        // docked guard is what the "no chrome" check below tests (the engine also skips docked windows).
        UiChrome::titleButtons(0, true, ImGui::GetFontSize(), ImGui::GetStyle().FramePadding,
                               ImGui::CalcTextSize(kWin, nullptr, true).x, kDeclared, true, g_band);
        ImGui::Text("ELLIE");
        ImGui::End();
        if (!open) g_open = false;
    }
    ImGui::Render();
}
static void frames(int n) { for (int i = 0; i < n; ++i) frame(); }
static ImGuiWindow* win() { return ImGui::FindWindowByName(kWin); }
static ImGuiWindow* pwin() { return ImGui::FindWindowByName(kPanels); }
static bool inRail(ImGuiWindow* w) { return w && w->DockIsActive && w->DockId == kRailNode; }
// The seed plus the chrome window saved as a tab of the left rail (as the shipped panel_layout_default.ini, whose
// Panels##hs sits in that rail's lower node 0x4; the rail's upper node 0x3 is the one every seed carries).
// node 0 = saved FLOATING, at a rect away from the launch rect.
static std::string panelsSaved(const std::string& seed, ImGuiID node) {
    char block[160];
    if (node == 0)
        ImFormatString(block, IM_COUNTOF(block), "\n[Window][%s]\nPos=700,300\nSize=400,500\nCollapsed=0\n", kPanels);
    else
        ImFormatString(block, IM_COUNTOF(block), "\n[Window][%s]\nPos=0,62\nSize=440,450\nCollapsed=0\nDockId=0x%08X,1\n",
                       kPanels, node);
    return seed + block;
}
// A DIFFERENT layout (Envy 12-07): the seed's windows with its dock tree replaced by one that also has a RIGHT rail
// (node 0x6) beside the world, where the user docked Panels. Same dockspace / host ids as the seed; the left rail is
// kept so the seed's own windows still have their nodes.
static const ImGuiID kRightNode = 0x00000006;
static std::string rightRailSeed(const std::string& seed) {
    const size_t at = seed.find("[Docking][Data]");
    if (at == std::string::npos) return std::string();
    return seed.substr(0, at) +
        "[Docking][Data]\n"
        "DockSpace     ID=0x08BD597D Window=0x1BBC0F80 Pos=0,62 Size=1920,895 Split=X\n"
        "  DockNode    ID=0x00000001 Parent=0x08BD597D SizeRef=440,895 Split=Y Selected=0xAC437A35\n"
        "    DockNode  ID=0x00000003 Parent=0x00000001 SizeRef=389,450 Selected=0xAC437A35\n"
        "    DockNode  ID=0x00000004 Parent=0x00000001 SizeRef=389,442\n"
        "  DockNode    ID=0x00000007 Parent=0x08BD597D SizeRef=1478,895 Split=X\n"
        "    DockNode  ID=0x00000002 Parent=0x00000007 SizeRef=1038,895 CentralNode=1\n"
        "    DockNode  ID=0x00000006 Parent=0x00000007 SizeRef=438,895\n\n";
}
// The [Window][Panels##hs] block of the layout ImGui would save now.
static std::string savedPanelsBlock() {
    const std::string ini = ImGui::SaveIniSettingsToMemory();
    const std::string head = std::string("[Window][") + kPanels + "]";
    const size_t at = ini.find(head);
    if (at == std::string::npos) return std::string();
    const size_t end = ini.find("\n[", at + head.size());
    return ini.substr(at, end == std::string::npos ? std::string::npos : end - at);
}
// A W4 launch: the window saved docked, the launch rect forced on its first frame, then a few frames.
static void panelsLaunch(const std::string& seed, ImGuiID node) {
    newContext(panelsSaved(seed, node)); g_kept = 0; frames(2);
    g_panels = true; g_panelsCond = ImGuiCond_Always; frames(4);
}
static ImRect full(ImGuiWindow* w) { return ImRect(w->Pos.x, w->Pos.y, w->Pos.x + w->SizeFull.x, w->Pos.y + w->SizeFull.y); }

// Button centres, by the same arithmetic as UiChrome::titleButtons (X, then maximize, then minimize).
static ImVec2 buttonCentre(int slot /* 1 = maximize, 2 = minimize */) {
    ImGuiWindow* w = win();
    const ImGuiStyle& st = ImGui::GetStyle();
    const float sz = ImGui::GetFontSize(), gap = st.ItemInnerSpacing.x;
    const ImRect tb = w->TitleBarRect();
    const float right = tb.Max.x - st.FramePadding.x - slot * (sz + gap);
    return ImVec2(right - sz * 0.5f, tb.Min.y + st.FramePadding.y + sz * 0.5f);
}
static void click(ImVec2 p) { frame(p); frame(p, 1); frame(p, 0); frames(3); }
static void dragTitleTo(ImVec2 to) {
    const ImRect t = win()->TitleBarRect();
    const ImVec2 from(t.Min.x + 80.0f, (t.Min.y + t.Max.y) * 0.5f);
    frame(from); frame(from, 1);
    for (int i = 1; i <= 16; ++i) {
        const float a = (float)i / 16.0f;
        frame(ImVec2(from.x + (to.x - from.x) * a, from.y + (to.y - from.y) * a));
    }
    frame(to); frame(to); frame(to, 0); frames(3);
}
static ImVec2 nodeCentre(ImGuiDockNode* n) { return n ? ImVec2(n->Pos.x + n->Size.x * 0.5f, n->Pos.y + n->Size.y * 0.5f) : ImVec2(960, 500); }

int main(int argc, char** argv) {
    if (argc < 2) { std::fprintf(stderr, "usage: %s <config/panel_layout_default.ini> [--neg | --neg-dockpos]\n", argv[0]); return 2; }
    const bool neg = argc > 2 && std::strcmp(argv[2], "--neg") == 0;
    const bool negDock = argc > 2 && std::strcmp(argv[2], "--neg-dockpos") == 0;
    if (neg) { g_dockFlags = ImGuiDockNodeFlags_PassthruCentralNode; g_neg = true; }
    std::ifstream f(argv[1], std::ios::binary);
    std::stringstream ss; ss << f.rdbuf();
    const std::string seed = ss.str();
    if (seed.empty()) { std::printf("FAIL seed ini empty: %s\n", argv[1]); return 1; }
    std::printf("window_chrome_selftest imgui=%s neg=%d neg-dockpos=%d\n", IMGUI_VERSION, neg ? 1 : 0, negDock ? 1 : 0);
    newContext(seed); frames(2);
    if (!ImGui::DockBuilderGetNode(kRailNode)) { std::printf("FAIL seed has no left-rail node 0x%08X\n", kRailNode); return 1; }

    // W4 NEG: the same launches without the rule. The forced launch rect must pull the window out of its node, in the
    // seed's left rail and in the other layout's right rail. Floating: the rule is a no-op for a floating window by
    // construction (PosUndock only matters to a docked one), so no rule-removal NEG can move that check; its NEG drops
    // the forced rect instead, which shows the check reads the rect the launch applied.
    if (negDock) {
        int missed = 0;
        const auto negDocked = [&](const char* what, const std::string& s, ImGuiID node) {
            g_noRule = true;
            panelsLaunch(s, node);
            ImGuiWindow* p = pwin();
            const bool docked = p && p->DockIsActive && p->DockId == node;
            std::printf("NEG %s docked=%d dockId=0x%08X pos=%.0f,%.0f -> the check %s\n", what, docked ? 1 : 0,
                        p ? p->DockId : 0u, p ? p->Pos.x : -1.0f, p ? p->Pos.y : -1.0f,
                        docked ? "did NOT discriminate" : "discriminates");
            if (docked) ++missed;
        };
        negDocked("launch-force left-rail", seed, kRailNode);
        const std::string right = rightRailSeed(seed);
        if (right.empty()) { std::printf("FAIL seed has no [Docking][Data]\n"); return 1; }
        negDocked("launch-force right-rail", right, kRightNode);
        g_noRule = false;
        newContext(panelsSaved(seed, 0)); g_kept = 0; frames(2);
        g_panels = true; frames(4);                         // no forced rect
        ImGuiWindow* p = pwin();
        const bool atLaunch = p && nearV(p->Pos, g_panelsRect.Min) && nearV(p->SizeFull, g_panelsRect.GetSize());
        std::printf("NEG floating-no-force pos=%.0f,%.0f size=%.0f,%.0f -> the check %s\n", p ? p->Pos.x : -1.0f,
                    p ? p->Pos.y : -1.0f, p ? p->SizeFull.x : -1.0f, p ? p->SizeFull.y : -1.0f,
                    atLaunch ? "did NOT discriminate" : "discriminates");
        if (atLaunch) ++missed;
        ImGui::DestroyContext();
        return missed ? 1 : 0;
    }

    // W1: a drop on the world's centre does not dock (the window stays floating at its size).
    newContext(seed); frames(2); g_open = true; frames(3);
    dragTitleTo(nodeCentre(ImGui::DockBuilderGetCentralNode(g_dockspace)));
    const bool w1 = !win()->DockIsActive && nearV(win()->SizeFull, kDeclared);
    if (neg) {
        std::printf("NEG drop-on-world docked=%d size=%.0f,%.0f -> the check %s\n", win()->DockIsActive ? 1 : 0,
                    win()->SizeFull.x, win()->SizeFull.y, w1 ? "did NOT discriminate" : "discriminates");
        ImGui::DestroyContext();
        return w1 ? 1 : 0;
    }
    check(w1, "W1 a drop on the world centre leaves the window floating at its declared size");

    // W1: edge docking still works (drop on the left rail's tab node).
    newContext(seed); frames(2); g_open = true; frames(3);
    dragTitleTo(nodeCentre(ImGui::DockBuilderGetNode(0x00000003)));
    check(win()->DockIsActive && !(win()->DockNode && win()->DockNode->IsCentralNode()),
          "W1 a drop on the left rail still docks there");
    UiChrome::maxRecs.clear(); frames(3);
    check(UiChrome::maxRecs.find(win()->ID) == UiChrome::maxRecs.end(), "W3 a docked window gets no chrome");

    // W3 maximize -> the band; restore -> the exact previous rect.
    newContext(seed); frames(2); g_open = true; frames(3);
    const ImRect before = full(win());
    click(buttonCentre(1));
    check(nearV(win()->Pos, g_band.Min) && nearV(win()->SizeFull, g_band.GetSize()), "W3 maximize fills the work band");
    check(UiChrome::maxRecs[win()->ID].on, "W3 maximize is recorded");
    // The band moves (toolbar toggled / viewport resized): a maximized window follows it.
    g_band = ImRect(0.0f, 62.0f, 1920.0f, 900.0f); frames(4);
    check(nearV(win()->Pos, g_band.Min) && nearV(win()->SizeFull, g_band.GetSize()), "W3 a maximized window follows the band");
    g_band = ImRect(0.0f, 62.0f, 1920.0f, 957.0f); frames(4);
    click(buttonCentre(1));
    check(nearV(win()->Pos, before.Min) && nearV(win()->SizeFull, before.GetSize()), "W3 restore returns the exact previous rect");
    check(!UiChrome::maxRecs[win()->ID].on, "W3 restore clears maximized");

    // W3 minimize -> collapsed; the same button again -> expanded at the same size.
    const ImVec2 sizeBeforeMin = win()->SizeFull;
    click(buttonCentre(2));
    check(win()->Collapsed, "W3 minimize collapses to the title bar");
    click(buttonCentre(2));
    check(!win()->Collapsed && nearV(win()->SizeFull, sizeBeforeMin), "W3 the minimize slot restores, same size");

    // W3 maximized, then moved by hand: no longer maximized.
    click(buttonCentre(1));
    dragTitleTo(ImVec2(700.0f, 300.0f));
    check(!UiChrome::maxRecs[win()->ID].on, "W3 moving a maximized window ends maximized");

    // W3 a band-sized window with no record (a big size from the layout file): restore -> declared size, centred.
    newContext(seed); frames(2); g_open = true; frames(3);
    g_pendingSize = g_band.GetSize(); frames(2);
    ImGui::SetWindowPos(kWin, g_band.Min, ImGuiCond_Always); frames(2);
    UiChrome::maxRecs.clear(); frames(2);
    click(buttonCentre(1));
    const ImVec2 centred(g_band.GetCenter().x - kDeclared.x * 0.5f, g_band.GetCenter().y - kDeclared.y * 0.5f);
    check(nearV(win()->SizeFull, kDeclared) && nearV(win()->Pos, centred),
          "W3 restore of a band-sized window with no record goes to the declared size, centred");

    // W1 + layout file: a window SAVED as docked in the central node (an old layout) opens floating.
    newContext(seed + "\n[Window][Ellie  [Ctrl+E]##ellie]\nPos=443,62\nSize=1477,895\nCollapsed=0\nDockId=0x00000002,0\n");
    frames(2); g_open = true; frames(3);
    {
        ImGuiDockNode* c = ImGui::DockBuilderGetCentralNode(g_dockspace);
        const ImVec2 want = c ? ImVec2(c->Pos.x + (c->Size.x - kDeclared.x) * 0.5f, c->Pos.y + (c->Size.y - kDeclared.y) * 0.5f) : ImVec2(-1, -1);
        std::printf("INFO saved-in-central: docked=%d pos=%.0f,%.0f size=%.0f,%.0f want_pos=%.0f,%.0f\n",
                    win()->DockIsActive ? 1 : 0, win()->Pos.x, win()->Pos.y, win()->SizeFull.x, win()->SizeFull.y,
                    want.x, want.y);
        check(!win()->DockIsActive && nearV(win()->SizeFull, kDeclared) && nearV(win()->Pos, want),
              "W2 a window saved in the central node opens floating at its declared size, centred on the world");
    }

    // W4: the chrome window saved docked in the rail, its launch rect forced on its first frame (window not
    // created yet: the rule reads the SAVED DockId), then forced again on a band change (the live DockId).
    panelsLaunch(seed, kRailNode);
    {
        ImGuiWindow* p = pwin();
        std::printf("INFO launch-force: docked=%d dockId=0x%08X kept=%d pos=%.0f,%.0f\n", p && p->DockIsActive ? 1 : 0,
                    p ? p->DockId : 0u, g_kept, p ? p->Pos.x : -1.0f, p ? p->Pos.y : -1.0f);
        check(inRail(p) && g_kept >= 1, "W4 a window saved in the left rail stays docked when its launch rect is forced on its first frame");
        check(savedPanelsBlock().find("DockId=0x00000003") != std::string::npos,
              "W4 the layout it saves keeps it in the rail (DockId=0x00000003)");
        const int keptBefore = g_kept;
        g_panelsRect = ImRect(0.0f, 62.0f, 440.0f, 900.0f); g_panelsCond = ImGuiCond_Always; frames(3);
        check(inRail(pwin()) && g_kept > keptBefore, "W4 it stays docked when the rect is forced again (band change)");
        g_panelsRect = ImRect(0.0f, 62.0f, 440.0f, 957.0f);
        // Closed and reopened with an on-appearing position (CenterWindowOnAppearance's condition).
        g_panels = false; frames(3);
        g_panels = true; g_panelsCond = ImGuiCond_Appearing; frames(4);
        check(inRail(pwin()), "W4 a docked window reopened with an on-appearing position stays docked");
        // Explicit undocks are unchanged: opcode 56 (DockBuilderDockWindow(name, 0)) then the rect, same frame.
        g_panelsFloat = true; g_panelsRect = ImRect(300.0f, 200.0f, 740.0f, 650.0f); g_panelsCond = ImGuiCond_Always; frames(4);
        p = pwin();
        std::printf("INFO explicit-float: docked=%d dockId=0x%08X pos=%.0f,%.0f\n", p && p->DockIsActive ? 1 : 0,
                    p ? p->DockId : 0u, p ? p->Pos.x : -1.0f, p ? p->Pos.y : -1.0f);
        check(p && !p->DockIsActive && p->DockId == 0 && nearV(p->Pos, ImVec2(300.0f, 200.0f)),
              "W4 an explicit float (opcode 56) still undocks it, at the rect sent");
        g_panelsRect = ImRect(0.0f, 62.0f, 440.0f, 957.0f);
    }
    // The world's own node is W2's: a window saved there is not kept docked by W4.
    {
        newContext(seed); frames(2);
        ImGuiDockNode* c = ImGui::DockBuilderGetCentralNode(g_dockspace);
        const ImGuiID central = c ? c->ID : 0;
        panelsLaunch(seed, central);
        ImGuiWindow* p = pwin();
        check(central != 0 && g_kept == 0 && p && !p->DockIsActive, "W4 a window saved in the world's node is left to W2 (floats)");
    }
    // W4, a DIFFERENT layout: the user docked Panels in a right rail (node 0x6), not the shipped left rail.
    {
        const std::string right = rightRailSeed(seed);
        if (!right.empty()) panelsLaunch(right, kRightNode);
        ImGuiWindow* p = right.empty() ? nullptr : pwin();
        std::printf("INFO right-rail: docked=%d dockId=0x%08X kept=%d pos=%.0f,%.0f\n", p && p->DockIsActive ? 1 : 0,
                    p ? p->DockId : 0u, g_kept, p ? p->Pos.x : -1.0f, p ? p->Pos.y : -1.0f);
        check(p && p->DockIsActive && p->DockId == kRightNode && g_kept >= 1,
              "W4 a window the user docked in a RIGHT rail (another layout) stays docked when its launch rect is forced");
        check(p && savedPanelsBlock().find("DockId=0x00000006") != std::string::npos,
              "W4 the layout it saves keeps it in the right rail (DockId=0x00000006)");
    }
    // W4, floating: a window saved floating takes the forced launch rect, exactly as before (the rule never fires).
    {
        panelsLaunch(seed, 0);
        ImGuiWindow* p = pwin();
        std::printf("INFO floating: docked=%d dockId=0x%08X kept=%d pos=%.0f,%.0f size=%.0f,%.0f\n",
                    p && p->DockIsActive ? 1 : 0, p ? p->DockId : 0u, g_kept, p ? p->Pos.x : -1.0f, p ? p->Pos.y : -1.0f,
                    p ? p->SizeFull.x : -1.0f, p ? p->SizeFull.y : -1.0f);
        check(p && !p->DockIsActive && p->DockId == 0 && g_kept == 0 && nearV(p->Pos, g_panelsRect.Min)
              && nearV(p->SizeFull, g_panelsRect.GetSize()),
              "W4 a window saved FLOATING stays floating and takes the forced launch rect (the rule never fires)");
    }

    ImGui::DestroyContext();
    std::printf("%s window_chrome_selftest fails=%d\n", g_fail ? "FAIL" : "PASS", g_fail);
    return g_fail ? 1 : 0;
}
