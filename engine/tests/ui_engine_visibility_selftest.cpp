#include "overlay_system.h"
#include "imgui.h"
#include "imgui_internal.h"
#include <cstdio>
#include <cstring>

// Only the login-visible query is stubbed: no renderer/Vulkan/network is started.
// Visibility state and transition are the actual production OverlaySystem class.
static bool loginVisible = false;
bool ImGuiLogin_IsVisible() { return loginVisible; }

int main(int argc, char** argv) {
    const bool legacy = argc > 1 && std::strcmp(argv[1], "--legacy-policy") == 0;
    int failures = 0, checks = 0;
    auto check = [&](bool ok, const char* label) {
        ++checks;
        std::printf("%s %s\n", ok ? "PASS" : "FAIL", label);
        failures += !ok;
    };
    auto startup = [&](OverlaySystem& overlay) {
        if (legacy) overlay.setEnabled(true); // exact inherited f6/d7/57a default
    };
    auto session = [&](OverlaySystem& overlay) {
        if (!legacy) overlay.resetDebugForSession(); // actual init() boundary method
    };

    ImGui::CreateContext();
    ImGui::GetIO().IniFilename = nullptr;
    const char* saved = "[Window][Engine]\nPos=10,10\nSize=408,488\nCollapsed=0\n\n";
    ImGui::LoadIniSettingsFromMemory(saved);
    check(ImGui::FindWindowSettingsByID(ImHashStr("Engine")) != nullptr,
          "saved open Engine window settings retained");

    OverlaySystem ordinary;
    startup(ordinary);
    check(!ordinary.isEnabled(), "ordinary startup debug hidden");
    check(!ordinary.shouldRender(), "debug-only overlay does not force a pass");
    ordinary.setHasExternalUI(true);
    check(ordinary.shouldRender(), "viewer UI still renders with Engine hidden");

    ordinary.setEnabled(!ordinary.isEnabled()); // unchanged F1 forwarding operation
    check(ordinary.isEnabled(), "explicit F1 enables debug after startup");
    ordinary.setEnabled(!ordinary.isEnabled());
    check(!ordinary.isEnabled(), "second explicit F1 hides debug");

    OverlaySystem preSession;
    startup(preSession);
    preSession.setEnabled(false); // existing PreSession call remains in production
    loginVisible = true;
    check(!preSession.isEnabled() && preSession.shouldRender(),
          "pre-session hiding retains login rendering");
    loginVisible = false;

    OverlaySystem world;
    startup(world);
    session(world);
    world.setHasExternalUI(true);
    check(!world.isEnabled() && world.shouldRender(),
          "new login-to-world renderer keeps debug hidden and UI visible");

    world.setEnabled(true); // persisted/prior debug-on state at a new session boundary
    check(world.isEnabled(), "persisted-on fixture is actually on before boundary");
    session(world);
    check(!world.isEnabled(), "session boundary overrides persisted-on debug");
    check(ImGui::FindWindowSettingsByID(ImHashStr("Engine")) != nullptr,
          "session boundary does not erase saved Engine layout");
    world.setEnabled(true); // unchanged explicit Engine checkbox/F1 state
    check(world.isEnabled(), "explicit debug activation still works after boundary");
    world.setEnabled(false);
    check(!world.isEnabled(), "explicit debug deactivation still works");

    ImGui::DestroyContext();
    std::printf("%s ui-engine-visibility checks=%d failures=%d mode=%s; offline CPU production state only\n",
                failures ? "FAIL" : "PASS", checks, failures, legacy ? "legacy-policy-negative" : "current");
    return failures ? 1 : 0;
}
