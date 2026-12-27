// ui_pictures_full_selftest.cpp - [UITEX] (2026-12-22). Every picture the UI draws (World Map tiles, profile and teleport
// pictures) needs a place in one pool of the card. This is the real engine on the real driver, with a small pool:
//   (no argument)  20 places, 40 pictures: those without a place are not drawn, the viewer lives, and they are drawn once
//                  others have gone.
//   scroll         600 places and the World Map's own numbers (mapTilesToFree in WorldMap.hs): six times the pool passes by,
//                  every tile in view is drawn in every frame, and the places come back.
// The code before the fix dies in the first run: "access violation ... in amdvlk64.dll". Only functions that the old code
// has too are called here, so this file builds on both. Run it on AMD, whose driver counts the pool exactly, in a folder
// with "shaders"; the window stays hidden. Exit 0 = PASS, 1 = FAIL, 2 = nothing tested, 3 = the process died.
#include "renderer_api.h"
#include "renderer_c_api.h"
#include "imgui.h"
#include "imgui_internal.h"

#include <windows.h>
#include <vulkan/vulkan.h>
#include <algorithm>
#include <cstdarg>
#include <cstdio>
#include <cstring>
#include <set>
#include <vector>

namespace {

uint32_t         g_places = 20;            // what this run gives the UI's pool
uint32_t         g_viewerPlaces = 0;       // what the viewer asked for
VkDescriptorPool g_uiPool = VK_NULL_HANDLE;
VkDevice         g_device = VK_NULL_HANDLE;
int              g_used = 0, g_peak = 0, g_refused = 0;   // places the driver gave out and has not got back; its refusals

template <typename Fn>
Fn driver(const char* name) {
    return reinterpret_cast<Fn>(reinterpret_cast<void*>(GetProcAddress(GetModuleHandleW(L"vulkan-1.dll"), name)));
}

}  // namespace

// The driver's own functions, with a count for the UI's pool: the first pool of a thousand or more single pictures. The old
// 2D renderer makes two that look the same, later (vk_engine.cpp: _overlay.init, then _uiRenderer.init).
extern "C" VKAPI_ATTR VkResult VKAPI_CALL vkCreateDescriptorPool(VkDevice device, const VkDescriptorPoolCreateInfo* info,
                                                                 const VkAllocationCallbacks* cb, VkDescriptorPool* pool) {
    static const auto real = driver<PFN_vkCreateDescriptorPool>("vkCreateDescriptorPool");
    if (g_uiPool != VK_NULL_HANDLE || info->poolSizeCount != 1 || info->maxSets < 1024 ||
        info->pPoolSizes[0].descriptorCount != info->maxSets || info->pPoolSizes[0].type != VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER)
        return real(device, info, cb, pool);
    const VkDescriptorPoolSize size = { VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, g_places };
    VkDescriptorPoolCreateInfo cut = *info;
    cut.maxSets = g_places;
    cut.pPoolSizes = &size;
    const VkResult r = real(device, &cut, cb, pool);
    g_viewerPlaces = info->maxSets;
    g_uiPool = *pool;
    g_device = device;
    return r;
}

extern "C" VKAPI_ATTR VkResult VKAPI_CALL vkAllocateDescriptorSets(VkDevice device, const VkDescriptorSetAllocateInfo* info,
                                                                   VkDescriptorSet* sets) {
    static const auto real = driver<PFN_vkAllocateDescriptorSets>("vkAllocateDescriptorSets");
    const VkResult r = real(device, info, sets);
    if (info->descriptorPool != g_uiPool) return r;
    if (r == VK_SUCCESS) g_peak = std::max(g_peak, g_used += (int)info->descriptorSetCount);
    else ++g_refused;
    return r;
}

extern "C" VKAPI_ATTR VkResult VKAPI_CALL vkFreeDescriptorSets(VkDevice device, VkDescriptorPool pool, uint32_t n,
                                                               const VkDescriptorSet* sets) {
    static const auto real = driver<PFN_vkFreeDescriptorSets>("vkFreeDescriptorSets");
    if (pool == g_uiPool) g_used -= (int)n;
    return real(device, pool, n, sets);
}

namespace {

const char* const kErrFile = "ui_pictures_full_stderr.txt";
const char* const kWindow = "Pictures###pictures_selftest";
int g_rows = 0, g_failed = 0, g_made = 0;
int g_plain = 0;   // draws with a texture in the window when it shows no picture

void row(bool ok, const char* fmt, ...) {
    ++g_rows;
    if (!ok) ++g_failed;
    printf("UIFULL %s ", ok ? "ok  " : "FAIL");
    va_list ap;
    va_start(ap, fmt);
    vprintf(fmt, ap);
    va_end(ap);
    printf("\n");
    fflush(stdout);
}

int errLines(const char* what) {
    fflush(stderr);
    int n = 0;
    char line[1024];
    FILE* f = fopen(kErrFile, "r");
    while (f && fgets(line, sizeof(line), f)) n += strstr(line, what) != nullptr;
    if (f) fclose(f);
    return n;
}

LONG WINAPI died(EXCEPTION_POINTERS* e) {
    const EXCEPTION_RECORD& r = *e->ExceptionRecord;
    HMODULE module = nullptr;
    char path[MAX_PATH] = "?";
    if (GetModuleHandleExA(GET_MODULE_HANDLE_EX_FLAG_FROM_ADDRESS | GET_MODULE_HANDLE_EX_FLAG_UNCHANGED_REFCOUNT,
                           reinterpret_cast<LPCSTR>(r.ExceptionAddress), &module))
        GetModuleFileNameA(module, path, sizeof(path));
    const char* name = strrchr(path, '\\');
    const bool access = r.ExceptionCode == EXCEPTION_ACCESS_VIOLATION && r.NumberParameters >= 2;
    printf("UIFULL DIED: %s %08lX at address 0x%llX, in %s. %d pictures made, %d places used of %u, %d refusals\n",
           access ? "access violation" : "error", r.ExceptionCode, access ? (unsigned long long)r.ExceptionInformation[1] : 0ull,
           name ? name + 1 : path, g_made, g_used, g_places, g_refused);
    fflush(stdout);
    TerminateProcess(GetCurrentProcess(), 3);
    return EXCEPTION_EXECUTE_HANDLER;
}

bool startEngine() {
    WNDCLASSW wc{};
    wc.lpfnWndProc = DefWindowProcW;
    wc.hInstance = GetModuleHandleW(nullptr);
    wc.lpszClassName = L"OpenGirlUiPicturesFullSelftest";
    RegisterClassW(&wc);
    RendererConfig config;
    config.windowHandle = CreateWindowExW(0, wc.lpszClassName, L"ui pictures full", WS_POPUP, 0, 0, 640, 360, nullptr, nullptr,
                                          wc.hInstance, nullptr);
    config.width = 640;
    config.height = 360;
    if (!config.windowHandle) return false;
    Renderer_Init(config);
    return Renderer_GetDescriptorSetMax() != 0;
}

// A frame in the viewer's order: begin(), then what the map does with its tiles, then show().
void begin() {
    MSG msg;
    while (PeekMessageW(&msg, nullptr, 0, 0, PM_REMOVE)) DispatchMessageW(&msg);
    renderer_prepare_frame();
    renderer_process_texture_queue(32);
}

// Sends a window with these pictures; returns how many of them are in the frame.
int show(const std::vector<uint64_t>& ids) {
    std::vector<UICommand_C> list;
    auto add = [&list](uint32_t type, float a, float b, float c, float d) {
        UICommand_C cmd{};
        cmd.type = type;
        cmd.f[0] = a; cmd.f[1] = b; cmd.f[2] = c; cmd.f[3] = d;
        list.push_back(cmd);
        return list.back().text;
    };
    add(UI_SET_WINDOW_POS, 10, 10, 1, 0);
    add(UI_SET_WINDOW_SIZE, 600, 330, 1, 0);
    strcpy(add(UI_BEGIN_WINDOW, 0, 0, 0, 0), kWindow);
    strcpy(add(UI_TEXT, 0, 0, 0, 0), "Pictures");
    for (size_t i = 0; i < ids.size(); ++i)
        memcpy(add(UI_DRAW_IMAGE, float(i % 30) * 19.0f, 40.0f + float(i / 30) * 19.0f, 18, 18), &ids[i], sizeof(ids[i]));
    add(UI_END_WINDOW, 0, 0, 0, 0);

    renderer_begin_frame();
    renderer_clear_draws();
    UIEvent_C events[8];
    renderer_submit_ui(list.data(), (uint32_t)list.size(), events, 8);
    std::set<ImTextureID> pictures;   // ImGui's own textures (letters, panel backgrounds) carry _TexData
    if (const ImGuiWindow* w = ImGui::FindWindowByName(kWindow))
        for (const ImDrawCmd& c : w->DrawList->CmdBuffer)
            if (c.ElemCount && !c.TexRef._TexData) pictures.insert(c.TexRef._TexID);
    renderer_end_frame();
    return (int)pictures.size() - g_plain;
}

struct Picture { TextureHandle_C tex; uint64_t id; };

// What the map does with a tile it has loaded.
Picture load() {
    static std::vector<uint32_t> pixels(32 * 32);
    std::fill(pixels.begin(), pixels.end(), 0xFF000000u | (uint32_t)(g_made * 40503));
    ++g_made;
    const TextureHandle_C tex = renderer_create_texture_ex(32, 32, pixels.data(), 4, 0);
    return { tex, renderer_texture_to_imgui_id(tex) };
}

void fullRun() {
    const int letters = g_used, room = (int)g_places - letters;
    std::vector<Picture> all;
    std::vector<uint64_t> ids;
    begin();
    for (int i = 0; i < 40; ++i) all.push_back(load());
    for (const Picture& p : all) ids.push_back(p.id);
    int least = show(ids), most = least;
    for (int i = 0; i < 30; ++i) {
        begin();
        const int n = show(ids);
        least = std::min(least, n);
        most = std::max(most, n);
    }
    row(least == room && most == room, "40 pictures, room for %d: %d to %d drawn in 31 frames", room, least, most);
    row(g_used == (int)g_places && g_refused > 0, "the driver gave out %d of %u places and refused %d times", g_used, g_places, g_refused);
    row(errLines("[UITEX] the UI's descriptor pool is full") == 1, "log lines about it: %d", errLines("[UITEX] the UI's descriptor pool is full"));

    begin();
    for (int i = 0; i < 10; ++i) renderer_destroy_texture(all[i].tex);
    const int now = show(ids);   // the viewer sends its last list again for up to 4 frames
    int later = now, frames = 1;
    for (; later != room && frames < 60; ++frames) {
        begin();
        later = show(ids);
    }
    row(now == room - 10 && later == room, "10 of them destroyed, the old list sent again: %d drawn at once, %d in frame %d", now, later, frames);

    begin();
    for (size_t i = 10; i < all.size(); ++i) renderer_destroy_texture(all[i].tex);
    show(ids);
    for (int i = 0; i < 30; ++i) { begin(); show({}); }
    row(g_used == letters, "all destroyed: %d places used, %d before the first picture", g_used, letters);
}

// The map at 1080p shows 15 x 17 tiles. The user moves right: a column of 17 every 10 frames is what the viewer loads at most
// (8 tiles every 5th frame). More than 300 loaded tiles out of view = the 200 farthest go.
void scrollRun() {
    const int wide = 15, high = 17, steps = 200, letters = g_used;
    struct Tile { int column; Picture p; };
    std::vector<Tile> loaded;   // by column
    auto loadColumn = [&](int c) { for (int i = 0; i < high; ++i) loaded.push_back({ c, load() }); };
    int gaps = 0, cleanUps = 0, came = 0, full = 0;
    int highFrom = 1 << 30, highTo = 0, lowFrom = 1 << 30, lowTo = 0;
    for (int left = 0; left <= steps; ++left) {
        begin();
        if (left == 0) for (int c = 0; c < wide; ++c) loadColumn(c);
        else loadColumn(left + wide - 1);
        const auto seen = std::find_if(loaded.begin(), loaded.end(), [&](const Tile& t) { return t.column >= left; });
        const bool cleanUp = seen - loaded.begin() > 300;
        if (cleanUp) {
            for (int i = 0; i < 200; ++i) renderer_destroy_texture(loaded[i].p.tex);
            loaded.erase(loaded.begin(), loaded.begin() + 200);
        }
        std::vector<uint64_t> view;
        for (const Tile& t : loaded) if (t.column >= left) view.push_back(t.p.id);
        for (int f = 0; f < 10; ++f) {
            if (f) begin();
            gaps += show(view) != wide * high;
            if (cleanUp && f == 0) {
                full = g_used;
                highFrom = std::min(highFrom, full);
                highTo = std::max(highTo, full);
            }
        }
        if (cleanUp) ++cleanUps;
        else if (full) {   // the step after a clean-up
            came += g_used < full - 150;
            lowFrom = std::min(lowFrom, g_used);
            lowTo = std::max(lowTo, g_used);
            full = 0;
        }
        if (left % 25 == 0) { printf("UIFULL      after %4d pictures: %d places used\n", g_made, g_used); fflush(stdout); }
    }
    row(g_made > 6 * (int)g_places && g_refused == 0, "%d pictures went by, the pool holds %u, %d refusals; at most %d places used at a time",
        g_made, g_places, g_refused, g_peak);
    row(gaps == 0, "frames in which a tile in view was missing: %d of %d", gaps, (steps + 1) * 10);
    row(cleanUps > 10 && came == cleanUps, "clean-ups: %d, and after %d of them the places came back: from %d..%d down to %d..%d",
        cleanUps, came, highFrom, highTo, lowFrom, lowTo);
    begin();   // Reload: all go
    for (const Tile& t : loaded) renderer_destroy_texture(t.p.tex);
    show({});
    for (int i = 0; i < 60; ++i) { begin(); show({}); }
    row(g_used == letters, "Reload: %d places used, %d before the first tile", g_used, letters);
}

}  // namespace

int main(int argc, char** argv) {
    const bool scroll = argc > 1 && !strcmp(argv[1], "scroll");
    if (scroll) g_places = 600;
    if (!freopen(kErrFile, "w", stderr)) {
        printf("UIFULL-SELFTEST REFUSED: cannot write %s\n", kErrFile);
        return 2;
    }
    setvbuf(stderr, nullptr, _IONBF, 0);
    if (!startEngine()) {
        printf("UIFULL-SELFTEST REFUSED: no engine (Vulkan device, shaders folder?)\n");
        return 2;
    }
    SetUnhandledExceptionFilter(died);
    for (int i = 0; i < 9; ++i) { begin(); show({}); }
    begin();
    g_plain = show({});
    row(g_used > 0 && g_used < 5, "the UI's pool: %u places in the viewer, %u here, the letters have %d", g_viewerPlaces, g_places, g_used);
    if (scroll) scrollRun();
    else fullRun();
    Renderer_CallerMutationBarrier("selftest");
    row(vkDeviceWaitIdle(g_device) == VK_SUCCESS, "the card still answers");
    const bool tested = scroll || g_refused > 0;
    if (tested) printf("UIFULL-SELFTEST %s %s (%d rows, %d failed)\n", scroll ? "scroll" : "full", g_failed ? "FAIL" : "PASS", g_rows, g_failed);
    else printf("UIFULL-SELFTEST REFUSED: this driver gives out more places than the pool has, run it on AMD\n");
    fflush(stdout);
    TerminateProcess(GetCurrentProcess(), !tested ? 2 : g_failed ? 1 : 0);   // no exit through loaded drivers
    return 1;
}
