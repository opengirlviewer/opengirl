// ui_upload_widgets_selftest.cpp -- engine/ui_upload_widgets.*: the slider in metres, the drag area and the pictures the viewer
// draws itself, driven through real ImGui frames by a mouse that sends events. CPU only: no Vulkan, no window.
//
// A stand-in for the GPU follows ImGui_ImplVulkan_UpdateTexture (vendor/imgui/imgui_impl_vulkan.cpp:937) and the engine's frame
// (OverlaySystem::finishAndClone, VulkanEngine::prepareFrame): it keeps the pixels of every texture, notes for each frame which
// textures its commands name, and lets kEngineFramesInFlight frames run at once. So it notices a texture that is destroyed while
// a frame may still use it, one that is never destroyed, and pixels that never arrive. Freed memory is filled with 0xDD.
//
//   ui-upload-widgets-selftest.exe         last line "UI_UPLOAD_WIDGETS_SELFTEST PASS checks=N switch=own", exit code 0
//   ui-upload-widgets-selftest.exe --neg   with a planted mistake, the drag area as one would write it first (it counts while
//                                          the item is active): must end with FAIL and exit code 1
//
// The commands go through ownSwitch below, which has the same lines as renderer_submit_ui. Compiled with
// UI_UPLOAD_REAL_SWITCH and linked with renderer_c_api.cpp they go through renderer_submit_ui itself (switch=real), and two
// things more are looked at: the older sliders read what they read before, and what is drawn after our commands does not move.
#include "../renderer_c_api.h"
#include "../renderer_types.h"
#include "../ui_pick_theme.h"
#include "../ui_upload_widgets.h"
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <functional>
#include <map>
#include <random>
#include <set>
#include <string>
#include <vector>

static int g_checks = 0, g_failed = 0;
static void check(bool ok, const char* what) {
    ++g_checks;
    if (ok) return;
    if (++g_failed <= 20) std::printf("FAIL %s\n", what);
}

// ---- Memory: counted, and spoilt when it is given back ---------------------------------------------------------------------
static long g_blocks = 0;
static void* takeMemory(size_t size, void*) {
    char* p = (char*)std::malloc(size + 16);
    std::memcpy(p, &size, sizeof(size));
    ++g_blocks;
    return p + 16;
}
static void giveMemory(void* at, void*) {
    if (!at) return;
    char* p = (char*)at - 16;
    size_t size;
    std::memcpy(&size, p, sizeof(size));
    std::memset(p, 0xDD, size + 16);
    --g_blocks;
    std::free(p);
}

// ---- The stand-in for the GPU and its backend --------------------------------------------------------------------------------
struct Gpu {
    struct Texture {
        int w, h, slot;                 // slot: -1 = not one of our pictures
        std::vector<uint32_t> pixels;
    };
    std::map<ImTextureID, Texture> live;
    std::map<long, std::set<ImTextureID>> running;   // frames that may still be drawn -> the textures they use
    long frame = 0;
    ImTextureID nextId = 1;
    int images = 8;                     // what the backend compares UnusedFrames with
    int creates = 0, updates = 0, destroys = 0;      // of our pictures
    int early = 0;                      // destroyed while a frame that uses it may still run
    int missing = 0;                    // a command names a texture that is not there
    int strange = 0;                    // a state the backend would assert on, or memory that was given back

    void beginFrame() {                 // prepareFrame: the fence of this slot has been waited for
        ++frame;
        while (!running.empty() && running.begin()->first <= frame - kEngineFramesInFlight) running.erase(running.begin());
    }
    void update(ImTextureData* t) {
        const int slot = UiUpload::isPicture(t) ? UiUpload::pictureSlot(t) : -1;
        const bool ours = slot >= 0;
        if (t->Status == ImTextureStatus_WantCreate) {
            if (t->TexID != ImTextureID_Invalid || t->BackendUserData || t->Format != ImTextureFormat_RGBA32 || !t->Pixels) { ++strange; return; }
            const uint32_t* px = (const uint32_t*)t->Pixels;
            live[nextId] = Texture{t->Width, t->Height, slot, std::vector<uint32_t>(px, px + (size_t)t->Width * t->Height)};
            t->SetTexID(nextId++);
            t->BackendUserData = this;
            t->SetStatus(ImTextureStatus_OK);
            creates += ours;
        } else if (t->Status == ImTextureStatus_WantUpdates) {
            auto it = live.find(t->TexID);
            const ImTextureRect r = t->UpdateRect;
            if (it == live.end() || !t->Pixels || r.x + r.w > it->second.w || r.y + r.h > it->second.h) { ++strange; t->SetStatus(ImTextureStatus_OK); return; }
            for (int y = r.y; y < r.y + r.h; ++y)
                std::memcpy(&it->second.pixels[(size_t)y * it->second.w + r.x], t->GetPixelsAt(r.x, y), (size_t)r.w * 4);
            t->SetStatus(ImTextureStatus_OK);
            updates += ours;
        } else if (t->Status == ImTextureStatus_WantDestroy) {
            if (t->UnusedFrames >= images) destroy(t);
        } else {
            ++strange;
        }
    }
    void destroy(ImTextureData* t) {
        if (UiUpload::isPicture(t)) {
            ++destroys;
            for (const auto& f : running) early += (int)f.second.count(t->TexID);
        }
        live.erase(t->TexID);
        t->SetTexID(ImTextureID_Invalid);
        t->BackendUserData = nullptr;
        t->SetStatus(ImTextureStatus_Destroyed);
    }
    void finishAndClone(const ImDrawData* data) {
        for (ImTextureData* t : *data->Textures)
            if (t->Status != ImTextureStatus_OK) update(t);
        std::set<ImTextureID>& uses = running[frame];
        for (const ImDrawList* list : data->CmdLists)
            for (const ImDrawCmd& c : list->CmdBuffer) {
                if (c.UserCallback) continue;
                const ImTextureID id = c.TexRef._TexData ? c.TexRef._TexData->TexID : c.TexRef._TexID;
                if (live.count(id)) uses.insert(id); else ++missing;
            }
    }
    void loseAll() {                    // ImGui_ImplVulkan_DestroyDeviceObjects: the shutdown, or the card was lost
        running.clear();
        for (ImTextureData* t : ImGui::GetPlatformIO().Textures)
            if (t->RefCount == 1 && t->BackendUserData) destroy(t);
    }
    int pictures() const { int n = 0; for (const auto& t : live) n += t.second.slot >= 0; return n; }
};
static Gpu g_gpu;

// ---- Commands and frames -----------------------------------------------------------------------------------------------------
typedef std::vector<UICommand_C> Commands;
typedef std::vector<UIEvent_C> Events;
static bool g_neg = false;
static const char* kWindow = "Upload";

static UICommand_C command(uint32_t type, uint32_t id = 0, float a = 0, float b = 0, float c = 0, float d = 0, const char* text = "") {
    UICommand_C x{};
    x.type = type; x.id = id;
    x.f[0] = a; x.f[1] = b; x.f[2] = c; x.f[3] = d;
    std::snprintf(x.text, sizeof(x.text), "%s", text);
    return x;
}
// Our window, 420 x 360 at 100, 100 (forced every frame), with these commands in it.
static Commands inWindow(const Commands& inside) {
    Commands all{command(UI_SET_WINDOW_POS, 0, 100, 100, 1), command(UI_SET_WINDOW_SIZE, 0, 420, 360, 1),
                 command(UI_BEGIN_WINDOW, 0, 0, 0, 0, 0, kWindow)};
    all.insert(all.end(), inside.begin(), inside.end());
    all.push_back(command(UI_END_WINDOW));
    return all;
}

#ifdef UI_UPLOAD_REAL_SWITCH
static const char* kSwitch = "real";
// What renderer_submit_ui calls outside ImGui for the commands below; nothing else of renderer_c_api.cpp is reached.
void Renderer_SetHasExternalUI(bool) {}
extern "C" ImFont* OverlaySystem_GetFontBody(void) { return nullptr; }
extern "C" ImFont* OverlaySystem_GetFontSemibold(void) { return nullptr; }
#else
static const char* kSwitch = "own";
#endif

// The planted mistake of --neg.
static uint32_t firstTry(const UICommand_C& c, UIEvent_C* events, uint32_t n, uint32_t maxEvents) {
    char label[32];
    std::snprintf(label, sizeof(label), "##first_%u", (unsigned)c.id);
    ImGui::InvisibleButton(label, ImVec2(c.f[0], c.f[1]), ImGuiButtonFlags_MouseButtonLeft | ImGuiButtonFlags_MouseButtonRight);
    const ImVec2 d = ImGui::GetIO().MouseDelta;
    if (ImGui::IsItemActive() && (d.x != 0 || d.y != 0) && n < maxEvents) {
        events[n] = {};
        events[n].type = EVT_DRAG_AREA; events[n].id = c.id;
        events[n].f[0] = d.x; events[n].f[1] = d.y; events[n].f[3] = (float)GImGui->ActiveIdMouseButton;
        ++n;
    }
    return n;
}

static uint32_t ownSwitch(const UICommand_C* cmds, uint32_t count, UIEvent_C* events, uint32_t maxEvents) {
    uint32_t n = 0;
    for (uint32_t i = 0; i < count; ++i) {
        const UICommand_C& c = cmds[i];
        switch (c.type) {
        case UI_SET_WINDOW_POS:  ImGui::SetNextWindowPos(ImVec2(c.f[0], c.f[1])); break;
        case UI_SET_WINDOW_SIZE: ImGui::SetNextWindowSize(ImVec2(c.f[0], c.f[1])); break;
        case UI_BEGIN_WINDOW:    ImGui::Begin(c.text); break;
        case UI_END_WINDOW:      ImGui::End(); break;
        case UI_BEGIN_CHILD:     ImGui::BeginChild(c.text, ImVec2(c.f[0], c.f[1]), c.f[2] > 0.5f); break;
        case UI_END_CHILD:       ImGui::EndChild(); break;
        case UI_SPACER:          ImGui::Dummy(ImVec2(0.0f, c.f[1])); break;
        case UI_SLIDER_FLOAT:    n = UiUpload::metresSlider(c, events, n, maxEvents); break;
        case UI_DRAG_AREA:       n = g_neg ? firstTry(c, events, n, maxEvents) : UiUpload::dragArea(c, events, n, maxEvents); break;
        case UI_PICTURE:         UiUpload::picture(c); break;
        case UI_PICTURE_BUTTON:  n = UiUpload::pictureButton(c, events, n, maxEvents); break;
        default:                 check(false, "a command that the test's own switch does not know");
        }
    }
    return n;
}

// One frame, in the engine's order. 'afterwards' runs between the last command and the end of the frame.
static std::string g_text;              // what stood in the frame, as ImGui's text log has it (only if asked for)
static bool g_wantText = false;
static Events frame(const Commands& cmds, uint32_t maxEvents = 32, const std::function<void()>& afterwards = nullptr) {
    g_gpu.beginFrame();
    ImGui::NewFrame();
    if (g_wantText) ImGui::LogToBuffer();
    Events events(maxEvents + 1);
    std::memset(&events[maxEvents], 0x5A, sizeof(UIEvent_C));
    const UIEvent_C guard = events[maxEvents];
#ifdef UI_UPLOAD_REAL_SWITCH
    const uint32_t n = g_neg ? ownSwitch(cmds.data(), (uint32_t)cmds.size(), events.data(), maxEvents)
                             : renderer_submit_ui(cmds.data(), (uint32_t)cmds.size(), events.data(), maxEvents);
#else
    const uint32_t n = ownSwitch(cmds.data(), (uint32_t)cmds.size(), events.data(), maxEvents);
#endif
    check(n <= maxEvents && std::memcmp(&events[maxEvents], &guard, sizeof(guard)) == 0, "never more events than there is room for");
    if (g_wantText) { g_text = GImGui->LogBuffer.c_str(); ImGui::LogFinish(); }
    if (afterwards) afterwards();
    ImGui::Render();
    g_gpu.finishAndClone(ImGui::GetDrawData());
    events.resize(n <= maxEvents ? n : 0);
    return events;
}
static void idle(const Commands& cmds, int frames) { for (int i = 0; i < frames; ++i) frame(cmds); }

static void start() {
    ImGui::CreateContext();
    ImGuiIO& io = ImGui::GetIO();
    io.IniFilename = io.LogFilename = nullptr;
    io.DisplaySize = ImVec2(1280, 720);
    io.DeltaTime = 1.0f / 60.0f;
    io.BackendFlags |= ImGuiBackendFlags_RendererHasTextures;
    io.ConfigFlags |= ImGuiConfigFlags_NavEnableKeyboard;   // as overlay_system.cpp
    io.Fonts->AddFontDefault();
    UiPick::Apply(2);
}
static void stop() {                    // OverlaySystem::cleanup
    g_gpu.loseAll();
    UiPick::ForgetMaterials();
    ImGui::DestroyContext();
}

static void mouse(ImVec2 p) { ImGui::GetIO().AddMousePosEvent(p.x, p.y); }
static void press(int button) { ImGui::GetIO().AddMouseButtonEvent(button, true); }
static void release(int button) { ImGui::GetIO().AddMouseButtonEvent(button, false); }
static void wheel(float steps) { ImGui::GetIO().AddMouseWheelEvent(0.0f, steps); }

static ImGuiWindow* window(const char* name = kWindow) { return ImGui::FindWindowByName(name); }
static ImVec2 firstItem(const char* name = kWindow) { return window(name)->DC.CursorStartPos; }   // the top left corner of the first item
static ImVec2 plus(ImVec2 a, float x, float y) { return ImVec2(a.x + x, a.y + y); }
static bool same(ImVec2 a, ImVec2 b) { return a.x == b.x && a.y == b.y; }
static int count(const Events& events, uint32_t type, uint32_t id) {
    int n = 0;
    for (const auto& e : events) n += e.type == type && e.id == id;
    return n;
}
// Everything the drag area 'id' said in these events, added up.
struct Drag { int events = 0; float x = 0, y = 0, wheel = 0; bool otherButton = false; };
static void add(Drag& d, const Events& events, uint32_t id, int button) {
    for (const auto& e : events)
        if (e.type == EVT_DRAG_AREA && e.id == id) {
            ++d.events;
            d.x += e.f[0]; d.y += e.f[1]; d.wheel += e.f[2];
            d.otherButton |= e.f[3] != (float)button;
        }
}

// ---- What a window has drawn ---------------------------------------------------------------------------------------------------
struct Shown { ImTextureID id; int slot; ImRect box; ImRect uv; ImVec4 clip; };
static std::vector<Shown> shown(const char* name = kWindow) {   // our pictures, in the order they were drawn
    std::vector<Shown> all;
    const ImDrawList* dl = window(name)->DrawList;
    for (const ImDrawCmd& c : dl->CmdBuffer) {
        const ImTextureData* t = c.TexRef._TexData;
        if (!t || !UiUpload::isPicture(t)) continue;
        for (unsigned i = 0; i + 6 <= c.ElemCount; i += 6) {
            Shown s{t->TexID, UiUpload::pictureSlot(t), ImRect(FLT_MAX, FLT_MAX, -FLT_MAX, -FLT_MAX), ImRect(FLT_MAX, FLT_MAX, -FLT_MAX, -FLT_MAX), c.ClipRect};
            for (unsigned k = 0; k < 6; ++k) {
                const ImDrawVert& v = dl->VtxBuffer[(int)(c.VtxOffset + dl->IdxBuffer[(int)(c.IdxOffset + i + k)])];
                s.box.Add(v.pos);
                s.uv.Add(v.uv);
            }
            all.push_back(s);
        }
    }
    return all;
}
static Shown first(const std::vector<Shown>& all) { return all.empty() ? Shown{ImTextureID_Invalid, -1, ImRect(), ImRect(), ImVec4()} : all[0]; }
struct Coloured { int points = 0; ImRect box = ImRect(FLT_MAX, FLT_MAX, -FLT_MAX, -FLT_MAX); };
static Coloured coloured(ImU32 colour, const char* name = kWindow) {   // every point of the window drawn in exactly this colour
    Coloured c;
    for (const ImDrawVert& v : window(name)->DrawList->VtxBuffer)
        if (v.col == colour) { ++c.points; c.box.Add(v.pos); }
    return c;
}
static bool sameBox(const ImRect& a, ImVec2 lo, float w, float h) { return same(a.Min, lo) && same(a.Max, plus(lo, w, h)); }

static std::vector<uint32_t> pixels(int w, int h, uint32_t seed) {
    std::vector<uint32_t> px((size_t)w * h);
    for (size_t i = 0; i < px.size(); ++i) px[i] = (uint32_t)(i * 2654435761u) ^ (seed * 40503u + 0xFF000000u);
    return px;
}
static bool set(uint32_t slot, int w, int h, const std::vector<uint32_t>& px) { return UiUpload::pictureSet(slot, (uint32_t)w, (uint32_t)h, px.data()); }

// ---- 1. The slider in metres ----------------------------------------------------------------------------------------------------
static void slider() {
    const Commands one = inWindow({command(UI_SLIDER_FLOAT, 11, 12, 3, 96, 3, "##distance")});
    idle(one, 2);
    auto numbers = [] { return g_text.find_first_of("0123456789") != std::string::npos; };
    g_wantText = true;
    frame(inWindow({command(UI_SLIDER_FLOAT, 12, 12, 3, 96, 3, "away##other")}));
    check(g_text.find("away") != std::string::npos, "this test sees the words that are drawn");
    frame(one);
    check(!numbers(), "the slider shows no number: its knob would lie on it");
    check(g_text.find("distance") == std::string::npos, "a label with ## shows no text");
    g_wantText = false;
    idle(one, 2);
    // A click in the middle: 3 * sqrt(96 / 3) = 17 m on a logarithmic scale, 49.5 on an even one.
    const float width = window()->DC.ItemWidth, height = ImGui::GetFrameHeight();
    mouse(plus(firstItem(), width * 0.5f, height * 0.5f));
    idle(one, 2);
    press(0);
    const Events e = frame(one);
    check(e.size() == 1 && e[0].type == EVT_SLIDER_CHANGED && e[0].id == 11, "a click moves the slider and says so once");
    check(!e.empty() && e[0].f[0] >= 16 && e[0].f[0] <= 18, "the middle of the slider is 17 m: logarithmic");
    check(frame(one, 0).empty(), "no room for events: none, and nothing written");
    release(0);
    idle(one, 40);

    // A cup can be looked at from 12 cm to 3.8 m: the middle is 0.12 * sqrt(3.8 / 0.12) = 68 cm. A ring from 15 mm to 50 cm: 87 mm.
    for (const auto& thing : {ImVec4(0.12f, 0.24f, 3.8f, 0.675f), ImVec4(0.015f, 0.03f, 0.5f, 0.0866f)}) {
        const Commands small = inWindow({command(UI_SLIDER_FLOAT, 11, thing.y, thing.x, thing.z, 3, "##distance")});
        mouse(plus(firstItem(), width * 0.5f, height * 0.5f));
        idle(small, 2);
        press(0);
        const Events s = frame(small);
        check(s.size() == 1 && s[0].f[0] > 0.95f * thing.w && s[0].f[0] < 1.05f * thing.w, "the middle of the slider is right for a small thing");
        release(0);
        idle(small, 40);
    }

    // Pulled from the left end, a pixel in each frame, and what the event says comes back as the value of the next frame, as in the
    // viewer. Every pixel must make the value larger by the same small part of itself, for something small as well: a jump of the
    // first pixel is what somebody notices at once.
    for (const auto& range : {ImVec2(3, 96), ImVec2(0.12f, 3.8f), ImVec2(0.015f, 0.5f)}) {
        float value = range.x;
        int said = 0, withNumber = 0;
        float least = 2, most = 0;      // by how much one pixel multiplies the value
        auto turn = [&] {
            for (const auto& event : frame(inWindow({command(UI_SLIDER_FLOAT, 11, value, range.x, range.y, 3, "##distance")})))
                if (event.type == EVT_SLIDER_CHANGED && event.id == 11) { value = event.f[0]; ++said; }
        };
        mouse(plus(firstItem(), 12, height * 0.5f));
        turn(); turn();
        press(0);
        turn();
        check(said == 0 && value == range.x, "taking hold of it moves nothing");
        g_wantText = true;
        for (int pixel = 1; pixel <= 60; ++pixel) {
            const float before = value;
            mouse(plus(firstItem(), 12.0f + pixel, height * 0.5f));
            turn();
            least = ImMin(least, value / before);
            most = ImMax(most, value / before);
            withNumber += numbers();
        }
        g_wantText = false;
        release(0);
        idle(one, 40);
        check(said == 60 && least > 1.005f && most - least < 0.0001f, "the slider moves without steps, and the event has the exact value");
        check(value > 1.7f * range.x && value < 3 * range.x, "sixty pixels from the left end it is about twice as far away");
        check(withNumber == 0, "no number all the way");
    }
#ifdef UI_UPLOAD_REAL_SWITCH
    if (!g_neg) {   // The older readouts of the same command are what they were.
        const char* said[3] = {"12.000", "12.0 dB", "12"};
        for (int mode = 0; mode < 3; ++mode) {
            g_wantText = true;
            frame(inWindow({command(UI_SLIDER_FLOAT, 11, 12, 3, 96, (float)mode, "##distance")}));
            g_wantText = false;
            check(g_text.find(said[mode]) != std::string::npos && g_text.find(" m") == std::string::npos, "the older sliders read as before");
            check(mode != 2 || g_text.find("12.") == std::string::npos, "f3 = 2 is still a whole number");
        }
    }
#endif
}

// ---- 2. The drag area ------------------------------------------------------------------------------------------------------------
static void dragging() {
    const uint32_t kId = 21, kOther = 22;
    const Commands two = inWindow({command(UI_DRAG_AREA, kId, 200, 120), command(UI_DRAG_AREA, kOther, 200, 60), command(UI_SPACER, 0, 0, 1000)});
    idle(two, 2);
    const ImVec2 at = firstItem();
    std::mt19937 rng(20261222);
    auto pick = [&](int lo, int hi) { return lo + (int)(rng() % (unsigned)(hi - lo + 1)); };

    // From the press to the release, with whatever happens in one frame: several moves, none, a move together with the press or
    // the release, far outside the window. The events add up to the way exactly.
    int lost = 0, wrongButton = 0, before = 0, still = 0, after = 0, other = 0;
    for (int trial = 0; trial < 400; ++trial) {
        const int button = trial & 1;
        ImVec2 now = plus(at, (float)pick(5, 190), (float)pick(5, 110));
        mouse(now);
        Drag none;
        add(none, frame(two), kId, button);
        const ImVec2 from = plus(at, (float)pick(5, 190), (float)pick(5, 110));
        mouse(now = from);              // this way was made before the press
        press(button);
        Events e = frame(two);
        add(none, e, kId, button);
        before += none.events;
        Drag d;
        for (int k = pick(0, 6); k > 0; --k) {
            const int moves = pick(0, 2);
            const ImVec2 last = now;
            for (int m = 0; m < moves; ++m) mouse(now = ImVec2((float)pick(-300, 1500), (float)pick(-300, 1000)));
            e = frame(two);
            still += same(last, now) && !e.empty();
            add(d, e, kId, button);
            other += count(e, EVT_DRAG_AREA, kOther);
        }
        if (pick(0, 1)) mouse(now = plus(now, (float)pick(-40, 40), (float)pick(-40, 40)));   // and up in the same frame
        release(button);
        add(d, frame(two), kId, button);
        lost += d.x != now.x - from.x || d.y != now.y - from.y || d.wheel != 0;
        wrongButton += d.otherButton;
        mouse(plus(now, 3, 3));
        Drag rest;
        add(rest, frame(two), kId, button);
        after += rest.events;
    }
    check(before == 0, "no way is counted before the button is down");
    check(lost == 0, "the events of a drag add up to the way from the press to the release");
    check(wrongButton == 0, "they name the button that holds the area");
    check(still == 0, "no event in a frame in which nothing moved");
    check(after == 0, "nothing after the button is up");
    check(other == 0, "the other area in the window says nothing");
    if (g_neg) return;

    idle(two, 60);                      // the time in which two clicks make one double click is over
    mouse(plus(at, 50, 120 + 20));      // the second area
    idle(two, 2);
    press(0);
    frame(two);
    mouse(plus(at, 60, 120 + 25));
    Events e = frame(two);
    release(0);
    frame(two);
    check(count(e, EVT_DRAG_AREA, kOther) == 1 && e.size() == 1 && e[0].f[0] == 10 && e[0].f[1] == 5, "several areas in one window");

    // A double click puts the view back; a click or a double click with the right button does not.
    idle(two, 60);
    mouse(plus(at, 100, 60));
    idle(two, 2);
    int twice[2] = {0, 0}, drags = 0;
    for (int button = 0; button < 2; ++button) {
        for (int click = 0; click < 2; ++click) {
            press(button);
            e = frame(two);
            twice[button] += count(e, EVT_BUTTON_DOUBLE_CLICKED, kId);
            drags += count(e, EVT_DRAG_AREA, kId);
            check(click == 1 || twice[button] == 0, "one click is no double click");
            release(button);
            e = frame(two);
            drags += count(e, EVT_DRAG_AREA, kId);
        }
        idle(two, 60);
    }
    check(twice[0] == 1 && twice[1] == 0, "a double click of the left button is reported once");
    check(drags == 0, "a click without a move is no drag");
}

static void wheels() {
    const uint32_t kId = 31;
    const Commands plain = inWindow({command(UI_DRAG_AREA, kId, 200, 200), command(UI_SPACER, 0, 0, 1000)});
    idle(plain, 2);
    ImVec2 at = firstItem();
    mouse(plus(at, 50, 60));
    idle(plain, 3);
    Drag d;
    for (int i = 0; i < 5; ++i) { wheel(-1); add(d, frame(plain), kId, 0); add(d, frame(plain), kId, 0); }
    check(d.events == 5 && d.wheel == -5 && d.x == 0 && d.y == 0, "every step of the wheel over the area is reported");
    check(window()->Scroll.y == 0, "the window does not scroll with it");
    mouse(plus(at, 50, 260));           // below the area
    idle(plain, 3);
    wheel(-1);
    d = Drag();
    add(d, frame(plain), kId, 0);
    add(d, frame(plain), kId, 0);
    check(d.events == 0 && window()->Scroll.y > 0, "beside the area the wheel scrolls the window as always");
    mouse(ImVec2(5, 5));
    idle(plain, 60);
    ImGui::SetScrollY(window(), 0);
    idle(plain, 2);

    const Commands nested = inWindow({command(UI_BEGIN_CHILD, 0, 300, 200, 1, 0, "##box"), command(UI_DRAG_AREA, kId, 200, 150), command(UI_END_CHILD), command(UI_SPACER, 0, 0, 1000)});
    idle(nested, 3);
    mouse(plus(firstItem(), 50, 60));
    idle(nested, 3);
    d = Drag();
    wheel(-2);
    add(d, frame(nested), kId, 0);
    add(d, frame(nested), kId, 0);
    check(d.events == 1 && d.wheel == -2 && window()->Scroll.y == 0, "in a box inside the window neither of them scrolls");
    mouse(ImVec2(5, 5));
    idle(nested, 60);

    // The area appears under a mouse that does not move, in the very frame of a step: NewFrame has given that step to the window.
    const Commands without = inWindow({command(UI_SPACER, 0, 0, 200), command(UI_SPACER, 0, 0, 1000)});
    idle(without, 2);
    mouse(plus(firstItem(), 50, 20));
    idle(without, 3);
    wheel(-1);
    d = Drag();
    add(d, frame(plain), kId, 0);
    check(window()->Scroll.y > 0 && d.events == 0, "one step of the wheel never does both");
    mouse(ImVec2(5, 5));
    idle(plain, 60);
    ImGui::SetScrollY(window(), 0);
    idle(plain, 2);

    // Rolled up: there is no area, whatever the mouse does where its title bar is.
    ImGui::SetWindowCollapsed(kWindow, true);
    idle(plain, 2);
    mouse(plus(window()->Pos, 60, 8));
    idle(plain, 2);
    wheel(-1);
    check(frame(plain).empty(), "a rolled-up window says nothing");
    ImGui::SetWindowCollapsed(kWindow, false);
    mouse(ImVec2(5, 5));
    idle(plain, 3);
    mouse(plus(at, 50, 60));
    idle(plain, 2);
    wheel(1);
    check(frame(plain, 0).empty(), "no room for events: nothing is written");
    mouse(ImVec2(5, 5));
    idle(plain, 2);
}

// A page that is being scrolled brings a drag area under the mouse: the page goes on, until the wheel has rested. A turn of the
// wheel that began over the area is the area's, until the mouse leaves it.
static void scrollUnderWay() {
    const uint32_t kId = 61;
    // The second area, 900 wide, makes the page wider than its window: a wheel that tilts can move it sideways.
    const Commands page = inWindow({command(UI_SPACER, 0, 0, 300), command(UI_DRAG_AREA, kId, 200, 900), command(UI_DRAG_AREA, kId + 1, 900, 10), command(UI_SPACER, 0, 0, 1500)});
    idle(page, 3);
    const ImVec2 at = firstItem(), here = plus(at, 60, 200);
    const float spacing = ImGui::GetStyle().ItemSpacing.y;
    mouse(here);
    idle(page, 3);
    Drag d;
    int stood = 0, over = 0;
    auto step = [&](float steps, int restAfter) {   // one step of the wheel, then so many frames of rest; gives how far the page went
        const float before = window()->Scroll.y;
        wheel(steps);
        for (int i = 0; i <= restAfter; ++i) add(d, frame(page), kId, 0);
        return window()->Scroll.y - before;
    };
    for (int i = 0; i < 12; ++i) {                  // twelve steps in a second
        stood += step(-1, 4) <= 0;
        over += here.y >= firstItem().y + 300 + spacing;
    }
    check(over >= 6, "the page has brought the area under the mouse");
    check(stood == 0 && d.events == 0, "a scroll that is under way goes on, and the area gets nothing");
    add(d, frame(page), kId, 0);
    idle(page, 30);
    check(step(-1, 0) > 0 && d.events == 0, "half a second without a step is no rest");

    idle(page, 60);
    const float stands = window()->Scroll.y;
    d = Drag();
    for (int i = 0; i < 5; ++i) step(1, 3);
    check(d.events == 5 && d.wheel == 5 && window()->Scroll.y == stands, "after a rest the area gets the wheel and the page stands still");

    const float sideways = window()->Scroll.x;
    ImGui::GetIO().AddMouseWheelEvent(-1.0f, 0.0f);
    idle(page, 2);
    check(window()->Scroll.x > sideways && GImGui->WheelingWindow == window(), "a tilted wheel moves the page sideways");
    d = Drag();
    for (int i = 0; i < 3; ++i) step(1, 1);
    check(d.events == 3 && d.wheel == 3 && window()->Scroll.y == stands, "a turn that began over the area stays with it all the same");

    mouse(plus(at, 330, 200));                      // beside the area, over the page
    d = Drag();
    add(d, frame(page), kId, 0);
    check(step(-1, 1) > 0 && d.events == 0, "when the mouse has left the area the wheel scrolls the page at once");
    mouse(ImVec2(5, 5));
    idle(page, 60);
    ImGui::SetScrollX(window(), 0);
    ImGui::SetScrollY(window(), 0);
    idle(page, 2);
}

// ---- 3. The pictures ---------------------------------------------------------------------------------------------------------------
// What a slot shows on the screen is what was set last: looked at on the GPU's side.
static bool shows(const Shown& s, uint32_t slot, int w, int h, const std::vector<uint32_t>& px) {
    auto it = g_gpu.live.find(s.id);
    return s.slot == (int)slot && it != g_gpu.live.end() && it->second.w == w && it->second.h == h && it->second.pixels == px;
}

static void pictures() {
    const uint32_t kSlot = 3;
    const ImU32 box = ImGui::ColorConvertFloat4ToU32(UiPick::Surface(UiPick::P().well));
    const Commands show = inWindow({command(UI_PICTURE, 0, (float)kSlot, 300, 200), command(UI_PICTURE, 0, (float)kSlot + 1, 60, 40)});
    idle(show, 3);
    check(shown().empty(), "nothing is set: no picture");
    const Coloured empty = coloured(box);
    check(empty.points == 8 && same(empty.box.Min, firstItem()), "a plain box for each empty slot");
    const ImVec2 room = window()->ContentSize;

    // Refused, and nothing changes: neither for a slot that is empty nor for one with a picture.
    const std::vector<uint32_t> px = pixels(300, 200, 1), big(16, 0);
    for (int round = 0; round < 2; ++round) {
        const int listed = GImGui->UserTextures.Size;
        check(!UiUpload::pictureSet(UiUpload::kPictureSlots, 300, 200, px.data()), "slot 24 is refused");
        check(!UiUpload::pictureSet(0xFFFFFFFFu, 300, 200, px.data()), "slot -1 is refused");
        check(!UiUpload::pictureSet(kSlot, 300, 200, nullptr), "a null pointer is refused");
        check(!UiUpload::pictureSet(kSlot, 0, 200, px.data()) && !UiUpload::pictureSet(kSlot, 300, 0, px.data()), "a side of 0 is refused");
        check(!UiUpload::pictureSet(kSlot, 5000, 5000, big.data()), "5000 x 5000 is refused");   // it would read far past 'big'
        check(!UiUpload::pictureSet(kSlot, 4097, 1, big.data()) && !UiUpload::pictureSet(kSlot, 1, 4097, big.data()), "4097 is refused");
        check(!UiUpload::pictureSet(kSlot, 0x80000001u, 0x80000001u, big.data()), "a size that would wrap round is refused");
        check(GImGui->UserTextures.Size == listed, "a refused picture leaves nothing behind");
        idle(show, 2);
        if (round == 0) {
            check(shown().empty(), "a refused picture is not shown");
            check(set(kSlot, 300, 200, px), "a good picture is taken");
        } else {
            check(shown().size() == 1 && shows(first(shown()), kSlot, 300, 200, px), "a refused picture leaves the old one alone");
        }
    }

    std::vector<Shown> s = shown();
    check(s.size() == 1 && sameBox(s[0].box, firstItem(), 300, 200), "the picture stands at the cursor in the size asked for");
    check(s.size() == 1 && same(s[0].uv.Min, ImVec2(0, 0)) && same(s[0].uv.Max, ImVec2(1, 1)), "all of it, the top row at the top");
    check(coloured(box).points == 4, "the box is gone where there is a picture, and stays where there is none");
    check(same(window()->ContentSize, room), "nothing has moved when the picture came");

    // New pixels, the same size: the same texture, written again once.
    const ImTextureID id = first(s).id;
    ImTextureData* mine = nullptr;
    for (ImTextureData* t : GImGui->UserTextures) if (UiUpload::isPicture(t)) mine = t;
    check(mine && mine->Status == ImTextureStatus_OK, "a picture on the GPU is OK");
    const int creates = g_gpu.creates, updates = g_gpu.updates;
    const std::vector<uint32_t> px2 = pixels(300, 200, 2), px3 = pixels(300, 200, 3);
    check(set(kSlot, 300, 200, px2) && set(kSlot, 300, 200, px3), "new pixels are taken, twice in one frame too");
    check(mine && mine->Status == ImTextureStatus_WantUpdates, "new pixels: the backend is asked to copy them");
    check(shows(first(s), kSlot, 300, 200, px), "until the end of the frame the GPU keeps the old ones");
    frame(show);
    s = shown();
    check(s.size() == 1 && first(s).id == id && shows(first(s), kSlot, 300, 200, px3), "the last pixels arrive in the same texture");
    check(mine && mine->Status == ImTextureStatus_OK, "and it is OK again");
    check(g_gpu.creates == creates && g_gpu.updates == updates + 1, "by one upload, without a new texture");
    idle(show, 3);
    check(g_gpu.updates == updates + 1, "a picture that does not change costs nothing");

    // It scrolls and clips like any item.
    const Commands longer = inWindow({command(UI_SPACER, 0, 0, 10), command(UI_PICTURE, 0, (float)kSlot, 300, 200), command(UI_SPACER, 0, 0, 2000)});
    idle(longer, 2);
    const ImVec2 up = first(shown()).box.Min;
    ImGui::SetScrollY(window(), 100);
    idle(longer, 2);
    s = shown();
    check(s.size() == 1 && same(s[0].box.Min, plus(up, 0, -100)), "a picture scrolls with its window");
    check(s.size() == 1 && s[0].clip.y >= window()->InnerRect.Min.y - 1, "and is cut off at its edge");
    ImGui::SetScrollY(window(), 1500);
    idle(longer, 2);
    check(shown().empty(), "out of sight it is not drawn");
    ImGui::SetScrollY(window(), 0);
    idle(show, 2);

    // Emptied, twice, and one that never was.
    UiUpload::pictureClear(kSlot);
    UiUpload::pictureClear(kSlot);
    UiUpload::pictureClear(kSlot + 1);
    UiUpload::pictureClear(UiUpload::kPictureSlots);
    frame(show);
    check(shown().empty() && coloured(box).points == 8, "an emptied slot is a box again");
    check(same(window()->ContentSize, room), "of the same size");
    idle(show, 12);
    check(g_gpu.pictures() == 0 && GImGui->UserTextures.Size == 0, "and its texture is gone");
}

// Sizes that change all the time (a window that somebody pulls larger), for the smallest number of images a backend may have, for
// the usual one, and for 1: then only our own waiting protects the frames that still run.
static void newSizes() {
    for (int images : {8, 2, 1}) {
        g_gpu.images = images;
        const int destroys = g_gpu.destroys, creates = g_gpu.creates;
        int wrong = 0, most = 0;
        std::vector<uint32_t> px;
        for (int i = 0; i < 300; ++i) {
            // Sometimes before the commands of a frame, sometimes after them: the picture just drawn leaves in the same frame.
            const int w = 40 + (i * 7) % 90, h = 30 + (i * 5) % 50;
            const Commands show = inWindow({command(UI_PICTURE, 0, 0, (float)w, (float)h), command(UI_PICTURE, 0, 1, 20, 20)});
            const std::vector<uint32_t> next = pixels(w, h, (uint32_t)i);
            const int how = i % 5;
            if (how == 4) {
                const std::vector<uint32_t> old = px;
                frame(show, 32, [&] { set(0, w, h, next); });
                auto it = g_gpu.live.find(first(shown()).id);
                wrong += shown().size() != 1 || it == g_gpu.live.end() || it->second.pixels != old;
            } else {
                if (how == 3) { set(0, w + 1, h, pixels(w + 1, h, 9)); UiUpload::pictureClear(0); }
                set(0, w, h, next);
                frame(show);
                wrong += shown().size() != 1 || !shows(first(shown()), 0, w, h, next);
            }
            px = next;
            most = ImMax(most, g_gpu.pictures());
        }
        check(wrong == 0, "every frame shows the picture that was set for it");
        check(most <= 2 + ImMax(images, (int)kDeferredDestroyRing), "old pictures go away while new ones come");
        const Commands show = inWindow({command(UI_PICTURE, 0, 0, 50, 50)});
        idle(show, images + 6);
        check(g_gpu.pictures() == 1 && GImGui->UserTextures.Size == 1, "one is left at the end, the one in the slot");
        check(g_gpu.creates - creates == g_gpu.destroys - destroys + 1, "every other one was made and destroyed once");
        UiUpload::pictureClear(0);
        idle(show, images + 6);
        check(g_gpu.pictures() == 0 && GImGui->UserTextures.Size == 0, "and none after it is emptied");
    }
    g_gpu.images = 8;
    check(g_gpu.early == 0, "no texture is destroyed while a frame that uses it may still run");
}

static void allSlots() {
    Commands inside;
    std::vector<std::vector<uint32_t>> px;
    for (uint32_t slot = 0; slot < UiUpload::kPictureSlots; ++slot) {
        inside.push_back(command(UI_PICTURE, 0, (float)slot, 10, 5));
        px.push_back(pixels(8 + (int)slot, 4, slot));
        check(set(slot, 8 + (int)slot, 4, px.back()), "every slot from 0 to 23 takes a picture");
    }
    inside.push_back(command(UI_PICTURE, 0, 24, 10, 5));     // boxes: there is no such slot
    inside.push_back(command(UI_PICTURE, 0, -1, 10, 5));
    const Commands show = inWindow(inside);
    idle(show, 2);
    auto allThere = [&] {
        const std::vector<Shown> s = shown();
        bool ok = s.size() == UiUpload::kPictureSlots;
        for (uint32_t slot = 0; ok && slot < UiUpload::kPictureSlots; ++slot) ok = shows(s[slot], slot, 8 + (int)slot, 4, px[slot]);
        return ok;
    };
    check(allThere(), "24 pictures at once, each in its slot");
    check(coloured(ImGui::ColorConvertFloat4ToU32(UiPick::Surface(UiPick::P().well))).points == 8, "slots that do not exist are boxes");
    // The card was lost, with one picture just on its way out: ImGui makes the others again by itself.
    px[5] = pixels(9, 9, 77);
    set(5, 9, 9, px[5]);
    g_gpu.loseAll();
    idle(show, 2);
    const std::vector<Shown> s = shown();
    check(s.size() == UiUpload::kPictureSlots && shows(s[5], 5, 9, 9, px[5]) && shows(s[23], 23, 31, 4, px[23]), "after the card was lost all pictures come back");
    idle(show, 12);
    check(g_gpu.pictures() == (int)UiUpload::kPictureSlots && GImGui->UserTextures.Size == (int)UiUpload::kPictureSlots, "and only they");
    for (uint32_t slot = 0; slot < UiUpload::kPictureSlots; ++slot) UiUpload::pictureClear(slot);
    idle(show, 12);
    check(g_gpu.pictures() == 0 && GImGui->UserTextures.Size == 0, "all of them can be emptied at once");
}

// A window pulled so small that nothing is left for its pictures: Haskell then sends sizes of 0 and less.
static void noRoom() {
    set(6, 64, 40, pixels(64, 40, 4));
    const Commands tiny = inWindow({command(UI_DRAG_AREA, 51, 0, 0), command(UI_DRAG_AREA, 52, -5, -5), command(UI_PICTURE, 0, 6, 0, -4), command(UI_PICTURE, 0, 7, -3, 0),
                                    command(UI_PICTURE_BUTTON, 53, 6, 0, 0), command(UI_PICTURE_BUTTON, 54, 7, -8, -8)});
    idle(tiny, 3);
    check(window()->ContentSize.x == 1, "a size of 0 or less is 1 px");
    check(frame(tiny).empty(), "and says nothing");
}

static void buttons() {
    const uint32_t kId = 41;
    set(6, 64, 40, pixels(64, 40, 5));
    for (int theme = 0; theme < 3; ++theme) {
        UiPick::Apply(theme);
        const Commands plain = inWindow({command(UI_PICTURE_BUTTON, kId, 6, 96, 60, 0), command(UI_PICTURE_BUTTON, kId + 1, 7, 96, 60, 0)});
        const Commands picked = inWindow({command(UI_PICTURE_BUTTON, kId, 6, 96, 60, 1), command(UI_PICTURE_BUTTON, kId + 1, 7, 96, 60, 0)});
        mouse(ImVec2(5, 5));
        idle(plain, 3);
        const ImVec2 at = firstItem(), room = window()->ContentSize;
        const ImVec4 panel = UiPick::EntryAdjacentPanel(window());
        const ImVec4 chosen = UiPick::EntryEdgeColor(panel, false, true);
        ImVec4 faint = UiPick::EntryEdgeColor(panel, true, false);
        faint.w = 0.45f;
        const ImU32 chosenColour = ImGui::ColorConvertFloat4ToU32(chosen), faintColour = ImGui::ColorConvertFloat4ToU32(faint);
        check(shown().size() == 1 && sameBox(first(shown()).box, at, 96, 60), "a picture button is as large as asked for");
        check(coloured(chosenColour).points == 0 && coloured(faintColour).points == 0, "no rim when it is neither picked nor under the mouse");
        idle(picked, 2);
        const Coloured rim = coloured(chosenColour);
        const float soft = 1.01f;       // the line has a soft edge of 1 px
        const ImRect most(plus(at, -soft, -soft), plus(at, 96 + soft, 60 + soft)), least(plus(at, 3, 3), plus(at, 93, 57));
        check(rim.points > 0 && most.Contains(rim.box) && rim.box.Contains(least), "a picked one has a rim, inside its edge");
        check(UiPick::Contrast(chosen, panel) >= 3, "the rim can be seen in every theme");
        check(same(window()->ContentSize, room), "nothing moves when it is picked");
        mouse(plus(at, 40, 30));
        idle(plain, 2);
        check(coloured(faintColour).points > 0 && coloured(chosenColour).points == 0, "a faint rim under the mouse");
        check(same(window()->ContentSize, room), "nothing moves then either");
    }
    UiPick::Apply(2);
    const Commands plain = inWindow({command(UI_PICTURE_BUTTON, kId, 6, 96, 60, 0), command(UI_PICTURE_BUTTON, kId + 1, 7, 96, 60, 0), command(UI_SPACER, 0, 0, 900)});
    idle(plain, 60);
    int clicks = 0, others = 0;
    auto run = [&](int frames) {
        for (int i = 0; i < frames; ++i) {
            const Events e = frame(plain);
            clicks += count(e, EVT_BUTTON_CLICKED, kId);
            others += (int)e.size() - count(e, EVT_BUTTON_CLICKED, kId);
        }
    };
    mouse(plus(firstItem(), 40, 30));
    run(2);
    press(0);
    run(2);
    check(clicks == 0, "a button waits for the release");
    release(0);
    run(2);
    check(clicks == 1 && others == 0, "one click, one event");
    ImGui::SetNavCursorVisible(true);
    ImGui::GetIO().AddKeyEvent(ImGuiKey_Space, true);
    run(2);
    ImGui::GetIO().AddKeyEvent(ImGuiKey_Space, false);
    run(2);
    check(clicks == 2 && others == 0, "the space bar presses it, like any button");
    press(0);
    run(1);
    mouse(ImVec2(5, 5));
    release(0);
    run(2);
    check(clicks == 2 && others == 0, "let go beside it: no click");
    // Over a picture button the wheel belongs to the window.
    mouse(plus(firstItem(), 40, 30));
    run(2);
    wheel(-1);
    run(2);
    check(window()->Scroll.y > 0, "the wheel over a picture button scrolls the window");
    ImGui::SetScrollY(window(), 0);
    mouse(ImVec2(5, 5));
    run(60);
}

#ifdef UI_UPLOAD_REAL_SWITCH
// What the window draws with absolute places after our commands stays where it was (UI_MAP_CLICK_AREA moves it).
static void placesStay() {
    UICommand_C mark = command(UI_DRAW_RECT_FILLED, 0, 150, 90, 21, 13);
    mark.text[0] = (char)201; mark.text[1] = 17; mark.text[2] = 99;
    const ImU32 colour = IM_COL32(201, 17, 99, 255);
    const UICommand_C ours[] = {command(UI_SPACER, 0, 0, 10), command(UI_DRAG_AREA, 5, 80, 40), command(UI_PICTURE, 0, 6, 80, 40), command(UI_PICTURE_BUTTON, 6, 6, 80, 40), command(UI_MAP_CLICK_AREA, 7, 80, 40)};
    for (const UICommand_C& c : ours) {
        idle(inWindow({command(UI_SPACER, 0, 0, 30), c, mark}), 2);
        const Coloured r = coloured(colour);
        const bool stays = r.points == 4 && sameBox(r.box, plus(window()->Pos, 150, 90), 21, 13);
        check(stays == (c.type != UI_MAP_CLICK_AREA), "what is drawn after our commands stays where it was");
    }
}
#endif

int main(int argc, char** argv) {
    g_neg = argc > 1 && std::strcmp(argv[1], "--neg") == 0;
    std::setvbuf(stdout, nullptr, _IONBF, 0);   // the last line counts even if the next step crashes
    ImGui::SetAllocatorFunctions(takeMemory, giveMemory);
    const std::vector<uint32_t> px = pixels(20, 10, 1);
    check(!set(0, 20, 10, px), "before ImGui is up a picture is refused");
    UiUpload::pictureClear(0);

    long left = 0;                      // blocks that stay without any picture (none, unless ImGui itself keeps some)
    for (int life = 0; life < 3; ++life) {
        start();
        if (life == 0) {
            idle(inWindow({command(UI_SPACER, 0, 0, 10)}), 5);
        } else if (g_neg) {
            dragging();
        } else {
            slider();
            dragging();
            wheels();
            scrollUnderWay();
            pictures();
            newSizes();
            allSlots();
            noRoom();
            buttons();
#ifdef UI_UPLOAD_REAL_SWITCH
            placesStay();
#endif
            set(2, 33, 44, pixels(33, 44, 1));                       // the end comes with pictures in their slots,
            idle(inWindow({command(UI_PICTURE, 0, 2, 33, 44)}), 2);
            set(2, 44, 33, pixels(44, 33, 1));                       // one on its way out, and one that was never drawn
        }
        stop();
        if (life == 0) left = g_blocks;
        check(g_blocks == left, "after the end no memory is left behind");
        check(!set(0, 20, 10, px), "after ImGui is down a picture is refused");
        for (uint32_t slot = 0; slot <= UiUpload::kPictureSlots; ++slot) UiUpload::pictureClear(slot);
        check(g_blocks == left && !ImGui::GetCurrentContext(), "and emptying a slot does nothing");
    }
    check(g_gpu.missing == 0, "no command names a texture that is not there");
    check(g_gpu.strange == 0, "the backend never sees a state it does not know");
    check(g_gpu.early == 0, "no texture was destroyed too early");
    std::printf("UI_UPLOAD_WIDGETS_SELFTEST %s checks=%d failed=%d switch=%s%s textures made=%d written=%d destroyed=%d\n",
                g_failed ? "FAIL" : "PASS", g_checks, g_failed, kSwitch, g_neg ? " neg" : "", g_gpu.creates, g_gpu.updates, g_gpu.destroys);
    return g_failed ? 1 : 0;
}
