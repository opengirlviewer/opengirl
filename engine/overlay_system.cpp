#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "ui_pick_theme.h"
#include "ui_frost_observe.h"
#include "tests/material_oracle/joint_objects.h"
#ifdef JOINT_NATIVE_RECORDER
#define vkCreateRenderPass jr::objectCreateRenderPass
#define vkDestroyRenderPass jr::objectDestroyRenderPass
#define vkCreateFramebuffer jr::objectCreateFramebuffer
#define vkDestroyFramebuffer jr::objectDestroyFramebuffer
#endif
#include "overlay_system.h"
#include "imgui_login.h"
#include "blink_catcher.h"  // BLINK-CATCHER: burned-in frame number (must be fresh EVERY frame)
#include "renderer_api.h"   // Renderer_QueryVRAMStats (VRAM overlay line)
#include "cjk_font_pick.h"  // CJK UI-font fallbacks: pick order + glyph filter (OPENGIRL_UI_CJK=0 opts out)
#include "ui_dockspace_policy.h"  // the main dockspace's flags (bug 2 W1: nothing docks over the world)
#include "ui_window_chrome.h"     // bug 2 W2: evictCentralNode after DockSpace
#include "ui_ini_writer.h"        // [UI-INI] I1: the panel-layout file written off the ImGui thread
#include "ui_upload_widgets.h"    // [UI-picture]: which textures are the viewer's own pictures

#include <imgui.h>
#include <imgui_internal.h>
#include <imgui_impl_vulkan.h>
#include <imgui_impl_win32.h>
#include <misc/freetype/imgui_freetype.h>   // colour emoji: the FreeType font loader (engine/vendor/freetype)

#include <windows.h>
#include <cstdio>
#include <cstdlib>   // getenv — OPENGIRL_FPS_PANEL_LOG measurement gate
#include <cstring>   // strstr — --replay-mode detection for the panel-layout ini
#include <algorithm>
#include <map>
#include <cmath>
#include <chrono>    // [UI-font] init timing (CJK card: the CJK font read happens at UI init)
#include <string>
#include <fstream>
#include <memory>    // [UI-INI] the layout writer
#include "log_mask.h"
#include "user_paths.h"

struct OverlayDrawData::Impl {
    ImDrawData drawData;
    float frostPercent=0;
    std::vector<std::unique_ptr<ImDrawList>> drawLists;
};

OverlayDrawData::OverlayDrawData() : _impl(std::make_unique<Impl>()) {}
OverlayDrawData::~OverlayDrawData() = default;

// Height (px) reserved at the TOP of the dockspace for the status bar, so that
// left/right-docked panels start below it. Set every frame by the Haskell side
// (renderer_set_dock_top_inset -> OverlaySystem_SetDockTopInset): the status-bar
// height when the bar is shown, 0 when it is hidden. Defaults to the shown value so
// the first frame (before Haskell sets it) is correct.
static float g_dockTopReserve = 24.0f * 1.5f;  // = 36px; keep in sync with Panels.hs status-bar height
extern "C" void OverlaySystem_SetDockTopInset(float reserve_px) { g_dockTopReserve = reserve_px; }

// GUI-6 FIX (2026-09-20, dC -- owner's gate on MASTER CAND 2): ONE BOOL GATES THE ENGINE WINDOW,
// and it is this overlay's own _enabled -- the very flag F1 flips (renderer_toggle_imgui ->
// Renderer_ToggleImGui -> VulkanEngine::setImGuiEnabled -> setEnabled).  The GUI-6 revision added
// a SECOND file-static here that gated the same window in series with _enabled, so F1 and the
// Panels-panel checkbox could disagree and neither control alone could show/hide the window.
// The Engine window is the ONLY content below the `if (!_enabled) return;` in emitContent(), so
// the Panels checkbox now literally is F1's switch: F1 unticks it, unticking it is F1 off.

// Height (px) reserved at the BOTTOM of the dockspace for the bottom toolbar, so
// docked panels sit ABOVE it instead of behind it (mirror of the top status-bar
// reserve). Set each frame by the Haskell side: the toolbar height when shown, 0
// when hidden. (yeuph 2026-06-21)
static float g_dockBottomReserve = 0.0f;
extern "C" void OverlaySystem_SetDockBottomInset(float reserve_px) { g_dockBottomReserve = reserve_px; }

// The ImGui work-area top (client-Y just below the main menu bar), captured each
// frame in beginFrame(). The Haskell side reads this (renderer_get_workarea_top) to
// pin the status bar flush against the menu bar with no gap.
static float g_workAreaTopY = 0.0f;
extern "C" float OverlaySystem_GetWorkAreaTop() { return g_workAreaTopY; }

// Projection lens-shift (proj column-major idx 8 = X, idx 9 = Y) so the view centres on the
// world area the docks leave free. G2 (lane-GUI 2026-12-13, owner: "the screen center needs to
// follow the center of vertical *and* horizontal docked panels"): this file now only PUBLISHES
// the ImGui central dock node rect each frame (g_centralRect, window px: x, y, w, h; w = 0 =
// unknown). The viewer combines it with the corner-wedge panels in one pure function
// (Viewer.GUI.ViewRect, QC'd) and pushes both shifts back (renderer_set_lens_shift); the render
// projection, the frustum and the click ray all read those. 0, 0 = no shift. PIN_RENDER.
static float g_lensShiftX = 0.0f;
static float g_lensShiftY = 0.0f;
static float g_centralRect[4] = {0.0f, 0.0f, 0.0f, 0.0f};
extern "C" float OverlaySystem_GetLensShiftX() { return g_lensShiftX; }
extern "C" float OverlaySystem_GetLensShiftY() { return g_lensShiftY; }
extern "C" void OverlaySystem_SetLensShift(float sx, float sy) {
    g_lensShiftX = std::isfinite(sx) ? sx : 0.0f;
    g_lensShiftY = std::isfinite(sy) ? sy : 0.0f;
}
extern "C" void OverlaySystem_GetCentralRect(float* out4) {
    if (!out4) return;
    for (int i = 0; i < 4; ++i) out4[i] = g_centralRect[i];
}

// UI font pair, loaded in init(). Semibold falls back to the body face when no
// semibold file exists. renderer_c_api.cpp pushes the semibold for window
// titles / section headers (weight hierarchy — part of the de-uglification).
static ImFont* g_uiFontBody = nullptr;
static ImFont* g_uiFontSemibold = nullptr;
extern "C" ImFont* OverlaySystem_GetFontBody() { return g_uiFontBody; }
extern "C" ImFont* OverlaySystem_GetFontSemibold() { return g_uiFontSemibold; }

// CJK fallback font bytes (CJK card, 2026-12-04). Each file is read ONCE per process and shared by the body and
// semibold merges (AddFontFromMemoryTTF with FontDataOwnedByAtlas = false), so the CPU cost is one copy (msyh.ttc +
// malgun.ttf = 33,163,548 B on BoxName), not one per merge. Held for the process lifetime on purpose (never freed):
// ImGui 1.92 needs the data for the whole atlas life (imgui.h FontDataOwnedByAtlas), and a re-init reuses it. CPU RAM,
// not VRAM: the atlas rasterizes only the CJK glyphs actually drawn. nullptr = unreadable or not a font at that face.
static double g_cjkReadMs = 0.0;   // wall time of the CJK file reads below (UI init only), on the [UI-font] init line
static std::vector<unsigned char>* cjkFontBytes(int idx, const std::string& path) {
    static std::vector<unsigned char>* s_bytes[CjkFont::kCandidateCount] = {};
    if (idx < 0 || idx >= CjkFont::kCandidateCount) return nullptr;
    if (!s_bytes[idx]) {
        const auto t0 = std::chrono::steady_clock::now();
        struct ReadTimer {   // adds this read's wall time on every exit path
            std::chrono::steady_clock::time_point t0;
            ~ReadTimer() {
                g_cjkReadMs += std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - t0).count();
            }
        } readTimer{t0};
        FILE* f = fopen(path.c_str(), "rb");
        if (!f) return nullptr;
        auto* v = new std::vector<unsigned char>();
        if (fseek(f, 0, SEEK_END) == 0) {
            const long n = ftell(f);
            if (n > 0 && fseek(f, 0, SEEK_SET) == 0) {
                v->resize((size_t)n);
                if (fread(v->data(), 1, (size_t)n, f) != (size_t)n) v->clear();
            }
        }
        fclose(f);
        if (!CjkFont::headerOk(v->data(), v->size(), CjkFont::kCandidates[idx].faceIndex)) { delete v; return nullptr; }
        s_bytes[idx] = v;
    }
    return s_bytes[idx];
}

// [UI-atlas] witness (CJK card, 2026-12-04): one line per ImGui texture the Vulkan backend CREATES or DESTROYS in
// finishAndClone's update loop. An event, never per frame: an atlas grow makes a new texture and retires the old one.
// live= sums every texture still allocated on the GPU after the event (OK / WantUpdates / WantDestroy; W*H*bpp), so a
// run's last line is the UI atlas VRAM; cleanup() prints a final line with the peak. Touched under _backendMutex only.
static double g_uiAtlasLiveMiB = 0.0, g_uiAtlasPeakMiB = 0.0;
static int g_uiAtlasCreates = 0, g_uiAtlasDestroys = 0;
static double uiTexMiB(const ImTextureData* t) {
    return (double)t->Width * (double)t->Height * (double)t->BytesPerPixel / (1024.0 * 1024.0);
}
static void uiAtlasWitness(const ImVector<ImTextureData*>& all, const ImTextureData* t, ImTextureStatus before) {
    const bool created = before == ImTextureStatus_WantCreate && t->Status == ImTextureStatus_OK;
    const bool destroyed = before == ImTextureStatus_WantDestroy && t->Status == ImTextureStatus_Destroyed;
    if (!created && !destroyed) return;
    const bool picture = UiUpload::isPicture(t);   // counted and printed apart, so [UI-atlas] stays what it was
    double live = 0.0;
    int liveN = 0;
    for (const ImTextureData* x : all)
        if (UiUpload::isPicture(x) == picture &&
            (x->Status == ImTextureStatus_OK || x->Status == ImTextureStatus_WantUpdates ||
             x->Status == ImTextureStatus_WantDestroy)) { live += uiTexMiB(x); ++liveN; }
    if (picture) {   // [UI-picture]: a new size or a cleared slot, never a picture that only got new pixels
        static int lines = 0;   // a window that somebody pulls larger makes new sizes all the time: 100 lines, then every 100th
        if (++lines > 100 && lines % 100 != 0) return;
        fprintf(stdout, "[UI-picture] %s slot=%d %dx%d live=%d tex %.2f MiB\n", created ? "create" : "destroy",
                UiUpload::pictureSlot(t), t->Width, t->Height, liveN, live);
        return;
    }
    if (created) ++g_uiAtlasCreates; else ++g_uiAtlasDestroys;
    g_uiAtlasLiveMiB = live;
    if (live > g_uiAtlasPeakMiB) g_uiAtlasPeakMiB = live;
    fprintf(stdout, "[UI-atlas] %s id=%d %dx%d bpp=%d MiB=%.2f live=%d tex %.2f MiB peak=%.2f MiB\n",
            created ? "create" : "destroy", t->UniqueID, t->Width, t->Height, t->BytesPerPixel, uiTexMiB(t), liveN, live,
            g_uiAtlasPeakMiB);
}

// ---------------------------------------------------------------------------
// UI THEME SYSTEM (de-ugly, round 2 — 2026-07-03). Three palettes, switchable
// LIVE from Haskell via renderer_apply_theme(int) -> OverlaySystem_ApplyTheme(int).
// Only sets ImGuiStyle::Colors (metrics are shared, set once in init()); it takes
// effect the next frame, so a runtime switch needs no re-init.
//   0 = CaliGirl  (deep blue panels + pink top bar & pink accent)
//   1 = Cottage Core      (warm wood + brass)
//   2 = Goth Girl  (true blacks + warm gold — the default)
//
// ALL COLOR VALUES ARE TRUE sRGB now that the overlay renders via a UNORM view
// (see the UI gamma fix in swapchain.cpp). Every palette before 2026-07-03 was
// tuned THROUGH the double-encode bug and read ~2x brighter than authored —
// do not copy old anchor values forward.
//
// Design rules (yeuph-derived):
//  - CLEAR value steps between tiers (n0..n3 + hover) — no haze.
//  - Hovering is a NEUTRAL tier step; the accent is reserved for
//    selected/active/semantic marks (checks, sliders, selection, links).
//    Accent-on-hover everywhere is what made round 1 read as loud/amateur.
//  - Panels sit over a live 3D world: every surface OPAQUE (alpha 1.0).
// ---------------------------------------------------------------------------
static int g_uiTheme = 0;
extern "C" int  OverlaySystem_GetTheme() { return g_uiTheme; }
extern "C" void OverlaySystem_SetUiFrost(float value) { UiPick::frostPercent=UiFrost::clampPercent(value); }
extern "C" float OverlaySystem_GetUiFrost() { return UiPick::frostPercent; }

// UI SCALE (#10): a user multiplier on the 1.5 baseline, s in {0.5,0.75,1,1.5,2}.
// g_referenceStyle captures the UNSCALED base metrics + theme colors in init()
// (right before the baseline ScaleAllSizes(1.5)). OverlaySystem_SetUiScale (below,
// after ApplyTheme) restores it, applies ScaleAllSizes(1.5*s), re-applies the live
// theme colors, and sets FontScaleMain=s so the dynamic font atlas (ImGui 1.92
// IMGUI_HAS_TEXTURES) re-bakes crisp at the new size. Live from Haskell via
// renderer_set_ui_scale(float). Default 1.0 == the historical 1.5x look.
static ImGuiStyle g_referenceStyle;
static bool  g_referenceStyleCaptured = false;
static float g_uiScale = 1.0f;
extern "C" float OverlaySystem_GetUiScale() { return g_uiScale; }

// #9: OS-owned cursor. PIN_RENDER (the bound window/UI thread) owns creation,
// shape changes, WM_SETCURSOR and retirement. Windows moves/composites the HCURSOR
// independently of ImGui, Vulkan presents and the viewer's message/frame cadence.
static HWND g_cursorWindow = nullptr;
static HCURSOR g_dartCursor = nullptr;
static HCURSOR g_beamCursor = nullptr;
// Resize family, indexed EW, NS, NWSE, NESW, All (resizeSlot()).
static HCURSOR g_resizeCursors[5] = {};
static HCURSOR g_originalClassCursor = nullptr;
static float g_cursorScale = 0.0f;
static bool g_cursorHidden = false;
static ImGuiMouseCursor g_cursorShape = ImGuiMouseCursor_Arrow;

static bool cursorContainsPoly(const ImVec2* polygon, size_t count,
                               float x, float y) {
    bool inside = false;
    for (size_t i = 0, j = count - 1; i < count; j = i++) {
        const auto& a = polygon[i];
        const auto& b = polygon[j];
        if ((a.y > y) != (b.y > y) &&
            x < (b.x - a.x) * (y - a.y) / (b.y - a.y) + a.x)
            inside = !inside;
    }
    return inside;
}

// #9: one Goth Girl pointer is three nested outlines plus gold. Black keyline
// between `outline` and `rim`, pure white band between `rim` and `inset`, black
// core within `inset`, and the gold laid over the core last. Both pointers use
// the same 1.163-unit band so their edges weigh the same at any UI ratio.
// The numbers come from tools/gen_goth_cursors.py, which also previews them.
struct CursorShape {
    float boxWidth, boxHeight;      // unit box, multiplied by the UI scale
    float hotspotX, hotspotY;       // unit coords
    const ImVec2* outline; size_t outlineCount;
    const ImVec2* rim; size_t rimCount;
    const ImVec2* inset; size_t insetCount;
    const ImVec2* gold[2]; size_t goldCount[2];
    bool goldBand = false;          // band between rim and inset: white (arrow) or the pointer gold (I-beam)
    bool whiteCore = false;         // everything inside the rim is white (I-beam: white band + white core, black keyline)
};

static HCURSOR rasterizeCursor(const CursorShape& shape, float scale) {
    // Rasterize only on init/scale changes, with 4x4 coverage and premultiplied
    // BGRA. The hotspot is carried in unit coords so it survives every scale.
    const int width = static_cast<int>(std::ceil(shape.boxWidth * scale));
    const int height = static_cast<int>(std::ceil(shape.boxHeight * scale));
    BITMAPINFO info{};
    info.bmiHeader.biSize = sizeof(BITMAPINFOHEADER);
    info.bmiHeader.biWidth = width;
    info.bmiHeader.biHeight = -height;
    info.bmiHeader.biPlanes = 1;
    info.bmiHeader.biBitCount = 32;
    info.bmiHeader.biCompression = BI_RGB;
    void* bits = nullptr;
    HBITMAP color = CreateDIBSection(nullptr, &info, DIB_RGB_COLORS, &bits, nullptr, 0);
    if (!color) return nullptr;
    auto* pixels = static_cast<uint32_t*>(bits);
    const int maskStride = ((width + 15) / 16) * 2; // CreateBitmap: WORD-aligned
    std::vector<uint8_t> maskBits(maskStride * height, 0xff);
    const unsigned goldR = IM_F32_TO_INT8_SAT(0.900f);
    const unsigned goldG = IM_F32_TO_INT8_SAT(0.700f);
    const unsigned goldB = IM_F32_TO_INT8_SAT(0.300f);
    for (int y = 0; y < height; ++y) {
        for (int x = 0; x < width; ++x) {
            unsigned r = 0, g = 0, b = 0, a = 0;
            for (int sy = 0; sy < 4; ++sy) {
                for (int sx = 0; sx < 4; ++sx) {
                    const float px = (x + (sx + 0.5f) / 4) / scale;
                    const float py = (y + (sy + 0.5f) / 4) / scale;
                    if (!cursorContainsPoly(shape.outline, shape.outlineCount, px, py))
                        continue;
                    a += 255;
                    bool isGold = false;
                    for (int slot = 0; slot < 2 && !isGold; ++slot)
                        isGold = shape.goldCount[slot] &&
                                 cursorContainsPoly(shape.gold[slot],
                                                    shape.goldCount[slot], px, py);
                    // Pure black core/keyline; pure white border; exact gold.
                    if (isGold) {
                        r += goldR; g += goldG; b += goldB;
                    } else if (shape.whiteCore && cursorContainsPoly(shape.rim, shape.rimCount, px, py)) {
                        r += 255; g += 255; b += 255;   // band AND core white; keyline outside the rim stays black
                    } else if (cursorContainsPoly(shape.rim, shape.rimCount, px, py) &&
                               !cursorContainsPoly(shape.inset, shape.insetCount, px, py)) {
                        if (shape.goldBand) { r += goldR; g += goldG; b += goldB; }
                        else { r += 255; g += 255; b += 255; }
                    }
                }
            }
            pixels[y * width + x] = ((a + 8) / 16 << 24) | ((r + 8) / 16 << 16) |
                                     ((g + 8) / 16 << 8) | ((b + 8) / 16);
            if (a) maskBits[y * maskStride + x / 8] &= ~(0x80 >> (x % 8));
        }
    }
    HBITMAP mask = CreateBitmap(width, height, 1, 1, maskBits.data());
    ICONINFO icon{};
    icon.fIcon = FALSE;
    icon.xHotspot = static_cast<DWORD>(shape.hotspotX * scale);
    icon.yHotspot = static_cast<DWORD>(shape.hotspotY * scale);
    icon.hbmColor = color;
    icon.hbmMask = mask;
    HCURSOR cursor = mask ? CreateIconIndirect(&icon) : nullptr;
    if (mask) DeleteObject(mask);
    DeleteObject(color); // CreateIconIndirect copies both bitmaps.
    return cursor;
}

// The arrow (#9): a stemless dart, 50% larger than the original 1x, so
// 18x20 * 2.25 = 40.5x45 pixels. The leading tip is the hotspot at every scale.
static HCURSOR createViewerCursor(float scale) {
    static const ImVec2 outline[] = {{0, 0}, {18, 7}, {10, 10}, {7, 20}};
    static const ImVec2 rim[] = {{1.163f, 1.203f}, {16.038f, 6.988f},
                                 {9.429f, 9.466f}, {6.949f, 17.735f}};
    static const ImVec2 inset[] = {{2.326f, 2.407f}, {14.076f, 6.976f},
                                   {8.858f, 8.933f}, {6.898f, 15.469f}};
    static const ImVec2 facet[] = {{3.5f, 3.5f}, {12.5f, 6.7f}, {8.7f, 7.8f}};
    CursorShape shape{};
    shape.boxWidth = 18; shape.boxHeight = 20;
    shape.hotspotX = 0; shape.hotspotY = 0;
    shape.outline = outline; shape.outlineCount = IM_ARRAYSIZE(outline);
    shape.rim = rim; shape.rimCount = IM_ARRAYSIZE(rim);
    shape.inset = inset; shape.insetCount = IM_ARRAYSIZE(inset);
    shape.gold[0] = facet; shape.goldCount[0] = IM_ARRAYSIZE(facet);
    return rasterizeCursor(shape, scale);
}

// The text-input pointer: the same palette, the same band weight, the classic
// serifed I-beam. Windows' stock IDC_IBEAM is the one place the Goth Girl
// scheme used to break -- hovering any chat box handed the pointer back to the
// OS. The hotspot is the beam CENTRE (not a corner): a caret aims from the
// middle of the stem, which is also where a person expects the click to land.
// 15x26 * 2.25 = 33.75x58.5 pixels, taller than the dart the way a caret is.
static HCURSOR createTextCursor(float scale) {
    static const ImVec2 outline[] = {
        {1, 0}, {14, 0}, {14, 6.400f}, {10.700f, 6.400f}, {10.700f, 19.600f},
        {14, 19.600f}, {14, 26}, {1, 26}, {1, 19.600f}, {4.300f, 19.600f},
        {4.300f, 6.400f}, {1, 6.400f}};
    static const ImVec2 rim[] = {
        {2.163f, 1.163f}, {12.837f, 1.163f}, {12.837f, 5.237f}, {9.537f, 5.237f},
        {9.537f, 20.763f}, {12.837f, 20.763f}, {12.837f, 24.837f},
        {2.163f, 24.837f}, {2.163f, 20.763f}, {5.463f, 20.763f},
        {5.463f, 5.237f}, {2.163f, 5.237f}};
    static const ImVec2 inset[] = {
        {3.326f, 2.326f}, {11.674f, 2.326f}, {11.674f, 4.074f}, {8.374f, 4.074f},
        {8.374f, 21.926f}, {11.674f, 21.926f}, {11.674f, 23.674f},
        {3.326f, 23.674f}, {3.326f, 21.926f}, {6.626f, 21.926f},
        {6.626f, 4.074f}, {3.326f, 4.074f}};
    static const ImVec2 goldTop[] = {
        {3, 1.906f}, {12, 1.906f}, {12, 4.494f}, {3, 4.494f}};
    static const ImVec2 goldBottom[] = {
        {3, 21.506f}, {12, 21.506f}, {12, 24.094f}, {3, 24.094f}};
    CursorShape shape{};
    shape.boxWidth = 15; shape.boxHeight = 26;
    shape.hotspotX = 7.5f; shape.hotspotY = 13;
    shape.outline = outline; shape.outlineCount = IM_ARRAYSIZE(outline);
    shape.rim = rim; shape.rimCount = IM_ARRAYSIZE(rim);
    shape.inset = inset; shape.insetCount = IM_ARRAYSIZE(inset);
    // yeuph 2026-09-13 (ALL TEST 2 gate): "remove the white border, replace with the yellow we use
    // for the pointer and make the whole interior black" -- the band is the pointer gold and the
    // gold serif bars are gone, so the core is solid black. (goldTop/goldBottom kept for the preview tool.)
    // yeuph 2026-09-13 18:34, third cut: "make it a white outline and fill the inside white, with a
    // small black outline around the white like the mouse cursor. That'll be fine for now."
    // ...and 18:37, corrected: "a thin black outline like the cursor but the border being white,
    // black infill" -- black keyline, white band, black core, no gold bars.
    (void)goldTop; (void)goldBottom;
    shape.goldCount[0] = 0; shape.goldCount[1] = 0;
    shape.goldBand = false;
    shape.whiteCore = false;
    return rasterizeCursor(shape, scale);
}

// The resize family. yeuph 2026-09-28 (Discord 20:14): the window-edge pointers
// were the last stock Windows ones. The I-beam's scheme: black keyline, white band,
// black core, no gold, the beam's 15x26 box with its stem (6.4) and serif span (13),
// hotspot at the centre. NS is the base arrow; EW, NWSE and NESW are the same arrow
// turned about its centre (90, -45, +45 degrees, exactly as the generator turns it),
// and ResizeAll is the four-headed cross, 32x32 so its heads clear each other.
// Slots: 0 EW, 1 NS, 2 NWSE, 3 NESW, 4 All.
static HCURSOR createResizeCursor(float scale, int slot) {
    static const ImVec2 nsOutline[] = {
        {7.500f, 0}, {14, 8}, {10.700f, 8}, {10.700f, 18}, {14, 18}, {7.500f, 26},
        {1, 18}, {4.300f, 18}, {4.300f, 8}, {1, 8}};
    static const ImVec2 nsRim[] = {
        {7.500f, 1.844f}, {11.557f, 6.837f}, {9.537f, 6.837f}, {9.537f, 19.163f},
        {11.557f, 19.163f}, {7.500f, 24.156f}, {3.443f, 19.163f}, {5.463f, 19.163f},
        {5.463f, 6.837f}, {3.443f, 6.837f}};
    static const ImVec2 nsInset[] = {
        {7.500f, 3.689f}, {9.113f, 5.674f}, {8.374f, 5.674f}, {8.374f, 20.326f},
        {9.113f, 20.326f}, {7.500f, 22.311f}, {5.887f, 20.326f}, {6.626f, 20.326f},
        {6.626f, 5.674f}, {5.887f, 5.674f}};
    static const ImVec2 allOutline[] = {
        {12.800f, 8}, {9.500f, 8}, {16, 0}, {22.500f, 8}, {19.200f, 8},
        {19.200f, 12.800f}, {24, 12.800f}, {24, 9.500f}, {32, 16}, {24, 22.500f},
        {24, 19.200f}, {19.200f, 19.200f}, {19.200f, 24}, {22.500f, 24}, {16, 32},
        {9.500f, 24}, {12.800f, 24}, {12.800f, 19.200f}, {8, 19.200f}, {8, 22.500f},
        {0, 16}, {8, 9.500f}, {8, 12.800f}, {12.800f, 12.800f}};
    static const ImVec2 allRim[] = {
        {13.963f, 6.837f}, {11.943f, 6.837f}, {16, 1.844f}, {20.057f, 6.837f},
        {18.037f, 6.837f}, {18.037f, 13.963f}, {25.163f, 13.963f}, {25.163f, 11.943f},
        {30.156f, 16}, {25.163f, 20.057f}, {25.163f, 18.037f}, {18.037f, 18.037f},
        {18.037f, 25.163f}, {20.057f, 25.163f}, {16, 30.156f}, {11.943f, 25.163f},
        {13.963f, 25.163f}, {13.963f, 18.037f}, {6.837f, 18.037f}, {6.837f, 20.057f},
        {1.844f, 16}, {6.837f, 11.943f}, {6.837f, 13.963f}, {13.963f, 13.963f}};
    static const ImVec2 allInset[] = {
        {15.126f, 5.674f}, {14.387f, 5.674f}, {16, 3.689f}, {17.613f, 5.674f},
        {16.874f, 5.674f}, {16.874f, 15.126f}, {26.326f, 15.126f}, {26.326f, 14.387f},
        {28.311f, 16}, {26.326f, 17.613f}, {26.326f, 16.874f}, {16.874f, 16.874f},
        {16.874f, 26.326f}, {17.613f, 26.326f}, {16, 28.311f}, {14.387f, 26.326f},
        {15.126f, 26.326f}, {15.126f, 16.874f}, {5.674f, 16.874f}, {5.674f, 17.613f},
        {3.689f, 16}, {5.674f, 14.387f}, {5.674f, 15.126f}, {15.126f, 15.126f}};
    CursorShape shape{};
    if (slot == 4) {
        shape.boxWidth = 32; shape.boxHeight = 32;
        shape.hotspotX = 16; shape.hotspotY = 16;
        shape.outline = allOutline; shape.outlineCount = IM_ARRAYSIZE(allOutline);
        shape.rim = allRim; shape.rimCount = IM_ARRAYSIZE(allRim);
        shape.inset = allInset; shape.insetCount = IM_ARRAYSIZE(allInset);
        return rasterizeCursor(shape, scale);
    }
    constexpr int n = IM_ARRAYSIZE(nsOutline);
    static_assert(IM_ARRAYSIZE(nsRim) == n && IM_ARRAYSIZE(nsInset) == n, "one vertex per edge");
    const float degrees = slot == 0 ? 90.0f : slot == 2 ? -45.0f : slot == 3 ? 45.0f : 0.0f;
    const float c = std::cos(degrees * IM_PI / 180.0f), s = std::sin(degrees * IM_PI / 180.0f);
    const float cx = 7.5f, cy = 13.0f; // the NS box centre = the hotspot
    auto turn = [&](const ImVec2& p) {
        return ImVec2(cx + (p.x - cx) * c - (p.y - cy) * s,
                      cy + (p.x - cx) * s + (p.y - cy) * c);
    };
    ImVec2 outline[n], rim[n], inset[n];
    float minX = 1e9f, maxX = -1e9f, minY = 1e9f, maxY = -1e9f;
    for (int i = 0; i < n; ++i) {
        outline[i] = turn(nsOutline[i]); rim[i] = turn(nsRim[i]); inset[i] = turn(nsInset[i]);
        minX = std::min(minX, outline[i].x); maxX = std::max(maxX, outline[i].x);
        minY = std::min(minY, outline[i].y); maxY = std::max(maxY, outline[i].y);
    }
    // Box: the beam's 15x26 (turned for EW), or the diagonal's own extent.
    float w = 15, h = 26;
    if (slot == 0) { w = 26; h = 15; }
    else if (slot != 1) { w = std::ceil(maxX - minX - 1e-4f); h = std::ceil(maxY - minY - 1e-4f); }
    const float dx = w / 2 - (minX + maxX) / 2, dy = h / 2 - (minY + maxY) / 2;
    for (int i = 0; i < n; ++i) {
        outline[i].x += dx; outline[i].y += dy;
        rim[i].x += dx; rim[i].y += dy;
        inset[i].x += dx; inset[i].y += dy;
    }
    shape.boxWidth = w; shape.boxHeight = h;
    shape.hotspotX = w / 2; shape.hotspotY = h / 2;
    shape.outline = outline; shape.outlineCount = n;
    shape.rim = rim; shape.rimCount = n;
    shape.inset = inset; shape.insetCount = n;
    return rasterizeCursor(shape, scale);
}

static int resizeSlot(ImGuiMouseCursor shape) {
    switch (shape) {
    case ImGuiMouseCursor_ResizeEW: return 0;
    case ImGuiMouseCursor_ResizeNS: return 1;
    case ImGuiMouseCursor_ResizeNWSE: return 2;
    case ImGuiMouseCursor_ResizeNESW: return 3;
    case ImGuiMouseCursor_ResizeAll: return 4;
    default: return -1;
    }
}

static HCURSOR viewerCursorHandle() {
    if (g_cursorHidden || g_cursorShape == ImGuiMouseCursor_None) return nullptr;
    // The resize family is ours (2026-09-28); the other semantic shapes stay
    // OS-owned (including native busy animation).
    LPCTSTR id = IDC_ARROW;
    const int slot = resizeSlot(g_cursorShape);
    if (slot >= 0 && g_resizeCursors[slot]) return g_resizeCursors[slot];
    switch (g_cursorShape) {
    case ImGuiMouseCursor_Arrow: return g_dartCursor ? g_dartCursor : LoadCursor(nullptr, IDC_ARROW);
    case ImGuiMouseCursor_TextInput:
        return g_beamCursor ? g_beamCursor : LoadCursor(nullptr, IDC_IBEAM);
    case ImGuiMouseCursor_ResizeAll: id = IDC_SIZEALL; break;
    case ImGuiMouseCursor_ResizeEW: id = IDC_SIZEWE; break;
    case ImGuiMouseCursor_ResizeNS: id = IDC_SIZENS; break;
    case ImGuiMouseCursor_ResizeNESW: id = IDC_SIZENESW; break;
    case ImGuiMouseCursor_ResizeNWSE: id = IDC_SIZENWSE; break;
    case ImGuiMouseCursor_Hand: id = IDC_HAND; break;
    case ImGuiMouseCursor_Wait: id = IDC_WAIT; break;
    case ImGuiMouseCursor_Progress: id = IDC_APPSTARTING; break;
    case ImGuiMouseCursor_NotAllowed: id = IDC_NO; break;
    }
    return LoadCursor(nullptr, id); // Shared system handles must not be destroyed.
}

static bool viewerOwnsCursor() {
    if (!g_cursorWindow) return false;
    if (GetCapture() == g_cursorWindow) return true;
    POINT pos{};
    RECT client{};
    return GetCursorPos(&pos) && WindowFromPoint(pos) == g_cursorWindow &&
           ScreenToClient(g_cursorWindow, &pos) && GetClientRect(g_cursorWindow, &client) &&
           PtInRect(&client, pos);
}

static void installViewerCursor() {
    if (viewerOwnsCursor()) SetCursor(viewerCursorHandle());
}

static void regenerateViewerCursor() {
    if (!g_cursorWindow) return;
    const float scale = 2.25f * g_uiScale;
    if (g_dartCursor && g_beamCursor && g_cursorScale == scale) return;
    HCURSOR replacement = createViewerCursor(scale);
    if (!replacement) {
        fprintf(stderr, "[CURSOR] CreateIconIndirect failed (%lu); retaining native cursor\n", GetLastError());
        return;
    }
    // The I-beam is allowed to fail on its own: a null handle just sends
    // ImGuiMouseCursor_TextInput back to the stock IDC_IBEAM, which is where
    // it was before #9 grew a text pointer. It must not cost us the arrow.
    // 2026-09-13 (yeuph, ALL TEST gate): "the cursor for chat needs downsized to
    // 60%" -- the I-beam follows the UI scale like the arrow but at 0.6 of it.
    HCURSOR beamReplacement = createTextCursor(scale * 0.6f);
    if (!beamReplacement)
        fprintf(stderr, "[CURSOR] text-input CreateIconIndirect failed (%lu); retaining native I-beam\n", GetLastError());
    // The resize family is the beam's size (0.6) and fails the same way: a null
    // slot falls back to that shape's stock IDC_SIZE* cursor, nothing else.
    HCURSOR resizeReplacement[IM_ARRAYSIZE(g_resizeCursors)];
    for (int slot = 0; slot < IM_ARRAYSIZE(g_resizeCursors); ++slot) {
        resizeReplacement[slot] = createResizeCursor(scale * 0.6f, slot);
        if (!resizeReplacement[slot])
            fprintf(stderr, "[CURSOR] resize slot %d CreateIconIndirect failed (%lu); retaining native cursor\n", slot, GetLastError());
    }
    HCURSOR previous = g_dartCursor;
    HCURSOR previousBeam = g_beamCursor;
    HCURSOR previousResize[IM_ARRAYSIZE(g_resizeCursors)];
    for (int slot = 0; slot < IM_ARRAYSIZE(g_resizeCursors); ++slot) {
        previousResize[slot] = g_resizeCursors[slot];
        g_resizeCursors[slot] = resizeReplacement[slot];
    }
    g_dartCursor = replacement;
    g_beamCursor = beamReplacement;
    g_cursorScale = scale;
    SetClassLongPtr(g_cursorWindow, GCLP_HCURSOR,
                    reinterpret_cast<LONG_PTR>(g_cursorHidden ? nullptr : g_dartCursor));
    installViewerCursor();
    // Retire only after replacing both the class reference and current cursor.
    if (previous) {
        if (GetCursor() == previous) SetCursor(LoadCursor(nullptr, IDC_ARROW));
        DestroyCursor(previous);
    }
    if (previousBeam) {
        if (GetCursor() == previousBeam) SetCursor(LoadCursor(nullptr, IDC_ARROW));
        DestroyCursor(previousBeam);
    }
    for (HCURSOR old : previousResize) {
        if (!old) continue;
        if (GetCursor() == old) SetCursor(LoadCursor(nullptr, IDC_ARROW));
        DestroyCursor(old);
    }
}

static void initViewerCursor(HWND hwnd) {
    g_cursorWindow = hwnd;
    g_originalClassCursor = reinterpret_cast<HCURSOR>(GetClassLongPtr(hwnd, GCLP_HCURSOR));
    g_cursorHidden = false;
    g_cursorShape = ImGuiMouseCursor_Arrow;
    ImGui::GetIO().MouseDrawCursor = false;
    // Stop the stock backend overwriting our HCURSOR in NewFrame/WM_SETCURSOR.
    ImGui::GetIO().ConfigFlags |= ImGuiConfigFlags_NoMouseCursorChange;
    regenerateViewerCursor();
}

extern "C" void OverlaySystem_SetCursorHidden(bool hidden) {
    g_cursorHidden = hidden;
    if (!g_cursorWindow) return;
    SetClassLongPtr(g_cursorWindow, GCLP_HCURSOR,
                    reinterpret_cast<LONG_PTR>(hidden ? nullptr : g_dartCursor));
    if (hidden) SetCursor(nullptr); // F4: immediate, no ShowCursor counter to balance.
    else installViewerCursor();
}

static void updateViewerCursorShape() {
    // PIN_RENDER: UI determines shape at frame cadence; position never enters
    // draw data. Once selected, even a completely stalled renderer cannot freeze
    // the OS pointer. WM_SETCURSOR uses this cached shape without needing a frame.
    const ImGuiMouseCursor shape = ImGui::GetMouseCursor();
    if (shape != g_cursorShape) {
        g_cursorShape = shape;
        installViewerCursor();
    }
}

static void cleanupViewerCursor() {
    if (!g_cursorWindow) return;
    if (IsWindow(g_cursorWindow))
        SetClassLongPtr(g_cursorWindow, GCLP_HCURSOR, reinterpret_cast<LONG_PTR>(g_originalClassCursor));
    const HCURSOR current = GetCursor();
    bool ours = current && (current == g_dartCursor || current == g_beamCursor);
    for (HCURSOR resize : g_resizeCursors) ours = ours || (current && current == resize);
    if (g_cursorHidden || ours)
        SetCursor(g_originalClassCursor ? g_originalClassCursor : LoadCursor(nullptr, IDC_ARROW));
    if (g_dartCursor) DestroyCursor(g_dartCursor);
    if (g_beamCursor) DestroyCursor(g_beamCursor);
    for (HCURSOR& resize : g_resizeCursors) {
        if (resize) DestroyCursor(resize);
        resize = nullptr;
    }
    g_dartCursor = g_beamCursor = g_originalClassCursor = nullptr;
    g_cursorWindow = nullptr;
    g_cursorScale = 0.0f;
    g_cursorHidden = false;
}


extern "C" void OverlaySystem_ApplyTheme(int themeId) {
    g_uiTheme = (themeId >= 0 && themeId <= 2) ? themeId : 0;
    UiPick::Apply(g_uiTheme);
    // Corners and box edges belong to the theme. 1.5 = the baseline of ScaleAllSizes; before the reference style is
    // captured the style is unscaled.
    UiLook::Metrics(ImGui::GetStyle(), g_referenceStyleCaptured ? 1.5f * g_uiScale : 1.0f);
}

// ===========================================================================
// PANEL LAYOUT DURABILITY (yeuph 2026-08-05)
// ===========================================================================
// BEHAVIOUR CHANGE: ImGui's window/dock layout no longer lives in a per-run-dir
// `imgui.ini`. It lives at ONE stable absolute path shared by every build and
// every run directory:
//
//     %LOCALAPPDATA%\opengirl\imgui_panels.ini
//
// WHY: ImGui's default `io.IniFilename = "imgui.ini"` is relative to the CURRENT
// WORKING DIRECTORY. Every rebuild/deploy launches from a different run dir
// (LocalDir, LocalDir_<arc>\_<arc>_run, ...), so each one had its own
// private layout file and yeuph's carefully-arranged panels vanished on every
// rebuild. A CWD-relative settings file cannot survive that; an absolute one can.
//
// The path is DERIVED (LOCALAPPDATA -> USERPROFILE\.opengirl -> exe dir), never
// a hardcoded drive letter or repo root: run dirs are worktrees, so anchoring to
// "the repo" would just re-create the per-run-dir split we are deleting, and a
// hardcoded LocalDir would silently dead-end on any box laid out differently.
//
// SEEDING: on first use (stable file absent) we copy the best layout we can
// reach, so the arrangement carries over with zero manual steps. Priority:
//   1. config/panel_layout_default.ini  (curated + committed; his 08-05 clean exit;
//      neutral name since alpha 5: no file or DLL string is named after the owner)
//   2. the run dir's / exe dir's own imgui.ini  (whatever this dir happened to have)
// Canonical beats a stray imgui.ini deliberately: agent replay legs leave
// imgui.ini files all over the worktrees and none of those are his layout.
//
// REPLAY LEGS ARE READ-ONLY: a `--replay-mode` launch LOADS the layout (so the
// UI looks right in captures) but never writes it back. ~100 worktrees run replay
// legs; without this guard any one of them resizing/clamping a window would
// quietly rewrite yeuph's shared layout file.
//
// DIAL (opt-out, per project rules the feature itself is default-ON):
//   OPENGIRL_IMGUI_INI=<abs path>  use that file instead (and allow writes even
//                                  under --replay-mode: an explicit path is owned
//                                  by whoever set it)
//   OPENGIRL_IMGUI_INI=0           legacy behaviour: per-run-dir ./imgui.ini
// ---------------------------------------------------------------------------

static bool panelIniFileExists(const std::string& p) {
    DWORD a = GetFileAttributesW(bgWidePath(p).c_str());
    return a != INVALID_FILE_ATTRIBUTES && !(a & FILE_ATTRIBUTE_DIRECTORY);
}

// [NAME-SCRUB 2026-12-16] <parent>\<leaf>, unless only the pre-rename folder exists: then that one
// (same rule as Viewer.DevRoot.userFolderIn, so the layout stays beside the user's other files).
static std::string userDirIn(const std::string& parent, const std::string& leaf, const std::string& oldLeaf) {
    const std::string n = parent + "\\" + leaf, o = parent + "\\" + oldLeaf;
    const DWORD an = GetFileAttributesW(bgWidePath(n).c_str());
    if (an != INVALID_FILE_ATTRIBUTES && (an & FILE_ATTRIBUTE_DIRECTORY)) return n;
    const DWORD ao = GetFileAttributesW(bgWidePath(o).c_str());
    if (ao != INVALID_FILE_ATTRIBUTES && (ao & FILE_ATTRIBUTE_DIRECTORY)) return o;
    return n;
}

// The one stable absolute path. Creates the containing directory if needed. Not static: user_folder_selftest.cpp.
std::string panelIniStablePath() {
    std::string dir;
    if (const std::string la = bgEnvFolder(L"LOCALAPPDATA"); !la.empty())
        dir = userDirIn(la, "opengirl", OPENGIRL_LEGACY_USER_DIR);
    else if (const std::string up = bgEnvFolder(L"USERPROFILE"); !up.empty())
        dir = userDirIn(up, ".opengirl", std::string(".") + OPENGIRL_LEGACY_USER_DIR);
    else
        dir = getExeDir();          // last resort: at least it is absolute
    CreateDirectoryW(bgWidePath(dir).c_str(), nullptr);   // no-op if it already exists
    return dir + "\\imgui_panels.ini";
}

// First-use seed. Loud, one line, says exactly what it did.
void panelIniSeed(const std::string& dst) {
    if (panelIniFileExists(dst)) return;
    const std::string exeDir = getExeDir();
    const std::string cands[] = {
        "config\\panel_layout_default.ini",                 // run dir == worktree root
        exeDir + "\\config\\panel_layout_default.ini",
        exeDir + "\\..\\config\\panel_layout_default.ini",  // run dir nested under the worktree
        "imgui.ini",                                      // this run dir's own old layout
        exeDir + "\\imgui.ini",
    };
    for (const std::string& src : cands) {
        if (!panelIniFileExists(src)) continue;
        if (CopyFileW(bgWidePath(src).c_str(), bgWidePath(dst).c_str(), TRUE)) {
            fprintf(stdout, "[PANELINI] seeded %s from %s\n", dst.c_str(), src.c_str());
            return;
        }
    }
    fprintf(stdout, "[PANELINI] no seed found (looked for config\\panel_layout_default.ini "
                    "and imgui.ini near the run dir + exe) -- starting from ImGui defaults\n");
}

static bool panelIniReplayLaunch() {
    const char* cl = GetCommandLineA();
    return cl && strstr(cl, "--replay-mode") != nullptr;
}

// [UI-INI] I1 (lane-HPSCENE 2026-12-13): the layout file is written OFF the ImGui thread. ImGui never gets a
// read/write io.IniFilename any more (its own timed save opened + wrote + closed the file inside NewFrame, and its
// shutdown save did the same inside DestroyContext). Instead: the startup load is explicit (below, same place),
// io.IniFilename stays nullptr, ImGui raises io.WantSaveIniSettings on the same dirty + IniSavingRate timer, and
// beginFrame builds the text (PIN_RENDER) and posts a copy to this writer (FREE: one thread, latest wins, temp +
// rename; engine/ui_ini_writer.h). null = this run never writes the layout (a --replay-mode leg, or the =0 opt-out).
static std::unique_ptr<UiIni::LatestWinsWriter> g_panelIniWriter;

// Point ImGui at the stable layout file. MUST be called after CreateContext()
// (settings handlers live on the context) and before the first NewFrame() (that
// is when ImGui auto-loads io.IniFilename).
static void panelIniInstall(ImGuiIO& io) {
    // Static storage: io.IniFilename is a borrowed const char* that ImGui keeps
    // for the whole life of the context, so it must NOT point at a temporary.
    static std::string s_panelIni;

    const char* env = og_getenv("OPENGIRL_IMGUI_INI");
    const bool optOut = env && env[0] == '0' && env[1] == '\0';
    if (optOut) {
        fprintf(stdout, "[PANELINI] OPENGIRL_IMGUI_INI=0 -- legacy per-run-dir .\\imgui.ini\n");
        fflush(stdout);
        return;                       // leave ImGui's CWD-relative default in place
    }

    const bool explicitPath = env && *env;
    s_panelIni = explicitPath ? std::string(env) : panelIniStablePath();

    panelIniSeed(s_panelIni);

    if (panelIniReplayLaunch() && !explicitPath) {
        ImGui::LoadIniSettingsFromDisk(s_panelIni.c_str());
        io.IniFilename = nullptr;     // load, never save
        fprintf(stdout, "[PANELINI] ini=%s (READ-ONLY: --replay-mode leg)\n", bgMaskUserPath(s_panelIni).c_str());
    } else {
        // [UI-INI] I1: load here (the auto-load at the first NewFrame needs io.IniFilename, which stays nullptr so
        // ImGui never writes from NewFrame); saves go through g_panelIniWriter (beginFrame + cleanup).
        ImGui::LoadIniSettingsFromDisk(s_panelIni.c_str());
        io.IniFilename = nullptr;
        g_panelIniWriter = std::make_unique<UiIni::LatestWinsWriter>(s_panelIni);
        fprintf(stdout, "[PANELINI] ini=%s (read/write%s; written off the ImGui thread)\n", bgMaskUserPath(s_panelIni).c_str(),
                explicitPath ? ", OPENGIRL_IMGUI_INI override" : "");
    }
    fflush(stdout);
}

// UI SCALE (#10): apply the user scale multiplier live. See the g_referenceStyle
// note near OverlaySystem_ApplyTheme. Clamps to the shipped range; s==1.0 restores
// the historical 1.5x baseline. Runs on the render thread via renderer_set_ui_scale.
extern "C" void OverlaySystem_SetUiScale(float s) {
    if (!(s > 0.0f)) s = 1.0f;                 // NaN / non-positive guard
    if (s < 0.5f) s = 0.5f;
    if (s > 3.0f) s = 3.0f;
    g_uiScale = s;
    if (!g_referenceStyleCaptured) return;     // init() not run yet; re-applied at ready
    ImGuiStyle& style = ImGui::GetStyle();
    style = g_referenceStyle;                  // restore unscaled base metrics + ref colors
    style.ScaleAllSizes(1.5f * s);             // 1.5 baseline * user multiplier
    // Window constraints and dock splitters are geometry, not widget chrome.
    style.WindowMinSize = ImVec2(g_referenceStyle.WindowMinSize.x * 1.5f,
                                g_referenceStyle.WindowMinSize.y * 1.5f);
    style.DockingSeparatorSize = g_referenceStyle.DockingSeparatorSize * 1.5f;
    style.DisplayWindowPadding = ImVec2(g_referenceStyle.DisplayWindowPadding.x * 1.5f,
                                       g_referenceStyle.DisplayWindowPadding.y * 1.5f);
    style.DisplaySafeAreaPadding = ImVec2(g_referenceStyle.DisplaySafeAreaPadding.x * 1.5f,
                                         g_referenceStyle.DisplaySafeAreaPadding.y * 1.5f);
    OverlaySystem_ApplyTheme(g_uiTheme);       // re-apply the LIVE theme colors on top
    style.FontScaleMain = s;                   // dynamic font atlas re-bakes crisp at s*20px
    style.MouseCursorScale = 2.25f * s;        // 50% larger; preserve fractional UI ratios
    regenerateViewerCursor();                 // replaces the OS bitmap only when scale changes
}

void OverlaySystem::init(VulkanContext* ctx, VkFormat swapchainFormat,
                          const std::vector<VkImageView>& swapchainImageViews,
                          VkExtent2D swapchainExtent, void* windowHandle) {
    // Normal login creates/reinitializes this overlay. Saved layout or a prior
    // debug toggle must not expose Engine until the user explicitly enables it.
    resetDebugForSession();
    _ctx = ctx;

    // Initialize perf counter frequency
    LARGE_INTEGER freq;
    QueryPerformanceFrequency(&freq);
    _perfFrequency = freq.QuadPart;

    // 1. Separate descriptor pool for ImGui
    VkDescriptorPoolSize poolSizes[] = {
        { VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, 4096 },  // one per World Map tile / picture, freed with its texture (ui_pictures.h). A 4K map shows ~775 tiles and keeps 300 more. Was 16, then 1024: full = AMD driver AV (reading 0x18)
    };
    VkDescriptorPoolCreateInfo poolInfo = {};
    poolInfo.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
    poolInfo.flags = VK_DESCRIPTOR_POOL_CREATE_FREE_DESCRIPTOR_SET_BIT;
    poolInfo.maxSets = 4096;  // was 16, 1024 — see poolSizes comment above (map-tile descriptor exhaustion)
    poolInfo.poolSizeCount = 1;
    poolInfo.pPoolSizes = poolSizes;
    VK_CHECK(vkCreateDescriptorPool(_ctx->device, &poolInfo, nullptr, &_descriptorPool));

    // 2. ImGui render pass — loadOp=LOAD, storeOp=STORE, stays COLOR_ATTACHMENT_OPTIMAL
    VkAttachmentDescription colorAtt = {};
    colorAtt.format = swapchainFormat;
    colorAtt.samples = VK_SAMPLE_COUNT_1_BIT;
    colorAtt.loadOp = VK_ATTACHMENT_LOAD_OP_LOAD;
    colorAtt.storeOp = VK_ATTACHMENT_STORE_OP_STORE;
    colorAtt.stencilLoadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
    colorAtt.stencilStoreOp = VK_ATTACHMENT_STORE_OP_DONT_CARE;
    colorAtt.initialLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
    colorAtt.finalLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;

    VkAttachmentReference colorRef = {};
    colorRef.attachment = 0;
    colorRef.layout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;

    VkSubpassDescription subpass = {};
    subpass.pipelineBindPoint = VK_PIPELINE_BIND_POINT_GRAPHICS;
    subpass.colorAttachmentCount = 1;
    subpass.pColorAttachments = &colorRef;

    VkSubpassDependency dep = {};
    dep.srcSubpass = VK_SUBPASS_EXTERNAL;
    dep.dstSubpass = 0;
    dep.srcStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
    dep.dstStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
    dep.srcAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
    dep.dstAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT | VK_ACCESS_COLOR_ATTACHMENT_READ_BIT;

    VkRenderPassCreateInfo rpInfo = {};
    rpInfo.sType = VK_STRUCTURE_TYPE_RENDER_PASS_CREATE_INFO;
    rpInfo.attachmentCount = 1;
    rpInfo.pAttachments = &colorAtt;
    rpInfo.subpassCount = 1;
    rpInfo.pSubpasses = &subpass;
    rpInfo.dependencyCount = 1;
    rpInfo.pDependencies = &dep;
    VK_CHECK(vkCreateRenderPass(_ctx->device, &rpInfo, nullptr, &_renderPass));

    // 3. Per-swapchain framebuffers
    initFramebuffers(swapchainImageViews, swapchainExtent);

    // 4. ImGui context
    IMGUI_CHECKVERSION();
    ImGui::CreateContext();
    ImGui::StyleColorsDark();

    // ⛔ TURN OFF ImGui's DEVELOPER-ERROR OVERLAY. It defaults ON, and it renders
    // INTO THE SHIPPING VIEWER: yeuph has been seeing a red-bordered panel reading
    // "MESSAGE FROM DEAR IMGUI / Programmer error: N visible items with conflicting
    // ID!" plus red outlines on the offending widgets, as though it were a feature
    // of the product (screenshotted 2026-08-02). A duplicate label is a bug for US
    // to fix, not a dialog for the user to read.
    //
    // This is the "disable the warning" HALF of the repair only -- the duplicate
    // labels are fixed at their source (see resolveAgentLinks in Panels.hs: the
    // colliding labels were identical secondlife:///app/agent/<uuid> URLs used as
    // button text). Both halves are needed: this stops a future stray duplicate
    // painting debug chrome over shipping UI.
    ImGui::GetIO().ConfigDebugHighlightIdConflicts = false;

    // UI style: metrics below are SHARED across all themes; colors are theme-driven.
    // (Values are pre-ScaleAllSizes(1.5); effective on-screen size is 1.5x these.)
    // Geometry language: soft rounded corners, hairline window borders, no inner
    // frame borders (hierarchy comes from the tier fills), generous padding.
    ImGuiStyle& style = ImGui::GetStyle();
    style.WindowRounding    = 7.0f;
    style.ChildRounding     = 6.0f;
    style.PopupRounding     = 7.0f;
    style.FrameRounding     = 6.0f;
    style.GrabRounding      = 6.0f;
    style.TabRounding       = 6.0f;
    style.ScrollbarRounding = 9.0f;
    style.WindowBorderSize  = 1.0f;
    style.FrameBorderSize   = 0.0f;
    style.ChildBorderSize   = 0.0f;
    style.PopupBorderSize   = 1.0f;
    style.TabBorderSize     = 0.0f;
    style.WindowPadding     = ImVec2(10, 8);
    style.FramePadding      = ImVec2(8, 3);
    style.ItemSpacing       = ImVec2(6, 4);
    style.ItemInnerSpacing  = ImVec2(6, 4);
    style.CellPadding       = ImVec2(6, 1);
    style.ScrollbarSize     = 12.0f;
    style.GrabMinSize       = 12.0f;
    style.WindowTitleAlign  = ImVec2(0.0f, 0.5f);
    // Bug 2 W3 (lane-DEVFIX 2026-12-07): no ImGui collapse triangle at the top-left. Every titled floating
    // window gets [_] minimize + [ ] maximize / restore next to its X instead (ui_window_chrome.h); the
    // title-bar double-click still minimizes. Set before g_referenceStyle is captured, so a UI-scale change
    // keeps it. Docked tab bars lose ImGui's tab-list triangle with it (their tabs and X stay).
    style.WindowMenuButtonPosition = ImGuiDir_None;
    style.SeparatorTextBorderSize = 2.0f;
    style.DisabledAlpha     = 0.55f;

    // Colors are theme-driven (metrics above are shared). Default theme comes from
    // OPENGIRL_UI_THEME (0=CaliGirl, 1=Cottage Core, 2=Goth Girl); unset => 2 (Goth Girl default).
    { float value=0;std::ifstream saved("ui_frost.txt");if((saved>>value)&&(saved>>std::ws).eof())UiPick::frostPercent=UiFrost::clampPercent(value);else UiPick::frostPercent=UiFrost::kDefaultPercent; }
    // This is the pre-Haskell fallback; the Haskell side re-applies the persisted
    // theme (ui_theme.txt) once the renderer is ready. Live-switchable via
    // renderer_apply_theme(int) with no re-init.
    {
        const char* themeEnv = og_getenv("OPENGIRL_UI_THEME");
        const char* lookEnv = og_getenv("OPENGIRL_THEME_LOOK");   // 0 = the look before 12-27
        UiPick::lookWanted = UiPick::LookWanted(lookEnv, GetCommandLineA());
        OverlaySystem_ApplyTheme(themeEnv ? atoi(themeEnv) : 2);
    }

    // Capture the UNSCALED reference (base metrics + theme colors) BEFORE the
    // baseline scale, so OverlaySystem_SetUiScale can rescale from a clean base
    // (ScaleAllSizes is multiplicative/in-place — never safe to re-call on live).
    g_referenceStyle = style;
    g_referenceStyleCaptured = true;

    // 4K/HiDPI: scale all widget sizes (tabs, padding, rounding) by 1.5x
    // (baseline; equivalent to OverlaySystem_SetUiScale(1.0)). User scale composes as 1.5*s.
    style.ScaleAllSizes(1.5f);
    style.MouseCursorScale = 2.25f * g_uiScale;

    ImGuiIO& io = ImGui::GetIO();
    io.MouseDrawCursor = false;                // #9: Windows composites the default-ON HCURSOR
    io.ConfigFlags |= ImGuiConfigFlags_NavEnableKeyboard;

    // Load the UI font pair (body + semibold for titles/headers).
    //
    // HISTORY (2026-07-03): the old loader looked ONLY in getExeDir()/fonts/,
    // but nothing ever deploys fonts/ next to the exe — so it silently fell
    // through to ImGui's built-in 13px ProggyClean bitmap font. Every "the UI
    // text looks unprofessional" complaint traced back to that. The loader now
    // also checks the CWD (run.bat launches from the repo root) and finally the
    // Windows system fonts, which always exist.
    //
    // Face preference: static Inter pair (drop Inter-Regular.ttf +
    // Inter-SemiBold.ttf into fonts/ to use them) → Segoe UI pair (Windows
    // native, screen-hinted statics) → variable Inter.ttf (no semibold; soft
    // fvar defaults under stb) → ImGui default as the last resort.
    {
        const auto uiFontT0 = std::chrono::steady_clock::now();   // [UI-font] init timing, printed after the sources line
        auto findFont = [](const std::string& dir, const char* name) -> std::string {
            std::string p = dir + name;
            return panelIniFileExists(p) ? p : std::string();
        };
        std::string exeFonts = getExeDir() + "/fonts/";
        std::string cwdFonts = "fonts/";
        const char* windir = og_getenv("WINDIR");
        std::string sysFonts = std::string(windir ? windir : "C:/Windows") + "/Fonts/";

        auto findUiFont = [&](const char* name) -> std::string {
            std::string p = findFont(exeFonts, name);
            if (p.empty()) p = findFont(cwdFonts, name);
            return p;
        };

        std::string bodyPath, semiboldPath;
        std::string interReg = findUiFont("Inter-Regular.ttf");
        std::string interSemi = findUiFont("Inter-SemiBold.ttf");
        if (!interReg.empty()) {
            bodyPath = interReg;
            semiboldPath = interSemi;  // may be empty -> body used for both
        } else {
            std::string segoe = findFont(sysFonts, "segoeui.ttf");
            if (!segoe.empty()) {
                bodyPath = segoe;
                semiboldPath = findFont(sysFonts, "seguisb.ttf");
            } else {
                bodyPath = findUiFont("Inter.ttf");
                if (bodyPath.empty()) bodyPath = findUiFont("NotoSans-Regular.ttf");
            }
        }

        // 13px is ImGui's native design size; the style is scaled 1.5x, so the
        // matching body size is ~20px (13 * 1.5 = 19.5, rounded for crisper stems).
        const float UI_FONT_SIZE = 20.0f;

        // COLOUR EMOJI (lane-ALPHA 2026-11-05; PIN_RENDER, default ON, no switch). The atlas loader is FreeType, and
        // every UI font source except Segoe UI Emoji NAMES stb_truetype itself (FontLoader), so all text rasterizes
        // exactly as before and only the emoji source draws its COLR/CPAL colour layers through FreeType. Not the other
        // way round: a per-source loader with its own LoaderInit (FreeType's) asserts, imgui_draw.cpp:3085
        // ("FIXME-NEWATLAS: Unsupported yet"); stb's has none. Set before the first AddFont (the loader inits with the
        // atlas builder). The "[UI-font] sources:" line below names every source's loader.
        const ImFontLoader* stbLoader = ImFontAtlasGetFontLoaderForStbTruetype();
        io.Fonts->SetFontLoader(ImGuiFreeType::GetFontLoader());
        static const char kEmojiSourceName[] = "seguiemj.ttf (colour)";

        ImFontConfig fontCfg;
        fontCfg.OversampleH = 2;
        fontCfg.OversampleV = 2;
        fontCfg.FontLoader = stbLoader;

        // NO glyph-range filter (owner 09-27, "chat emoji"; 2026-09-30). The atlas is dynamic (ImGui 1.92 with
        // ImGuiBackendFlags_RendererHasTextures): glyphs rasterize on first use, and a range is only a FILTER. The
        // old Latin-only range (0x20-0x24F) drew every other script (Cyrillic, Greek, ...) as '?'.
        //
        // Emoji + symbols: Segoe UI Emoji, then Segoe UI Symbol, are MERGED into each UI font (a merged source only
        // supplies codepoints the fonts before it lack), so a chat line mixes text and emoji in one font. The emoji
        // source draws in colour through FreeType (above); Segoe UI Symbol stays monochrome on stb_truetype. With
        // IMGUI_USE_WCHAR32 (imconfig.h) codepoints above U+FFFF (almost all emoji) reach the atlas at all; with
        // 16-bit ImWchar they all became U+FFFD.
        std::string emojiPath = findFont(sysFonts, "seguiemj.ttf");
        std::string symbolPath = findFont(sysFonts, "seguisym.ttf");

        // CJK (lane-DEVTOOLS 2026-12-04, CJK card; PIN_RENDER init only, default ON, opt-out OPENGIRL_UI_CJK=0).
        // Microsoft YaHei (Han + kana), then Malgun Gothic (Hangul), merge AFTER emoji + symbol, from the user's own
        // Windows fonts: we ship no font file. Each CJK source carries GlyphExcludeRanges = everything but the CJK blocks
        // (cjk_font_pick.h), so it serves CJK codepoints only and never takes over a Latin / Cyrillic / symbol codepoint
        // the sources before it lack. (ImGui 1.92.7 does not filter by GlyphRanges on the dynamic atlas: only the legacy
        // preload reads it.) Han unification: YaHei draws Simplified-Chinese forms, so Japanese text shows Chinese-style
        // kanji (known beta limit; later fix = pick the Han font by system locale). No CJK file found, or the opt-out =
        // today's sources exactly (same merged count, same atlas). Per frame: nothing (a glyph rasterizes on first use).
        const bool cjkOn = CjkFont::enabled(og_getenv("OPENGIRL_UI_CJK"));
        const std::vector<int> cjkPick = CjkFont::pickIfEnabled(og_getenv("OPENGIRL_UI_CJK"),
            [&](const char* file) { return !findFont(sysFonts, file).empty(); });
        static_assert(sizeof(ImWchar) == 4, "CJK exclude ranges reach U+10FFFF: needs IMGUI_USE_WCHAR32 (imconfig.h)");
        static_assert(CjkFont::kCandidateCount == 2, "the [UI-font] line prints cjk= then hangul=");
        ImWchar cjkExclude[CjkFont::kExcludeCount];   // AddFont copies GlyphExcludeRanges (ImMemdup): a local is enough
        for (int i = 0; i < CjkFont::kExcludeCount; ++i) cjkExclude[i] = (ImWchar)CjkFont::kExcludeRanges[i];

        auto mergeFallbacks = [&](const char* which) {
            ImFontConfig mergeCfg = fontCfg;
            mergeCfg.MergeMode = true;
            int merged = 0;
            const char* emojiLoader = "missing";
            if (!emojiPath.empty()) {
                ImFontConfig emojiCfg = mergeCfg;
                emojiCfg.FontLoader = nullptr;   // = the atlas loader, FreeType
                emojiCfg.FontLoaderFlags = ImGuiFreeTypeLoaderFlags_LoadColor;
                ImFormatString(emojiCfg.Name, IM_COUNTOF(emojiCfg.Name), "%s", kEmojiSourceName);
                if (io.Fonts->AddFontFromFileTTF(emojiPath.c_str(), UI_FONT_SIZE, &emojiCfg)) {
                    ++merged;
                    emojiLoader = "FreeType colour";
                } else if (io.Fonts->AddFontFromFileTTF(emojiPath.c_str(), UI_FONT_SIZE, &mergeCfg)) {
                    ++merged;   // FreeType could not open it: today's monochrome stb merge
                    emojiLoader = "stb_truetype (FreeType failed)";
                }
            }
            if (!symbolPath.empty() && io.Fonts->AddFontFromFileTTF(symbolPath.c_str(), UI_FONT_SIZE, &mergeCfg)) ++merged;
            // CJK sources last, on stb_truetype like every text source (mergeCfg), font bytes shared across merges.
            std::string cjkState[CjkFont::kCandidateCount];
            for (int i = 0; i < CjkFont::kCandidateCount; ++i) cjkState[i] = cjkOn ? "missing" : "off";
            size_t cjkCpuBytes = 0;
            for (int idx : cjkPick) {
                const CjkFont::Candidate& cand = CjkFont::kCandidates[idx];
                const std::string path = sysFonts + cand.file;
                std::vector<unsigned char>* bytes = cjkFontBytes(idx, path);
                bool ok = false;
                if (bytes) {
                    ImFontConfig cjkCfg = mergeCfg;
                    cjkCfg.FontDataOwnedByAtlas = false;
                    cjkCfg.FontNo = cand.faceIndex;
                    cjkCfg.GlyphExcludeRanges = cjkExclude;
                    ImFormatString(cjkCfg.Name, IM_COUNTOF(cjkCfg.Name), "%s", cand.file);
                    ok = io.Fonts->AddFontFromMemoryTTF(bytes->data(), (int)bytes->size(), UI_FONT_SIZE, &cjkCfg) != nullptr;
                    cjkCpuBytes += bytes->size();
                }
                if (ok) ++merged;
                cjkState[idx] = ok ? path : path + " (load failed)";
            }
            fprintf(stdout, "[UI-font] %s: merged %d fallback font(s) (emoji=%s [%s], symbol=%s, cjk=%s, hangul=%s; "
                            "cjkCpuBytes=%zu = %.1f MiB CPU, shared by all merges)\n", which, merged,
                    emojiPath.empty() ? "missing" : emojiPath.c_str(), emojiLoader,
                    symbolPath.empty() ? "missing" : symbolPath.c_str(), cjkState[0].c_str(), cjkState[1].c_str(),
                    cjkCpuBytes, (double)cjkCpuBytes / (1024.0 * 1024.0));
        };

        ImFont* body = bodyPath.empty() ? nullptr
            : io.Fonts->AddFontFromFileTTF(bodyPath.c_str(), UI_FONT_SIZE, &fontCfg);
        if (body) {
            fprintf(stdout, "[UI-font] body: %s @ %.0fpx\n", bgMaskUserPath(bodyPath).c_str(), UI_FONT_SIZE);
        } else {
            fprintf(stderr, "[UI-font] NO usable font found (tried exe fonts/, ./fonts/, %s) — "
                    "falling back to ImGui default bitmap font.\n", sysFonts.c_str());
            // The no-template defaults (PixelSnapH) with stb named, so the fallback draws as it always did.
            ImFontConfig defaultCfg;
            defaultCfg.PixelSnapH = true;
            defaultCfg.FontLoader = stbLoader;
            body = io.Fonts->AddFontDefault(&defaultCfg);
        }
        mergeFallbacks("body");   // merges into the font added last = body
        ImFont* semibold = nullptr;
        if (!semiboldPath.empty())
            semibold = io.Fonts->AddFontFromFileTTF(semiboldPath.c_str(), UI_FONT_SIZE, &fontCfg);
        if (semibold) {
            fprintf(stdout, "[UI-font] semibold: %s @ %.0fpx\n", bgMaskUserPath(semiboldPath).c_str(), UI_FONT_SIZE);
            mergeFallbacks("semibold");
        }
        g_uiFontBody = body;
        g_uiFontSemibold = semibold ? semibold : body;

        // E5 (Envy [165c1e]): every font source and its loader, once. Only the emoji source may run on the atlas
        // loader (FreeType); any other source without stb named is a hard error line, so a future AddFont cannot
        // quietly change how text rasterizes.
        std::string srcLine = "[UI-font] sources (atlas loader ";
        srcLine += io.Fonts->FontLoader && io.Fonts->FontLoader->Name ? io.Fonts->FontLoader->Name : "?";
        srcLine += "):";
        int notStb = 0;
        for (const ImFontConfig& src : io.Fonts->Sources) {
            const ImFontLoader* l = src.FontLoader ? src.FontLoader : io.Fonts->FontLoader;
            const bool emojiSrc = strcmp(src.Name, kEmojiSourceName) == 0;
            srcLine += " ";
            srcLine += src.Name;
            srcLine += "=";
            srcLine += l && l->Name ? l->Name : "?";
            if (src.FontLoader != stbLoader && !emojiSrc) ++notStb;
        }
        fprintf(stdout, "%s\n", srcLine.c_str());
        // CJK card (Envy READ c): the CJK font read happens here, at UI init, so its cost is a load-time number.
        fprintf(stdout, "[UI-font] init: %.1f ms for the whole UI font setup (CJK file read %.1f ms, cjk=%s)\n",
                std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - uiFontT0).count(),
                g_cjkReadMs, cjkOn ? (cjkPick.empty() ? "no-file" : "on") : "off");
        if (notStb > 0)
            fprintf(stderr, "[UI-font] ERROR: %d font source(s) without stb_truetype named (only the emoji source may use "
                            "the atlas loader): text would rasterize differently\n", notStb);
    }
    io.ConfigFlags |= ImGuiConfigFlags_DockingEnable;

    // 4b. Panel layout durability: stable absolute ini path + first-use seed.
    // AFTER DockingEnable (the dock nodes in the file are only meaningful with
    // docking on) and BEFORE the first NewFrame() -- see panelIniInstall above.
    panelIniInstall(io);

    // 5. Win32 backend
    ImGui_ImplWin32_Init((HWND)windowHandle);
    initViewerCursor((HWND)windowHandle);

    // Disable multi-viewport — we only need in-window docking, not multiple OS windows.
    // Win32 backend auto-sets PlatformHasViewports which triggers a Vulkan surface assert.
    io.BackendFlags &= ~ImGuiBackendFlags_PlatformHasViewports;

    // 6. Vulkan backend
    ImGui_ImplVulkan_InitInfo initInfo = {};
    initInfo.ApiVersion = VK_API_VERSION_1_2;
    initInfo.Instance = _ctx->instance;
    initInfo.PhysicalDevice = _ctx->physicalDevice;
    initInfo.Device = _ctx->device;
    initInfo.QueueFamily = _ctx->graphicsQueueFamily;
    initInfo.Queue = _ctx->graphicsQueue;
    initInfo.DescriptorPool = _descriptorPool;
    initInfo.MinImageCount = 2;
    initInfo.ImageCount = static_cast<uint32_t>(swapchainImageViews.size());
    initInfo.PipelineInfoMain.RenderPass = _renderPass;
    initInfo.PipelineInfoMain.MSAASamples = VK_SAMPLE_COUNT_1_BIT;
    ImGui_ImplVulkan_Init(&initInfo);
    _detachedBackendState = ImGui_ImplVulkan_GetDetachedState();

    // 7. Secondary command buffer pool for overlay caching
    VkCommandPoolCreateInfo poolCI = {};
    poolCI.sType = VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO;
    poolCI.flags = VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT;
    poolCI.queueFamilyIndex = _ctx->graphicsQueueFamily;
    VK_CHECK(vkCreateCommandPool(_ctx->device, &poolCI, nullptr, &_secondaryPool));

    VkCommandBufferAllocateInfo allocCI = {};
    allocCI.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO;
    allocCI.commandPool = _secondaryPool;
    allocCI.level = VK_COMMAND_BUFFER_LEVEL_SECONDARY;
    allocCI.commandBufferCount = MAX_OVERLAY_FRAMES;
    VK_CHECK(vkAllocateCommandBuffers(_ctx->device, &allocCI, _secondaryCmdBuf));
    for (uint32_t i = 0; i < MAX_OVERLAY_FRAMES; i++)
        _secondaryValid[i] = false;

    _initialized = true;
    fprintf(stdout, "ImGui initialized (Vulkan + Win32 backend).\n");
}

void OverlaySystem::initFramebuffers(const std::vector<VkImageView>& swapchainImageViews,
                                      VkExtent2D swapchainExtent) {
    _framebuffers.resize(swapchainImageViews.size());
    for (size_t i = 0; i < swapchainImageViews.size(); i++) {
        VkFramebufferCreateInfo fbInfo = {};
        fbInfo.sType = VK_STRUCTURE_TYPE_FRAMEBUFFER_CREATE_INFO;
        fbInfo.renderPass = _renderPass;
        fbInfo.attachmentCount = 1;
        fbInfo.pAttachments = &swapchainImageViews[i];
        fbInfo.width = swapchainExtent.width;
        fbInfo.height = swapchainExtent.height;
        fbInfo.layers = 1;
        VK_CHECK(vkCreateFramebuffer(_ctx->device, &fbInfo, nullptr, &_framebuffers[i]));
    }
}

void OverlaySystem::recreateFramebuffers(const std::vector<VkImageView>& swapchainImageViews,
                                          VkExtent2D swapchainExtent) {
    releaseFramebuffers();
    initFramebuffers(swapchainImageViews, swapchainExtent);
}

void OverlaySystem::releaseFramebuffers() {
    if (!_ctx) return;
    for (auto fb : _framebuffers) {
        if (fb != VK_NULL_HANDLE) vkDestroyFramebuffer(_ctx->device, fb, nullptr);
    }
    _framebuffers.clear();
}

// PANEL TAB MEMORY ACROSS THE LOADING GAP (owner 2026-09-29: "which tab was in
// front resets on TP").  During a TP only the loading window is submitted, so every
// docked tab set collapses and re-forms; ImGui then selects whichever tab arrives
// last (AutoSelectNewTabs), not the one the user had in front.  We remember each
// dock node's selected tab while it holds >= 2 tabs, and after a gap of >= 20
// rendered frames with no such node we re-assert the remembered tab for 90 frames
// (a real mouse click cancels the re-assert so the user always wins).
static void panelTabMemoryUpdate() {
    static std::map<ImGuiID, ImGuiID> saved;
    static int gapFrames = 0;
    static int restoreLeft = 0;
    ImGuiContext& g = *ImGui::GetCurrentContext();
    const ImVector<ImGuiStoragePair>& nodes = g.DockContext.Nodes.Data;
    auto liveTabNode = [&](int i) -> ImGuiDockNode* {
        ImGuiDockNode* n = (ImGuiDockNode*)nodes[i].val_p;
        if (!n || !n->TabBar || n->Windows.Size < 2 || n->LastFrameActive != g.FrameCount) return nullptr;
        return n;
    };
    int active = 0;
    for (int i = 0; i < nodes.Size; i++) if (liveTabNode(i)) active++;
    if (active == 0) {
        if (gapFrames < 100000) gapFrames++;
        return;
    }
    if (gapFrames >= 20 && !saved.empty()) {
        restoreLeft = 90;
        fprintf(stdout, "[PANELTAB] restoring selected tabs after %d-frame gap (%d nodes remembered)\n",
                gapFrames, (int)saved.size());
        fflush(stdout);
    } else if (restoreLeft > 0) {
        if (ImGui::IsMouseClicked(0)) restoreLeft = 0; else restoreLeft--;
    }
    gapFrames = 0;
    for (int i = 0; i < nodes.Size; i++) {
        ImGuiDockNode* n = liveTabNode(i);
        if (!n) continue;
        ImGuiTabBar* tb = n->TabBar;
        if (restoreLeft > 0) {
            auto it = saved.find(n->ID);
            if (it != saved.end() && tb->SelectedTabId != it->second &&
                ImGui::TabBarFindTabByID(tb, it->second) != nullptr)
                tb->SelectedTabId = tb->NextSelectedTabId = n->SelectedTabId = it->second;
        } else if (tb->SelectedTabId != 0) {
            saved[n->ID] = tb->SelectedTabId;
        }
    }
}

void OverlaySystem::beginFrame() {
    if (!_initialized) return;
    _hasExternalUI = false;
    ImGui_ImplVulkan_NewFrame();
    ImGui_ImplWin32_NewFrame();
    UiPick::BeginFrostFrame();
    ImGui::NewFrame();

    // [UI-INI] I1: ImGui's save timer fired inside NewFrame (dirty + IniSavingRate). Build the text here = PIN_RENDER
    // (the ImGui thread owns the settings); the copy goes to the writer thread = FREE. No file I/O on this thread.
    if (g_panelIniWriter) {
        ImGuiIO& iniIo = ImGui::GetIO();
        if (iniIo.WantSaveIniSettings) {
            size_t n = 0;
            const char* text = ImGui::SaveIniSettingsToMemory(&n);
            g_panelIniWriter->post(std::string(text, n));
            iniIo.WantSaveIniSettings = false;
        }
    }

    // F8 belongs to the floating-text toggle (Haskell WndProc); the theme is picked in
    // Preferences > Graphics.  The old F8 theme-cycle hotkey was removed so one key never does both.

    // BLINK-CATCHER frame-number overlay. Drawn HERE, engine-side, on the foreground draw
    // list -- NOT through the Haskell [UICmd] path, which rebuilds only every 5th frame
    // (Frame/PanelSubmit.hs) and would therefore burn a STALE frame number into 4 of every
    // 5 captured images. PIN_RENDER.
    //
    // Gated on _enabled so Shift+F1 and the picture keys (F6, F7, F10: Viewer.UiHidden) hide the banner
    // along with the rest of the UI -- a face-pic must not come out with a diagnostic
    // caption across it. The RING KEEPS RECORDING regardless; only the burned-in number
    // goes away, and the filename carries it anyway.
    if (_enabled) blink::DrawOverlay();

    // ARM LABEL — deliberately NOT gated on _enabled. The owner gates A/B arms live from
    // the screen, and on 2026-08-17 he reported the lamp "oscillating again" on what was
    // the NEGCTL arm; an unlabelled control arm costs his eyes, not just time. It is
    // silent unless an arm is non-default, so it cannot caption a normal session.
    blink::DrawArmLabel();

    // Full-viewport dockspace — any window can be docked by dragging.
    // Must be called right after NewFrame(), before any Begin() calls.
    //
    // Inlined replica of ImGui::DockSpaceOverViewport (imgui.cpp ~20494) with ONE
    // change: the dockspace host window's top edge is inset down to just under the
    // Haskell status bar, so panels docked to the left/right begin BELOW the status
    // bar instead of sliding up underneath it (yeuph 2026-06-20). The host window
    // label ("WindowOverViewport_%08X") and GetID("DockSpace") are kept IDENTICAL to
    // the stock call, so existing saved dock layouts (imgui.ini) are preserved and
    // simply re-fit into the reduced area — no re-docking needed.
    //
    // g_dockTopReserve is the status-bar height to reserve below the menu bar. It is
    // set EACH FRAME by the Haskell side via renderer_set_dock_top_inset:
    //   status-bar visible -> status-bar height (= 24*uiScale = 36px)
    //   status-bar hidden  -> 0 (no reserve; panels return to just under the menu bar)
    // The dock host is inset DOWN from the work-area top (which already excludes the
    // menu bar) by this reserve, so docked panels begin exactly at the status-bar
    // bottom regardless of the real menu-bar height.
    // (yeuph 2026-06-20: the status bar is toggleable; docked panels must follow.)
    {
        const ImGuiViewport* viewport = ImGui::GetMainViewport();
        // A theme with floating pieces at the top: Haskell adds the status row's height to this, so it is moved by
        // what that row really takes (UiLook::TopShift; 0 in every other theme).
        const float topShift = UiLook::TopShift(g_dockTopReserve);
        g_workAreaTopY = viewport->WorkPos.y + topShift;  // published to Haskell for status-bar placement

        ImVec2 hostPos  = viewport->WorkPos;
        ImVec2 hostSize = viewport->WorkSize;
        // Reserve exactly the status bar's ACTUAL rendered height (measured from the
        // previous frame) so docked panels meet its bottom edge with no overlap,
        // regardless of font/padding. g_dockTopReserve is the shown/hidden flag
        // (0 = hidden) plus a first-frame fallback before the window exists.
        float reserve = 0.0f;
        if (g_dockTopReserve > 0.0f) {
            ImGuiWindow* sb = ImGui::FindWindowByName("##statsbar");
            reserve = (sb && sb->WasActive && sb->Size.y > 0.0f) ? sb->Size.y : g_dockTopReserve;
            if (UiLook::HasPieces()) reserve = g_dockTopReserve + topShift;
        }
        if (reserve > 0.0f) { hostPos.y += reserve; hostSize.y -= reserve; }

        // Reserve the bottom toolbar's height (measured from "##toolbar" last frame)
        // so docked panels sit ABOVE it, not behind it. g_dockBottomReserve is the
        // shown/hidden flag (0 = hidden) plus a first-frame fallback. (yeuph 2026-06-21)
        float bottomReserve = 0.0f;
        if (g_dockBottomReserve > 0.0f) {
            ImGuiWindow* tb = ImGui::FindWindowByName("##toolbar");
            // 2px LESS than the bar's measured height: the bar renders 1px past
            // the screen edge (overscan) and sub-pixel rounding varies per scale,
            // so an exact-meet reserve leaves a world-colored sliver between the
            // docked panels and the bar. Tucking the dock area slightly BEHIND
            // the opaque bar guarantees contact on any monitor (yeuph 2026-07-04).
            bottomReserve = (tb && tb->WasActive && tb->Size.y > 0.0f) ? (tb->Size.y - 2.0f)
                                                                       : g_dockBottomReserve;
        }
        if (bottomReserve > 0.0f) hostSize.y -= bottomReserve;

        ImGui::SetNextWindowPos(hostPos);
        ImGui::SetNextWindowSize(hostSize);
        ImGui::SetNextWindowViewport(viewport->ID);

        ImGuiWindowFlags host_flags =
              ImGuiWindowFlags_NoTitleBar | ImGuiWindowFlags_NoCollapse
            | ImGuiWindowFlags_NoResize  | ImGuiWindowFlags_NoMove
            | ImGuiWindowFlags_NoDocking | ImGuiWindowFlags_NoBringToFrontOnFocus
            | ImGuiWindowFlags_NoNavFocus | ImGuiWindowFlags_NoBackground;  // PassthruCentralNode

        char label[40];
        ImFormatString(label, IM_COUNTOF(label), "WindowOverViewport_%08X", viewport->ID);

        ImGui::PushStyleVar(ImGuiStyleVar_WindowRounding, 0.0f);
        ImGui::PushStyleVar(ImGuiStyleVar_WindowBorderSize, 0.0f);  // (yeuph 2026-06-21: dock-area demarcation border tried + reverted; he disliked it)
        ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding, ImVec2(0.0f, 0.0f));
        ImGui::Begin(label, nullptr, host_flags);
        ImGui::PopStyleVar(3);

        const ImGuiID dockspace_id = ImGui::GetID("DockSpace");
        // Bug 2 W1 (lane-DEVFIX 2026-12-07): the flags live in ui_dockspace_policy.h (the selftest drives the
        // same constant): PassthruCentralNode + NoDockingOverCentralNode, so no panel can dock over the world.
        ImGui::DockSpace(dockspace_id, ImVec2(0.0f, 0.0f), UiDockspace::kMainFlags);
        // Bug 2 W2: a window an OLD layout file saved inside the world's node floats again, at its declared
        // size, centred on the world (the flag above only stops new drops). ui_window_chrome.h. PIN_RENDER.
        UiChrome::evictCentralNode(dockspace_id);

        // Docked-panel-aware view centering (yeuph 2026-06-20 X; G2 2026-12-13 X and Y): publish the
        // central (world) node's rect, window-relative. The viewer turns it into the lens shifts
        // (Viewer.GUI.ViewRect: s = 1 - (2c + size)/full on each axis) and pushes them back.
        {
            ImGuiDockNode* central = ImGui::DockBuilderGetCentralNode(dockspace_id);
            if (central && central->Size.x > 1.0f && central->Size.y > 1.0f) {
                g_centralRect[0] = central->Pos.x - viewport->Pos.x;
                g_centralRect[1] = central->Pos.y - viewport->Pos.y;
                g_centralRect[2] = central->Size.x;
                g_centralRect[3] = central->Size.y;
            } else {
                for (int i = 0; i < 4; ++i) g_centralRect[i] = 0.0f;
            }
        }
        ImGui::End();
    }
}

void OverlaySystem::recordFrameTime(float frameTimeMs) {
    std::lock_guard<std::mutex> lock(_frameStatsMutex);
    _frameTimeHistory[_fpsHistoryHead] = frameTimeMs;
    _fpsHistoryHead = (_fpsHistoryHead + 1) % FPS_HISTORY_SIZE;
    if (_fpsHistoryCount < FPS_HISTORY_SIZE) _fpsHistoryCount++;
}

void OverlaySystem::emitContent() {
    if (!_initialized) return;

    FrameStats frameStats;
    float frameTimeHistory[FPS_HISTORY_SIZE];
    uint32_t fpsHistoryHead;
    uint32_t fpsHistoryCount;
    {
        std::lock_guard<std::mutex> lock(_frameStatsMutex);
        frameStats = _frameStats;
        memcpy(frameTimeHistory, _frameTimeHistory, sizeof(frameTimeHistory));
        fpsHistoryHead = _fpsHistoryHead;
        fpsHistoryCount = _fpsHistoryCount;
    }

    // A1 step-4b MEASUREMENT (OPENGIRL_FPS_PANEL_LOG=1, default-off): log the EXACT
    // engine-panel FPS percentiles (avg / 1% low / 0.1% low) to stdout so a
    // telemetry-OFF replay reports the same numbers the on-screen Engine panel
    // shows — WITHOUT the heavy PERF_LOG path. Runs BEFORE the _enabled (F1)
    // early-return below, so it works headless. Same window (600) + same formula
    // as the panel. Pure measurement scaffolding — emits nothing unless gated on.
    {
        static int s_fpsLogMode = -1;
        static uint64_t s_fpsLogTick = 0;
        if (s_fpsLogMode < 0) {
            const char* e = og_getenv("OPENGIRL_FPS_PANEL_LOG");
            s_fpsLogMode = (e && e[0] == '1') ? 1 : 0;
        }
        s_fpsLogTick++;
        if (s_fpsLogMode == 1 && fpsHistoryCount > 0 && (s_fpsLogTick % 60 == 0)) {
            uint32_t n = fpsHistoryCount;
            float sortedFt[FPS_HISTORY_SIZE];
            for (uint32_t i = 0; i < n; i++) {
                uint32_t idx = (fpsHistoryHead + FPS_HISTORY_SIZE - n + i) % FPS_HISTORY_SIZE;
                sortedFt[i] = frameTimeHistory[idx];
            }
            std::sort(sortedFt, sortedFt + n);
            double sumMs = 0.0;
            for (uint32_t i = 0; i < n; i++) sumMs += sortedFt[i];
            double avgMs = sumMs / n;
            float avgFps = (avgMs > 0.001) ? static_cast<float>(1000.0 / avgMs) : 0.0f;
            uint32_t oneCount = (n + 99) / 100;
            double sum1 = 0.0;
            for (uint32_t i = n - oneCount; i < n; i++) sum1 += sortedFt[i];
            float oneLow = (sum1 > 0.0) ? static_cast<float>(1000.0 / (sum1 / oneCount)) : 0.0f;
            uint32_t ptOneCount = (n + 999) / 1000;
            double sum01 = 0.0;
            for (uint32_t i = n - ptOneCount; i < n; i++) sum01 += sortedFt[i];
            float ptOneLow = (sum01 > 0.0) ? static_cast<float>(1000.0 / (sum01 / ptOneCount)) : 0.0f;
            printf("[FPS-PANEL] tick=%llu engFrame=%llu n=%u avg=%.2f 1%%=%.2f 0.1%%=%.2f (worstMs=%.1f)\n",
                   (unsigned long long)s_fpsLogTick,
                   (unsigned long long)frameStats.frameNumber,
                   n, avgFps, oneLow, ptOneLow, sortedFt[n - 1]);
            fflush(stdout);
        }
    }

    // P14: Login panel takes priority over debug overlay when visible.
    // Login renders regardless of _enabled (F1 toggle) — it is not a debug overlay.
    if (ImGuiLogin_IsVisible()) {
        ImGuiLogin_Render();
        return;
    }

    // Debug stats only render when overlay is enabled (F1 toggle)
    if (!_enabled) return;

    const auto& s = frameStats;

    ImGui::SetNextWindowPos(ImVec2(10, 10), ImGuiCond_FirstUseEver);
    // FG1: Engine uses the same optional panel frost as every other window.
    ImGui::Begin("Engine", nullptr, ImGuiWindowFlags_AlwaysAutoResize | ImGuiWindowFlags_NoFocusOnAppearing);
    if(UiFrostObserve::enabled()){
        const auto lo=ImGui::GetWindowPos(),size=ImGui::GetWindowSize();
        UiFrostObserve::rect(1,lo,ImVec2(lo.x+size.x,lo.y+size.y),UiPick::frostPercent,!ImGui::IsWindowCollapsed());
    }

    // Compute FPS percentiles from ring buffer
    float avgFps = s.fps;
    float onePercentLow = 0.0f;
    float pointOneLow = 0.0f;
    if (fpsHistoryCount > 0) {
        // Copy and sort frame times (ascending: fastest first, slowest last)
        uint32_t n = fpsHistoryCount;
        float sorted[FPS_HISTORY_SIZE];
        for (uint32_t i = 0; i < n; i++) {
            uint32_t idx = (fpsHistoryHead + FPS_HISTORY_SIZE - n + i) % FPS_HISTORY_SIZE;
            sorted[i] = frameTimeHistory[idx];
        }
        std::sort(sorted, sorted + n);

        // Average FPS from ring buffer (more stable than instantaneous)
        double sumMs = 0.0;
        for (uint32_t i = 0; i < n; i++) sumMs += sorted[i];
        double avgMs = sumMs / n;
        avgFps = (avgMs > 0.001f) ? static_cast<float>(1000.0 / avgMs) : 0.0f;

        // 1% low: average of the HIGHEST (worst) 1% of frame times
        uint32_t oneCount = (n + 99) / 100;
        double sum1 = 0.0;
        for (uint32_t i = n - oneCount; i < n; i++) sum1 += sorted[i];
        double oneMs = sum1 / oneCount;
        onePercentLow = (oneMs > 0.001) ? static_cast<float>(1000.0 / oneMs) : 0.0f;

        // 0.1% low: average of the HIGHEST (worst) 0.1% of frame times
        uint32_t ptOneCount = (n + 999) / 1000;
        double sum01 = 0.0;
        for (uint32_t i = n - ptOneCount; i < n; i++) sum01 += sorted[i];
        double ptOneMs = sum01 / ptOneCount;
        pointOneLow = (ptOneMs > 0.001) ? static_cast<float>(1000.0 / ptOneMs) : 0.0f;
    }
    ImGui::Text("FPS: %.1f  1%%: %.1f  0.1%%: %.1f", avgFps, onePercentLow, pointOneLow);
    ImGui::Text("Frame: %.2f ms", s.frameTimeMs);
    ImGui::Text("Draws: %u opaque, %u transparent, %u skinned",
                s.drawCallsOpaque, s.drawCallsTransparent, s.drawCallsSkinned);
    ImGui::Text("Batches: %u opaque, %u shadow  HiZ: %u opq, %u ter, %u trn",
                s.batchCountOpaque, s.batchCountShadow, s.hizCulled, s.hizCulledTerrain, s.hizCulledTransparent);
    ImGui::Text("Frame #: %llu", (unsigned long long)s.frameNumber);

    if (s.gpuTiming.valid) {
        ImGui::Separator();
        ImGui::Text("GPU (ms): shadow %.1f  gbuf %.1f  light %.1f",
                    s.gpuTiming.shadowMs, s.gpuTiming.gbufferMs, s.gpuTiming.lightingMs);
        ImGui::Text("  bloom %.1f  comp %.1f  total %.1f",
                    s.gpuTiming.bloomMs, s.gpuTiming.compositeMs, s.gpuTiming.totalGpuMs);
    }

    if (s.cpuTiming.valid) {
        ImGui::Separator();
        ImGui::Text("CPU (ms): begin %.1f  submit %.1f  end %.1f",
                    s.cpuTiming.shimBeginMs, s.cpuTiming.shimSubmitMs, s.cpuTiming.shimEndMs);
        ImGui::Text("  fence %.1f  ssbo %.1f  record %.1f  engine %.1f",
                    s.cpuTiming.fenceWaitMs, s.cpuTiming.ssboUpdateMs,
                    s.cpuTiming.cmdRecordMs, s.cpuTiming.totalEngineMs);
        // P12e-mt: Multi-threaded command recording timing
        if (s.cpuTiming.mtEnabled) {
            ImGui::Text("  MT record: %.2f ms (parallel)", s.cpuTiming.mtCmdRecordParallelMs);
        } else {
            ImGui::Text("  MT record: %.2f ms (serial)", s.cpuTiming.mtCmdRecordSerialMs);
        }
        // P12e-perf: Sub-breakdown of cmdRecordMs
        ImGui::Text("  RG build %.1f  texCopy %.1f  overhead %.1f  imgui %.1f",
                    s.cpuTiming.renderGraphBuildMs, s.cpuTiming.textureCopyMs,
                    s.cpuTiming.parallelOverheadMs, s.cpuTiming.imguiMs);
        ImGui::Text("  UI %.1f  acq %.1f  qSub %.1f  qPrs %.1f  occH %u",
                    s.cpuTiming.uiPassMs, s.cpuTiming.acquireMs,
                    s.cpuTiming.queueSubmitMs, s.cpuTiming.queuePresentMs,
                    s.cpuTiming.occlusionHistorySize);
    }

    ImGui::Separator();
    ImGui::Text("Tex: %u  Mat: %u  Buf: %u",
                s.resources.texturesAllocated, s.resources.materialsAllocated,
                s.resources.buffersAllocated);
    ImGui::Text("Desc: %u / %u", s.resources.descriptorSetsUsed, s.resources.descriptorSetsMax);
    {
        // Live VRAM (device-local heaps) via VK_EXT_memory_budget. Color-coded so
        // "are we at the limit" is readable at a glance.
        uint32_t vU = 0, vB = 0, vH = 0, vHC = 0;
        Renderer_QueryVRAMStats(&vU, &vB, &vH, &vHC);
        if (vB > 0) {
            float pct = 100.0f * (float)vU / (float)vB;
            ImVec4 col = (pct >= 90.0f) ? ImVec4(1.0f, 0.3f, 0.3f, 1.0f)
                       : (pct >= 75.0f) ? ImVec4(1.0f, 0.8f, 0.2f, 1.0f)
                                        : ImVec4(0.4f, 1.0f, 0.4f, 1.0f);
            // Theme-adaptive legibility (same rule as renderer_c_api's
            // UI_COLOR_TEXT): bright status colors were authored for dark
            // panels — on light themes remap to a darker same-hue tone.
            {
                const ImVec4& bg = ImGui::GetStyleColorVec4(ImGuiCol_WindowBg);
                float bgLum = 0.2126f*bg.x + 0.7152f*bg.y + 0.0722f*bg.z;
                float txLum = 0.2126f*col.x + 0.7152f*col.y + 0.0722f*col.z;
                if (bgLum > 0.45f && txLum > 0.45f) {
                    float k = 0.40f / (txLum + 1e-3f);
                    col.x *= k; col.y *= k; col.z *= k;
                }
            }
            ImGui::TextColored(col, "VRAM: %u / %u MB (%.0f%%)  host %u MB", vU, vB, pct, vH);
        } else {
            ImGui::Text("VRAM: %u MB  host %u MB", vU, vH);
        }
    }

    bool hasWarnings = s.warnings.transformOverflow || s.warnings.jointOverflow ||
                       s.warnings.lightOverflow || s.warnings.descriptorPoolFull;
    if (hasWarnings) {
        ImGui::Separator();
        ImGui::PushStyleColor(ImGuiCol_Text, ImVec4(1.0f, 0.3f, 0.3f, 1.0f));
        if (s.warnings.transformOverflow)
            ImGui::Text("TRANSFORM OVERFLOW (%u)", s.warnings.transformsUsed);
        if (s.warnings.jointOverflow)
            ImGui::Text("JOINT OVERFLOW (%u)", s.warnings.jointsUsed);
        if (s.warnings.descriptorPoolFull)
            ImGui::Text("DESCRIPTOR POOL FULL");
        ImGui::PopStyleColor();
    }

    ImGui::Separator();
    ImGui::TextDisabled("Shift+F1 to toggle");
    ImGui::End();
}

bool OverlaySystem::prepareFrost(ImDrawData* data,VkCommandBuffer cmd,VkImage image,VkFormat format,VkExtent2D extent,uint32_t slot,float percent){
 bool panels=false;
 if(data)for(auto* list:data->CmdLists)for(const auto& draw:list->CmdBuffer)
  panels=panels||draw.GetTexID()==UiPick::frostTextureId;
 const auto texture=_frost.record(_ctx,cmd,image,format,extent,slot,percent,panels);
 if(!UiPick::ResolveFrostMarkers(data,(ImTextureID)texture)){
  std::fprintf(stderr,"ASSERTION FAILED: FG1 unresolved frost marker; overlay refused before Vulkan binding\n");
  return false;
 }
 return true;
}
void OverlaySystem::render(VkCommandBuffer cmd, uint32_t imageIndex, VkExtent2D swapchainExtent,VkImage image,VkFormat format,uint32_t frameSlot) {
    if (!_initialized) return;
    // shouldRender() already gates the call to this function — always finalize ImGui here.
    updateViewerCursorShape();
    panelTabMemoryUpdate();
    ImGui::Render();
    if(!prepareFrost(ImGui::GetDrawData(),cmd,image,format,swapchainExtent,frameSlot,UiPick::FrostFramePercent()))return;
    VkRenderPassBeginInfo rpInfo = {};
    rpInfo.sType = VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO;
    rpInfo.renderPass = _renderPass;
    rpInfo.framebuffer = _framebuffers[imageIndex];
    rpInfo.renderArea.extent = swapchainExtent;
    vkCmdBeginRenderPass(cmd, &rpInfo, VK_SUBPASS_CONTENTS_INLINE);
    ImGui_ImplVulkan_RenderDrawData(ImGui::GetDrawData(), cmd);
    vkCmdEndRenderPass(cmd);
}

std::shared_ptr<OverlayDrawData> OverlaySystem::finishAndClone() {
    if (!_initialized) return {};
    updateViewerCursorShape();
    panelTabMemoryUpdate();
    ImGui::Render();
    const ImDrawData* source = ImGui::GetDrawData();
    if (!source || !source->Valid) return {};

    // Texture creation/updates are context-affine too. Resolve them before reading
    // TexRef so the clone carries final Vulkan descriptor-set IDs only.
    std::lock_guard<std::mutex> backendLock(_backendMutex);
    if (source->Textures)
        for (ImTextureData* texture : *source->Textures)
            if (texture->Status != ImTextureStatus_OK) {
                const ImTextureStatus before = texture->Status;
                _ctx->withQueue([&] {
                    ImGui_ImplVulkan_UpdateTexture(texture);
                    return VK_SUCCESS;
                });
                uiAtlasWitness(*source->Textures, texture, before);   // [UI-atlas]: create / destroy events only
            }

    // Arbitrary callbacks may capture caller/context-owned state. Only the backend's
    // sentinel reset callback has well-defined detached replay semantics.
    for (const ImDrawList* list : source->CmdLists)
        for (const ImDrawCmd& cmd : list->CmdBuffer)
            if (cmd.UserCallback && cmd.UserCallback != ImDrawCallback_ResetRenderState) {
                fprintf(stderr, "[ENGTHR] detached ImGui clone rejected unsupported arbitrary callback\n");
                return {};
            }

    auto clone = std::shared_ptr<OverlayDrawData>(new OverlayDrawData());
    clone->_impl->frostPercent=UiPick::FrostFramePercent();
    ImDrawData& dst = clone->_impl->drawData;
    dst.Valid = source->Valid;
    dst.TotalIdxCount = source->TotalIdxCount;
    dst.TotalVtxCount = source->TotalVtxCount;
    dst.DisplayPos = source->DisplayPos;
    dst.DisplaySize = source->DisplaySize;
    dst.FramebufferScale = source->FramebufferScale;
    dst.OwnerViewport = nullptr;
    dst.Textures = nullptr;
    clone->_impl->drawLists.reserve(source->CmdLists.Size);
    for (const ImDrawList* sourceList : source->CmdLists) {
        std::unique_ptr<ImDrawList> list(sourceList->CloneOutput());
        for (ImDrawCmd& cmd : list->CmdBuffer) {
            const ImTextureID stableId = cmd.GetTexID();
            cmd.TexRef = ImTextureRef(stableId);
            cmd.UserCallbackData = nullptr; // reset-state carries no payload
            cmd.UserCallbackDataSize = 0;
            cmd.UserCallbackDataOffset = -1;
        }
        dst.CmdLists.push_back(list.get());
        clone->_impl->drawLists.push_back(std::move(list));
    }
    dst.CmdListsCount = dst.CmdLists.Size;
    return clone;
}

void OverlaySystem::renderDetached(const std::shared_ptr<OverlayDrawData>& drawData,
                                   VkCommandBuffer cmd, uint32_t imageIndex,
                                   VkExtent2D swapchainExtent, uint32_t frameSlot,VkImage image,VkFormat format) {
    if (!_initialized || !drawData) return;
    if(!prepareFrost(&drawData->_impl->drawData,cmd,image,format,swapchainExtent,frameSlot,drawData->_impl->frostPercent))return;
    std::lock_guard<std::mutex> backendLock(_backendMutex);
    VkRenderPassBeginInfo rpInfo = {};
    rpInfo.sType = VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO;
    rpInfo.renderPass = _renderPass;
    rpInfo.framebuffer = _framebuffers[imageIndex];
    rpInfo.renderArea.extent = swapchainExtent;
    vkCmdBeginRenderPass(cmd, &rpInfo, VK_SUBPASS_CONTENTS_INLINE);
    ImGui_ImplVulkan_RenderDrawDataDetached(_detachedBackendState,
                                            &drawData->_impl->drawData, cmd, frameSlot);
    vkCmdEndRenderPass(cmd);
}

void OverlaySystem::renderCached(VkCommandBuffer cmd, uint32_t imageIndex, VkExtent2D swapchainExtent) {
    if (!_initialized) return;
    uint32_t fi = imageIndex % MAX_OVERLAY_FRAMES;
    if (!_secondaryValid[fi]) return;  // no cache yet, skip silently

    // End the current ImGui frame without rendering (discard empty widget state)
    updateViewerCursorShape();
    ImGui::EndFrame();

    // Replay the cached secondary from the last real render
    VkRenderPassBeginInfo rpInfo = {};
    rpInfo.sType = VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO;
    rpInfo.renderPass = _renderPass;
    rpInfo.framebuffer = _framebuffers[imageIndex];
    rpInfo.renderArea.extent = swapchainExtent;
    vkCmdBeginRenderPass(cmd, &rpInfo, VK_SUBPASS_CONTENTS_SECONDARY_COMMAND_BUFFERS);
    vkCmdExecuteCommands(cmd, 1, &_secondaryCmdBuf[fi]);
    vkCmdEndRenderPass(cmd);
}

void OverlaySystem::endFrameNoRender() {
    if (!_initialized) return;
    updateViewerCursorShape();
    ImGui::EndFrame();
}

void OverlaySystem::cleanup() {
    if (!_initialized) return;

    _frost.cleanup();
    cleanupViewerCursor();
    {   // [UI-atlas] final, before the backend shutdown destroys the textures (CJK card witness, see uiAtlasWitness)
        std::lock_guard<std::mutex> backendLock(_backendMutex);
        fprintf(stdout, "[UI-atlas] final live=%.2f MiB peak=%.2f MiB creates=%d destroys=%d\n",
                g_uiAtlasLiveMiB, g_uiAtlasPeakMiB, g_uiAtlasCreates, g_uiAtlasDestroys);
    }
    ImGui_ImplVulkan_Shutdown();
    _detachedBackendState = nullptr;
    ImGui_ImplWin32_Shutdown();
    UiPick::ForgetMaterials();
    // [UI-INI] I1: the final layout, built here (ImGui thread) and written by the writer thread; finish() joins, so
    // shutdown waits for it exactly as ImGui's own DestroyContext save did. Same condition as ImGui's: only once the
    // settings were loaded (CreateContext + DestroyContext with no NewFrame must not write an empty file).
    if (g_panelIniWriter) {
        if (GImGui && GImGui->SettingsLoaded) {
            size_t n = 0;
            const char* text = ImGui::SaveIniSettingsToMemory(&n);
            const std::string fin(text, n);
            g_panelIniWriter->finish(&fin);
        } else {
            g_panelIniWriter->finish(nullptr);
        }
        const UiIni::LatestWinsWriter::Stats s = g_panelIniWriter->stats();
        fprintf(stdout, "[UI-INI] final posted=%llu written=%llu superseded=%llu failed=%llu lastErr=%lu maxWriteMs=%.1f\n",
                (unsigned long long)s.posted, (unsigned long long)s.written, (unsigned long long)s.superseded,
                (unsigned long long)s.failed, (unsigned long)s.lastErr, s.maxWriteMs);
        fflush(stdout);
        g_panelIniWriter.reset();
    }
    ImGui::DestroyContext();

    releaseFramebuffers();

    if (_renderPass != VK_NULL_HANDLE)
        vkDestroyRenderPass(_ctx->device, _renderPass, nullptr);
    _renderPass = VK_NULL_HANDLE;

    if (_descriptorPool != VK_NULL_HANDLE)
        vkDestroyDescriptorPool(_ctx->device, _descriptorPool, nullptr);
    _descriptorPool = VK_NULL_HANDLE;

    if (_secondaryPool != VK_NULL_HANDLE)
        vkDestroyCommandPool(_ctx->device, _secondaryPool, nullptr);
    _secondaryPool = VK_NULL_HANDLE;

    _initialized = false;
}

// Forward declaration (intentionally #if 0'd in imgui_impl_win32.h, as per ImGui convention)
extern IMGUI_IMPL_API LRESULT ImGui_ImplWin32_WndProcHandler(HWND hWnd, UINT msg, WPARAM wParam, LPARAM lParam);

// Called from renderer_c_api.cpp — forward Win32 messages to ImGui
extern "C" uint8_t OverlaySystem_ForwardWndProc(void* hwnd, uint32_t msg, uintptr_t wParam, intptr_t lParam) {
    // Both the Haskell viewer and native engine consume this TRUE result. Leave
    // non-client resize/title-bar handling to DefWindowProc; never reset to arrow
    // on client mouse movement, even while there are no UI/render frames.
    if (hwnd == g_cursorWindow && msg == WM_SETCURSOR && LOWORD(lParam) == HTCLIENT) {
        SetCursor(viewerCursorHandle());
        return 1;
    }
    LRESULT r = ImGui_ImplWin32_WndProcHandler((HWND)hwnd, msg, (WPARAM)wParam, (LPARAM)lParam);
    return r ? 1 : 0;
}
