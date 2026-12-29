#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "ui_pick_theme.h"
/* renderer_c_api.cpp — extern "C" wrappers calling renderer_api.h
 *
 * Each function casts from C struct pointers to C++ references where needed.
 * The C and C++ struct layouts are identical (verified by static_assert below).
 */

#include "renderer_c_api.h"
#include "start_fail.h"        // [START-WORDS] renderer_allow_start_error_box
#include "ui_components.h"
#include "ui_window_chrome.h"
#include "ui_unasked_window.h"
#include "ui_docked_ids.h"
#include "ui_mouse_only.h"
#include "ui_toast_guard.h"
#include "ui_frost_observe.h"
#include "ui_input_buffers.h"
#include "ui_text_gather.h"
#include "ui_bottom_floor.h"
#include "ui_upload_widgets.h"
#include "renderer_api.h"
#include "draw_builder.h"
#include "particle_system.h"
#include "mesh_cache.h"
#include "tam_bc7_cache.h" // TAM T2: bake decoded-cache, checked before any decode
#include "j2c_decode.h"      // engine-side CPU J2C decode (OpenJPEG) — the only
                             // decode lane since NVJ-DELETE (2026-10-28)
#include "mesh_decode.h"   // mesh_buffers_swap_active_lod_from_asset_impl
#include "mesh_decimate.h" // R7.1 r71_genlod_set_runtime (live decimator toggle)
#include "thread_ledger.h" // directive ③ thread-ledger register / pull FFI
#include "hang_watchdog.h" // hotfix C: hand the frame-phase crumb to the hang watchdog
#include "blink_catcher.h" // BLINK-CATCHER: renderer_blink_frame publishes the Haskell f=N
#include "scene_object_manager.h" // [HOVERTEXT] scene_get_object + the floating-text table
#include "ladder_pool.h"   // [M8] renderer_set_mesh_detail -> ladder_pool::set_user_tier
#include "vram_scale.h"    // [M8] the [MESH-DETAIL] witness prints the device-local heap size
#include <algorithm>
#include <cmath>
#include <chrono>
#include <vector>
#include <unordered_map>
#include <cstdio>
#include <cstring>   // strncpy/strcmp (quarter-dock drag window matching)
#include <exception>
#include <imgui.h>
#include <imgui_internal.h>
#include <imgui_impl_win32.h>

static_assert(sizeof(MeshCreateAsyncStats) == 160,
              "MeshCreateAsyncStats fixed-width Haskell ABI drift");

// [FFI-GUARD] (atlas-FULL crash fix, 2026-06-20): per-frame engine exports must NOT
// let a C++ exception (e.g. std::bad_alloc under heap/atlas saturation) UNWIND into
// the GHC-compiled caller. GHC frames have no C++ unwind tables, so libunwind aborts
// with "libunwind: pc not in table" = a hard crash (recurred 2026-06-01 + 2026-06-20
// under [Atlas] FULL). Degrade to a safe default (INVALID handle 0 / no-op drop) — the
// failure currency is already 0-guarded downstream (vk_engine.cpp draw consumers
// `if(!vb||!ib)continue`, mesh_decode upload sites check ==INVALID_BUFFER). The
// [FFI-GUARD] log keeps every swallowed exception VISIBLE (monitor for any type other
// than bad_alloc/length_error -> that is a separate source bug, not OOM). Zero-cost on
// the happy path (no throw = no overhead).
#define FFI_CATCH_RET(name, default_) \
    catch (const std::exception& _e) { std::fprintf(stderr, "[FFI-GUARD] %s: %s -> degrade(" #default_ ")\n", name, _e.what()); std::fflush(stderr); return (default_); } \
    catch (...) { std::fprintf(stderr, "[FFI-GUARD] %s: unknown exception -> degrade(" #default_ ")\n", name); std::fflush(stderr); return (default_); }
#define FFI_CATCH_VOID(name) \
    catch (const std::exception& _e) { std::fprintf(stderr, "[FFI-GUARD] %s: %s -> drop frame\n", name, _e.what()); std::fflush(stderr); } \
    catch (...) { std::fprintf(stderr, "[FFI-GUARD] %s: unknown exception -> drop frame\n", name); std::fflush(stderr); }

/* Force linker to pull in ImGui Win32 backend + IO functions from static lib.
 * MSVC strips these because they're only called indirectly via
 * OverlaySystem_ForwardWndProc -> ImGui_ImplWin32_WndProcHandler.
 * This dummy function is never called but prevents dead-code elimination. */
extern IMGUI_IMPL_API LRESULT ImGui_ImplWin32_WndProcHandler(HWND, UINT, WPARAM, LPARAM);
__declspec(dllexport) void _force_link_imgui_win32(void) {
    volatile auto p1 = &ImGui_ImplWin32_WndProcHandler;
    volatile auto p2 = &ImGui_ImplWin32_NewFrame;
    ImGuiIO& io = ImGui::GetIO();
    io.AddMouseButtonEvent(0, false);
    io.AddMousePosEvent(0, 0);
    (void)p1; (void)p2;
}
#include <cstring>
#include <cstdlib>
#include <cassert>
#include <cstddef>   // offsetof (skinned-transform batch layout asserts)
#include <unordered_set>
#include <utility>
#include <atomic>
#include <windows.h>  // AV parallel-track: VEH crash breadcrumb (async-safe, no CRT stdio in handler)
#include "crash_address_classifier.h"

/* Verify C and C++ struct layouts match */
static_assert(sizeof(DrawCommand_C) == sizeof(DrawCommand),
    "DrawCommand_C size mismatch");
static_assert(sizeof(CameraParams_C) == sizeof(CameraParams),
    "CameraParams_C size mismatch");
static_assert(sizeof(MaterialParams_C) == sizeof(MaterialParams),
    "MaterialParams_C size mismatch");
static_assert(sizeof(RendererConfig_C) == sizeof(RendererConfig),
    "RendererConfig_C size mismatch");
static_assert(sizeof(SkyParams_C) == sizeof(SkyParams),
    "SkyParams_C size mismatch");
static_assert(sizeof(WaterParams_C) == sizeof(WaterParams),
    "WaterParams_C size mismatch");
static_assert(sizeof(PBRVertex_C) == sizeof(PBRVertex),
    "PBRVertex_C size mismatch");
/* [LLAW 2026-10-01] 72 bytes; the Haskell Storable (Renderer/Types.hs) is checked
   against renderer_sizeof_light_data at startup (verifySizes). */
static_assert(sizeof(LightData_C) == sizeof(LightData) && sizeof(LightData) == 72,
    "LightData_C size mismatch");

/* ---- Focused window tracking for Ctrl+W ---- */
static uint32_t g_focused_window_id = 0;

// OpenSuite's figure card looks its picture up as UI_DRAW_IMAGE does.
static const bool g_suitePictureSet = (UiSuite::PictureSet = Renderer_UiPictureSet, true);
// [IMPORT] ImGui frame number of the last frame the first-launch import window ("##hs_import") was
// submitted; far in the past = never. Read at the login chooser's Begin (UI_BEGIN_WINDOW).
static int g_import_window_frame = -1000;

/* ---- Per-widget input buffers (16 slots, keyed by id % 16) ---- */
static UiInputs::Buffers g_input_buffers;
/* #1b chat input auto-grow: last-rendered height (px, incl. item spacing) of each
   multiline auto-grow input, keyed by widget id % 16. renderer_get_input_height
   reports it so the viewer can size the scroll child above the input next frame. */
static float g_input_heights[16] = {};
static char g_last_input_text[UiInputs::kLastTextBytes] = "";  /* holds the largest field (the About) whole */
static bool g_tab_item_open = false;

/* ---- MAP-1: map canvas draw origin ----
   The World Map / Minimap emit a UI_MAP_CLICK_AREA that reserves the canvas at
   the post-toolbar cursor. We record its top-left (GetItemRectMin) here so the
   absolute-positioned map draw primitives (rect/circle/line/image) anchor to the
   SAME origin the click area uses, not GetWindowPos() (the window title-bar top).
   Reset at every BeginWindow so it only applies inside a window that actually
   emitted a map click area (and only AFTER the click area is emitted). */
static bool   g_map_origin_valid = false;
static ImVec2 g_map_origin = ImVec2(0.0f, 0.0f);

// On Air visualizer: the live content width of the "On Air" panel, captured each
// frame after its Begin(). The Haskell side reads it (1-frame lag) to scale the
// equalizer bars to the window width. (yeuph 2026-06-21)
static float  g_onAirContentW = 0.0f;

// G2b (LEG 2 nit 2): the Panels column's rect + state (0 none, 1 floating, 2 docked) from the last
// submit_ui frame. Written and read on the render thread only (PIN_RENDER).
static float g_panels_rect[4] = {0.0f, 0.0f, 0.0f, 0.0f};
static int g_panels_state = 0;

// Resolve the stable full-viewport dockspace HOST window created by
// OverlaySystem::render().  Its rect IS the live dock band: the viewport work
// area with the status-bar top reserve and the toolbar bottom reserve already
// applied (overlay_system.cpp, g_dockTopReserve / g_dockBottomReserve).
// Deliberately evaluated on the render thread, after DockSpace() has been
// submitted and before the panel BeginWindow commands below.
static ImGuiWindow* renderer_main_dockspace_host() {
    const ImGuiViewport* viewport = ImGui::GetMainViewport();
    if (!viewport) return nullptr;
    char label[40];
    ImFormatString(label, IM_COUNTOF(label), "WindowOverViewport_%08X", viewport->ID);
    return ImGui::FindWindowByName(label);
}

/* ---- QUARTER-DOCK DRAG TARGETS (2026-09-14, owner voice 18:25) -------------
 *
 * PIN_RENDER.  Every line in this block runs inside renderer_submit_ui -- i.e.
 * on hs-render between BeginFrame and EndFrame -- and touches only the ImGui
 * context and its foreground draw list.  No frame node changes lane.
 *
 * ImGui's built-in dock preview has no CORNER concept: it offers edges (which
 * become full-height rails) and the centre.  The quarter placement the owner
 * wants already exists on the Haskell side (Panels.hs dockBand/dockSlotRect/
 * applyDock), but nothing ever told Haskell "the user dropped panel X on corner
 * C", because ImGui owns the drag.  This is that missing signal:
 *
 *   - while one of OUR panel windows is being dragged, draw four translucent
 *     gold wedges in the corners of the live dock band;
 *   - when the mouse is inside one, fill that quadrant as a preview AND
 *     suppress ImGui's own edge preview for the frame by adding
 *     ImGuiWindowFlags_NoDocking to that window's Begin flags -- Begin() gates
 *     BeginDockableDragDropSource() on exactly that flag (imgui.cpp:8584), so
 *     no drag-drop payload exists and no edge dock can be queued;
 *   - on release over a wedge, emit EVT_PANEL_DROPPED_ON_CORNER carrying the
 *     panel's WINDOW ID in .id and the slot in f[0].  Haskell resolves the id
 *     with panelNameFromToggleId -- the same public lookup the title-bar X and
 *     focus paths use -- and routes the drop into the SAME RequestPanelDock
 *     path that /dock and the Dock Manager buttons use.
 *
 * The id, not the title, is what crosses: UIEvent_C has no text field, and a
 * new string-getter export cannot be linked by a viewer built against an engine
 * import library that predates it.  Every DOCKABLE panel is a CloseWindow spec,
 * so its BeginWindow command always carries a non-zero id; the PlainWindow
 * surfaces that carry id 0 are chrome, overlays and modals, none of which dock.
 *
 * Outside a wedge, native full-height edge docking is completely untouched and
 * still persists through imgui.ini.
 *
 * WIRE SLOT ENUM -- must match Haskell Viewer.GUI.PanelState.dockSlotFromWire:
 *     0 = DockTL, 1 = DockBL, 2 = DockTR, 3 = DockBR
 * which is the declaration order of Haskell's `data DockSlot`.
 *
 * Ships DEFAULT-ON; there is no flag.
 */
static bool     g_corner_drag_live = false;     // one of our panels is being dragged
static int      g_corner_drag_slot = -1;        // wedge under the mouse this frame (-1 none)
static uint32_t g_corner_drag_wid  = 0;         // that panel's BeginWindow id (= its close/toggle id)
static char     g_corner_drag_title[128] = {0}; // that panel's ImGui window title (for the Begin() match)

// PURE: which corner wedge (0..3, -1 = none) contains p, for a band [mn,mx]
// whose wedges are right triangles with legs of `leg` px.  A point is inside
// the wedge at corner C iff it is inside the band and within `leg` of C in L1
// (Manhattan) distance -- which is exactly the triangle drawn below.
static int dock_corner_hit_test(const ImVec2& mn, const ImVec2& mx, float leg, const ImVec2& p) {
    if (p.x < mn.x || p.x > mx.x || p.y < mn.y || p.y > mx.y) return -1;
    const ImVec2 corners[4] = {
        ImVec2(mn.x, mn.y),   // 0 = DockTL
        ImVec2(mn.x, mx.y),   // 1 = DockBL
        ImVec2(mx.x, mn.y),   // 2 = DockTR
        ImVec2(mx.x, mx.y),   // 3 = DockBR
    };
    for (int s = 0; s < 4; s++) {
        if (ImFabs(p.x - corners[s].x) + ImFabs(p.y - corners[s].y) <= leg)
            return s;
    }
    return -1;
}

// The live dock band, in screen px.  Prefers the dockspace host window's rect
// (menu/status/toolbar reserves already applied); falls back to the viewport
// work area before the host exists.
static bool dock_corner_band(ImVec2* out_mn, ImVec2* out_mx) {
    const ImGuiViewport* vp = ImGui::GetMainViewport();
    if (!vp) return false;
    ImVec2 mn = vp->WorkPos;
    ImVec2 mx = ImVec2(vp->WorkPos.x + vp->WorkSize.x, vp->WorkPos.y + vp->WorkSize.y);
    if (ImGuiWindow* host = renderer_main_dockspace_host()) {
        if (host->Size.x > 1.0f && host->Size.y > 1.0f) {
            mn = host->Pos;
            mx = ImVec2(host->Pos.x + host->Size.x, host->Pos.y + host->Size.y);
        }
    }
    if (mx.x - mn.x < 64.0f || mx.y - mn.y < 64.0f) return false;
    *out_mn = mn;
    *out_mx = mx;
    return true;
}

static float dock_corner_leg(const ImVec2& mn, const ImVec2& mx) {
    return ImClamp(ImMin(mx.x - mn.x, mx.y - mn.y) * 0.22f, 56.0f, 220.0f);
}

// The quadrant a drop on `slot` lands in, for the PREVIEW fill only.  The
// authoritative rect is Haskell's dockSlotRect (which uses the slot's
// configured panel width); the preview shows the dragged window's own width so
// what the owner sees under the cursor is the panel they are holding.
static void dock_corner_quadrant(const ImVec2& mn, const ImVec2& mx, int slot,
                                 float panel_w, ImVec2* out_mn, ImVec2* out_mx) {
    const float band_w = mx.x - mn.x;
    const float half_h = (mx.y - mn.y) * 0.5f;
    const float w = ImClamp(panel_w, 200.0f, band_w * 0.6f);
    const float top = (slot == 1 || slot == 3) ? mn.y + half_h : mn.y;
    const float left = (slot >= 2) ? mx.x - w : mn.x;
    *out_mn = ImVec2(left, top);
    *out_mx = ImVec2(left + w, top + half_h);
}

// Called ONCE at the top of renderer_submit_ui, before the command loop, so the
// ImGuiWindowFlags_NoDocking suppression below can be folded into the dragged
// panel's Begin() on this same frame.  Returns the new event count.
static uint32_t dock_corner_drag_update(const UICommand_C* cmds, uint32_t cmd_count,
                                        UIEvent_C* events_out, uint32_t max_events,
                                        uint32_t n) {
    const bool     was_live = g_corner_drag_live;
    const int      was_slot = g_corner_drag_slot;
    const uint32_t was_wid  = g_corner_drag_wid;

    ImGuiContext* ctx = ImGui::GetCurrentContext();
    const char* drag_name = nullptr;
    if (ctx && ctx->MovingWindow) {
        // g.MovingWindow is the window clicked; RootWindowDockTree is the one
        // that actually moves (imgui_internal.h:2433).
        ImGuiWindow* root = ctx->MovingWindow->RootWindowDockTree
                          ? ctx->MovingWindow->RootWindowDockTree : ctx->MovingWindow;
        if (root->DockNodeAsHost) {
            // Dragging a whole dock node: name it by the tab on show.
            ImGuiDockNode* node = root->DockNodeAsHost;
            ImGuiWindow* vis = node->VisibleWindow;
            if (!vis && node->Windows.Size > 0) vis = node->Windows[0];
            if (vis) drag_name = vis->Name;
        } else {
            drag_name = root->Name;
        }
    }

    // Only offer corners for windows WE submitted this frame, AND only those
    // that carry a routable id.  '##'-prefixed names are the status/toolbar
    // strips and the overlay surfaces; they are NoMove anyway and never dock.
    // id == 0 is a PlainWindow spec (chrome / overlay / modal), none of which is
    // dockable, and Haskell has no way to name it — so it gets no wedges either.
    bool owned = false;
    uint32_t drag_wid = 0;
    if (drag_name && drag_name[0] && !(drag_name[0] == '#' && drag_name[1] == '#')) {
        for (uint32_t i = 0; i < cmd_count; i++) {
            if (cmds[i].type == UI_BEGIN_WINDOW && strcmp(cmds[i].text, drag_name) == 0) {
                owned = (cmds[i].id != 0);
                drag_wid = cmds[i].id;
                break;
            }
        }
    }

    ImVec2 mn, mx;
    if (owned && dock_corner_band(&mn, &mx)) {
        const float leg = dock_corner_leg(mn, mx);
        const ImVec2 mouse = ImGui::GetIO().MousePos;
        const int slot = dock_corner_hit_test(mn, mx, leg, mouse);

        g_corner_drag_live = true;
        g_corner_drag_slot = slot;
        g_corner_drag_wid  = drag_wid;
        strncpy(g_corner_drag_title, drag_name, sizeof(g_corner_drag_title) - 1);
        g_corner_drag_title[sizeof(g_corner_drag_title) - 1] = '\0';

        if (ImDrawList* dl = ImGui::GetForegroundDrawList()) {
            if (slot >= 0) {
                // Quadrant preview, in ImGui's own docking-preview colour so it
                // reads as the same gesture as an edge drop.
                float panel_w = 350.0f;
                if (ImGuiWindow* w = ImGui::FindWindowByName(drag_name))
                    if (w->Size.x > 1.0f) panel_w = w->Size.x;
                ImVec2 qmn, qmx;
                dock_corner_quadrant(mn, mx, slot, panel_w, &qmn, &qmx);
                dl->AddRectFilled(qmn, qmx, ImGui::GetColorU32(ImGuiCol_DockingPreview, 0.40f));
                dl->AddRect(qmn, qmx, ImGui::GetColorU32(ImGuiCol_DockingPreview, 0.90f), 0.0f, 0, 2.0f);
            }
            const ImVec2 corner[4] = {
                ImVec2(mn.x, mn.y), ImVec2(mn.x, mx.y),
                ImVec2(mx.x, mn.y), ImVec2(mx.x, mx.y),
            };
            for (int s = 0; s < 4; s++) {
                const float sx = (s >= 2) ? -1.0f : 1.0f;              // toward band interior
                const float sy = (s == 1 || s == 3) ? -1.0f : 1.0f;
                const ImVec2 a = corner[s];
                const ImVec2 b = ImVec2(corner[s].x + sx * leg, corner[s].y);
                const ImVec2 c = ImVec2(corner[s].x, corner[s].y + sy * leg);
                const bool hot = (s == slot);
                dl->AddTriangleFilled(a, b, c, hot ? IM_COL32(255, 214, 96, 210)
                                                   : IM_COL32(255, 198, 64, 110));
                dl->AddTriangle(a, b, c, IM_COL32(255, 228, 148, 235), hot ? 3.0f : 1.5f);
            }
        }

        // Cancel ImGui's in-flight window drag-drop payload the moment the
        // cursor enters a wedge, so its edge preview stops on THIS frame rather
        // than one frame later when the suppressed source ages out.
        if (slot >= 0 && ctx && ctx->DragDropActive)
            ImGui::ClearDragDrop();
        return n;
    }

    // Not dragging one of ours (any more).  ImGui clears g.MovingWindow in
    // NewFrame on mouse-up, so the release frame is exactly the first frame
    // this branch is reached -- and the latched slot is the wedge the owner was
    // looking at when they let go.
    if (was_live && was_slot >= 0 && was_wid != 0 && n < max_events) {
        events_out[n] = {};
        events_out[n].type = EVT_PANEL_DROPPED_ON_CORNER;
        events_out[n].id = was_wid;                 // panel window id
        events_out[n].f[0] = (float)was_slot;       // 0=TL 1=BL 2=TR 3=BR
        n++;
    }
    g_corner_drag_live = false;
    g_corner_drag_slot = -1;
    g_corner_drag_wid = 0;
    g_corner_drag_title[0] = '\0';
    return n;
}

/* GUI-4 (2026-09-20, dC): TITLE-BAR DOUBLE-CLICK -- RESTORE THE DEFAULT SIZE, ELSE MINIMISE.
 *
 * The owner: "double-click on a window title: size != default -> restore default size;
 * at default -> minimise (existing)".
 *
 * ImGui already owns the second half (vendor/imgui/imgui.cpp:8081-8097, "Collapse window
 * by double-clicking on title bar": WantCollapseToggle -> window->Collapsed = !Collapsed).
 * It has no notion of a panel's DEFAULT size, so the first half is the engine's.
 *
 * The declared default is the size a panel sends for ITSELF: f[2]=0 is the panel's own
 * SetWindowSize (FirstUseEver); f[2]=1 is a force-once size command, which is BOTH the
 * dock slot rect (applyDock) and the pull-out default written by Panels.floatSizeOnce.
 * Both are recorded -- while a panel floats it re-sends f[2]=0 every frame, so the
 * panel's own default replaces a stale dock rect on the first floating frame.
 *
 * 'size' is the window's last EXPANDED size: on the frame ImGui collapses it,
 * GetWindowSize() already reports the collapsed title-bar height, so the comparison the
 * rule needs is the previous frame's.
 */
struct RdrWinSizeRec { ImVec2 size; ImVec2 def; bool haveDef; };
static std::unordered_map<ImGuiID, RdrWinSizeRec> g_winSizeRec;
static ImVec2 g_pendingDeclaredSize(0.0f, 0.0f);
static bool   g_pendingDeclaredValid = false;

static void renderer_apply_window_float(const char* title) {
    if (!title || !title[0]) return;
    ImGui::DockBuilderDockWindow(title, 0);
    const ImGuiViewport* viewport = ImGui::GetMainViewport();
    if (viewport) {
        // A deterministic but draggable cascade, applied once when the request is
        // consumed.  The subsequent ordinary BeginWindow owns movement normally.
        ImGui::SetWindowPos(title,
            ImVec2(viewport->WorkPos.x + viewport->WorkSize.x * 0.18f,
                   viewport->WorkPos.y + viewport->WorkSize.y * 0.14f),
            ImGuiCond_Always);
    }
}

/* Declared in renderer_c_api.h with RENDERER_API */
void renderer_get_last_input_text(char* out, uint32_t max_len) {
    if (max_len > 0) {
        strncpy(out, g_last_input_text, max_len - 1);
        out[max_len - 1] = '\0';
    }
}

uint32_t renderer_broadcast_ui_version(void) { return 5; }
uint8_t renderer_broadcast_state_visible(void) { return UiKit::broadcastStateVisible() ? 1 : 0; }

void renderer_get_input_buf(uint32_t widgetId, char* out, uint32_t max_len) {
    int idx = widgetId % 16;
    if (max_len > 0) {
        strncpy(out, g_input_buffers.get(widgetId), max_len - 1);
        out[max_len - 1] = '\0';
    }
}

uint32_t renderer_get_focused_window_id(void) {
    return g_focused_window_id;
}

void renderer_set_input_buf(uint32_t widgetId, const char* text) {
    /* Per-widget size: the About box holds 500 bytes (the server's cap), every other field 255. */
    g_input_buffers.set(widgetId, text);
}

/* ---- Crash breadcrumb VEH (AV parallel-track diagnostic, 2026-07-05) ----
 *
 * A first-hook Vectored Exception Handler that, on the FIRST 0xC0000005 access
 * violation, dumps the three off-heap Haskell breadcrumb Ints (crash phase /
 * occlusion section / palette section) + the faulting address + access type + a
 * coarse address classification, then ALWAYS returns EXCEPTION_CONTINUE_SEARCH so
 * GHC's own RTS VEH (rts/win32/veh.c) still prints "Access violation in generated
 * code" and the process still dies normally. Our handler NEVER swallows the fault.
 *
 * STRICT async-safety inside the handler: no malloc, no CRT stdio, no Haskell
 * re-entry. A tiny manual hex writer fills a static fixed buffer, followed by a
 * single WriteFile to STDERR. One-shot via std::atomic exchange so a fault storm
 * cannot loop the handler. */
static const long long* g_crumbPhasePtr = nullptr;
static const long long* g_crumbOcclPtr  = nullptr;
static const long long* g_crumbPalPtr   = nullptr;
static std::atomic<unsigned long long> g_ghcHeapLo{0};
static std::atomic<unsigned long long> g_ghcHeapHi{0};
/* Arena-identification (AV-arc item b): module bases captured at arm time (safe
 * there; the handler itself only reads them + calls VirtualQuery, no alloc). */
static unsigned long long g_crumbExeBase = 0;
static unsigned long long g_crumbDllBase = 0;
static std::atomic<bool> g_vehInstalled{false};
static std::atomic<bool> g_vehFired{false};

// async-safe string append into [p,end); returns new write cursor.
static char* veh_append(char* p, char* end, const char* s) {
    while (*s && p < end) *p++ = *s++;
    return p;
}
// async-safe fixed-width "0x" + 16 hex digits writer.
static char* veh_hex64(char* p, char* end, unsigned long long v) {
    static const char digits[] = "0123456789abcdef";
    if (p < end) *p++ = '0';
    if (p < end) *p++ = 'x';
    for (int i = 15; i >= 0; --i) {
        if (p < end) *p++ = digits[(v >> (i * 4)) & 0xF];
    }
    return p;
}

/* [VEH-OWNER] helpers (RESERVE-READ rider, f1NEG1 2026-12-02). Same handler rules
 * as above: no alloc, no CRT, no loader lock. Every read of memory we do not own
 * goes through ReadProcessMemory, so a bad header fails the read instead of
 * faulting inside the handler. */
static bool veh_rpm(unsigned long long src, void* dst, SIZE_T n) {
    SIZE_T got = 0;
    return ReadProcessMemory(GetCurrentProcess(), (LPCVOID)(uintptr_t)src, dst, n, &got) && got == n;
}
// Base of the committed IMAGE mapping holding addr, else 0 (private / mapped / free).
static unsigned long long veh_image_base(unsigned long long addr) {
    MEMORY_BASIC_INFORMATION m;
    if (VirtualQuery((LPCVOID)(uintptr_t)addr, &m, sizeof(m)) != sizeof(m)) return 0;
    if (m.State != MEM_COMMIT || m.Type != MEM_IMAGE) return 0;
    return (unsigned long long)(uintptr_t)m.AllocationBase;
}
// The image's own PE export-directory name (e.g. "ucrtbase.dll") into out[cap].
// Read from the mapped headers, not the loader: GetModuleFileName takes the loader lock.
static bool veh_image_name(unsigned long long base, char* out, unsigned cap) {
    if (cap == 0) return false;
    out[0] = 0;
    IMAGE_DOS_HEADER dos;
    if (!veh_rpm(base, &dos, sizeof(dos)) || dos.e_magic != IMAGE_DOS_SIGNATURE) return false;
    if (dos.e_lfanew <= 0 || dos.e_lfanew > 0x1000) return false;
    IMAGE_NT_HEADERS64 nt;
    if (!veh_rpm(base + (unsigned long long)dos.e_lfanew, &nt, sizeof(nt))) return false;
    if (nt.Signature != IMAGE_NT_SIGNATURE || nt.OptionalHeader.Magic != IMAGE_NT_OPTIONAL_HDR64_MAGIC) return false;
    if (nt.OptionalHeader.NumberOfRvaAndSizes <= IMAGE_DIRECTORY_ENTRY_EXPORT) return false;
    const IMAGE_DATA_DIRECTORY& dir = nt.OptionalHeader.DataDirectory[IMAGE_DIRECTORY_ENTRY_EXPORT];
    if (dir.VirtualAddress == 0 || dir.Size < sizeof(IMAGE_EXPORT_DIRECTORY)) return false;
    IMAGE_EXPORT_DIRECTORY ed;
    if (!veh_rpm(base + dir.VirtualAddress, &ed, sizeof(ed)) || ed.Name == 0) return false;
    unsigned i = 0;
    for (; i + 1 < cap; ++i) {
        char ch = 0;
        if (!veh_rpm(base + ed.Name + i, &ch, 1) || ch == 0) break;
        out[i] = (ch >= 0x20 && ch < 0x7f) ? ch : '?';
    }
    out[i] = 0;
    return i > 0;
}
// "<module>+0x<off>" for an address: the two bases captured at arm time first (same
// names as the ip= token), then the image's export name, then "image@<base>";
// outside any image = "noimage:<addr>". Sets *isCrt when the module hosts memcpy.
static char* veh_module_off(char* p, char* end, unsigned long long addr, bool* isCrt) {
    if (isCrt) *isCrt = false;
    const unsigned long long base = veh_image_base(addr);
    if (!base) {
        p = veh_append(p, end, "noimage:");
        return veh_hex64(p, end, addr);
    }
    if (g_crumbDllBase && base == g_crumbDllBase) {
        p = veh_append(p, end, "sl-engine-dll");
    } else if (g_crumbExeBase && base == g_crumbExeBase) {
        p = veh_append(p, end, "opengirl.exe");
    } else {
        char name[48];
        if (veh_image_name(base, name, sizeof(name))) {
            p = veh_append(p, end, name);
            if (isCrt) *isCrt = crash_module_is_crt(name);
        } else {
            p = veh_append(p, end, "image@");
            p = veh_hex64(p, end, base);
        }
    }
    p = veh_append(p, end, "+");
    return veh_hex64(p, end, addr - base);
}

/* [VEH-OWNER] RESERVE-READ rider (f1NEG1, 2026-12-02). f1NEG1 read a RESERVE/PRIVATE
 * page from inside ucrtbase memcpy and printed `ip=unattributed`; naming the CALLER
 * took a minidump plus a disassembly. Runs AFTER the crumb's own WriteFile (Envy
 * review 12-02): the handler is one-shot, so a nested fault in here passes through
 * and must never cost the crumbs above it. Two writes, safest first:
 *   1) bucket = page state x access (classify_crash_page); faultOwner = the module
 *      when the faulting page is an IMAGE, else its type; ipMod = the faulting IP's
 *      module, crt=1 when that module hosts memcpy (then the first ret= frame owns
 *      the bad pointer). VirtualQuery + ReadProcessMemory only.
 *   2) ret = up to 4 return addresses by RtlVirtualUnwind over a COPY of the fault
 *      context. RtlVirtualUnwind reads the stack directly, so it goes LAST: a fault
 *      in the walk loses only this line. Each step needs rsp inside this thread's
 *      TEB [StackLimit, StackBase) with 0x200 B of headroom below StackBase. The walk
 *      stops at the first frame with no unwind data (GHC code has none), so a CRT
 *      copy called from Haskell prints exactly the Haskell return address. */
static void veh_owner_write(EXCEPTION_POINTERS* ep, unsigned long long faultAddr,
                            unsigned long long accessType) {
    HANDLE h = GetStdHandle(STD_ERROR_HANDLE);
    if (!h || h == INVALID_HANDLE_VALUE) return;
    static char obuf[512];
    char* p = obuf;
    char* end = obuf + sizeof(obuf);
    DWORD wrote = 0;

    MEMORY_BASIC_INFORMATION fm;
    const bool fq = VirtualQuery((LPCVOID)(uintptr_t)faultAddr, &fm, sizeof(fm)) == sizeof(fm);
    p = veh_append(p, end, "[VEH-OWNER] bucket=");
    p = veh_append(p, end, crash_page_bucket_name(
                               classify_crash_page(fq, fq ? (std::uint32_t)fm.State : 0u, accessType)));
    p = veh_append(p, end, " faultOwner=");
    if (!fq) {
        p = veh_append(p, end, "query-fail");
    } else if (fm.Type == MEM_IMAGE && fm.State == MEM_COMMIT) {
        p = veh_module_off(p, end, faultAddr, nullptr);
    } else {
        p = veh_append(p, end, fm.Type == MEM_IMAGE ? "image-uncommitted" :
                               fm.Type == MEM_MAPPED ? "mapped" :
                               fm.Type == MEM_PRIVATE ? "private" : "none");
    }
    bool ipCrt = false;
    p = veh_append(p, end, " ipMod=");
    p = veh_module_off(p, end, (unsigned long long)(uintptr_t)ep->ExceptionRecord->ExceptionAddress, &ipCrt);
    p = veh_append(p, end, ipCrt ? " crt=1\n" : " crt=0\n");
    WriteFile(h, obuf, (DWORD)(p - obuf), &wrote, nullptr);
    FlushFileBuffers(h);

    p = obuf;
    p = veh_append(p, end, "[VEH-OWNER] ret=");
#if defined(_M_X64) || defined(__x86_64__)
    if (ep->ContextRecord) {
        const NT_TIB* tib = (const NT_TIB*)NtCurrentTeb();
        const unsigned long long stLo = tib ? (unsigned long long)(uintptr_t)tib->StackLimit : 0;
        const unsigned long long stHi = tib ? (unsigned long long)(uintptr_t)tib->StackBase : 0;
        CONTEXT uc = *ep->ContextRecord;   // RtlVirtualUnwind edits its context
        int printed = 0;
        for (int depth = 0; depth < 4; ++depth) {
            if (!(stLo < stHi && uc.Rsp >= stLo && uc.Rsp + 0x200 <= stHi)) break;
            DWORD64 imageBase = 0;
            PRUNTIME_FUNCTION fn = RtlLookupFunctionEntry(uc.Rip, &imageBase, nullptr);
            if (fn) {
                PVOID handlerData = nullptr;
                DWORD64 establisher = 0;
                RtlVirtualUnwind(0 /* UNW_FLAG_NHANDLER */, imageBase, uc.Rip, fn, &uc,
                                 &handlerData, &establisher, nullptr);
            } else if (depth == 0 &&
                       !(g_crumbExeBase && veh_image_base(uc.Rip) == g_crumbExeBase)) {
                // A leaf with no unwind data: the x64 ABI keeps its return address at
                // [rsp]. NOT applied inside opengirl.exe: GHC code has no unwind data
                // and does not keep return addresses on the C stack, so [rsp] there
                // would be a guess.
                unsigned long long ra = 0;
                if (!veh_rpm(uc.Rsp, &ra, sizeof(ra))) break;
                uc.Rip = ra;
                uc.Rsp += 8;
            } else {
                break;   // no unwind data past the first frame (GHC code): stop, never guess
            }
            if (uc.Rip == 0) break;
            if (printed) p = veh_append(p, end, ",");
            p = veh_module_off(p, end, uc.Rip, nullptr);
            ++printed;
        }
        if (!printed) p = veh_append(p, end, "none");
    } else {
        p = veh_append(p, end, "no-context");
    }
#else
    p = veh_append(p, end, "n/a");
#endif
    p = veh_append(p, end, "\n");
    WriteFile(h, obuf, (DWORD)(p - obuf), &wrote, nullptr);
    FlushFileBuffers(h);
}

static LONG CALLBACK veh_crumb_handler(EXCEPTION_POINTERS* ep) {
    if (!ep || !ep->ExceptionRecord) return EXCEPTION_CONTINUE_SEARCH;
    const EXCEPTION_RECORD* er = ep->ExceptionRecord;
    if (er->ExceptionCode != 0xC0000005u) return EXCEPTION_CONTINUE_SEARCH;
    HangWatchdog_NoteAv(ep);   // [DUMP-B] every AV: count + last tid/rip/addr; the first one stashed for the terminate/abort dump
    // one-shot: only the first AV prints crumbs; nested/subsequent faults pass through.
    bool expected = false;
    if (!g_vehFired.compare_exchange_strong(expected, true)) return EXCEPTION_CONTINUE_SEARCH;

    static char buf[4096];
    char* p = buf;
    char* end = buf + sizeof(buf);

    // ExceptionInformation[0] = access type (0 read, 1 write, 8 DEP/exec),
    // ExceptionInformation[1] = faulting virtual address.
    unsigned long long accessType = 0;
    unsigned long long faultAddr = 0;
    if (er->NumberParameters >= 2) {
        accessType = (unsigned long long)er->ExceptionInformation[0];
        faultAddr  = (unsigned long long)er->ExceptionInformation[1];
    }

    p = veh_append(p, end, "\n[VEH-CRUMB] AV(0xC0000005) faultAddr=");
    p = veh_hex64(p, end, faultAddr);
    p = veh_append(p, end, " access=");
    p = veh_append(p, end, accessType == 1 ? "write" : (accessType == 8 ? "exec" : "read"));
    p = veh_append(p, end, " class=");
    const unsigned long long ghcHeapLo = g_ghcHeapLo.load(std::memory_order_relaxed);
    const unsigned long long ghcHeapHi = g_ghcHeapHi.load(std::memory_order_relaxed);
    p = veh_append(p, end,
                   crash_address_class_name(
                       classify_crash_address(faultAddr, ghcHeapLo, ghcHeapHi)));
    /* FAULTING IP + owning module + thread. 2026-08-06: the 08-05 subtree-gate AV
     * cost a whole disassembly session to answer "which FUNCTION faulted", because
     * the crumb printed the faulting DATA address and never the faulting CODE
     * address. ExceptionAddress is already in the record and the two module bases
     * were captured at arm time, so attributing it needs no API call and stays
     * async-safe. GetCurrentThreadId is a TEB read -- also handler-safe. Without
     * this line, `class=` is the only provenance signal, and `class=` is dead
     * whenever the GHC heap bounds are registered as [0,0) (the pre-fix state). */
    {
        const unsigned long long ip = (unsigned long long)(uintptr_t)er->ExceptionAddress;
        p = veh_append(p, end, " faultIP=");
        p = veh_hex64(p, end, ip);
        if (g_crumbDllBase && ip >= g_crumbDllBase &&
            (ip - g_crumbDllBase) < 0x10000000ull) {
            p = veh_append(p, end, " ip=sl-engine-dll+");
            p = veh_hex64(p, end, ip - g_crumbDllBase);
        } else if (g_crumbExeBase && ip >= g_crumbExeBase &&
                   (ip - g_crumbExeBase) < 0x40000000ull) {
            p = veh_append(p, end, " ip=opengirl.exe+");
            p = veh_hex64(p, end, ip - g_crumbExeBase);
        } else {
            p = veh_append(p, end, " ip=unattributed");
        }
        p = veh_append(p, end, " tid=");
        p = veh_hex64(p, end, (unsigned long long)GetCurrentThreadId());
    }
    p = veh_append(p, end, "\n[VEH-CRUMB] crashPhase=");
    p = veh_hex64(p, end, g_crumbPhasePtr ? (unsigned long long)*g_crumbPhasePtr : 0);
    p = veh_append(p, end, " occlSec=");
    p = veh_hex64(p, end, g_crumbOcclPtr ? (unsigned long long)*g_crumbOcclPtr : 0);
    p = veh_append(p, end, " palSec=");
    p = veh_hex64(p, end, g_crumbPalPtr ? (unsigned long long)*g_crumbPalPtr : 0);
    /* Arena identification (AV-arc item b, 2026-07-06): classify the faulting
     * PAGE — State/Type/AllocationBase name the reservation the address falls in
     * (FREE = unmapped hole at a reservation boundary; RESERVE+PRIVATE = a
     * reserved-uncommitted range, e.g. the GHC heap reservation; IMAGE = module).
     * The 0x7ff6bffffff8 lineage = 8 below 0x7ff6c0000000 — this names what maps
     * AT the boundary. VirtualQuery is handler-safe (no alloc, no CRT). */
    {
        MEMORY_BASIC_INFORMATION mbi;
        SIZE_T got = VirtualQuery((LPCVOID)(uintptr_t)faultAddr, &mbi, sizeof(mbi));
        p = veh_append(p, end, "\n[VEH-CRUMB] page: ");
        if (got == sizeof(mbi)) {
            p = veh_append(p, end, "state=");
            p = veh_append(p, end, mbi.State == MEM_COMMIT ? "COMMIT" :
                                   mbi.State == MEM_RESERVE ? "RESERVE" : "FREE");
            p = veh_append(p, end, " type=");
            p = veh_append(p, end, mbi.Type == MEM_IMAGE ? "IMAGE" :
                                   mbi.Type == MEM_MAPPED ? "MAPPED" :
                                   mbi.Type == MEM_PRIVATE ? "PRIVATE" : "none");
            p = veh_append(p, end, " protect=");
            p = veh_hex64(p, end, (unsigned long long)mbi.Protect);
            p = veh_append(p, end, " allocBase=");
            p = veh_hex64(p, end, (unsigned long long)(uintptr_t)mbi.AllocationBase);
            p = veh_append(p, end, " regionBase=");
            p = veh_hex64(p, end, (unsigned long long)(uintptr_t)mbi.BaseAddress);
            p = veh_append(p, end, " regionSize=");
            p = veh_hex64(p, end, (unsigned long long)mbi.RegionSize);
        } else {
            p = veh_append(p, end, "query-fail");
        }
        /* NEIGHBOR probe: the lineage faults at (1GB-boundary − 8) in FREE space —
         * the mapping ENDING just below the boundary names the arena the bad
         * pointer was computed FROM. Query one page-pair below the fault. */
        {
            MEMORY_BASIC_INFORMATION nmbi;
            SIZE_T ngot = VirtualQuery((LPCVOID)(uintptr_t)(faultAddr - 0x2000), &nmbi, sizeof(nmbi));
            p = veh_append(p, end, " below: ");
            if (ngot == sizeof(nmbi)) {
                p = veh_append(p, end, nmbi.State == MEM_COMMIT ? "COMMIT" :
                                       nmbi.State == MEM_RESERVE ? "RESERVE" : "FREE");
                p = veh_append(p, end, "/");
                p = veh_append(p, end, nmbi.Type == MEM_IMAGE ? "IMAGE" :
                                       nmbi.Type == MEM_MAPPED ? "MAPPED" :
                                       nmbi.Type == MEM_PRIVATE ? "PRIVATE" : "none");
                p = veh_append(p, end, " allocBase=");
                p = veh_hex64(p, end, (unsigned long long)(uintptr_t)nmbi.AllocationBase);
                p = veh_append(p, end, " size=");
                p = veh_hex64(p, end, (unsigned long long)nmbi.RegionSize);
            } else {
                p = veh_append(p, end, "query-fail");
            }
        }
        p = veh_append(p, end, " exeBase=");
        p = veh_hex64(p, end, g_crumbExeBase);
        p = veh_append(p, end, " dllBase=");
        p = veh_hex64(p, end, g_crumbDllBase);
    }
    // Fault-only context: distinguish a bad memcpy source from a corrupt length.
    // No heap allocation, CRT formatting, raw pointer dereference, or recovery.
#if defined(_M_X64) || defined(__x86_64__)
    if (ep->ContextRecord) {
        const CONTEXT& c=*ep->ContextRecord;
        const char* names[]={"rax","rbx","rcx","rdx","rsi","rdi","r8","r9",
                             "r10","r11","r12","r13","r14","r15","rsp","rbp"};
        const unsigned long long values[]={c.Rax,c.Rbx,c.Rcx,c.Rdx,c.Rsi,c.Rdi,c.R8,c.R9,
                                            c.R10,c.R11,c.R12,c.R13,c.R14,c.R15,c.Rsp,c.Rbp};
        p=veh_append(p,end,"\n[VEH-REGS]");
        for (unsigned i=0;i<16;++i) {
            p=veh_append(p,end," ");p=veh_append(p,end,names[i]);
            p=veh_append(p,end,"=");p=veh_hex64(p,end,values[i]);
        }
        // GHC uses RBP as its stack cursor. ReadProcessMemory bounds a failed
        // read safely if this register is unrelated or corrupt at the fault.
        unsigned long long words[24];
        SIZE_T got=0;
        const BOOL read=ReadProcessMemory(GetCurrentProcess(),
            reinterpret_cast<LPCVOID>(c.Rbp),words,sizeof(words),&got);
        p=veh_append(p,end,"\n[VEH-STG] rbpWords=");
        if (read && got==sizeof(words)) {
            for (unsigned i=0;i<24;++i) {
                p=veh_append(p,end," ");p=veh_hex64(p,end,words[i]);
            }
        } else p=veh_append(p,end,"unreadable");
    }
#endif
    p = veh_append(p, end, "\n[VEH-CRUMB] (GHC RTS VEH prints next; returning CONTINUE_SEARCH)\n");

    HANDLE h = GetStdHandle(STD_ERROR_HANDLE);
    if (h && h != INVALID_HANDLE_VALUE) {
        DWORD wrote = 0;
        WriteFile(h, buf, (DWORD)(p - buf), &wrote, nullptr);
        FlushFileBuffers(h);
    }
    veh_owner_write(ep, faultAddr, accessType);   // [VEH-OWNER]: after the crumb write, never before it
    return EXCEPTION_CONTINUE_SEARCH;
}

void renderer_register_crash_crumbs(const long long* phasePtr,
                                    const long long* occlPtr,
                                    const long long* palPtr,
                                    unsigned long long ghcHeapLo,
                                    unsigned long long ghcHeapHi) {
    g_crumbPhasePtr = phasePtr;
    g_crumbOcclPtr  = occlPtr;
    g_crumbPalPtr   = palPtr;
    /* Hotfix C: the same cell answers "where was Haskell?" for a HANG as it does for an
     * AV. Free to share — the watchdog only ever reads it, off the frame path. */
    HangWatchdog_SetPhasePtr(phasePtr);
    g_ghcHeapLo.store(ghcHeapLo, std::memory_order_relaxed);
    g_ghcHeapHi.store(ghcHeapHi, std::memory_order_relaxed);
    /* Arena-identification: capture module bases now (NOT in the handler). */
    g_crumbExeBase = (unsigned long long)(uintptr_t)GetModuleHandleA(nullptr);
    {
        HMODULE hm = nullptr;
        if (GetModuleHandleExA(GET_MODULE_HANDLE_EX_FLAG_FROM_ADDRESS |
                               GET_MODULE_HANDLE_EX_FLAG_UNCHANGED_REFCOUNT,
                               (LPCSTR)&renderer_register_crash_crumbs, &hm))
            g_crumbDllBase = (unsigned long long)(uintptr_t)hm;
    }
    bool wasInstalled = g_vehInstalled.exchange(true);
    if (!wasInstalled) {
        AddVectoredExceptionHandler(1 /* first-hook */, veh_crumb_handler);
        // One-shot armed print (normal stdio fine here — NOT in the handler). Cohort
        // rule: log the armed state so legs can ASSERT the handler is installed;
        // never read silence as success.
        std::printf("[VEH-CRUMB] armed: first-hook VEH installed; phasePtr=%p occlPtr=%p palPtr=%p ghcHeap=[0x%llx,0x%llx) exeBase=0x%llx dllBase=0x%llx\n",
                    (void*)phasePtr, (void*)occlPtr, (void*)palPtr,
                    (unsigned long long)ghcHeapLo, (unsigned long long)ghcHeapHi,
                    g_crumbExeBase, g_crumbDllBase);
        std::fflush(stdout);
    } else {
        // Idempotent re-registration: refresh crumb pointers, handler stays installed.
        std::printf("[VEH-CRUMB] re-armed: crumb pointers refreshed (handler already installed)\n");
        std::fflush(stdout);
    }
}

void renderer_update_crash_heap_bounds(unsigned long long ghcHeapLo,
                                       unsigned long long ghcHeapHi) {
    if (ghcHeapLo == 0 || ghcHeapHi <= ghcHeapLo) return;

    unsigned long long oldLo = g_ghcHeapLo.load(std::memory_order_relaxed);
    while ((oldLo == 0 || ghcHeapLo < oldLo) &&
           !g_ghcHeapLo.compare_exchange_weak(oldLo, ghcHeapLo,
                                               std::memory_order_relaxed,
                                               std::memory_order_relaxed)) {}

    unsigned long long oldHi = g_ghcHeapHi.load(std::memory_order_relaxed);
    while (ghcHeapHi > oldHi &&
           !g_ghcHeapHi.compare_exchange_weak(oldHi, ghcHeapHi,
                                               std::memory_order_relaxed,
                                               std::memory_order_relaxed)) {}
}

/* ---- Lifecycle ---- */

void renderer_init(const RendererConfig_C* config) {
    Renderer_Init(*reinterpret_cast<const RendererConfig*>(config));
}

void renderer_shutdown(void) {
    // INC-2a: STOP THE DECODE POOL FIRST, and do it here rather than behind a new
    // export. j2c::shutdown() previously had zero callers and no C export, so the
    // workers were never joined at all; the queued fix was to export it, but this
    // entry point already exists and is already called, so wiring it here costs
    // no ABI change (and an ABI change means regenerating the import lib, which
    // is the 0xC0000139 hazard).
    //
    // ⚠ ORDER IS LOAD-BEARING. Renderer_Shutdown() reaches
    // Renderer_CleanupSingletons(), which deletes the TextureManager. Any worker
    // still alive past that point calls Renderer_QueueTextureUploadEx ->
    // getTextureManager() and constructs a fresh TextureManager against a
    // destroyed VkDevice. Pool down, THEN the renderer. j2c::shutdown() JOINS, so
    // when it returns no worker is still inside a decode.
    //
    // VERIFIED THIS ENTRY POINT ACTUALLY RUNS, rather than assumed — the viewer
    // has TWO teardown paths (SessionCleanup.hs):
    //   - NORMAL logout (:178) calls rendererShutdown. This is the path that
    //     matters and the one the ordering above protects.
    //   - TP-RESTART (:110) deliberately does NOT ("it touches corrupted heap and
    //     AVs") and exits immediately. That path is SAFE WITHOUT US: it never
    //     reaches Renderer_CleanupSingletons either, so nothing is destroyed
    //     under a live worker — process exit is the teardown.
    // ⛔ Do NOT "fix" the TP-restart path by adding a rendererShutdown call to it.
    // It was removed for a real AV, and the pool does not need it there.
    {
        /* KEPT witness (Envy 12-04): how many long text items crossed as head + CONT
         * this session. heads=0 conts=0 means the gather never ran (frame cost 0). */
        const UiTextGather::Stats& st = UiTextGather::stats();
        std::printf("[UITEXT-CONT] heads=%llu conts=%llu orphans=%llu capHits=%llu\n",
                    (unsigned long long)st.heads, (unsigned long long)st.conts,
                    (unsigned long long)st.orphans, (unsigned long long)st.capHits);
        std::fflush(stdout);
    }
    ::j2c::shutdown();
    Renderer_Shutdown();
}

void renderer_reset_all_resources(void) {
    Renderer_ResetAllResources();
}

/* ---- Buffer management ---- */

BufferHandle_C renderer_create_buffer(BufferType_C type, uint32_t size, const void* data) {
    try {
        if (type == RENDERER_BUFFER_SKINNED_VERTEX) {   // VQUANT: rigged records -> skinned upload
            if (size == 0 || size % sizeof(SkinnedPBRVertex) != 0) return 0;
            return Renderer_CreateSkinnedBuffer(size / uint32_t(sizeof(SkinnedPBRVertex)),
                                                static_cast<const SkinnedPBRVertex*>(data));
        }
        if (type > 1u) return 0;
        return Renderer_CreateBuffer(static_cast<BufferType>(type), size, data);
    }
    FFI_CATCH_RET("renderer_create_buffer", 0)
}

void renderer_destroy_buffer(BufferHandle_C handle) {
    Renderer_DestroyBuffer(handle);
}

uint64_t renderer_get_atlas_full_count(void) {
    return Renderer_GetAtlasFullCount();
}

void renderer_get_atlas_usage_stats(uint32_t* out_v_used, uint32_t* out_v_cap,
                                    uint32_t* out_i_used, uint32_t* out_i_cap,
                                    uint32_t* out_v_max_free, uint32_t* out_i_max_free,
                                    uint32_t* out_v_small_starved,
                                    uint32_t* out_i_small_starved) {
    Renderer_GetAtlasUsageStats(out_v_used, out_v_cap, out_i_used, out_i_cap,
                                out_v_max_free, out_i_max_free,
                                out_v_small_starved, out_i_small_starved);
}

void renderer_get_host_atlas_usage(uint32_t* out_used, uint32_t* out_cap) {
    Renderer_GetHostAtlasUsage(out_used, out_cap);
}

uint64_t renderer_get_host_atlas_full_count(void) {   // [TPFIX B]
    return Renderer_GetHostAtlasFullCount();
}

void renderer_prewarm_host_atlas(void) {
    Renderer_PrewarmHostAtlas();
}

void renderer_get_mem_pool_stats(uint64_t* out_live_bytes, uint32_t* out_live_blocks,
                                 uint64_t* out_host_spill_bytes) {
    Renderer_GetMemPoolStats(out_live_bytes, out_live_blocks, out_host_spill_bytes);
}

/* ---- Texture management ---- */

TextureHandle_C renderer_create_texture(uint32_t width, uint32_t height, const void* rgbaPixels) {
    try { return Renderer_CreateTexture(width, height, rgbaPixels); }
    FFI_CATCH_RET("renderer_create_texture", 0)
}

/* UI-drawn textures (TP-screen logo etc): UNORM storage so sRGB-encoded pixels
 * pass through the UNORM overlay pass unchanged (UI gamma fix follow-up). */
TextureHandle_C renderer_create_texture_ui(uint32_t width, uint32_t height, const void* rgbaPixels) {
    try { return Renderer_CreateTextureUI(width, height, rgbaPixels); }
    FFI_CATCH_RET("renderer_create_texture_ui", 0)
}

void renderer_destroy_texture(TextureHandle_C handle) {
    Renderer_DestroyTexture(handle);
}

TextureHandle_C renderer_create_texture_ex(uint32_t width, uint32_t height,
                                            const void* pixels, uint32_t components,
                                            uint8_t flipY) {
    try { return Renderer_CreateTextureEx(width, height, pixels, components, flipY != 0); }
    FFI_CATCH_RET("renderer_create_texture_ex", 0)
}

uint64_t renderer_texture_to_imgui_id(TextureHandle_C handle) {
    return Renderer_TextureToImGuiId(handle);
}

/* ---- Material management ---- */

MaterialHandle_C renderer_create_material(const MaterialParams_C* params) {
    try { return Renderer_CreateMaterial(*reinterpret_cast<const MaterialParams*>(params)); }
    FFI_CATCH_RET("renderer_create_material", 0)
}

MaterialHandle_C renderer_create_material_face_sign(const MaterialParams_C* params, float legacyFaceSign) {
    try { return Renderer_CreateMaterial(*reinterpret_cast<const MaterialParams*>(params), legacyFaceSign); }
    FFI_CATCH_RET("renderer_create_material_face_sign", 0)
}

void renderer_destroy_material(MaterialHandle_C handle) {
    Renderer_DestroyMaterial(handle);
}

/* ---- Frame submission ---- */

void renderer_prepare_frame(void) {
    try { Renderer_PrepareFrame(); }
    FFI_CATCH_VOID("renderer_prepare_frame")
}

void renderer_begin_frame(void) {
    try { Renderer_BeginFrame(); }
    FFI_CATCH_VOID("renderer_begin_frame")
}

void renderer_clear_draws(void) {
    try { Renderer_ClearDraws(); }
    FFI_CATCH_VOID("renderer_clear_draws")
}

void renderer_end_frame(void) {
    try {
        Renderer_EndFrame();
        // [P0-ENTROPY] morphism-P0 feed-bytes ruler: once-per-frame window tick
        // (default-ON, self-silencing when no avatar recompute was fed this window).
        Renderer_AnimUnitFrameBoundary();
    }
    FFI_CATCH_VOID("renderer_end_frame")
}

void renderer_record_scene(void) {
    try { Renderer_RecordScene(); }
    FFI_CATCH_VOID("renderer_record_scene")
}

void renderer_submit_and_present(void) {
    try { Renderer_SubmitAndPresent(); }
    FFI_CATCH_VOID("renderer_submit_and_present")
}

/* ---- Draw submission ---- */

void renderer_submit_draws(const DrawCommand_C* commands, uint32_t count) {
    try { Renderer_SubmitDraws(reinterpret_cast<const DrawCommand*>(commands), count); }
    FFI_CATCH_VOID("renderer_submit_draws")
}

void renderer_submit_skinned_draws(const void* commands, uint32_t count) {
    try { Renderer_SubmitSkinnedDraws(reinterpret_cast<const SkinnedDrawCommand*>(commands), count); }
    FFI_CATCH_VOID("renderer_submit_skinned_draws")
}

void renderer_submit_draws_with_hashes(const DrawCommand_C* commands, const uint32_t* hashes, uint32_t count) {
    try { Renderer_SubmitDrawsWithHashes(reinterpret_cast<const DrawCommand*>(commands), hashes, count); }
    FFI_CATCH_VOID("renderer_submit_draws_with_hashes")
}

void renderer_submit_skinned_draws_with_hashes(const void* commands, const uint32_t* hashes, uint32_t count) {
    try { Renderer_SubmitSkinnedDrawsWithHashes(reinterpret_cast<const SkinnedDrawCommand*>(commands), hashes, count); }
    FFI_CATCH_VOID("renderer_submit_skinned_draws_with_hashes")
}

void renderer_submit_terrain_draws(const DrawCommand_C* commands, uint32_t count) {
    try { Renderer_SubmitTerrainDraws(reinterpret_cast<const DrawCommand*>(commands), count); }
    FFI_CATCH_VOID("renderer_submit_terrain_draws")
}

/* ---- Terrain ---- */

void renderer_terrain_load_heightmap(const float* data, uint32_t gridsPerEdge) {
    Renderer_LoadTerrainHeightmap(data, gridsPerEdge);
}

void renderer_terrain_set_textures(TextureHandle_C layer0, TextureHandle_C layer1,
                                    TextureHandle_C layer2, TextureHandle_C layer3) {
    Renderer_SetTerrainTextures(layer0, layer1, layer2, layer3);
}

void renderer_terrain_set_params(float startHeight, float heightRange, float detailScale) {
    Renderer_SetTerrainParams(startHeight, heightRange, detailScale);
}

void renderer_terrain_set_origin(float x, float y, float z) {
    Renderer_SetTerrainOrigin(x, y, z);
}

void renderer_terrain_set_ground_mix(float s00, float s01, float s10, float s11,
                                     float r00, float r01, float r10, float r11,
                                     uint32_t globalX, uint32_t globalY) {
    const float start[4] = {s00, s01, s10, s11}, range[4] = {r00, r01, r10, r11};
    try { Renderer_SetTerrainGroundMix(start, range, globalX, globalY); }
    FFI_CATCH_VOID("renderer_terrain_set_ground_mix")
}

void renderer_terrain_auto_submit(const float cameraPos[3]) {
    try {
        Renderer_UpdateTerrainLOD(cameraPos);
        uint32_t count = 0;
        const DrawCommand* draws = Renderer_GetTerrainDrawCommands(&count);
        if (count > 0 && draws != nullptr) {
            Renderer_SubmitTerrainDraws(draws, count);
        }
    }
    FFI_CATCH_VOID("renderer_terrain_auto_submit")
}

void renderer_submit_water_draws(const DrawCommand_C* commands, uint32_t count) {
    try { Renderer_SubmitWaterDraws(reinterpret_cast<const DrawCommand*>(commands), count); }
    FFI_CATCH_VOID("renderer_submit_water_draws")
}

void renderer_submit_hud_draws(const DrawCommand_C* commands, uint32_t count) {
    try { Renderer_SubmitHudDraws(reinterpret_cast<const DrawCommand*>(commands), count); }
    FFI_CATCH_VOID("renderer_submit_hud_draws")
}

/* ---- Camera ---- */

static void hoverCaptureCamera(const float* view, const float* proj);   /* [HOVERTEXT] below */

void renderer_set_camera(const CameraParams_C* camera) {
    const CameraParams& cp = *reinterpret_cast<const CameraParams*>(camera);
    Renderer_SetCamera(cp);
    hoverCaptureCamera(cp.viewMatrix, cp.projMatrix);   /* the viewer's per-frame camera path */
}

/* [HOVERTEXT] this frame's camera, kept for the floating-text pass (both run on the render thread). */
static float s_hvView[16], s_hvProj[16];
static bool  s_hvCam = false;

static void hoverCaptureCamera(const float* view, const float* proj) {
    if (!view || !proj) return;
    memcpy(s_hvView, view, sizeof(s_hvView));
    memcpy(s_hvProj, proj, sizeof(s_hvProj));
    s_hvCam = true;
}

void renderer_set_camera_matrices(const float view[16], const float proj[16], const float pos[3]) {
    Renderer_SetCameraMatrices(view, proj, pos);
    hoverCaptureCamera(view, proj);
}

/* [HOVERTEXT] World position (SL coords) of a scene object: its local position through the parent
 * chain. An avatar attachment is placed relative to the avatar ROOT (the attachment point is not
 * resolved here), which is close for titlers and the like. HUD attachments are reported, not drawn. */
static bool hoverWorldPos(uint32_t lid, float out[3], float& scaleZ, bool& isHud) {
    CSceneObject o;
    if (!scene_get_object(lid, &o)) return false;
    scaleZ = o.scaleZ;
    isHud = false;
    float p[3] = {o.posX, o.posY, o.posZ};
    uint8_t state = o.state;
    uint32_t parent = o.parentId;
    for (int d = 0; d < 16; ++d) {
        const uint8_t ap = static_cast<uint8_t>((state >> 4) | (state << 4));
        if (ap >= 31 && ap <= 38) { isHud = true; return true; }
        if (parent == 0) break;
        CSceneObject q;
        if (!scene_get_object(parent, &q)) return false;
        /* p = q.pos + rotate(q.rot, p) */
        const float qx = q.rotX, qy = q.rotY, qz = q.rotZ, qw = q.rotW;
        const float tx = 2.0f * (qy * p[2] - qz * p[1]);
        const float ty = 2.0f * (qz * p[0] - qx * p[2]);
        const float tz = 2.0f * (qx * p[1] - qy * p[0]);
        const float rx = p[0] + qw * tx + (qy * tz - qz * ty);
        const float ry = p[1] + qw * ty + (qz * tx - qx * tz);
        const float rz = p[2] + qw * tz + (qx * ty - qy * tx);
        p[0] = q.posX + rx; p[1] = q.posY + ry; p[2] = q.posZ + rz;
        state = q.state;
        parent = q.parentId;
    }
    out[0] = p[0]; out[1] = p[1]; out[2] = p[2];
    return true;
}

/* [HOVERTEXT] llSetText floating text (bug batch 2 s2). PIN_RENDER: once per ImGui frame, from the
 * first renderer_submit_ui of that frame. It reads the change-driven table the object updates fill
 * (scene_hover_text_snapshot) and draws each entry above its object, with ZERO per-frame Haskell.
 * Style (owner 16:44): creator RGB, ~0.9x UI font, no plate. Coordinator defaults, for the owner to
 * see: Hi-Z occluded like name tags, 1 px shadow, 20 m with a fade from 16 m, HUDs skipped.
 * Wire alpha byte is inverted (0 = opaque), settled from our captures. Opt-out OPENGIRL_HOVERTEXT=0. */
static std::atomic<uint8_t> s_hvUserVisible{1};   /* F8 toggle (owner 09-30); default shown */
static void drawHoverTexts() {
    static int s_enabled = -1;
    if (s_enabled < 0) {
        const char* e = og_getenv("OPENGIRL_HOVERTEXT");
        s_enabled = (e && e[0] == '0') ? 0 : 1;
        printf("[HOVERTEXT] %s\n", s_enabled ? "on (OPENGIRL_HOVERTEXT=0 opts out)" : "off: OPENGIRL_HOVERTEXT=0");
        fflush(stdout);
    }
    if (!s_enabled || !s_hvCam || !s_hvUserVisible.load(std::memory_order_relaxed)) return;
    static int s_lastFrame = -1;
    const int frame = ImGui::GetFrameCount();
    if (frame == s_lastFrame) return;
    s_lastFrame = frame;
    const auto hvT0 = std::chrono::steady_clock::now();   /* per-frame cost of this pass */

    static std::vector<HoverTextEntry> entries;
    static uint64_t s_lastSets = 0, s_lastClears = 0;
    uint64_t sets = 0, clears = 0;
    scene_hover_text_snapshot(entries, &sets, &clears);
    uint32_t drawn = 0, tooFar = 0, offscreen = 0, occluded = 0, hud = 0, missing = 0;
    if (!entries.empty()) {
        ImDrawList* dl = ImGui::GetBackgroundDrawList();
        ImFont* font = ImGui::GetFont();
        const float sz = ImGui::GetFontSize() * 0.9f;
        const ImVec2 disp = ImGui::GetIO().DisplaySize;
        const float* V = s_hvView;
        const float* P = s_hvProj;
        for (const HoverTextEntry& e : entries) {
            float wp[3], scaleZ = 0.0f; bool isHud = false;
            if (!hoverWorldPos(e.lid, wp, scaleZ, isHud)) { ++missing; continue; }
            if (isHud) { ++hud; continue; }
            /* Anchor above the object, converted SL (X fwd, Y left, Z up) -> engine (X right, Y up, Z back). */
            const float sx = wp[0], sy = wp[1], sz2 = wp[2] + scaleZ * 0.5f + 0.15f;
            const float ex = -sy, ey = sz2, ez = -sx;
            /* View space (column-major), then clip. */
            const float vx = V[0] * ex + V[4] * ey + V[8]  * ez + V[12];
            const float vy = V[1] * ex + V[5] * ey + V[9]  * ez + V[13];
            const float vz = V[2] * ex + V[6] * ey + V[10] * ez + V[14];
            const float vw = V[3] * ex + V[7] * ey + V[11] * ez + V[15];
            const float dist = std::sqrt(vx * vx + vy * vy + vz * vz);
            if (dist > 20.0f) { ++tooFar; continue; }
            const float cx = P[0] * vx + P[4] * vy + P[8]  * vz + P[12] * vw;
            const float cy = P[1] * vx + P[5] * vy + P[9]  * vz + P[13] * vw;
            const float cw = P[3] * vx + P[7] * vy + P[11] * vz + P[15] * vw;
            if (cw <= 1.0e-4f) { ++offscreen; continue; }
            const float ndcX = cx / cw, ndcY = cy / cw;
            if (ndcX < -1.2f || ndcX > 1.2f || ndcY < -1.2f || ndcY > 1.2f) { ++offscreen; continue; }
            /* Hi-Z occlusion, the name-tag rule: hidden only when the whole tile is >= 0.15 m nearer. */
            const float pyr = Renderer_HiZDepthAtNDC(ndcX, ndcY);
            if (pyr > 0.001f) {
                const float d = cw - 0.15f;
                const float ndcD = (d <= 1.0e-4f) ? 1.0f : P[14] / d - P[10];
                if (pyr > ndcD) { ++occluded; continue; }
            }
            const float fade = dist <= 16.0f ? 1.0f : (20.0f - dist) / 4.0f;
            const uint8_t r = e.rgba & 0xFF, g = (e.rgba >> 8) & 0xFF, b = (e.rgba >> 16) & 0xFF;
            const float a = ((255 - ((e.rgba >> 24) & 0xFF)) / 255.0f) * fade;
            if (a < 0.02f) continue;
            const float hx = (ndcX + 1.0f) * 0.5f * disp.x, hy = (ndcY + 1.0f) * 0.5f * disp.y;
            /* Lines centred and stacked UPWARD from the anchor: the last line sits on it. */
            std::vector<std::pair<size_t, size_t>> lines;
            size_t st = 0;
            for (size_t i = 0; i <= e.text.size(); ++i)
                if (i == e.text.size() || e.text[i] == '\n') { lines.emplace_back(st, i); st = i + 1; }
            const float lh = sz * 1.1f;
            float y = hy - lh * static_cast<float>(lines.size());
            const ImU32 col = IM_COL32(r, g, b, static_cast<int>(a * 255.0f));
            const ImU32 shadow = IM_COL32(0, 0, 0, static_cast<int>(a * 200.0f));
            for (const auto& ln : lines) {
                const char* b0 = e.text.data() + ln.first;
                const char* b1 = e.text.data() + ln.second;
                const ImVec2 ext = font->CalcTextSizeA(sz, FLT_MAX, 0.0f, b0, b1);
                const ImVec2 pos(hx - ext.x * 0.5f, y);
                dl->AddText(font, sz, ImVec2(pos.x + 1.0f, pos.y + 1.0f), shadow, b0, b1);
                dl->AddText(font, sz, pos, col, b0, b1);
                y += lh;
            }
            ++drawn;
        }
    }
    /* Cost of this frame's pass (snapshot + per-entry scene reads + draw), accumulated between log lines. */
    const auto hvT1 = std::chrono::steady_clock::now();
    const double us = std::chrono::duration<double, std::micro>(hvT1 - hvT0).count();
    static double s_usSum = 0.0, s_usMax = 0.0;
    static uint32_t s_usN = 0;
    s_usSum += us; if (us > s_usMax) s_usMax = us; ++s_usN;
    /* Log on a set/clear change, at most one line per 5 s (it was ~2/s in a busy replay). */
    static bool s_pending = false;
    static std::chrono::steady_clock::time_point s_lastLog{};
    if (sets != s_lastSets || clears != s_lastClears) { s_pending = true; s_lastSets = sets; s_lastClears = clears; }
    if (s_pending && hvT1 - s_lastLog >= std::chrono::seconds(5)) {
        printf("[HOVERTEXT] sets=%llu clears=%llu entries=%zu drawn=%u far=%u offscreen=%u occluded=%u hud=%u missing=%u"
               " passUs mean=%.1f max=%.1f frames=%u\n",
               (unsigned long long)sets, (unsigned long long)clears, entries.size(),
               drawn, tooFar, offscreen, occluded, hud, missing,
               s_usN ? s_usSum / s_usN : 0.0, s_usMax, s_usN);
        fflush(stdout);
        s_pending = false; s_lastLog = hvT1;
        s_usSum = 0.0; s_usMax = 0.0; s_usN = 0;
    }
}

void renderer_set_terrain_draw_distance(float meters) {
    Renderer_SetTerrainDrawDistance(meters);
}

void renderer_set_shadow_quality(uint32_t sizeTexels) {
    Renderer_SetShadowQuality(sizeTexels);
}

void renderer_set_water_quality(uint32_t quality) {
    Renderer_SetWaterQuality(quality);
}

uint32_t renderer_get_water_quality(void) {
    return Renderer_GetWaterQuality();
}

void renderer_set_shadows_off(int32_t off) {
    Renderer_SetShadowsOff(off);
}

uint32_t renderer_get_shadow_quality(void) {
    return Renderer_GetShadowQuality();
}

int32_t renderer_set_mesh_detail(int32_t mode) {
    /* AUTO (-2) = MEDIUM (tier 1, read at 3 px: mesh_cache.h ladder_tier_px_scale) on every card -- the owner's order
     * (voice 10-14 06:26): a working decimator DEFAULT-ON in the Saturday kit, tier MEDIUM 3 px (06:24); Envy [6f2742]
     * plan memory/_SATURDAY_DECIMATOR_PLAN_2026-10-17.md. Was FAITHFUL (Envy ruling 10-02, lane M M3 memo s4). The rigged
     * class is OFF in code (ladder_pool.h kRiggedClass), so worn layers are not decimated by this; scenery ladders are drawn
     * only at user tier >= 1, so this flip is what turns them on. A saved explicit pick (0 FAITHFUL, -1 OFF) still wins. */
    int32_t tier = (mode == -2) ? 1 : std::min<int32_t>(2, std::max<int32_t>(-1, mode));
    /* [MEDIUM-MEASURE lane M 10-06] OPENGIRL_LADDER_USER_TIER=-1..2 overrides the Prefs tier (measurement legs only: gate
     * scaffolding, deleted after the MEDIUM block; the shipped default is changed in code, not by this env). */
    if (const char* e = og_getenv("OPENGIRL_LADDER_USER_TIER"); e && e[0]) tier = std::min<int32_t>(2, std::max<int32_t>(-1, std::atoi(e)));
    ladder_pool::set_user_tier(tier);
    static const char* kName[4] = {"OFF", "FAITHFUL", "LOSSY", "AGGRESSIVE"};   /* LOSSY = MEDIUM (3 px); name kept for log readers */
    std::printf("[MESH-DETAIL] mode=%d -> tier=%s (heapMB=%u)\n", (int)mode, kName[tier + 1], vramscale::get().mainHeapMB);
    std::fflush(stdout);
    return tier;
}

void renderer_set_shadow_caster_distance(float avatarMeters, float objectMeters) {
    try { Renderer_SetShadowCasterDistance(avatarMeters, objectMeters); }
    FFI_CATCH_VOID("renderer_set_shadow_caster_distance")
}

void renderer_set_genlod_enabled(uint8_t enabled) {
    r71_genlod_set_runtime(enabled != 0);
}

void renderer_set_genlod_theta(float v) {
    r71_genlod_set_theta_base(v);
}

/* R7.1 band-ladder runtime setters (2026-09-18). Delegates in the same shape as the theta setter above.
 *
 * These exist because the Advanced Graphics panel needs to move the band BOUNDARIES without a restart, and
 * until 2026-09-18 the three values behind them were one-shot statics with no setter at all.
 *
 * HONEST SCOPE, so a slider is not oversold:
 *   * renderer_set_genlod_theta2 IS a live visual control (with tier 2 armed): theta2 is the boundary
 *     between HIGH and the gentler near band, and the walk fold re-folds an avatar when its tier changes.
 *   * renderer_set_genlod_band_frac / band2_frac are NOT live visual controls. The band's vertex and index
 *     bytes are welded once at mesh-create time (makeBand), so a fraction change only affects meshes built
 *     afterwards; nothing re-welds an existing band. They are exposed so a future re-mint trigger can make
 *     them live, and so a non-slider caller can set them before a mesh load.
 *   * All three are NO-OPS while their env gate is set -- the env must keep winning for bench legs. */
void renderer_set_genlod_band_frac(float v) {
    r71_genlod_set_band_frac(v);
}
void renderer_set_genlod_band2_frac(float v) {
    r71_genlod_set_band2_frac(v);
}
void renderer_set_genlod_theta2(float v) {
    r71_genlod_set_theta2(v);
}

/* [QEM TIERS 2026-09-22] decimator tier: 0 OFF, 1 FAITHFUL (default), 2 LOSSY, 3 AGGRESSIVE. Out-of-range values
 * are ignored; a no-op while OPENGIRL_DECIMATOR_TIER pins the tier. Like the fraction setters it is NOT a live
 * visual control for bands already built (their bytes are fixed at mesh create); OFF is live (no band draws). */
void renderer_set_decimator_tier(uint32_t tier) {
    r71_genlod_set_tier((int)tier);
}
uint32_t renderer_get_decimator_tier(void) {
    return (uint32_t)r71_genlod_tier();
}

void renderer_set_render_resolution(uint32_t targetHeight) {
    Renderer_SetRenderResolution(targetHeight);
}

uint8_t renderer_set_windowed(uint8_t windowed) {
    return Renderer_SetWindowed(windowed != 0) ? 1 : 0;
}

uint8_t renderer_is_windowed(void) {
    return Renderer_IsWindowed() ? 1 : 0;
}

void renderer_get_camera(float outView[16], float outProj[16], float outPos[3]) {
    Renderer_GetCamera(outView, outProj, outPos);
}

void renderer_set_hud_camera(const float view[16], const float proj[16], const float pos[3]) {
    Renderer_SetHudCamera(view, proj, pos);
}

void renderer_skip_hud_rebuild(void) {
    Renderer_SkipHudRebuild();
}

void renderer_invalidate_hud_cache(void) {
    Renderer_InvalidateHudCache();
}

void renderer_skip_scene_rebuild(void) {
    Renderer_SkipSceneRebuild();
}

void renderer_skip_imgui_rebuild(void) {
    Renderer_SkipOverlayRebuild();
}

/* ---- GPU-driven Phase 1: Surgical transform SSBO updates ---- */

void renderer_update_transform(uint32_t transformIndex, const float modelMatrix[16]) {
    Renderer_UpdateTransform(transformIndex, modelMatrix);
}

void renderer_update_transforms_batch(
    const uint32_t* transformIndices, const float* modelMatrices, uint32_t count) {
    try { Renderer_UpdateTransformsBatch(transformIndices, modelMatrices, count); }
    FFI_CATCH_VOID("renderer_update_transforms_batch")
}

uint32_t renderer_get_draw_transform_map(uint32_t* outIndices, uint32_t maxCount) {
    return Renderer_GetDrawTransformMap(outIndices, maxCount);
}

/* ---- GPU-driven Phase 2: GPU frustum culling ---- */

void renderer_gpu_cull_set_enabled(uint8_t enabled) {
    Renderer_SetGpuCullingEnabled(enabled != 0);
}

uint32_t renderer_gpu_cull_visible_count(void) {
    return Renderer_GetGpuCullVisibleCount();
}

/* ---- Environment ---- */

void renderer_set_environment(const EnvironmentParams_C* env) {
    Renderer_SetEnvironment(*reinterpret_cast<const EnvironmentParams*>(env));
}

void renderer_set_sky_params(const SkyParams_C* sky) {
    Renderer_SetSkyParams(*reinterpret_cast<const SkyParams*>(sky));
}

void renderer_set_water_params(const WaterParams_C* water) {
    Renderer_SetWaterParams(*reinterpret_cast<const WaterParams*>(water));
}

void renderer_set_lights(const LightData_C* lights, uint32_t count) {
    Renderer_SetLights(reinterpret_cast<const LightData*>(lights), count);
}

void renderer_set_indoor_boxes(uint32_t count, const float* boxes, float kSky, float kHemi) {
    Renderer_SetIndoorBoxes(count, boxes, kSky, kHemi);
}

/* ---- Window ---- */

void renderer_notify_resize(uint32_t width, uint32_t height) {
    Renderer_NotifyResize(width, height);
}

/* ---- Texture pipeline ---- */

uint8_t renderer_queue_texture_upload(const uint8_t uuid[16], const uint8_t* data,
                                       uint32_t width, uint32_t height,
                                       uint32_t components, int32_t discardLevel,
                                       float distSq, uint8_t inFrustum, uint8_t allow_downgrade) {
    try { return Renderer_QueueTextureUpload(uuid, data, width, height, components, discardLevel, distSq, inFrustum != 0, allow_downgrade != 0) ? 1 : 0; }
    FFI_CATCH_RET("renderer_queue_texture_upload", 0)
}

// NVJ-DELETE (2026-10-28): the nvJPEG2000 GPU lane is gone from the engine.
// Both exports are KEPT as constant-0 stubs so the Haskell exe needs no change
// and no relink: 0 = "GPU lane unavailable" / "last decode ran on the CPU",
// which is now always true. Haskell-side cleanup (FFI.hs, TextureCache.hs
// nvjAvail) is a follow-up ticket; drop these two only together with it.
uint8_t renderer_nvjpeg2k_available(void) {
    return 0;
}

uint8_t renderer_last_decode_path(void) {
    return 0;
}

uint32_t renderer_gpu_vendor_id(void) {
    return Renderer_GetGpuVendorId();
}

uint8_t renderer_queue_texture_upload_j2c(const uint8_t uuid[16],
                                          const uint8_t* j2c, uint32_t j2cLen,
                                          int32_t discardLevel, float distSq,
                                          uint8_t inFrustum,
                                          uint32_t* outWidth, uint32_t* outHeight,
                                          uint8_t allow_downgrade) {
  try {
    // The viewer is closing: start no decode. Nobody stops the Haskell texture workers, and one that the end of the
    // process catches inside OpenJPEG can hold the heap's lock; what still runs at exit then waits for it for ever.
    // "Skipped" = nothing is retried, nothing counts as failed. (Seen: "[TM-RETIRED] late upload", three in one run.)
    const auto closing = [&] {
        if (!::j2c::stopped()) return false;
        if (outWidth) *outWidth = 0;
        if (outHeight) *outHeight = 0;
        return true;
    };
    if (closing()) return RENDERER_TEXUP_SKIPPED_RES;
    std::vector<uint8_t> rgba;
    uint32_t w = 0, h = 0;
    // Census hygiene: clear this thread's component-count slot BEFORE the
    // decode, so a value left over from an earlier decode on this thread
    // cannot be misread as belonging to this one (a TAM hit below never
    // enters j2c_decode.cpp and therefore never writes the slot).
    ::j2c::resetLastNumComps();
    // Engine-side CPU (OpenJPEG) decode is the ONLY lane: the nvJPEG2000 GPU
    // lane that used to run first here was deleted 2026-10-28 (NVJ-DELETE,
    // S5R A/B). Before the engine had this lane at all, this returned 0 and
    // the caller fell all the way back to the Haskell decoder over `safe` FFI.
    //
    // NOTE `::j2c::` is qualified from the global namespace deliberately -- the
    // BYTE-POINTER PARAMETER of this function is also named `j2c`, so the
    // unqualified name resolves to the parameter and does not compile.
    // Storm-war B: count decodes, default-ON. A rate needs a denominator.
    static std::atomic<uint64_t> s_cpuDecodes{0}, s_cpuFailed{0},
                                 s_nvjNextReport{1};

    /* TAM T2 READ (synchronous twin of the pool worker's hook). Same contract:
     * a hit skips the decode AND the encode; a refusal falls through to the
     * normal path; OPENGIRL_TAM_BC7=0 makes it a no-op that touches no disk.
     * This path is rare post-INC-2c (the async pool is the default route) but it
     * is the one the first ~12 textures of a cold load take, and those are all
     * 5-component bakes -- exactly the class this tier serves. */
    {
        std::vector<uint8_t> blocks;
        uint32_t bm = 0;
        if (tam::lookup(uuid, discardLevel, blocks, w, h, bm)) {
            const uint8_t hitRc = Renderer_QueueTextureUploadBC7(
                uuid, blocks.data(), (uint32_t)blocks.size(), w, h, bm,
                discardLevel, distSq, inFrustum != 0);
            if (hitRc == 1) {
                if (outWidth)  *outWidth  = w;
                if (outHeight) *outHeight = h;
                return hitRc;
            }
            w = 0; h = 0;   // refused -> decode normally
        }
    }

    if (closing()) return RENDERER_TEXUP_SKIPPED_RES;   // again: the look-up above reads the disk
    s_cpuDecodes.fetch_add(1, std::memory_order_relaxed);
    if (!::j2c::decodeToRGBA(j2c, (size_t)j2cLen, discardLevel, rgba, w, h)) {
        s_cpuFailed.fetch_add(1, std::memory_order_relaxed);
        return RENDERER_TEXUP_DECODE_FAILED;  // outWidth/outHeight deliberately left unwritten
    }
    {
        // Same 500-decode cadence as [TEX-NCHIST], so the two lines can be read
        // against each other: cpuFallback MUST track the NCHIST total (that
        // histogram counts successful CPU extractions, and this is their only
        // call site -- grep ::j2c::decodeToRGBA). Field names kept from the
        // two-lane era so existing log readers still parse; nvjOk is a literal 0.
        const uint64_t cpuN = s_cpuDecodes.load(std::memory_order_relaxed);
        uint64_t due = s_nvjNextReport.load(std::memory_order_relaxed);
        if (cpuN >= due && s_nvjNextReport.compare_exchange_strong(due, cpuN + 500,
                                                                  std::memory_order_relaxed)) {
            printf("[TEX-NVJ] decodes=%llu nvjOk=0 cpuFallback=%llu bothFailed=%llu gpuPct=0.0 | "
                   "GPU lane deleted 2026-10-28: CPU OpenJPEG only\n",
                   (unsigned long long)cpuN, (unsigned long long)cpuN,
                   (unsigned long long)s_cpuFailed.load(std::memory_order_relaxed));
            fflush(stdout);
        }
    }
    // The decode honors discardLevel (reduced-res for distant textures), so the
    // returned w/h ARE the true decoded resolution; the resolution-skip logic in
    // queueUpload keys on w*h. Pass discardLevel through for telemetry parity with
    // the CPU path.
    // Quad-state: propagate WHY the engine declined, so the caller can tell a
    // retryable backlog from the normal resolution-skip from a hard failure.
    // See the RENDERER_TEXUP_* block in renderer_c_api.h for the contract and for
    // why 1 must keep meaning OK.
    /* TAM T2: same bake discriminator as the pool worker -- the CPU decode
     * reported >= 5 components. resetLastNumComps() ran at the top of this
     * function, so the slot is unambiguously this decode's. */
    const bool isBake = ::j2c::lastNumComps() >= 5;
    if (isBake) tam::noteBakeCpuDecode();
    const uint8_t rc = Renderer_QueueTextureUploadEx(uuid, rgba.data(), w, h, 4,
                                                     discardLevel, distSq,
                                                     inFrustum != 0, allow_downgrade != 0,
                                                     isBake);
    // Written on every non-decode-failure path, so the caller can also use
    // (rc, w) as a discriminator against an OLD dll that only knows 0/1.
    if (outWidth)  *outWidth  = w;
    if (outHeight) *outHeight = h;

    // Name the first few textures WITH their component count. TextureCache.hs
    // already prints [TEX ENG #n] for these, but Haskell cannot see numcomps —
    // it never touches the codestream on this path any more. (nc=0 used to mean
    // an nvJPEG2000 decode; that lane is deleted, so every row here is CPU.)
    {
        static std::atomic<uint32_t> s_ncSample{0};
        const uint32_t n = s_ncSample.fetch_add(1, std::memory_order_relaxed) + 1;
        if (n <= 8) {
            printf("[TEX ENG-NC #%u] %02x%02x%02x%02x-%02x%02x-%02x%02x-%02x%02x-%02x%02x%02x%02x%02x%02x"
                   " %ux%u nc=%u rc=%u path=%s\n", n,
                   uuid[0],uuid[1],uuid[2],uuid[3], uuid[4],uuid[5], uuid[6],uuid[7],
                   uuid[8],uuid[9], uuid[10],uuid[11],uuid[12],uuid[13],uuid[14],uuid[15],
                   w, h, ::j2c::lastNumComps(), (unsigned)rc, "CPU");
            fflush(stdout);
        }
    }
    return rc;
  }
  FFI_CATCH_RET("renderer_queue_texture_upload_j2c", RENDERER_TEXUP_DECODE_FAILED)
}

// Engine-side CPU J2C decode, async pool. See renderer_c_api.h for the
// rejection-vs-failure contract, which the caller MUST honour.
uint8_t renderer_j2c_submit(const uint8_t uuid[16],
                            const uint8_t* j2c, uint32_t j2cLen,
                            int32_t discardLevel, float distSq,
                            uint8_t inFrustum, uint8_t allow_downgrade,
                            int32_t screenFloorLevel) {
  try {
    return ::j2c::submit(uuid, j2c, j2cLen, discardLevel, distSq,
                         inFrustum != 0, allow_downgrade != 0,
                         screenFloorLevel) ? 1 : 0;
  }
  FFI_CATCH_RET("renderer_j2c_submit", 0)
}

uint32_t renderer_j2c_drain_failures(uint8_t* outUuids, uint32_t maxCount) {
  try { return ::j2c::drainFailures(outUuids, maxCount); }
  FFI_CATCH_RET("renderer_j2c_drain_failures", 0)
}

uint32_t renderer_j2c_drain_completions(RendererJ2cCompletion* out, uint32_t maxCount) {
  try { return ::j2c::drainCompletions(out, maxCount); }
  FFI_CATCH_RET("renderer_j2c_drain_completions", 0)
}

void renderer_j2c_stats(uint32_t* outThreads, uint32_t* outQueued,
                        uint64_t* outBytesInFlight,
                        uint64_t* outDecodedOk, uint64_t* outDecodeFailed,
                        uint64_t* outRejected) {
  try {
    ::j2c::stats(outThreads, outQueued, outBytesInFlight,
                 outDecodedOk, outDecodeFailed, outRejected);
  }
  FFI_CATCH_VOID("renderer_j2c_stats")
}

TextureHandle_C renderer_lookup_texture(const uint8_t uuid[16]) {
    try { return Renderer_LookupTexture(uuid); }
    FFI_CATCH_RET("renderer_lookup_texture", 0)
}

void renderer_credit_texture_lookup(uint8_t resident,
                                    uint32_t additional_count) {
    try { Renderer_CreditTextureLookup(resident != 0, additional_count); }
    FFI_CATCH_VOID("renderer_credit_texture_lookup")
}

uint64_t renderer_texture_lookup_frame_number(void) {
    try { return Renderer_TextureLookupFrameNumber(); }
    FFI_CATCH_RET("renderer_texture_lookup_frame_number", 0)
}

/* FOLIAGE-ALPHA: LL analyzeAlpha verdict (see TextureManager::isSoftAlpha). */
uint8_t renderer_texture_is_soft_alpha(const uint8_t uuid[16]) {
    try { return Renderer_TextureIsSoftAlpha(uuid) ? 1 : 0; }
    FFI_CATCH_RET("renderer_texture_is_soft_alpha", 0)
}

/* FOLIAGE-ALPHA: verdict-flip drain (see TextureManager::drainSoftAlphaFlips). */
uint32_t renderer_drain_soft_alpha_flips(uint8_t* out, uint32_t maxCount) {
    try { return Renderer_DrainSoftAlphaFlips(out, maxCount); }
    FFI_CATCH_RET("renderer_drain_soft_alpha_flips", 0)
}

/* [AMCENSUS] alpha-content profile (see TextureManager::alphaProfile). */
uint32_t renderer_texture_alpha_profile(const uint8_t uuid[16]) {
    try { return Renderer_TextureAlphaProfile(uuid); }
    FFI_CATCH_RET("renderer_texture_alpha_profile", 0)
}

/* [ALPHACULL] RUNG D2 exact max texel alpha (see TextureManager::alphaMax).
 * The 0-on-throw contract is exactly right here: a failure reads as UNKNOWN, and
 * UNKNOWN draws the face. There is no failure mode of this call that can over-cull. */
uint32_t renderer_texture_alpha_max(const uint8_t uuid[16]) {
    try { return Renderer_TextureAlphaMax(uuid); }
    FFI_CATCH_RET("renderer_texture_alpha_max", 0)
}

/* [OPAQUEPROOF] proven-opaque diffuse (see TextureManager::opaqueProof). 0-on-throw =
 * not proven = the authored blend stays, so no failure of this call can change coverage. */
uint32_t renderer_texture_opaque_proof(const uint8_t uuid[16]) {
    try { return Renderer_TextureOpaqueProof(uuid); }
    FFI_CATCH_RET("renderer_texture_opaque_proof", 0)
}

/* FOLIAGE-REPEAT: emit-recorded max TE repeat for a texture (0 = unknown). */
float renderer_texture_max_repeat(const uint8_t uuid[16]) {
    try { return Renderer_TextureMaxRepeat(uuid); }
    FFI_CATCH_RET("renderer_texture_max_repeat", 0.0f)
}

/* FOLIAGE-REPEAT: bulk max-repeat snapshot (20B records, returns TOTAL). */
uint32_t renderer_snapshot_max_repeats(uint8_t* out_buf, uint32_t max_out) {
    try { return Renderer_SnapshotMaxRepeats(out_buf, max_out); }
    FFI_CATCH_RET("renderer_snapshot_max_repeats", 0)
}

void renderer_pin_texture(TextureHandle_C handle) {
    try { Renderer_PinTexture(handle); }
    FFI_CATCH_VOID("renderer_pin_texture")
}

void renderer_set_hud_pinned_textures(const uint8_t* uuids, uint32_t count) {
    try { Renderer_SetHudPinnedTextures(uuids, count); }
    FFI_CATCH_VOID("renderer_set_hud_pinned_textures")
}

uint32_t renderer_process_texture_queue(uint32_t maxCount) {
    try { return Renderer_ProcessTextureQueue(maxCount); }
    FFI_CATCH_RET("renderer_process_texture_queue", 0)
}

uint32_t renderer_consume_drawgate_visible_uploads(void) {
    return Renderer_ConsumeDrawGateVisibleUploads();
}

void renderer_texture_clear_all(void) {
    Renderer_TextureClearAll();
}

/* ---- ImGui ---- */

void renderer_toggle_imgui(void) {
    Renderer_ToggleImGui();
}

uint8_t renderer_is_imgui_enabled(void) {
    return Renderer_IsImGuiEnabled() ? 1 : 0;
}

// Post-shutdown AV class mechanism 2 (banked 2026-05-18, nvidia-overnight):
// Haskell side polls these FFIs during shutdown after _overlay.cleanup() has
// destroyed ImGui context (GImGui=nullptr). Without the null-context guard,
// ImGui::GetIO() returns nullptr+48=0x30 and the dereference of the Want*
// field at offset +184 reads address 0xe8 -> AV. See
// <repo>/memory/feedback_post_shutdown_av_class_clustering.md.
uint8_t renderer_imgui_wants_mouse(void) {
    if (!ImGui::GetCurrentContext()) return 0;
    return ImGui::GetIO().WantCaptureMouse ? 1 : 0;
}

// The two menus the viewer draws as plain windows, not as ImGui popups (PanelSpec.hs: GameMenu, ContextMenu): the arrows
// choose in them from the moment they open. The Gate's ellie suite fails when a title changes on one side only.
static bool nav_in_viewer_menu(const ImGuiContext& g) {
    const char* name = g.NavWindow ? g.NavWindow->RootWindow->Name : "";
    return strcmp(name, "Menu##hs_gamemenu") == 0 || strcmp(name, "##ctx_menu") == 0;
}

// Would the panels use a key now? io.WantCaptureKeyboard is also true for every panel that was merely clicked: Space
// does nothing in such a panel, and the avatar didn't jump either until a click on the world. Only these use one: an
// item held, edited or typed in, an open menu or list, or the keyboard cursor standing visibly on an item, which Space
// presses.
uint8_t renderer_imgui_wants_keyboard(void) {
    if (!ImGui::GetCurrentContext()) return 0;
    const ImGuiContext& g = *GImGui;
    return g.IO.NavVisible || g.ActiveId != 0 || g.OpenPopupStack.Size > 0 || nav_in_viewer_menu(g) ? 1 : 0;
}

uint8_t renderer_imgui_wants_text_input(void) {
    if (!ImGui::GetCurrentContext()) return 0;
    return ImGui::GetIO().WantTextInput ? 1 : 0;
}

// Forward Win32 messages to ImGui (implemented in overlay_system.cpp which has Windows.h)
extern "C" uint8_t OverlaySystem_ForwardWndProc(void* hwnd, uint32_t msg, uintptr_t wParam, intptr_t lParam);

uint8_t renderer_forward_wndproc(void* hwnd, uint32_t msg, uintptr_t wParam, intptr_t lParam) {
    return OverlaySystem_ForwardWndProc(hwnd, msg, wParam, lParam);
}

extern "C" void OverlaySystem_SetCursorHidden(bool hidden);
void renderer_set_cursor_hidden(uint8_t hidden) {
    OverlaySystem_SetCursorHidden(hidden != 0);
}

// Dockspace top reserve + work-area top + lens shift; implemented in overlay_system.cpp.
extern "C" void  OverlaySystem_SetDockTopInset(float reserve_px);
extern "C" void  OverlaySystem_SetDockBottomInset(float reserve_px);
extern "C" float OverlaySystem_GetWorkAreaTop(void);
extern "C" float OverlaySystem_GetLensShiftX(void);
extern "C" float OverlaySystem_GetLensShiftY(void);
extern "C" void  OverlaySystem_SetLensShift(float sx, float sy);
extern "C" void  OverlaySystem_GetCentralRect(float* out4);
extern "C" void  OverlaySystem_ApplyTheme(int themeId);
extern "C" ImFont* OverlaySystem_GetFontBody(void);
extern "C" ImFont* OverlaySystem_GetFontSemibold(void);
extern "C" int   OverlaySystem_GetTheme(void);
extern "C" void  OverlaySystem_SetUiScale(float s);
extern "C" float OverlaySystem_GetUiScale(void);

void renderer_set_dock_top_inset(float reserve_px) {
    OverlaySystem_SetDockTopInset(reserve_px);
}

void renderer_set_dock_bottom_inset(float reserve_px) {
    OverlaySystem_SetDockBottomInset(reserve_px);
}

float renderer_get_workarea_top(void) {
    return OverlaySystem_GetWorkAreaTop();
}

float renderer_get_lens_shift_x(void) {
    return OverlaySystem_GetLensShiftX();
}

// G2 (lane-GUI 2026-12-13): the vertical lens shift (proj column-major idx 9), the central dock
// node rect the viewer derives both shifts from, and the push of the shifts it computed.
float renderer_get_lens_shift_y(void) {
    return OverlaySystem_GetLensShiftY();
}

void renderer_set_lens_shift(float sx, float sy) {
    OverlaySystem_SetLensShift(sx, sy);
}

void renderer_get_view_central(float* out4) {
    OverlaySystem_GetCentralRect(out4);
}

int renderer_get_panels_rect(float* out4) {
    if (out4) { for (int k = 0; k < 4; k++) out4[k] = g_panels_rect[k]; }
    return g_panels_state;
}

// UI theme (de-ugly): apply/query the live ImGui color theme.
// 0 = CaliGirl, 1 = Cottage Core, 2 = Goth Girl. Takes effect next frame, no re-init.
void renderer_apply_theme(int themeId) {
    OverlaySystem_ApplyTheme(themeId);
}

int renderer_get_theme(void) {
    return OverlaySystem_GetTheme();
}

// UI scale (#10): live global UI/text scale multiplier, s in {0.5,0.75,1,2,3} on
// the 1.5 baseline. Fonts re-bake crisp (FontScaleMain) + chrome rescales
// (ScaleAllSizes from a captured reference). Takes effect next frame, no re-init.
extern "C" void OverlaySystem_SetUiFrost(float);
void renderer_set_ui_frost(float percent) { OverlaySystem_SetUiFrost(percent); }
extern "C" float OverlaySystem_GetUiFrost();
float renderer_get_ui_frost(void) { return OverlaySystem_GetUiFrost(); }
void renderer_set_ui_scale(float s) {
    OverlaySystem_SetUiScale(s);
}

float renderer_get_ui_scale(void) {
    return OverlaySystem_GetUiScale();
}

/* GUI-6 (2026-09-20, dC): the ENGINE's own "Engine" stats window.
 *
 * overlay_system.cpp emits it (Begin("Engine", ...)) as the tail of emitContent(), and
 * until now it was governed only by the F1 debug-overlay toggle that gates that whole
 * function.  The owner asked for it to become a checkbox in the Panels panel's Develop section.
 *
 * GUI-6 FIX (2026-09-20, dC -- owner's gate on MASTER CAND 2): ONE BOOL.  The checkbox reads and
 * writes exactly the flag F1 toggles (_enabled, through Renderer_Set/IsImGuiEnabled), so the two
 * controls can never disagree: pressing F1 unticks the checkbox and hides the Engine window, and
 * unticking the checkbox IS F1's off state.  There is no second gate on that window. */
void renderer_set_engine_panel_visible(uint8_t visible) {
    Renderer_SetImGuiEnabled(visible != 0);
}

void renderer_allow_start_error_box(uint8_t allow) {
    startfail::g_box.store(allow != 0);
}

uint8_t renderer_get_engine_panel_visible(void) {
    return Renderer_IsImGuiEnabled() ? 1 : 0;
}

// On Air visualizer: the live content width of the On Air panel (last frame).
float renderer_get_status_height(void) { return UiKit::statusHeight; }

float renderer_get_onair_width(void) {
    return g_onAirContentW;
}

// #1b chat input auto-grow: last-rendered height (px, incl. item spacing) of the
// multiline auto-grow input with this widget id (id % 16). 0 until it has rendered
// once. The viewer reads it (1-frame lag) to size the scroll child above the input.
float renderer_get_input_height(uint32_t widgetId) {
    return g_input_heights[widgetId % 16];
}

// Fill out[] with the window ids docked in the last list that held a window (ui_docked_ids.h); return count.
uint32_t renderer_get_docked_ids(uint32_t* out, uint32_t max_ids) {
    if (!out || max_ids == 0) return 0;
    uint32_t n = 0;
    for (uint32_t id : UiDocked::ids) {
        if (n >= max_ids) break;
        out[n++] = id;
    }
    return n;
}

/* ---- ImGui UI command submission ---- */

// TOAST PILE F4 (lane-ALPHA 2026-11-02, PIN_RENDER): how many toasts may stack, from the last
// frame's measured heights (-1 = no cap). Written and read on the render thread only.
static int s_toast_cap = -1;

/* Label colour for a filled (selected-state) button. The theme's text colour is
 * light in Goth Girl, so on a gold fill the label was near-invisible. Returns
 * true and sets `out` only when the theme text has poor contrast (< 3:1) against
 * `fill`; then picks near-black or near-white, whichever contrasts more. */
static bool filled_button_label_override(const ImVec4& fill, ImVec4& out) {
    if(UiPick::theme==1||UiPick::lookOn){out=UiPick::Ink(fill);return true;}
    auto lin = [](float v) { return v <= 0.03928f ? v / 12.92f : powf((v + 0.055f) / 1.055f, 2.4f); };
    auto lum = [&](const ImVec4& c) { return 0.2126f * lin(c.x) + 0.7152f * lin(c.y) + 0.0722f * lin(c.z); };
    auto ratio = [](float a, float b) { return a > b ? (a + 0.05f) / (b + 0.05f) : (b + 0.05f) / (a + 0.05f); };
    const float lf = lum(fill);
    if (ratio(lum(ImGui::GetStyleColorVec4(ImGuiCol_Text)), lf) >= 4.5f) return false;
    const ImVec4 dark=UiPick::theme==2?ImVec4(.07f,.06f,.08f,1):ImVec4(0,0,0,1);
    const ImVec4 light=UiPick::theme==2?ImVec4(.96f,.96f,.97f,1):ImVec4(1,1,1,1);
    out = ratio(lum(dark), lf) >= ratio(lum(light), lf) ? dark : light;
    if (ratio(lum(out),lf)<4.5f) out=ratio(0,lf)>=ratio(1,lf)?ImVec4(0,0,0,1):ImVec4(1,1,1,1);
    return true;
}

// The UI_TREE_POP that belongs to the UI_TREE_PUSH at `push` (nested nodes are counted), or `push` itself when the
// window ends first.
static uint32_t treePopOf(const UICommand_C* cmds, uint32_t cmd_count, uint32_t push) {
    uint32_t nested = 0;
    for (uint32_t j = push + 1; j < cmd_count && cmds[j].type != UI_END_WINDOW; ++j) {
        if (cmds[j].type == UI_TREE_PUSH) ++nested;
        else if (cmds[j].type == UI_TREE_POP && nested-- == 0) return j;
    }
    return push;
}

// The keyboard cursor goes with its window. ImGui leaves it on when the window it stood in closes (the Esc menu, a list, a
// panel used by keyboard) and shows it in the window that gets the focus next: Space then pressed a button of the bottom
// bar, or of the panel below, instead of making the avatar jump. Back in a window that was there before, the cursor is
// shown only if it was shown there the last time; a window that has just opened keeps it (Preferences chosen in the menu by
// keyboard), and so does one reached with Ctrl+Tab from another window. A click on the world ends it for all of them,
// and so does a UI hidden by a picture key: when it comes back, its windows appear, and Space pressed a button in the last one.
// PIN_RENDER: once per renderer_submit_ui, after NewFrame has moved the focus.
static void nav_cursor_goes_with_its_window(ImGuiContext& g) {
    static ImGuiID s_before = 0;                 // the window that had the focus the last time
    static bool s_world = false;                 // the world had it the last time
    constexpr ImGuiID kShown = 0x4E415643;       // in a window's own storage: the cursor was shown there
    ImGuiWindow* root = g.NavWindow ? g.NavWindow->RootWindow : nullptr;
    if (!root) {
        ImGui::SetNavCursorVisible(false);
        if (!s_world)
            for (ImGuiWindow* window : g.Windows)
                if (window->StateStorage.GetBool(kShown)) window->StateStorage.SetBool(kShown, false);
        s_world = true;
        return;
    }
    s_world = false;
    if (root->ID != s_before) {
        const ImGuiWindow* before = ImGui::FindWindowByID(s_before);
        bool gone = !before || !before->WasActive;
        if (before && (before->Flags & ImGuiWindowFlags_Popup)) {   // a list closes while it is still being drawn
            gone = true;
            for (const ImGuiPopupData& popup : g.OpenPopupStack)
                if (popup.Window == before) gone = false;
        }
        if (gone && !root->Appearing && !root->StateStorage.GetBool(kShown)) ImGui::SetNavCursorVisible(false);
        s_before = root->ID;
    }
    root->StateStorage.SetBool(kShown, g.NavCursorVisible);
}

uint32_t renderer_submit_ui(const UICommand_C* cmds, uint32_t cmd_count,
                             UIEvent_C* events_out, uint32_t max_events) {
    if (!cmds || cmd_count == 0) return 0;
    Renderer_SetHasExternalUI(true);
    nav_cursor_goes_with_its_window(*GImGui);
    UiDocked::beginList(cmds, cmd_count);
    g_panels_state = 0;   /* G2b: set again below when the Panels column is drawn this frame */
    drawHoverTexts();   /* [HOVERTEXT] PIN_RENDER, once per ImGui frame */
    uint32_t n = 0;
    // QUARTER-DOCK DRAG (PIN_RENDER): corner wedges + drop detection.  Runs
    // BEFORE the command loop so the NoDocking suppression below lands on the
    // dragged panel's Begin() this same frame.
    n = dock_corner_drag_update(cmds, cmd_count, events_out, max_events, n);
    {
        ImVec2 bandMin, bandMax;
        UiKit::workBand = dock_corner_band(&bandMin, &bandMax) ? ImRect(bandMin, bandMax) : ImRect();
        UiKit::onAirCollapsedTitle = ImRect();   // set again by this frame's On Air Begin
    }
    bool menubar_open = false;
    bool menu_open = false;
    bool in_menu = false;   // inside a BeginMenu..EndMenu (open or not); gates separators so a CLOSED menu's dropdown separators don't leak into the menu bar
    bool tab_item_open = false;
    bool tab_skip = false;  // inside an INACTIVE tab item (BeginTabItem returned false): skip its content widgets so each tab shows only its own content
    bool table_open = false;
    UiKit::Context kitContext;
    kitContext.pieces = UiLook::HasPieces();
    float menubar_switch_w = 0.0f;   // what they take, where the menu is a bar across the screen
    bool menubar_switches = false;   // the buttons at the right of the menu, in a theme with floating pieces
    bool statsbar_styled = false;  // compact padding pushed for the "##statsbar" window (popped at its EndWindow)
    bool g_in_toolbar_row = false;
    float g_toolbar_btn_h = 0.0f;  // actual scaled frame height of the centered row
    /* BOTTOM BAR ISLAND (owner 12-05, alpha 5): the toolbar window is only as wide as its centred
     * button row, so the world renders to the window's bottom edge left and right of it. Width =
     * the row measured in the ##toolbar branch (natural label size) + 2*WindowPadding.x, plus a
     * 2 px margin that keeps the row's own shrink test clear of ImGui's whole-pixel window size
     * (UiFloor::islandWidth / narrowToIsland in ui_bottom_floor.h, proven by ui-bottom-floor-cpp-selftest).
     * It is LAST frame's measurement (0 = none yet: full width); the centring uses THIS frame's
     * requested rect, so a viewport resize re-centres at once and only a label-width change waits
     * one frame. A row wider than the requested strip keeps the full width (labels shrink there).
     * PIN_RENDER state: written and read only inside renderer_submit_ui on the render thread. */
    static float s_toolbar_island_w = 0.0f;
    int pushed_font_count = 0;     // defensive balance for declarative PushFont/PopFont
    std::vector<bool> child_spacing; // scoped ItemSpacing for declarative child windows
    std::vector<bool> child_cut;     // beside it: a clip rect of our own (UiLook::WholeLines)
    bool fit_next_window = false;
    ImVec2 fit_window_pos, fit_viewport_size;
    // S3 FLOATERS (lane-ALPHA 2026-11-04): a SetWindowMinSize (UI_SET_WINDOW_SIZE f[2]=3), held for
    // the next UI_BEGIN_WINDOW, which issues it capped to the band (UiKit::floaterBeforeBegin).
    bool next_min_valid = false;
    ImVec2 next_min_size(0.0f, 0.0f);
    // BOTTOM-DOCK FLOOR (alpha 5): a UI_ANCHOR_BOTTOM_FLOOR, held for the next UI_BEGIN_WINDOW.
    bool next_floor_anchor = false;
    // TOAST PLACEMENT (lane-ALPHA 2026-11-01). fit_fixed_width: a SetWindowSizeAlways w 0
    // that follows a fit pins the fitted window's width (text wraps at the window edge, so a
    // content-fitted toast would shrink to its title). fit_stack_bottom: the bottom edge of
    // the last fit window this submit, for a fit asked with y < 0 ("stack below it").
    float fit_fixed_width = 0.0f;
    float fit_stack_bottom = -1.0f;
    // TOAST PILE (lane-ALPHA 2026-11-01). A toast fit (UI_SET_WINDOW_POS id 2) is clamped into
    // fit_area = UiKit::workBand (status row .. bottom bar), other fits into the client. A
    // stacked toast that runs past the area bottom joins the PILE: the first sits on the bottom
    // edge, each older one a title-bar height higher, so its title strip shows above the newer
    // one (fit_pile_top = the last pile member's top). toast_names / toast_appeared feed the
    // after-loop z order: newest toast in front, on any frame a toast (re)appears.
    bool fit_is_toast = false, fit_is_stacked = false, fit_is_centred = false;
    ImRect fit_area;
    float fit_pile_top = -1.0f;
    std::vector<const char*> toast_names;
    bool toast_appeared = false;
    // TOAST PILE F4 (lane-ALPHA 2026-11-02): no button may show under another toast's title. The
    // newest pile member never overlaps the stack, and the stack yields toasts to the pile (the
    // after-loop s_toast_cap) until the whole title cascade fits below it. toast_h = each toast's
    // natural height in submit order (0 = brand-new, not measured yet); toast_stack_end = the
    // bottom of the last STACKED toast; toast_y0 / toast_h0 = toast 0's placed top and height.
    std::vector<float> toast_h;
    float toast_stack_end = -1.0f, toast_y0 = -1.0f, toast_h0 = 0.0f, toast_tbh = 0.0f, toast_max_y = 0.0f;
    bool toast_pile_hidden = false;
    // No toast button may land under a click meant for another one (ui_toast_guard.h). toast_inert: the open window's
    // widgets are disabled, until its UI_END_WINDOW.
    static UiToastGuard::Guard s_toast_guard;
    {
        const ImGuiIO& io = ImGui::GetIO();
        s_toast_guard.beginFrame(io.MousePos, io.MouseDown[0], ImGui::GetTime(), ImGui::GetFrameCount());
    }
    bool toast_inert = false;
    // CaliGirl only: button/tab labels render in a deep canvas-blue instead of
    // the plum body text — the label picks up the blue canvas inside the pink
    // widgets (yeuph 2026-07-03). Returns true if a Text color was pushed.
    auto pushWidgetLabelColor = []() -> bool {
        if(UiPick::theme==2&&!UiPick::lookOn)return false;
        ImGui::PushStyleColor(ImGuiCol_Text, UiPick::Ink(ImGui::GetStyleColorVec4(ImGuiCol_Button)));
        return true;
    };
    bool combo_open = false;   /* 2026-06-11 annotator blink fix: BeginCombo's
        return was ignored — items + EndCombo were submitted while the popup
        was CLOSED (= every non-dropped frame), throwing "EndCombo in wrong
        window" per frame and corrupting the window's widget state (the
        blinky/slow Annotation panel). Same guard pattern as menu/tab/table. */
    /* bug-im-tabs-v3: per-frame edge-detect for EVT_TAB_CHANGED.
     * s_tab_selected_last_frame persists across submitUI calls (function-static);
     * tab_selected_this_frame is filled during the loop and swapped in at end. */
    static std::unordered_set<uint32_t> s_tab_selected_last_frame;
    std::unordered_set<uint32_t> tab_selected_this_frame;
    /* uiTextFull 127-B fix: the joined text of a head + UI_TEXT_CONT run
     * (ui_text_gather.h). One reused buffer: it grows to the longest item seen (capped
     * at 64 KiB) and is never freed, so there is no per-frame allocation after warmup.
     * Frames with no CONT never touch it. Render thread only (PIN_RENDER). */
    static std::string s_text_join;

    /* UI_LOOK_HINT: what is still pushed for the buttons it announced. PIN_RENDER, within this call. */
    int hint_strip = 0; bool hint_main = false;
    for (uint32_t i = 0; i < cmd_count; i++) {
        const auto& c = cmds[i];
        if (hint_strip > 0 || hint_main) {
            const uint32_t was = cmds[i - 1].type;
            const bool button = was == UI_BUTTON || was == UI_COLOR_BUTTON;
            const bool leaves = c.type == UI_END_WINDOW || c.type == UI_BEGIN_WINDOW || c.type == UI_BEGIN_CHILD || c.type == UI_END_CHILD || c.type == UI_LOOK_HINT;
            if (hint_main && (button || leaves)) { ImGui::PopStyleColor(4); hint_main = false; }
            if (hint_strip > 0) {
                hint_strip = leaves ? 0 : hint_strip - (button ? 1 : 0);
                if (hint_strip == 0) { ImGui::PopStyleVar(); UiLook::inStrip = false; }
            }
        }
        // Skip widgets inside an INACTIVE tab item so each tab renders only its own
        // content (ImGui requires the caller to skip content when BeginTabItem returns
        // false; the [UICmd] stream always emits both tabs, so we gate here). Only the
        // tab-structural commands pass through so the bar still builds. (dj-panel 2026-06-21)
        if (tab_skip
            && c.type != UI_TAB_ITEM && c.type != UI_TAB_ITEM_END
            && c.type != UI_TAB_BAR_BEGIN && c.type != UI_TAB_BAR_END) {
            continue;
        }
        switch (c.type) {
        /* UI_DOCK_WINDOW (55) is RETIRED.  Its handler (renderer_apply_window_dock
           / renderer_corner_dock_node) tried to express a corner as an ImGui dock
           node, which cannot hold one: ImGui merges away a split whose other half
           is empty, so every corner request resolved to the full-height edge rail.
           Corner slots are owned by Haskell's applyDock (quarter rect on a FLOATING
           window) and the emitter was removed on 2026-09-14.  The opcode number
           stays reserved in renderer_c_api.h so the wire numbering is stable. */
        case UI_COMPONENT:
            if (UiKit::Op(int(c.f[0])) == UiKit::KitBroadcastWindowSize) {
                // Feed the existing title-bar double-click default-size rule.
                g_pendingDeclaredSize = UiKit::broadcastWindowSize(c,OverlaySystem_GetFontBody());
                g_pendingDeclaredValid = true;
            }
            if (int(c.f[0]) >= int(UiKit::KitSuiteBegin)) {
                // [SUITE] a Suite op's long text arrives as head + UI_TEXT_CONT slices (UITypes.cmdsToRaws):
                // join them (same reused buffer as UI_TEXT) and draw ONE op. c stays bound to the head.
                bool joined = false;
                i = UiTextGather::Gather(cmds, cmd_count, i, s_text_join, joined);
                kitContext.suiteBeg = joined ? s_text_join.data() : c.text;
                kitContext.suiteEnd = joined ? s_text_join.data() + s_text_join.size()
                                             : c.text + UiTextGather::SlotLen(c.text);
                kitContext.dispatch(c,OverlaySystem_GetFontBody(),OverlaySystem_GetFontSemibold(),
                    nullptr,g_last_input_text,events_out,n,max_events);
                kitContext.suiteBeg = kitContext.suiteEnd = nullptr;
                break;
            }
            kitContext.dispatch(c,OverlaySystem_GetFontBody(),OverlaySystem_GetFontSemibold(),
                g_input_buffers.get(c.id),g_last_input_text,events_out,n,max_events,cmds+i+1,cmd_count-i-1);
            if(c.id==7012 && kitContext.lastStatusVisible)UiFrostObserve::item(c.id,0);
            break;
        case UI_FLOAT_WINDOW:
            renderer_apply_window_float(c.text);
            break;
        case UI_LOOK_HINT: {
            if (c.f[0] > 0.5f) {
                if (!UiPick::lookOn || !UiPick::L().onTop) break;
                const ImVec4 fill = UiPick::Hex(UiPick::P().selected);
                for (ImGuiCol k : { ImGuiCol_Button, ImGuiCol_ButtonHovered, ImGuiCol_ButtonActive }) ImGui::PushStyleColor(k, fill);
                ImGui::PushStyleColor(ImGuiCol_Text, UiPick::Ink(fill));
                hint_main = true;
                break;
            }
            const int want = (int)(c.f[1] + 0.5f);
            if (!UiLook::HasTabs() || want < 1) break;
            float width = 0; int found = 0;
            for (uint32_t j = i + 1; j < cmd_count && found < want && cmds[j].type != UI_END_WINDOW; j++)
                if (cmds[j].type == UI_BUTTON || cmds[j].type == UI_COLOR_BUTTON) {
                    width += ImGui::CalcTextSize(cmds[j].text, nullptr, true).x + 2 * ImGui::GetStyle().FramePadding.x;
                    ++found;
                }
            if (!found) break;
            const bool plate = UiLook::HasStrips();   // else the tabs lie flat on the page, at their usual distance
            if (plate) UiLook::StripPlate(width + (found - 1) * UiLook::StripGap());
            ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing, ImVec2(plate ? UiLook::StripGap() : ImGui::GetStyle().ItemSpacing.x, ImGui::GetStyle().ItemSpacing.y));
            UiLook::inStrip = true;
            hint_strip = found;
            break;
        }
        case UI_ANCHOR_BOTTOM_FLOOR:
            next_floor_anchor = true;
            break;
        case UI_BEGIN_WINDOW: {
            /* MAP-1: a fresh window has no map canvas origin until it emits a
               UI_MAP_CLICK_AREA. Reset so map draws in a window without one fall
               back to GetWindowPos(). */
            g_map_origin_valid = false;
            // Compact padding for the status bar so it renders as a thin bar
            // (yeuph 2026-06-20). Pushed before Begin, popped at the matching
            // UI_END_WINDOW. The status bar has no nested BeginWindow, so a single
            // flag is sufficient.
            bool barPiece = false;
            bool is_toolbar_bar = (c.text[0] == '#' && c.text[1] == '#' && strcmp(c.text, "##toolbar") == 0);
            if (!kitContext.status && c.text[0] == '#' && c.text[1] == '#' &&
                (strcmp(c.text, "##statsbar") == 0 || is_toolbar_bar)) {
                // ImGui's scaled WindowMinSize (32*1.5 = 48px) is the real floor that
                // kept the bar tall regardless of padding; drop it so the bar sizes to
                // its content row. Tight padding then makes it a thin bar.
                ImGui::PushStyleVar(ImGuiStyleVar_WindowMinSize, ImVec2(1.0f, 1.0f));
                // Bars are edge-docked strips — square corners, not floating pills
                // (yeuph 2026-07-03).
                // A theme with strips draws the bottom bar as one: round, its plain buttons without a line.
                const bool barStrip = is_toolbar_bar && UiLook::HasStrips();
                ImGui::PushStyleVar(ImGuiStyleVar_WindowRounding, barStrip ? ImGui::GetStyle().WindowRounding : 0.0f);
                if (is_toolbar_bar) {
                    // Bottom toolbar: BIG buttons that fill the bar top-to-bottom + a larger
                    // label font (SetWindowFontScale after Begin, below). yeuph 2026-07-03.
                    ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding, ImVec2(8.0f, 0.0f));  // 0 vertical: buttons touch top AND bottom
                    ImGui::PushStyleVar(ImGuiStyleVar_FramePadding,  ImVec2(12.0f, 2.0f));
                    ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing,   ImVec2(barStrip ? UiLook::StripGap() : 8.0f, 2.0f));
                    if (barStrip) barPiece = true;   // drawn after Begin, like the pieces at the top
                } else {
                    // Top status bar: thin single-row info strip.
                    ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding, ImVec2(8.0f, 2.0f));
                    ImGui::PushStyleVar(ImGuiStyleVar_FramePadding,  ImVec2(6.0f, 2.0f));
                    ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing,   ImVec2(6.0f, 2.0f));
                }
                statsbar_styled = true;
            }
            ImGuiWindowFlags flags = kitContext.status ? (ImGuiWindowFlags_AlwaysAutoResize | ImGuiWindowFlags_NoSavedSettings) : 0;
            if (c.text[0] == '#' && c.text[1] == '#') {
                flags |= ImGuiWindowFlags_NoTitleBar | ImGuiWindowFlags_NoResize
                      | ImGuiWindowFlags_NoMove    | ImGuiWindowFlags_NoScrollbar;
                // '##' surfaces are chrome, overlays and modals, none of which dock (the
                // QUARTER-DOCK DRAG TARGETS note at the top of this file), so they are never
                // a dock TARGET either: Begin()
                // opens a window's dockable drop target only without this flag. Without it,
                // dragging a panel over the bottom toolbar drew ImGui's dock cross on the bar,
                // and a drop on its centre tabbed the panel into the toolbar (BH5 t0540).
                flags |= ImGuiWindowFlags_NoDocking;
                if (statsbar_styled) flags |= ImGuiWindowFlags_NoScrollWithMouse;
                if (barPiece) flags |= ImGuiWindowFlags_NoBackground;
                /* '####' prefix: also disable background + inputs.
                   Used for the annotation-mode hover-highlight overlay so the
                   draw-list rect strokes are visible without window chrome
                   covering the 3D viewport. */
                if (c.text[2] == '#' && c.text[3] == '#') {
                    flags |= ImGuiWindowFlags_NoBackground
                          |  ImGuiWindowFlags_NoInputs
                          |  ImGuiWindowFlags_NoBringToFrontOnFocus
                          |  ImGuiWindowFlags_NoNav;
                }
            }
            // "Upload a model" has two columns that need their whole width. A dock node would cut off the right one.
            if (strstr(c.text, "##mesh_upload")) flags |= ImGuiWindowFlags_NoDocking;
            if(strcmp(c.text,"##dj_live")==0)flags |= UiKit::badgeWindowFlags();
            flags |= UiUnasked::flags(c.text);   // offers and script prompts never take the keyboard from a text box
            // [IMPORT] While the first-launch import window is up (it was submitted last frame), a
            // click on the login chooser behind it must not bring the chooser to the display front.
            // ImGui handles a click on a window's empty space at EndFrame, AFTER the import window's
            // Begin of that frame, so the chooser would be drawn over it for one frame (a blink)
            // before the re-front below puts it back. No effect when the import window is not up.
            if (g_import_window_frame >= ImGui::GetFrameCount() - 1 && strcmp(c.text, "##login-menu") == 0)
                flags |= ImGuiWindowFlags_NoBringToFrontOnFocus;
            const bool fit_window = fit_next_window;   // the fit block below clears the flag
            // QUARTER-DOCK DRAG (PIN_RENDER): while THIS panel is being dragged
            // and the cursor is inside one of the corner wedges, take it out of
            // ImGui's docking system for the frame.  Begin() gates
            // BeginDockableDragDropSource() on this flag (imgui.cpp:8584), so
            // ImGui's own full-height edge preview does not appear and no edge
            // dock is queued on release.  Every other cursor position, and every
            // other window, keeps native drag-docking untouched.
            if (g_corner_drag_live && g_corner_drag_slot >= 0
                && strcmp(c.text, g_corner_drag_title) == 0) {
                flags |= ImGuiWindowFlags_NoDocking;
            }
            if (fit_next_window) {
                flags |= ImGuiWindowFlags_AlwaysAutoResize | ImGuiWindowFlags_NoSavedSettings;
                flags &= ~ImGuiWindowFlags_NoScrollbar;
                // Measure the previous frame's complete rows, just as Begin's
                // auto-fit does. Size and clamp BEFORE Begin draws backgrounds
                // and establishes clipping; moving after Begin smears the menu.
                // A brand-new window uses ImGui's hidden measurement frame.
                ImGuiWindow* window = ImGui::FindWindowByName(c.text);
                if (fit_is_toast) {
                    // A toast never takes keyboard focus when it appears: ImGui's focus-on-appear
                    // cleared the active chat input (and closed open menus). The z order above
                    // other toasts comes from the after-loop re-front instead; a click still focuses.
                    flags |= ImGuiWindowFlags_NoFocusOnAppearing;
                    toast_names.push_back(c.text);
                    // ImGui's own "just activated" test (Begin), so a toast that comes back
                    // into the 12-toast cap counts as appearing, the same as a new one.
                    if (!window || window->LastFrameActive < ImGui::GetFrameCount() - 1)
                        toast_appeared = true;
                }
                if (window) {
                    ImVec2 size = ImGui::CalcWindowNextAutoFitSize(window);
                    if (fit_fixed_width > 0.0f)
                        size.x = ImMin(fit_fixed_width, fit_area.GetWidth());
                    ImGui::SetNextWindowSize(size, ImGuiCond_Always);
                    // A centred fit (id 3) asked for its CENTRE: its top-left is the centre minus half
                    // the measured size, then the same on-screen clamp.
                    const ImVec2 want = fit_is_centred
                        ? ImVec2(fit_window_pos.x - size.x * 0.5f, fit_window_pos.y - size.y * 0.5f)
                        : fit_window_pos;
                    ImVec2 pos(
                        ImClamp(want.x, fit_area.Min.x, ImMax(fit_area.Min.x, fit_area.Max.x - size.x)),
                        ImClamp(want.y, fit_area.Min.y, ImMax(fit_area.Min.y, fit_area.Max.y - size.y)));
                    const int toast_i = (int)toast_names.size() - 1;
                    if (fit_is_toast) { toast_h.push_back(size.y); toast_tbh = window->TitleBarHeight; toast_max_y = fit_area.Max.y; }
                    if (fit_is_toast && fit_is_stacked
                        && (fit_window_pos.y + size.y > fit_area.Max.y || fit_pile_top >= 0.0f
                            || (s_toast_cap >= 0 && toast_i >= s_toast_cap))) {
                        const float bottom = fit_area.Max.y - size.y;
                        if (fit_pile_top < 0.0f) {
                            // The newest pile member: whole on the band bottom, but never over the stack
                            // (its title would hide while its buttons show). Squeezed into the room under the
                            // stack (it scrolls) when that holds two title bars, else the pile hides behind toast 0.
                            pos.y = ImMax(fit_area.Min.y, bottom);
                            const float under = toast_stack_end + ImGui::GetStyle().ItemSpacing.y;
                            if (toast_stack_end >= 0.0f && pos.y < under) {
                                if (fit_area.Max.y - under >= 2.0f * window->TitleBarHeight) {
                                    pos.y = under;
                                    size.y = fit_area.Max.y - under;
                                } else toast_pile_hidden = true;
                            }
                        } else pos.y = ImMax(fit_area.Min.y, ImMin(bottom, fit_pile_top - window->TitleBarHeight));
                        if (toast_pile_hidden) {
                            pos.y = toast_y0 >= 0.0f ? toast_y0 : fit_area.Min.y;
                            if (toast_y0 >= 0.0f) size.y = ImMin(size.y, toast_h0);
                        }
                        ImGui::SetNextWindowSize(size, ImGuiCond_Always);
                        fit_pile_top = pos.y;
                    } else if (fit_is_toast) {
                        toast_stack_end = pos.y + size.y;
                        if (toast_i == 0) { toast_y0 = pos.y; toast_h0 = size.y; }
                    }
                    // The DJ badge never covers the collapsed On Air title bar (its X and arrow).
                    if (strcmp(c.text, "##dj_live") == 0)
                        pos = UiKit::badgeClearOfOnAir(pos, size, fit_viewport_size);
                    ImGui::SetNextWindowPos(pos, ImGuiCond_Always);
                    if (!fit_is_centred) fit_stack_bottom = pos.y + size.y;   // a centred dialog is no stack base
                } else {
                    // Brand-new window: ImGui measures it in a hidden frame. Measure it at the
                    // pinned width (0 = fit the height), and let a window stacked under it start
                    // at its top until its height is known next frame.
                    if (fit_fixed_width > 0.0f)
                        ImGui::SetNextWindowSize(ImVec2(ImMin(fit_fixed_width, fit_area.GetWidth()), 0.0f), ImGuiCond_Always);
                    if (!fit_is_centred) fit_stack_bottom = fit_window_pos.y;
                    if (fit_is_toast) toast_h.push_back(0.0f);   // not measured yet: the cap waits a frame
                }
                fit_next_window = false;
                fit_fixed_width = 0.0f;
            }
            /* Window titles render in the semibold face (weight hierarchy —
               title vs body text, 2026-07-03). Pushed only around Begin(): the
               title string is submitted to the draw list inside Begin, so the
               window CONTENT after the pop stays in the body face. */
            ImFont* titleFont = OverlaySystem_GetFontSemibold();
            if (titleFont) ImGui::PushFont(titleFont,
                kitContext.active&&!kitContext.status?UiKit::fontPixels(titleFont,15):0.0f);
            if(kitContext.active&&!kitContext.status)ImGui::PushStyleVar(ImGuiStyleVar_FramePadding,
                ImVec2(12*kitContext.s,ImMax(0.f,(54*kitContext.s-ImGui::GetFontSize())*.5f)));
            /* S3 FLOATERS (lane-ALPHA 2026-11-04): keep every titled floating window inside the
               work band and give it its declared minimum size. These are the LAST SetNext* calls
               before Begin (just below), after every SetWindowPos / SetWindowSize the panel sent
               (UI_SET_WINDOW_POS / UI_SET_WINDOW_SIZE run before this command), so they win.
               Not the '##' chrome and bars, the status strip, the fit windows (menus, toasts, the
               badge: fitted into fit_area above) or On Air (its own clampToBand after Begin, which
               the DJ selftest plants exercise). PIN_RENDER; default-on, no flag. */
            /* BOTTOM-DOCK FLOOR (alpha 5, owner 12-05; ui_bottom_floor.h). Decided here, from the rect the
             * panel forced this frame (ImGuiCond_Always) or else the window's live rect; a window on a floor
             * skips the S3 floater clamp below (see there) and gets the floor y as the last SetNextWindowPos
             * before Begin, issued only when y must change or the panel forced a rect this frame.
             * Skipped while the user moves the window (never fight a drag; it re-engages on the drop), for a
             * collapsed window and for one docked in the native dockspace. The island is the toolbar's rect
             * as of its last Begin (this frame when it came earlier in the list, else last frame); toolbar
             * not submitted = no island. Stateless per frame. PIN_RENDER. */
            bool floorOn = false, floorForced = false;
            ImVec2 floorPos(0.0f, 0.0f);
            float floorCurY = 0.0f;
            if (next_floor_anchor && !kitContext.status) {
                ImGuiContext& fg = *GImGui;
                ImGuiWindow* fw = ImGui::FindWindowByName(c.text);
                const ImGuiNextWindowData& fn = fg.NextWindowData;
                if (fw && !fw->DockIsActive && !fw->Collapsed
                    && !(fg.MovingWindow && fg.MovingWindow->RootWindowDockTree == fw->RootWindowDockTree)) {
                    ImVec2 pos = fw->Pos, size = fw->SizeFull;
                    floorForced = (fn.HasFlags & ImGuiNextWindowDataFlags_HasPos) && fn.PosCond == ImGuiCond_Always;
                    if (floorForced) pos = fn.PosVal;
                    if ((fn.HasFlags & ImGuiNextWindowDataFlags_HasSize) && fn.SizeCond == ImGuiCond_Always) {
                        if (fn.SizeVal.x > 0.0f) size.x = fn.SizeVal.x;
                        if (fn.SizeVal.y > 0.0f) size.y = fn.SizeVal.y;
                    }
                    UiFloor::Island isl{false, 0.0f, 0.0f, 0.0f};
                    if (ImGuiWindow* tb = ImGui::FindWindowByName("##toolbar"))
                        if (tb->LastFrameActive >= ImGui::GetFrameCount() - 1)
                            isl = UiFloor::Island{true, tb->Pos.x, tb->Pos.x + tb->Size.x, tb->Pos.y};
                    const ImGuiViewport* fvp = ImGui::GetMainViewport();
                    float ny = 0.0f;
                    floorOn = UiFloor::place(pos.x, pos.y, size.x, size.y, fvp->Pos.y + fvp->Size.y, isl, &ny);
                    floorPos = ImVec2(pos.x, ny);
                    floorCurY = pos.y;
                }
            }
            next_floor_anchor = false;
            /* A window ON a floor is the floor rule's, not the S3 clamp's: the clamp's band ends at the bar
             * top, so it would pull an off-island window back up, and its after-resize TRIM would cut the
             * window's height by the bar on every resize (SHIFT, never grow or shrink). Slots strip their
             * minimum size anyway (Panels 'dock'), so skipping the clamp here loses nothing a slot uses. */
            if (!floorOn && !fit_window && !kitContext.status && !(c.text[0] == '#' && c.text[1] == '#')
                && strncmp(c.text, "On Air", 6) != 0)
                UiKit::floaterBeforeBegin(c.text, UiKit::workBand, next_min_valid, next_min_size);
            next_min_valid = false;
            if (floorOn && (floorPos.y != floorCurY || floorForced))
                ImGui::SetNextWindowPos(floorPos, ImGuiCond_Always);
            /* BOTTOM BAR ISLAND (see s_toolbar_island_w): narrow the strip rect the panel sent
             * (UI_SET_WINDOW_POS / UI_SET_WINDOW_SIZE, already in NextWindowData) to the island,
             * centred in it (UiFloor::narrowToIsland, ui_bottom_floor.h). y and height are untouched. */
            if (is_toolbar_bar && !kitContext.status) {
                ImGuiNextWindowData& tbNext = GImGui->NextWindowData;
                if ((tbNext.HasFlags & ImGuiNextWindowDataFlags_HasPos) && (tbNext.HasFlags & ImGuiNextWindowDataFlags_HasSize))
                    UiFloor::narrowToIsland(s_toolbar_island_w, &tbNext.PosVal.x, &tbNext.SizeVal.x);
            }
            /* W4 (Panels pull-out at launch, ui_window_chrome.h): a position the panel sent never pulls a
             * window out of the dock node it sits in. Last before Begin, after every SetNextWindowPos above.
             * PIN_RENDER. */
            UiChrome::keepDockedOnPos(c.text);
            const bool statusPieces = kitContext.status && kitContext.modernStatus && kitContext.pieces;
            if (statusPieces) {
                flags |= ImGuiWindowFlags_NoBackground;
                ImGui::SetNextWindowPos(ImVec2(kitContext.place.x, kitContext.place.y), ImGuiCond_Always);
                ImGui::SetNextWindowSize(ImVec2(kitContext.place.w, 0.0f), ImGuiCond_Always);
            }
            /* If id != 0, show a close button (X) in the title bar.
               When clicked, emit ButtonClicked with that id. */
            if (c.id != 0) {
                bool p_open = true;
                ImGui::Begin(c.text, &p_open, flags);
                if (!p_open && n < max_events) {
                    events_out[n] = {};
                    events_out[n].type = EVT_BUTTON_CLICKED;
                    events_out[n].id = c.id;
                    n++;
                }
                // Track focused window for Ctrl+W
                if (ImGui::IsWindowFocused(ImGuiFocusedFlags_RootAndChildWindows)) {
                    g_focused_window_id = c.id;
                }
                // Track docked panels (for cross-launch persistence): record the
                // window id when it's docked into a node/tab this frame.
                if (ImGui::IsWindowDocked()) {
                    UiDocked::ids.insert(c.id);
                }
                // On Air visualizer: report this panel's live content width so the
                // Haskell side can scale the equalizer bars to the window. (yeuph)
                if (strncmp(c.text, "On Air", 6) == 0) {
                    g_onAirContentW = ImGui::GetContentRegionAvail().x;
                    UiKit::noteOnAirTitle();   // the badge placed later this frame keeps off a collapsed bar
                    // Keep the floating window whole inside the band (first frame, after a
                    // move or resize ends; never mid-move or docked).
                    UiKit::clampToBand(UiKit::workBand);
                }
            } else {
                ImGui::Begin(c.text, nullptr, flags);
            }
            if (statusPieces) kitContext.drawPieces();
            if(strcmp(c.text,"##dj_live")==0) ImGui::BringWindowToDisplayFront(ImGui::GetCurrentWindow());
            UiUnasked::frontOnAppear(c.text);
            if (fit_window && fit_is_toast
                && s_toast_guard.inert(c.text, ImGui::GetWindowPos(), ImGui::GetWindowSize(), ImGui::GetTime(), ImGui::GetFrameCount())) {
                ImGui::BeginDisabled();
                toast_inert = true;
            }
            /* G2b (lane-GUI 12-13, LEG 2 nit 2): the Panels column's live rect, read by the viewer next
             * frame (renderer_get_panels_rect) to re-fit the column only while it sits at its launch rect. */
            if (strcmp(c.text, "Panels##hs") == 0) {
                const ImGuiWindow* pw = ImGui::GetCurrentWindow();
                g_panels_rect[0] = pw->Pos.x;  g_panels_rect[1] = pw->Pos.y;
                g_panels_rect[2] = pw->Size.x; g_panels_rect[3] = pw->Size.y;
                g_panels_state = ImGui::IsWindowDocked() ? 2 : 1;
            }
            // [IMPORT] The first-launch import window is modal over the login chooser: while it is
            // up, PreSession.hs menuLoop gives the chooser no events. The chooser ("##login-menu")
            // is a full-client window WITHOUT NoBringToFrontOnFocus, so one click on it would bring
            // it to the front and bury this window while the chooser stays deaf (a login screen
            // that looks frozen). Keep this window in front on every frame it is submitted, and note
            // the frame so the chooser's Begin of the NEXT frame takes NoBringToFrontOnFocus (above).
            if (strstr(c.text, "##hs_import") != nullptr) {
                g_import_window_frame = ImGui::GetFrameCount();
                ImGui::BringWindowToDisplayFront(ImGui::GetCurrentWindow());
            }
            /* W3 window chrome (bug 2, ui_window_chrome.h): the title font size, frame padding and visible
             * title width exactly as Begin() used them -- both are popped on the next two lines. */
            const bool chromeTitled = !(flags & ImGuiWindowFlags_NoTitleBar);
            const float chromeTitleFs = ImGui::GetFontSize();
            const ImVec2 chromeTitlePad = ImGui::GetStyle().FramePadding;
            const float chromeTitleW = chromeTitled ? ImGui::CalcTextSize(c.text, UiLook::TitleEnd(c.text), true).x : 0.0f;
            if (titleFont) ImGui::PopFont();
            if(kitContext.active&&!kitContext.status)ImGui::PopStyleVar();
            /* GUI-4 (2026-09-20, dC): THE TITLE-BAR DOUBLE-CLICK RULE.
             *
             * Runs AFTER Begin() on purpose: ImGui's own collapse toggle happens INSIDE
             * Begin (imgui.cpp:8091-8093), so by here the window is already collapsed on
             * the gesture frame -- the restore has to undo that in the same frame, or the
             * owner would see the window minimise and jump back a frame later.
             *
             * Docked windows are skipped: ImGui does not collapse them (its guard at
             * imgui.cpp:8083 requires !window->DockIsActive) and their size belongs to the
             * dock node.
             *
             * The gesture is detected the way ImGui detects it -- the mouse is inside
             * TitleBarRect() on the frame MouseClickedCount[0] == 2 -- so the collapse
             * ARROW (which also sets WantCollapseToggle) can never be mistaken for it. */
            {
                ImGuiWindow* guiWin = ImGui::GetCurrentWindow();
                RdrWinSizeRec& rec = g_winSizeRec[guiWin->ID];
                /* Consume the pending declaration for whichever window this size command
                 * preceded -- title-bar-less chrome included (##statsbar / ##toolbar send
                 * sizes too), or their values would leak into the next panel's Begin. */
                if (g_pendingDeclaredValid) {
                    rec.def = g_pendingDeclaredSize;
                    rec.haveDef = true;
                    g_pendingDeclaredValid = false;
                    // Bug 2 W2: the size a window found in the world's dock node is floated at
                    // (UiChrome::evictCentralNode, run by overlay_system.cpp after DockSpace).
                    UiChrome::noteDeclared(guiWin->ID, rec.def);
                }
                if (!(flags & ImGuiWindowFlags_NoTitleBar)) {
                    const bool docked = ImGui::IsWindowDocked();
                    const bool collapsedNow = ImGui::IsWindowCollapsed();
                    if (!collapsedNow && !docked)
                        rec.size = ImGui::GetWindowSize();   // last expanded size
                    const ImRect titleRect = guiWin->TitleBarRect();
                    const ImVec2 mouse = ImGui::GetIO().MousePos;
                    const bool titleDoubleClick =
                        ImGui::GetIO().MouseClickedCount[0] == 2 &&
                        mouse.x >= titleRect.Min.x && mouse.x <= titleRect.Max.x &&
                        mouse.y >= titleRect.Min.y && mouse.y <= titleRect.Max.y;
                    if (rec.haveDef && collapsedNow && titleDoubleClick && !docked) {
                        const float dx = rec.size.x - rec.def.x;
                        const float dy = rec.size.y - rec.def.y;
                        if (dx > 0.5f || dx < -0.5f || dy > 0.5f || dy < -0.5f) {
                            ImGui::SetWindowSize(rec.def, ImGuiCond_Always);
                            ImGui::SetWindowCollapsed(false, ImGuiCond_Always);
                        }
                    }
                    /* W3 (lane-DEVFIX 2026-12-07, bug 2, the owner 12-05: "minimize type tools ... at the
                     * top-right corner"): [_] minimize + [ ] maximize / restore, left of the X, on every
                     * titled FLOATING window. Not docked (the node owns the rect), not fit windows, not the
                     * status strip. Restore without a recorded rect goes to rec.def, the declared default
                     * above. See ui_window_chrome.h. PIN_RENDER. */
                    if (!docked && !fit_window && !kitContext.status)
                        UiChrome::titleButtons(flags, c.id != 0, chromeTitleFs, chromeTitlePad, chromeTitleW,
                                               rec.def, rec.haveDef, UiKit::workBand);
                }
            }
            // PIN_RENDER strip layout: measure AFTER selecting the window font.
            // GetContentRegionAvail depends on previous contents/scroll state;
            // it is not the height of a centered text-and-button row.
            if (is_toolbar_bar) {
                if (barPiece) {
                    const ImVec2 lo = ImGui::GetWindowPos(), size = ImGui::GetWindowSize();
                    UiLook::Piece(ImGui::GetWindowDrawList(), lo, ImVec2(lo.x + size.x, lo.y + size.y));
                }
                ImGui::SetWindowFontScale(1.30f);
                g_in_toolbar_row = true;
                UiLook::inStrip = UiLook::HasStrips();
                // G2c (lane-GUI 12-13, LEG 2 nit): never taller than the strip itself. The hidden bar's
                // "Show bar" tab is a ~60-70 % strip; a full-bar-height plate ran past the screen edge and
                // cut its label. The full bar is unchanged (its frame height fits its strip).
                g_toolbar_btn_h = ImMin(ImGui::GetFrameHeight(), ImMax(1.0f, ImGui::GetWindowHeight() - 1.0f));
                /* CENTRED ROW (owner 12-05, voice): the bar's buttons sit in the middle of the window
                 * and stay there on resize. Measure the row from this window's own commands (up to its
                 * END): each plate button is label + 2*FramePadding.x wide, SameLine adds ItemSpacing.x.
                 * A window too narrow for the row shrinks the LABEL font, then the room around the labels
                 * (UiFloor::fitRow), so it fits; the bar and button height stay (g_toolbar_btn_h is measured above, before it).
                 * PIN_RENDER: one pass over this window's ~36 commands per frame. */
                {
                    const ImGuiStyle& tbSt = ImGui::GetStyle();
                    float tbText = 0.0f;
                    int tbBtns = 0;
                    for (uint32_t j = i + 1; j < cmd_count && cmds[j].type != UI_END_WINDOW; j++) {
                        if (cmds[j].type == UI_BUTTON || cmds[j].type == UI_COLOR_BUTTON) {
                            tbText += ImGui::CalcTextSize(cmds[j].text, nullptr, true).x;
                            tbBtns++;
                        }
                    }
                    if (tbBtns > 0) {
                        float tbFixed = tbBtns * 2.0f * tbSt.FramePadding.x + (tbBtns - 1) * tbSt.ItemSpacing.x;
                        // Island width for the NEXT frame: the natural row (before any shrink below).
                        s_toolbar_island_w = UiFloor::islandWidth(tbBtns, tbFixed, tbText, tbSt.WindowPadding.x);
                        const float tbAvail = ImGui::GetWindowWidth() - 2.0f * tbSt.WindowPadding.x;
                        const UiFloor::Row row = UiFloor::fitRow(tbBtns, tbText, tbAvail, tbSt.FramePadding.x, tbSt.ItemSpacing.x);
                        if (row.k < 1.0f) {
                            // ImGui rounds a letter size to whole pixels: round down here, or the row is wider again.
                            const float full = ImGui::GetFontSize(), k = ImMax(1.0f, ImTrunc(full * row.k)) / full;
                            ImGui::SetWindowFontScale(1.30f * k);
                            tbText *= k;
                            // Until this window's END, which pops both.
                            ImGui::GetStyle().FramePadding.x = row.padX;
                            ImGui::GetStyle().ItemSpacing.x = row.gapX;
                            tbFixed = tbBtns * 2.0f * row.padX + (tbBtns - 1) * row.gapX;
                        }
                        ImGui::SetCursorPosX(ImMax(tbSt.WindowPadding.x, (ImGui::GetWindowWidth() - (tbFixed + tbText)) * 0.5f));
                    } else {
                        s_toolbar_island_w = 0.0f;  // no buttons: the plain full-width strip
                    }
                }
            }
            if (statsbar_styled) {
                const float visibleH = ImGui::GetWindowHeight() - (is_toolbar_bar ? 1.0f : 0.0f);
                // Toolbar: its buttons are g_toolbar_btn_h tall even when the centred row shrank its label font.
                const float rowH = is_toolbar_bar ? g_toolbar_btn_h : ImGui::GetFrameHeight();
                ImGui::SetScrollY(0.0f);
                ImGui::SetCursorPosY(ImMax(0.0f, (visibleH - rowH) * 0.5f));
                // Set the shared baseline BEFORE the first text item, so later
                // SameLine buttons cannot shift just the following text down.
                ImGui::AlignTextToFramePadding();
            }
            break;
        }
        case UI_END_WINDOW:
            if(kitContext.status)UiKit::statusHeight=ImMax((kitContext.modernStatus?30:40)*kitContext.s,ImGui::GetWindowHeight());
            if (toast_inert) { ImGui::EndDisabled(); toast_inert = false; }
            ImGui::End();
            if (statsbar_styled) { ImGui::PopStyleVar(5); statsbar_styled = false; }
            g_in_toolbar_row = false;
            UiLook::inStrip = false;
            break;
        case UI_TEXT: {
            /* LONG TEXT (2026-12-04): text over 127 B arrives as this head plus
             * UI_TEXT_CONT slices right after it. Gather joins them and moves i past
             * them, so all three paths below draw ONE item from [tbeg, tend). A short
             * text has no CONT: it is drawn from c.text exactly as before. */
            bool joined = false;
            i = UiTextGather::Gather(cmds, cmd_count, i, s_text_join, joined);
            const char* tbeg = joined ? s_text_join.data() : c.text;
            const char* tend = joined ? s_text_join.data() + s_text_join.size()
                                      : c.text + UiTextGather::SlotLen(c.text);
            /* WORD WRAP (2026-08-02). Until now the engine had NO text wrapping
             * anywhere -- TextUnformatted draws a single unbroken line, so long chat
             * lines simply ran off the right edge of the panel and the tail was
             * invisible. That is yeuph's "it needs to only go to the edge of the
             * window and then start a new line", and it is also why a message could
             * look "missing" when it had rendered correctly just past the edge.
             *
             * PushTextWrapPos(0.0f) wraps at the window's content-region right edge,
             * so it is a no-op for anything already short enough. Suppressed inside
             * a toolbar row, where items are laid out horizontally on purpose and
             * wrapping would break the bar. */
            if (statsbar_styled) {
                ImGui::TextUnformatted(tbeg, tend);
            } else if (c.f[0] > 0.5f) {
                /* HANGING OUTDENT (f[0] = 1). First line continues beside whatever
                 * precedes it (the chat name button); every WRAPPED line restarts at
                 * the panel's LEFT margin, under the button, instead of aligning to
                 * where the text began.
                 *
                 * ImGui cannot express this: TextUnformatted/TextWrapped align every
                 * continuation to the item's start x, which is why plain
                 * PushTextWrapPos left line 2 hanging under the button (yeuph
                 * 2026-08-02: "the first line still needs to start to the right of
                 * the button ... the second should move to the far left"). So the
                 * line breaking is done here, one segment at a time:
                 *   line 1  gets the width remaining to the right of the cursor
                 *   line 2+ get the FULL content width, drawn from the left margin
                 * CalcWordWrapPositionA is ImGui's own breaker, so word breaking and
                 * measurement match its wrapped rendering exactly. */
                ImFont*     font        = ImGui::GetFont();
                const float fsize       = ImGui::GetFontSize();
                /* contentLeft is the panel's LEFT MARGIN (window-local), NOT the
                 * current cursor -- the cursor is sitting to the right of the name
                 * button, and using it as the margin is exactly the bug being fixed. */
                const float contentLeft = ImGui::GetCursorStartPos().x;
                const float contentMaxX = ImGui::GetContentRegionMax().x;
                const float fullW       = contentMaxX - contentLeft;
                const char* s           = tbeg;
                const char* end         = tend;
                float wrapW             = contentMaxX - ImGui::GetCursorPosX(); /* line 1 */
                while (s < end) {
                    if (wrapW <= 1.0f) wrapW = 1.0f;
                    /* CalcWordWrapPosition takes the size directly in this ImGui
                     * version; the legacy ...A(scale, …) wrapper multiplies by
                     * ImFont::LegacySize, which is not what we want here. */
                    const char* brk = font->CalcWordWrapPosition(fsize, s, end, wrapW);
                    /* never stall on a too-narrow column; step a WHOLE character so
                     * a multi-byte glyph is never split (was s + 1) */
                    if (brk <= s) brk = UiTextGather::NextCharEnd(s, end);
                    ImGui::TextUnformatted(s, brk);
                    s = brk;
                    while (s < end && *s == ' ') s++;   /* eat the break's space */
                    if (s < end) {
                        /* every subsequent line: full width, from the left margin */
                        ImGui::SetCursorPosX(contentLeft);
                        wrapW = fullW;
                    }
                }
            } else {
                ImGui::PushTextWrapPos(0.0f);
                ImGui::TextUnformatted(tbeg, tend);
                ImGui::PopTextWrapPos();
            }
            break;
        }
        case UI_TEXT_CONT:
            /* ORPHAN: every CONT that follows a text head was consumed by that head's
             * Gather (i moved past it), so a CONT reaching this switch has no head.
             * Ignored by rule (ui_text_gather.h): never drawn. Counted only. */
            UiTextGather::stats().orphans++;
            break;
        case UI_BUTTON: {
            // Full-width theme row, deliberately reusing the button click event.
            if (c.f[0] == 4.0f) {
                const bool selected = c.f[3] > .5f;
                const float h = ImGui::GetTextLineHeight() + 8.f * ImGui::GetStyle().FontScaleMain;
                bool hit = ImGui::Selectable(c.text, selected, ImGuiSelectableFlags_SpanAllColumns, ImVec2(0,h));
                if (selected) {
                    ImVec2 lo=ImGui::GetItemRectMin(),hi=ImGui::GetItemRectMax();
                    ImGui::GetWindowDrawList()->AddRectFilled(lo,ImVec2(lo.x+3,hi.y),ImGui::ColorConvertFloat4ToU32(UiPick::Hex(UiPick::P().hint)),1);
                }
                if(hit && n<max_events){events_out[n]={};events_out[n].type=EVT_BUTTON_CLICKED;events_out[n++].id=c.id;}
                break;
            }
            const bool textBtn = c.f[0] == 3.0f;
            bool labelPushed = !textBtn && pushWidgetLabelColor();
            /* f[0] = 1 -> COMPACT: shrink the button to the text's own line height.
             * Chat name buttons sit on every message row, and at default
             * FramePadding they are far taller than the text beside them, which is
             * pure wasted vertical space in a scrolling log (yeuph 2026-08-02:
             * "we still need the height of the buttons lowered ... pretty much to
             * the height of the text"). Opt-in, so every other Button is unchanged. */
            /* COMPACT BUTTONS: shrink via FramePadding, NOT via an explicit height.
             *
             * The previous attempt passed size = (0, GetTextLineHeight() + 4) while
             * leaving FramePadding at its themed 7.5 px. ImGui insets the label by
             * FramePadding before aligning it (RenderTextClipped between
             * bb.Min + padding and bb.Max - padding), so an explicit height smaller
             * than 2*padding makes that inner rect DEGENERATE and the label stops
             * being centred -- which is exactly the "text is right along the bottom,
             * maybe even hanging off a pixel" yeuph saw. Shrinking the padding and
             * letting ImGui size the frame keeps ButtonTextAlign's centring intact.
             *
             * y = 1 is effectively the floor: the frame is text height + 2*padding,
             * so anything below text height necessarily clips glyphs.
             * Rounding 2 (not 0): he wanted them squared off but still "slightly
             * rounded", not hard corners. */
            const bool compactBtn = (c.f[0] > 0.5f && c.f[0] < 1.5f) && !g_in_toolbar_row;
            const bool sizedBtn = (c.f[0] > 1.5f && c.f[0] < 2.5f) && !g_in_toolbar_row;
            ImVec2 btnSize = g_in_toolbar_row ? ImVec2(0.0f, g_toolbar_btn_h)
                           : sizedBtn ? ImVec2(c.f[1], c.f[2])
                                      : ImVec2(0.0f, 0.0f);
            if (compactBtn) {
                ImGui::PushStyleVar(ImGuiStyleVar_FramePadding, ImVec2(6.0f, 1.0f));
                ImGui::PushStyleVar(ImGuiStyleVar_FrameRounding, 2.0f);
            }
            /* f[3] = 1 (and NOT the text-only mode, which spends f[1..3] on RGB)
             * -> WRAP-AWARE: this button belongs to a row that must collapse onto
             * a second line rather than clip when the panel is too narrow (yeuph
             * 2026-09-13, IM panel). Same preflight ColorTextAtomic already does
             * for labels: measure the button's FULL width (label + 2*FramePadding,
             * or the explicit size for a sized button) against the width left on
             * this line, and start a new line when it will not fit.
             *
             * The cursor guard matters: without it, a button wider than the whole
             * content region would emit an EMPTY line before itself on every
             * frame. Only wrap when something already occupies this line (i.e. a
             * preceding SameLine put us to the right of the line's left edge). */
            if ((c.f[0] != 3.0f) && c.f[3] > 0.5f) {
                const ImVec2 lblSz = ImGui::CalcTextSize(c.text, nullptr, true);
                const float padX = compactBtn ? 6.0f : ImGui::GetStyle().FramePadding.x;
                float needW = (sizedBtn && c.f[1] > 0.0f) ? c.f[1] : (lblSz.x + padX * 2.0f);
                const float availW = ImGui::GetContentRegionAvail().x;
                const float lineStartX = ImGui::GetCursorStartPos().x;
                if (needW > availW && ImGui::GetCursorPosX() > lineStartX + 1.0f)
                    ImGui::NewLine();
            }
            /* r < 0 = use the active theme's own text colour (fixed RGB can vanish on a
             * light theme: yellow name line on beige). */
            const bool textBtnThemed = textBtn && c.f[1] < 0.0f;
            const bool nameBtn = textBtn && !textBtnThemed && UiPick::NameInk(ImVec4(c.f[1], c.f[2], c.f[3], 1)) && OverlaySystem_GetFontSemibold();
            if (nameBtn) ImGui::PushFont(OverlaySystem_GetFontSemibold(), 0.0f);
            if (textBtn) {
                if (textBtnThemed) ImGui::PushStyleColor(ImGuiCol_Text, ImGui::GetStyleColorVec4(ImGuiCol_Text));
                else {
                    const ImVec4 ink = UiPick::TextColor(ImVec4(c.f[1],c.f[2],c.f[3],1));
                    ImGui::PushStyleColor(ImGuiCol_Text, UiLook::InkHere(ink, !nameBtn));
                }
                ImGui::PushStyleColor(ImGuiCol_Button, ImVec4(0, 0, 0, 0));
                ImGui::PushStyleColor(ImGuiCol_ButtonHovered, ImVec4(0, 0, 0, 0));
                ImGui::PushStyleColor(ImGuiCol_ButtonActive, ImVec4(0, 0, 0, 0));
                ImGui::PushStyleVar(ImGuiStyleVar_FramePadding, ImVec2(0, 0));
                ImGui::PushStyleVar(ImGuiStyleVar_FrameBorderSize, 0.0f);
            }
            /* f[0] = 5 -> TOOLBAR button (UITypes ButtonToolbar); f[1] = 1 = its panel is open. The QUIET
             * "on" state (owner 12-05, replaces the [Brackets] label): the theme's own button fill tinted
             * 18 % toward the palette accent (the ListRow selected marker's colour), plus a 2 px accent
             * underline inside the plate. Label text unchanged. */
            const bool tbSel = (c.f[0] == 5.0f) && c.f[1] > 0.5f;
            ImVec4 tbAccent(0, 0, 0, 0);
            if (tbSel) {
                tbAccent = UiPick::Hex(UiPick::lookOn ? UiPick::P().selected : UiPick::P().hint);
                const ImGuiCol tbCols[3] = { ImGuiCol_Button, ImGuiCol_ButtonHovered, ImGuiCol_ButtonActive };
                for (ImGuiCol col : tbCols) {
                    const ImVec4 base = ImGui::GetStyleColorVec4(col);
                    ImVec4 mixed = ImLerp(base, tbAccent, UiPick::lookOn ? 1.0f : 0.18f);
                    mixed.w = base.w;
                    ImGui::PushStyleColor(col, mixed);
                }
                if (UiPick::lookOn) ImGui::PushStyleColor(ImGuiCol_Text, UiPick::Ink(tbAccent));
            }
            /* f[1] = 1 on an auto-sized button -> WAITING (UITypes ButtonWaiting): greyed, same size, no click. A press
             * that began before does not survive it either: ImGui drops the active id of a disabled item. */
            const bool waitingBtn = c.f[0] == 0.0f && c.f[1] > 0.5f;
            if (waitingBtn) ImGui::BeginDisabled();
            /* f[0] = 6 -> ROW in a list (UITypes ButtonRow); f[1] = 1 = picked. Same id and events as a button; a theme
             * without rows draws the button it always was. */
            const bool rowBtn = c.f[0] == 6.0f && UiLook::HasRows();
            bool btnClicked = rowBtn ? UiLook::RowButton(c.text, c.f[1] > 0.5f) : UiMouseOnly::button(c.id, c.text, btnSize);
            if (waitingBtn) ImGui::EndDisabled();
            if (tbSel) {
                ImGui::PopStyleColor(UiPick::lookOn ? 4 : 3);
                const ImVec2 lo = ImGui::GetItemRectMin(), hi = ImGui::GetItemRectMax();
                if (UiPick::lookOn) UiLook::PickedBar(ImGui::GetWindowDrawList(), lo, hi);
                else UiLook::QuietLine(ImGui::GetWindowDrawList(), lo, hi);
            }
            if (textBtn) {
                ImGui::PopStyleVar(2);
                ImGui::PopStyleColor(4);
                if (nameBtn) ImGui::PopFont();
            }
            if (compactBtn) ImGui::PopStyleVar(2);
            if (labelPushed) ImGui::PopStyleColor();
            if (btnClicked && n < max_events) {
                events_out[n] = {};
                events_out[n].type = EVT_BUTTON_CLICKED;
                events_out[n].id = c.id;
                n++;
            }
            if (ImGui::IsItemHovered() && ImGui::IsMouseClicked(ImGuiMouseButton_Right) && n < max_events) {
                events_out[n] = {};
                events_out[n].type = EVT_BUTTON_RIGHT_CLICKED;
                events_out[n].id = c.id;
                auto mp = ImGui::GetMousePos();
                events_out[n].f[0] = mp.x;
                events_out[n].f[1] = mp.y;
                n++;
            }
            /* LEFT DOUBLE-CLICK on any button (2026-09-13). Additive: the gesture
             * still emits its two EVT_BUTTON_CLICKED, so a surface that wants
             * double-click ONLY just leaves its id unbound for the single click.
             * ImGui owns the interval (io.MouseDoubleClickTime), so this matches
             * the OS/user setting instead of a hand-rolled Haskell timer. */
            if (ImGui::IsItemHovered() && ImGui::IsMouseDoubleClicked(ImGuiMouseButton_Left) && n < max_events) {
                events_out[n] = {};
                events_out[n].type = EVT_BUTTON_DOUBLE_CLICKED;
                events_out[n].id = c.id;
                n++;
            }
            break;
        }
        case UI_SLIDER_FLOAT: {
            if (c.f[3] > 2.5f) { n = UiUpload::metresSlider(c, events_out, n, max_events); break; }   // f[3]=3: metres, logarithmic
            float v = c.f[0];
            // f[3]=1 opts into a one-decimal dB readout; f[3]=2 an integer readout (ImGui rounds the value to the
            // format, so drags step by 1); zero keeps ImGui's default.
            const char* fmt = c.f[3] > 1.5f ? "%.0f" : c.f[3] > 0.5f ? "%.1f dB" : "%.3f";
            if (ImGui::SliderFloat(c.text, &v, c.f[1], c.f[2], fmt) && n < max_events) {
                events_out[n] = {};
                events_out[n].type = EVT_SLIDER_CHANGED;
                events_out[n].id = c.id;
                events_out[n].f[0] = v;
                n++;
            }
            if(c.id==19180 || c.id==19130)UiFrostObserve::slider(c.id,v);
            break;
        }
        case UI_CHECKBOX: {
            bool checked = c.f[0] > 0.5f;
            if (ImGui::Checkbox(c.text, &checked) && n < max_events) {
                events_out[n] = {};
                events_out[n].type = EVT_CHECKBOX_TOGGLED;
                events_out[n].id = c.id;
                events_out[n].f[0] = checked ? 1.0f : 0.0f;
                n++;
            }
            break;
        }
        case UI_SEPARATOR:
            if (!in_menu || menu_open) ImGui::Separator();  // skip separators inside a CLOSED menu so dropdown separators don't leak into the menu bar
            break;
        case UI_TREE_PUSH: {
            // The id is the command's, not the label: "Participants (12)" changes with every join, and a node
            // named by its label would close each time.
            const bool open = ImGui::TreeNodeEx(reinterpret_cast<const void*>(static_cast<uintptr_t>(c.id)),
                                                ImGuiTreeNodeFlags_None, "%s", c.text);
            if (n < max_events) {
                events_out[n] = {};
                events_out[n].type = EVT_TREE_TOGGLED;
                events_out[n].id = c.id;
                events_out[n].f[0] = open ? 1.0f : 0.0f;
                n++;
            }
            // The panels always send PUSH, body, POP. A closed node pushed nothing: popping it was an ImGui error in
            // every frame (its error box at the mouse) and moved everything below further left. Skip body and POP.
            if (!open) i = treePopOf(cmds, cmd_count, i);
            break;
        }
        case UI_TREE_POP:
            ImGui::TreePop();
            break;
        case UI_INPUT_TEXT: {
            /* Per-widget input buffer keyed by command id */
            int buf_idx = c.id % 16;
            char* buf = g_input_buffers.get(c.id);
            char label[32];
            snprintf(label, sizeof(label), "##input_%u", c.id);
            /* #1b: f[0] = maxRows. >=2 => auto-grow multiline (width fills the
               content region; height grows with the WRAPPED text from 1..maxRows
               rows, then scrolls internally). EnterReturnsTrue kept (Enter still
               sends), CtrlEnterForNewLine lets the user add explicit newlines. The
               rendered height (incl. item spacing) is reported via g_input_heights
               so the viewer sizes the scroll child above the input next frame. */
            const int maxRows = (int)c.f[0];
            const bool nav_cursor = GImGui->NavCursorVisible;
            bool submitted = false;
            if (maxRows >= 2) {
                float availW = ImGui::GetContentRegionAvail().x;
                /* A `SameLine, Button` right after the box (chat 1001's emoji button 7046, an IM
                   window's close "X") shares this row: leave it room, or the box fills the row and
                   the button lands past the panel edge where it can't be seen or clicked (emoji_btn,
                   2026-11-07). Same width the Button case measures for its wrap preflight. */
                if (i + 2 < cmd_count && cmds[i + 1].type == UI_SAME_LINE && cmds[i + 1].f[0] <= 0.0f
                        && cmds[i + 2].type == UI_BUTTON && cmds[i + 2].f[0] < 2.5f) {
                    const auto& b = cmds[i + 2];
                    const bool compact = b.f[0] > 0.5f && b.f[0] < 1.5f;
                    const bool sized = b.f[0] > 1.5f && b.f[1] > 0.0f;
                    const float padX = compact ? 6.0f : ImGui::GetStyle().FramePadding.x;
                    const float btnW = sized ? b.f[1] : ImGui::CalcTextSize(b.text, nullptr, true).x + padX * 2.0f;
                    availW -= btnW + ImGui::GetStyle().ItemSpacing.x;
                }
                if (availW < 1.0f) availW = 1.0f;
                ImFont* font = ImGui::GetFont();
                const float fsz = ImGui::GetFontSize();
                const float lineH = ImGui::GetTextLineHeight();
                const ImGuiStyle& st = ImGui::GetStyle();
                // This ImGui version gives the child zero WindowPadding and
                // advances its cursor by FramePadding.x once. Match that width,
                // its permanent scrollbar reserve, and its blank-preserving breaker.
                const float wrapW = ImMax(1.0f, availW - st.FramePadding.x - st.ScrollbarSize);
                int rows = 1;
                const char* end = buf + strlen(buf);
                for (const char* p = buf; p < end && rows < maxRows; ) {
                    const char* next = ImFontCalcWordWrapPositionEx(font, fsz, p, end, wrapW,
                                                                  ImDrawTextFlags_WrapKeepBlanks);
                    if (next == end) break;
                    ++rows;
                    p = *next == '\n' ? next + 1 : next;
                }
                float h = rows * lineH + st.FramePadding.y * 2.0f;
                g_input_heights[buf_idx] = h + st.ItemSpacing.y;
                ImGuiInputTextFlags flags = ImGuiInputTextFlags_EnterReturnsTrue
                                          | ImGuiInputTextFlags_CtrlEnterForNewLine
                                          | ImGuiInputTextFlags_WordWrap;
                if (ImGui::InputTextMultiline(label, buf, UiInputs::Buffers::capacity(c.id), ImVec2(availW, h), flags)
                        && n < max_events) {
                    submitted = true;
                }
            } else {
                if (ImGui::InputText(label, buf, UiInputs::Buffers::capacity(c.id),
                                      ImGuiInputTextFlags_EnterReturnsTrue) && n < max_events) {
                    submitted = true;
                }
            }
            // A box that takes the keyboard by itself (reclaim_focus below) also gets ImGui's keyboard cursor, and once
            // the box is left, that cursor would keep Space from the avatar. Tab and the arrows show it before this.
            if (!nav_cursor && ImGui::IsItemActivated()) ImGui::SetNavCursorVisible(false);
            if (submitted) {
                /* Save text for Haskell retrieval */
                strncpy(g_last_input_text, buf, sizeof(g_last_input_text) - 1);
                g_last_input_text[sizeof(g_last_input_text) - 1] = '\0';
                events_out[n] = {};
                events_out[n].type = EVT_TEXT_CHANGED;
                events_out[n].id = c.id;
                n++;
                buf[0] = '\0';
                // PIN_RENDER: f[1] opts chat inputs into a one-shot focus request.
                // ImGui activates this same widget next frame, after Enter clears it.
                const bool reclaim_focus = c.f[1] > 0.5f;
                if (reclaim_focus)
                    ImGui::SetKeyboardFocusHere(-1);
            }
            break;
        }
        case UI_COMBO_BEGIN:{
            /* f[1] = 1 (ComboBeginPreview, 2026-10-20): the text is the combo's PREVIEW -- the current value shown
             * inside the box -- with no side label, at full width. f[1] = 0 (every older ComboBegin) keeps the text
             * as the side label and an EMPTY box, unchanged. The hidden label carries the id, so two preview combos
             * in one window never share an ImGui id. */
            if (c.f[1] > 0.5f) {
                char hid[32];
                std::snprintf(hid, sizeof hid, "##combo%u", (unsigned)c.id);
                ImGui::SetNextItemWidth(-FLT_MIN);
                combo_open = ImGui::BeginCombo(hid, c.text);
                break;
            }
            /* f[1] = 0, DJ ids 35500..35699: the box previews the item whose index matches f[0]. */
            const char* preview="";
            if(c.id>=35500&&c.id<35700){
                preview="Choose...";
                for(uint32_t j=i+1;j<cmd_count && cmds[j].type!=UI_COMBO_END;++j)
                    if(cmds[j].type==UI_COMBO_ITEM && cmds[j].f[0]==c.f[0]){preview=cmds[j].text;break;}
            }
            combo_open = ImGui::BeginCombo(c.text,preview);
            break;}
        case UI_COMBO_ITEM:{
            if(combo_open){
                const bool dj=c.id>=35500&&c.id<35700;
                if(dj)ImGui::PushID(int(c.f[0]));
                const bool chosen=ImGui::Selectable(c.text,dj && c.f[1]>.5f);
                if(dj)ImGui::PopID();
                if(chosen && n<max_events){
                    events_out[n]={};events_out[n].type=EVT_COMBO_SELECTED;
                    events_out[n].id=c.id;events_out[n].f[0]=c.f[0];++n;
                }
            }
            break;}
        case UI_COMBO_END:
            if (combo_open) ImGui::EndCombo();
            combo_open = false;
            break;
        case UI_SAME_LINE:
            if (c.f[0] > 0.0f && menubar_open && !in_menu && UiLook::HasPieces()) {
                if (!menubar_switches) UiLook::BeginSwitches();
                menubar_switches = true;
            } else if (c.f[0] > 0.0f && menubar_open && !in_menu && UiPick::partsOn && menubar_switch_w > 0.0f) {
                if (!menubar_switches) UiLook::BeginBarSwitches(menubar_switch_w);
                menubar_switches = true;
            } else if (c.f[0] > 0.0f)
                ImGui::SameLine(c.f[0]);
            else
                ImGui::SameLine();
            break;
        case UI_COLOR_TEXT: {
            /* f[3] = 2 -> atomic (as 1) AND the exact colour: the theme remap is skipped.
             * The sender already picked a shade per theme (Landmarks' people count, owner
             * 12-17: green number, red 0). f[3] = 0 and 1 keep the theme remap. */
            const bool exactColor = c.f[3] > 1.5f;
            ImVec4 col=exactColor ? ImVec4(c.f[0],c.f[1],c.f[2],1)
                                  : UiPick::WindowTextColor(ImVec4(c.f[0],c.f[1],c.f[2],1));
            // The release line stands beside the login card, on the bar colour that fills that window.
            if(UiPick::lookOn&&!exactColor){const ImGuiWindow* lw=ImGui::GetCurrentWindow();
                if(!(lw->Flags&ImGuiWindowFlags_ChildWindow)&&strstr(lw->Name,"login"))col=UiPick::Hex(UiPick::L().menuInk);
                else col=UiLook::InkHere(col);}
            /* LONG TEXT (2026-12-04): same head + UI_TEXT_CONT gather as UI_TEXT. The
             * draw is TextColored's own body (push Text colour, TextUnformatted, pop)
             * over [tbeg, tend), so a joined item never passes through a "%s" format
             * buffer and a short one draws exactly as before. */
            bool joined = false;
            i = UiTextGather::Gather(cmds, cmd_count, i, s_text_join, joined);
            const char* tbeg = joined ? s_text_join.data() : c.text;
            const char* tend = joined ? s_text_join.data() + s_text_join.size()
                                      : c.text + UiTextGather::SlotLen(c.text);
            const bool nameText = !exactColor && UiPick::NameInk(ImVec4(c.f[0], c.f[1], c.f[2], 1)) && OverlaySystem_GetFontSemibold();
            if (nameText) ImGui::PushFont(OverlaySystem_GetFontSemibold(), 0.0f);
            auto drawColored = [&]() {
                ImGui::PushStyleColor(ImGuiCol_Text, col);
                ImGui::TextUnformatted(tbeg, tend);
                ImGui::PopStyleColor();
            };
            /* f[3] = 1 -> ATOMIC: keep the complete label together.  ImGui's word
             * wrapper eventually breaks a word between glyphs when the remaining
             * width is too small, which turned landmark badges such as "[90]" into
             * separate bracket/digit lines.  Preflight the label after SameLine;
             * when it will not fit, move the whole item to the next line, then draw
             * without wrapping.  If even a fresh line is narrower than the label,
             * it may clip horizontally but it still never splits internally. */
            const bool atomicText = c.f[3] > 0.5f;
            if (atomicText) {
                const float textW = ImGui::CalcTextSize(tbeg, tend).x;
                const float availW = ImGui::GetContentRegionAvail().x;
                if (textW > availW)
                    ImGui::NewLine();
                drawColored();
            /* Wrap for the same reason as UI_TEXT above -- chat bodies, tooltips and
             * notice text all come through ColorText, and an unwrapped ColorText
             * overflows exactly the same way. Toolbar rows excluded. */
            } else if (!statsbar_styled) {
                ImGui::PushTextWrapPos(0.0f);
                drawColored();
                ImGui::PopTextWrapPos();
            } else {
                drawColored();
            }
            if (nameText) ImGui::PopFont();
            break;
        }
        case UI_PROGRESS_BAR:
            ImGui::ProgressBar(c.f[0], ImVec2(-1, 0), c.text[0] ? c.text : nullptr);
            break;
        case UI_TAB_BAR_BEGIN:
            ImGui::BeginTabBar(c.text);
            break;
        case UI_TAB_BAR_END:
            ImGui::EndTabBar();
            break;
        case UI_TAB_ITEM: {
            bool selected = (c.f[0] > 0.5f);
            ImGuiTabItemFlags flags = selected ? ImGuiTabItemFlags_SetSelected : 0;
            /* Tab colors come from the active theme (2026-07-03). The old
             * hardcoded teal pushes here were painting every tab bar the same
             * regardless of theme — the single most visible theme-override. */
            bool tabLabelPushed = false;
            /* CLOSABLE TABS (2026-08-02). p_open was hardcoded nullptr, which is why
             * no tab in the viewer could ever have a close button -- yeuph: "there's
             * no way to close the messages ... they just kind of stay there
             * indefinitely". f[1] > 0.5 marks a tab closable; ImGui then draws the X
             * and clears `tabOpen` on the frame it is clicked. Opt-IN per tab so
             * every existing TabItem (Preferences, Perf, Build Tools, …) is
             * bit-identical to before: they pass f[1] = 0 and still get nullptr. */
            bool closable = (c.f[1] > 0.5f);
            bool tabOpen = true;
            tab_item_open = ImGui::BeginTabItem(c.text, closable ? &tabOpen : nullptr, flags);
            if (tabLabelPushed) ImGui::PopStyleColor();
            if (closable && !tabOpen && n < max_events) {
                events_out[n] = {};
                events_out[n].type = EVT_TAB_CLOSED;
                events_out[n].id = c.id;
                n++;
            }
            tab_skip = !tab_item_open;  // skip this tab's content widgets unless it's the active tab
            /* bug-im-tabs-v3: emit EVT_TAB_CHANGED only on TRANSITION
             * (not-selected -> selected), not every frame the tab is selected.
             * BeginTabItem returns true every frame the tab is current; without
             * edge-detect, the active tab self-fires TabChanged every frame,
             * Haskell handler then sets gsIMTabForceSelect=True every frame,
             * next render passes SetSelected on the active tab, which OVERRIDES
             * user clicks on other tabs -> the visible oscillation symptom on
             * bug-im-tabs v1 + v2. Edge-detect breaks the feedback loop for
             * ALL TabBars in the viewer (IM, Group Chat, Avatar Editor, Build
             * Tools, Preferences, Performance, Search, Inventory). */
            if (tab_item_open) {
                tab_selected_this_frame.insert(c.id);
                if (s_tab_selected_last_frame.find(c.id)
                        == s_tab_selected_last_frame.end()
                    && n < max_events) {
                    events_out[n] = {};
                    events_out[n].type = EVT_TAB_CHANGED;
                    events_out[n].id = c.id;
                    events_out[n].f[0] = c.f[0];
                    n++;
                }
            }
            break;
        }
        case UI_TAB_ITEM_END:
            if (tab_item_open) ImGui::EndTabItem();
            tab_item_open = false;
            tab_skip = false;  // leaving the tab item; resume normal rendering
            break;
        case UI_MENU_BAR_BEGIN: {
            // PIN_RENDER: keep the complete top bar at the 1x layout. Popping
            // these immediately after BeginMainMenuBar only fixed strip height;
            // scaled menu labels/buttons still overflowed the right edge.
            // Baseline metrics match overlay_system's 1.5x style at user 1x.
            const float scale = ImMax(0.5f, OverlaySystem_GetUiScale());
            ImGui::PushFont(OverlaySystem_GetFontBody(), 20.0f / scale);
            ImGui::PushStyleVar(ImGuiStyleVar_FramePadding,
                                ImVec2(15.0f, 7.5f));
            ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing, ImVec2(12.0f, 9.0f));
            ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding, ImVec2(18.0f, 15.0f));
            if (UiLook::HasPieces()) {
                // The words of this bar decide how wide its two pieces are.
                float menus = 0, buttons = 0;
                for (uint32_t j = i + 1; j < cmd_count && cmds[j].type != UI_MENU_BAR_END; j++) {
                    if (cmds[j].type == UI_MENU_BEGIN) menus += UiLook::MenuWidth(cmds[j].text);
                    if (cmds[j].type == UI_COLOR_BUTTON) buttons += UiLook::SwitchWidth(cmds[j].text, buttons == 0);
                }
                menubar_open = UiLook::BeginMenuPieces(menus, buttons);
            } else {
                menubar_switch_w = 0.0f;
                if (UiPick::partsOn)
                    for (uint32_t j = i + 1; j < cmd_count && cmds[j].type != UI_MENU_BAR_END; j++)
                        if (cmds[j].type == UI_COLOR_BUTTON) menubar_switch_w += UiLook::BarSwitchWidth(cmds[j].text, menubar_switch_w == 0.0f, UiPick::Green(ImVec4(cmds[j].f[0], cmds[j].f[1], cmds[j].f[2], 1)));
                menubar_open = ImGui::BeginMainMenuBar();
            }
            break;
        }
        case UI_MENU_BAR_END:
            if (menubar_switches) { UiLook::EndSwitches(); menubar_switches = false; }
            if (menubar_open) ImGui::EndMainMenuBar();
            ImGui::PopStyleVar(3);
            ImGui::PopFont();
            menubar_open = false;
            break;
        case UI_MENU_BEGIN: {
            const bool menuInk=UiPick::theme==1||UiPick::lookOn;
            if(menuInk)ImGui::PushStyleColor(ImGuiCol_Text,UiPick::Hex(UiPick::lookOn?UiPick::L().menuInk:UiPick::CottageCream));
            if(UiPick::lookOn)for(ImGuiCol col:{ImGuiCol_Header,ImGuiCol_HeaderHovered,ImGuiCol_HeaderActive})ImGui::PushStyleColor(col,UiPick::MenuHover());
            menu_open = menubar_open && ImGui::BeginMenu(c.text);
            if(UiPick::lookOn)ImGui::PopStyleColor(3);
            if(menuInk)ImGui::PopStyleColor();
            in_menu = true;
            break;
        }
        case UI_MENU_END:
            if (menu_open) ImGui::EndMenu();
            menu_open = false;
            in_menu = false;
            break;
        case UI_MENU_ITEM:
            if (menu_open && ImGui::MenuItem(c.text, nullptr, false, c.f[0] > 0.5f) && n < max_events) {
                events_out[n] = {};
                events_out[n].type = EVT_MENU_ITEM_CLICKED;
                events_out[n].id = c.id;
                n++;
            }
            break;
        case UI_TOOLTIP:
            if(kitContext.status&&kitContext.modernStatus&&!kitContext.lastStatusVisible)break;
            if (ImGui::IsItemHovered())
                ImGui::SetTooltip("%s", c.text);
            break;
        case UI_TABLE_BEGIN:
            table_open = ImGui::BeginTable(c.text, (int)c.f[0]);
            break;
        case UI_TABLE_NEXT_COL:
            if (table_open) ImGui::TableNextColumn();
            break;
        case UI_TABLE_END:
            if (table_open) ImGui::EndTable();
            table_open = false;
            break;
        case UI_SET_WINDOW_POS:
            if (c.id == 2) {
                // A toast that has to wait (ui_toast_guard.h): skip it whole, up to its UI_END_WINDOW.
                const uint32_t end = UiToastGuard::skipTo(s_toast_guard, cmds, cmd_count, i);
                if (end != i) { i = end; break; }
            }
            if (c.id == 1 || c.id == 2 || c.id == 3) {   // 1 = fit (menus, DJ badge), 2 = toast fit,
                                                          // 3 = centred fit (crash consent): f[0], f[1] = its CENTRE
                fit_next_window = true;
                fit_is_toast = c.id == 2;
                fit_is_centred = c.id == 3;
                fit_window_pos = ImVec2(c.f[0], c.f[1]);
                // y < 0 = STACK: directly below the previous fit window of this submit (toast
                // N under toast N-1, by real heights), or at -y when there is none yet.
                fit_is_stacked = !fit_is_centred && fit_window_pos.y < 0.0f;
                if (fit_is_toast && fit_is_stacked && toast_names.empty()) {   // the ones above it wait: it is the top toast
                    fit_is_stacked = false;
                    fit_window_pos.y = -fit_window_pos.y;
                }
                if (fit_is_stacked)
                    fit_window_pos.y = fit_stack_bottom >= 0.0f
                        ? fit_stack_bottom + ImGui::GetStyle().ItemSpacing.y
                        : -fit_window_pos.y;
                fit_viewport_size = ImVec2(ImMax(1.0f, c.f[2]), ImMax(1.0f, c.f[3]));
                // A toast stays in the work band (below the status row, above the bottom bar),
                // the same band the Broadcast window uses; a degenerate band falls back to the client.
                fit_area = ImRect(ImVec2(0.0f, 0.0f), fit_viewport_size);
                if (fit_is_toast && UiKit::workBand.GetWidth() >= 64.0f && UiKit::workBand.GetHeight() >= 64.0f) {
                    fit_area = UiKit::workBand;
                    // Toast 0 starts at the band top (the y it asks for is the no-band fallback).
                    if (!fit_is_stacked) fit_window_pos.y = fit_area.Min.y;
                }
                ImGui::SetNextWindowPos(fit_window_pos, ImGuiCond_Always);
                ImGui::SetNextWindowSize(ImVec2(0, 0), ImGuiCond_Always);
                ImGui::SetNextWindowSizeConstraints(ImVec2(0, 0), fit_area.GetSize());
            } else if (c.f[3] > 0.5f) {
                const ImGuiViewport* viewport = ImGui::GetMainViewport();
                ImGui::SetNextWindowPos(viewport->GetCenter(), ImGuiCond_Appearing,
                    ImVec2(0.5f, 0.5f));
            } else if (c.f[0] < 0 && c.f[1] < 0) {
                /* Sentinel (-1,-1): position at current mouse cursor */
                ImGui::SetNextWindowPos(ImGui::GetMousePos(),
                    c.f[2] > 0.5f ? ImGuiCond_Always : ImGuiCond_Once);
            } else {
                // FirstUseEver (not Once) for the non-Always case: a window that
                // already has saved ini data — i.e. one that was positioned or
                // DOCKED in a previous session — is left alone, so docked panels
                // restore into their tabs instead of being yanked out to the
                // cascade position. Brand-new windows still get the cascade pos.
                ImGui::SetNextWindowPos(ImVec2(c.f[0], c.f[1]),
                    c.f[2] > 0.5f ? ImGuiCond_Always : ImGuiCond_FirstUseEver);
            }
            /* NOTE: Do NOT call SetNextWindowFocus() here.
             * Multiple panels use SetWindowPosAlways (toolbar, chat overlay, minimap)
             * and the last one processed steals focus from user-clicked windows. */
            break;
        case UI_SET_WINDOW_SIZE:
            // S3 (lane-ALPHA 2026-11-04): f[2]=3 = SetWindowMinSize. Held, not applied here: the next
            // UI_BEGIN_WINDOW issues it capped to the band, after every other SetNext* call. Ahead of
            // the f[2] > 1.5 on-appearance test below, which would otherwise take it as a size.
            if (c.f[2] > 2.5f) {
                next_min_size = ImVec2(ImMax(0.0f, c.f[0]), ImMax(0.0f, c.f[1]));
                next_min_valid = true;
                break;
            }
            // After a fit (FitWindowToContentAt), an Always size with width > 0 PINS the fitted
            // width (applied at the fit's Begin above); the height still fits the content.
            if (fit_next_window && c.f[2] > 0.5f && c.f[2] <= 1.5f && c.f[0] > 1.0f) {
                fit_fixed_width = c.f[0];
                break;
            }
            // FirstUseEver (not Once) so a docked/previously-sized window keeps its
            // saved (dock-controlled) size instead of being forced back to the
            // default and undocked. (yeuph 2026-06-20 dock persistence)
            ImGui::SetNextWindowSize(ImVec2(c.f[0], c.f[1]),
                c.f[2] > 1.5f ? ImGuiCond_Appearing :
                c.f[2] > 0.5f ? ImGuiCond_Always : ImGuiCond_FirstUseEver);
            /* GUI-4: remember the size a panel declares for itself, for the title-bar
             * double-click rule (see RdrWinSizeRec above).  f[2]=2 (on-appearance) is a
             * transient re-open size, not a declared default, so it is skipped. */
            if (c.f[2] <= 1.5f && c.f[0] > 1.0f && c.f[1] > 1.0f) {
                g_pendingDeclaredSize = ImVec2(c.f[0], c.f[1]);
                g_pendingDeclaredValid = true;
            }
            break;
        case UI_INDENT:
            ImGui::Indent();
            break;
        case UI_UNINDENT:
            ImGui::Unindent();
            break;
        case UI_SET_SCROLL_Y: {
            /* f[1] = 1 -> FOLLOW-BOTTOM (2026-09-13, yeuph: "chat inputs aren't
             * keeping the most recent chat at the bottom very well; I keep having
             * to scroll down"). Emitted at the END of a message child EVERY frame,
             * unlike the one-shot f[0] kick beside it.
             *
             * Why this cannot be done in Haskell: the decision needs the CHILD
             * window's live scroll state, which only ImGui has. The rule is the
             * standard log-window idiom - stay pinned while the view is already at
             * (within one text line of) the bottom, and stop the moment the user
             * scrolls up deliberately. Scrolling back down re-arms it by itself,
             * with no flag to get stuck.
             *
             * SetScrollHereY(1.0f), not SetScrollY(GetScrollMaxY()): GetScrollMaxY
             * mid-frame is LAST frame's content height, so on the frame a message
             * is appended it is one line short. SetScrollHereY targets the CURRENT
             * cursor, i.e. the bottom of what was just emitted. */
            if (c.f[1] > 0.5f) {
                /* 2026-09-13 18:44 (yeuph): "when I move back to a chat tab it needs to
                 * reset the scroll to the bottom/newest text." A hidden tab's child is
                 * not drawn, its scroll stays where it was while messages keep landing,
                 * so on re-show scrollY < scrollMax - slack and the idiom above read it
                 * as "the user scrolled up" and stopped following. Remember, per child,
                 * whether it was following the last time it was drawn: a child that
                 * reappears after >1 frame and was following then is snapped to the
                 * bottom once and keeps following. A deliberate scroll-up still stops
                 * it, exactly as before.
                 * Owner 2026-09-29 (supersedes the following-only rule): ANY reshow -
                 * tab switch, panel toggle - lands on the newest line, even if the
                 * reader had scrolled up. Only while they stay on the pane does a
                 * scroll-up hold against arrivals (the atBottom test above). */
                /* ROOT CAUSE of "chat jumps to the TOP" (owner 2026-09-29, random
                 * moments and on tab/window switches): Begin()/BeginChild()'s return
                 * value is ignored above, so this handler also runs while the child
                 * is SKIPPED (docked tab not selected, window collapsed or clipped,
                 * child sized to nothing). A skipped window lays out no items, so
                 * its cursor never left the top; SetScrollHereY(1) then targets the
                 * TOP and ImGui applies that scroll target when the child returns.
                 * Do nothing for a skipped child - and do not stamp lastFrame, so
                 * the reshown test below still sees the gap. */
                if (ImGui::GetCurrentWindow()->SkipItems) break;
                struct FollowState { bool following; int lastFrame; float lastY; float lastMax; };
                static std::unordered_map<ImGuiID, FollowState> g_followState;
                const ImGuiID cid = ImGui::GetID("##scroll_follow_bottom");
                const int frame = ImGui::GetFrameCount();
                FollowState& st = g_followState[cid];
                const bool reshown = st.lastFrame != 0 && (frame - st.lastFrame) > 1;
                const float slack = ImGui::GetTextLineHeightWithSpacing();
                const float curY = ImGui::GetScrollY();
                const float curMax = ImGui::GetScrollMaxY();
                const bool atBottom = curY >= curMax - slack;
                const bool wasFollowing = st.following;
                /* [SCROLLFOLLOW] event-only log (owner chat-scroll bug may return):
                 * flips, reshow snaps, and content GROWING by >= one line while the
                 * reader is scrolled up (= a message landed and the view was held). */
                if (atBottom || reshown || st.lastFrame == 0) {
                    ImGui::SetScrollHereY(1.0f);
                    st.following = true;
                    if (reshown) {
                        fprintf(stdout, "[SCROLLFOLLOW] id=%08x reshow-snap y=%.0f max=%.0f\n", (unsigned)cid, curY, curMax);
                        fflush(stdout);
                    } else if (!wasFollowing && st.lastFrame != 0) {
                        fprintf(stdout, "[SCROLLFOLLOW] id=%08x re-pinned at bottom y=%.0f max=%.0f\n", (unsigned)cid, curY, curMax);
                        fflush(stdout);
                    }
                } else {
                    st.following = false;
                    if (wasFollowing) {
                        fprintf(stdout, "[SCROLLFOLLOW] id=%08x scrolled-up hold y=%.0f max=%.0f\n", (unsigned)cid, curY, curMax);
                        fflush(stdout);
                    } else if (curMax - st.lastMax >= slack) {
                        fprintf(stdout, "[SCROLLFOLLOW] id=%08x held-while-grew y=%.0f (was %.0f) max=%.0f (was %.0f)\n",
                                (unsigned)cid, curY, st.lastY, curMax, st.lastMax);
                        fflush(stdout);
                    }
                }
                st.lastY = curY;
                st.lastMax = curMax;
                st.lastFrame = frame;
                break;
            }
            float y = c.f[0];
            if (y < 0) y = ImGui::GetScrollMaxY();  // -1 = scroll to bottom
            ImGui::SetScrollY(y);
            break;
        }
        case UI_BEGIN_CHILD: {
            const bool loginCard = UiLook::HasLoginCard() && strcmp(c.text, "##login-menu-content") == 0;
            if (loginCard) { UiLook::LoginCard(c.f[0], c.f[1]); ImGui::PushStyleColor(ImGuiCol_ChildBg, ImVec4(0, 0, 0, 0)); }
            const ImVec2 margin = c.f[2] > 0.5f || loginCard ? ImVec2(0, 0) : UiLook::ListMargin(c.text, c.f[1]);
            if (margin.x > 0) ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding, margin);
            ImGui::BeginChild(c.text, ImVec2(c.f[0], c.f[1]), c.f[2] > 0.5f ? ImGuiChildFlags_Borders : margin.x > 0 ? ImGuiChildFlags_AlwaysUseWindowPadding : 0);
            if (margin.x > 0) ImGui::PopStyleVar();
            if (loginCard) ImGui::PopStyleColor();
            // PIN_RENDER: f[3] optionally scales vertical leading, including each
            // UITextHang wrap. Zero preserves existing BeginChild commands.
            const bool spaced = c.f[3] > 0.0f && c.f[3] != 1.0f;
            child_spacing.push_back(spaced);
            if (spaced) {
                const ImVec2 spacing = ImGui::GetStyle().ItemSpacing;
                ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing,
                                   ImVec2(spacing.x, spacing.y * c.f[3]));
            }
            float cut = UiLook::WholeLines(c.text);
            if (cut > 0 && !UiKit::plainRows(cmds + i, cmd_count - i, ImGui::GetWindowHeight() / ImGui::GetTextLineHeight() + 2)) cut = 0;
            child_cut.push_back(cut > 0);
            if (cut > 0) {
                const ImGuiWindow* cw = ImGui::GetCurrentWindow();
                ImGui::PushClipRect(ImVec2(cw->ClipRect.Min.x, cw->InnerRect.Min.y + cut), cw->ClipRect.Max, true);
            }
            break;
        }
        case UI_END_CHILD:
            if (!child_spacing.empty()) {
                if (child_spacing.back()) ImGui::PopStyleVar();
                child_spacing.pop_back();
            }
            if (!child_cut.empty()) {
                if (child_cut.back()) ImGui::PopClipRect();
                child_cut.pop_back();
            }
            ImGui::EndChild();
            break;
        case UI_DRAW_RECT_FILLED: {
            /* Draw filled rectangle on window draw list. Color in text[0..2] as bytes. */
            ImDrawList* dl = ImGui::GetWindowDrawList();
            /* MAP-1: anchor to the map canvas origin when one was reserved this
               window (map panels), else the window top-left. */
            ImVec2 wp = g_map_origin_valid ? g_map_origin : ImGui::GetWindowPos();
            float x = wp.x + c.f[0], y = wp.y + c.f[1];
            uint8_t cr = (uint8_t)c.text[0], cg = (uint8_t)c.text[1], cb = (uint8_t)c.text[2];
            const bool loginLook=UiLook::HasLogin() && strcmp(ImGui::GetCurrentWindow()->Name,"##login-menu")==0;
            if(loginLook&&c.f[3]>200){UiLook::LoginPage(dl,ImVec2(x,y),ImVec2(x+c.f[2],y+c.f[3]));break;}
            if((UiPick::theme!=2||UiPick::lookOn) && strstr(ImGui::GetCurrentWindow()->Name,"login")){
                ImVec4 skin=c.f[3]<=10?UiPick::LoginTrim():UiPick::Surface(UiPick::P().chrome);
                cr=ImU8(skin.x*255+.5f);cg=ImU8(skin.y*255+.5f);cb=ImU8(skin.z*255+.5f);
            }
            if (UiLook::WholePlate(ImGui::GetCurrentWindow(), ImVec2(x, y), ImVec2(x + c.f[2], y + c.f[3]), IM_COL32(cr, cg, cb, 255))) break;
            dl->AddRectFilled(ImVec2(x, y), ImVec2(x + c.f[2], y + c.f[3]),
                              IM_COL32(cr, cg, cb, 255));
            break;
        }
        case UI_DRAW_CIRCLE_FILLED: {
            ImDrawList* dl = ImGui::GetWindowDrawList();
            ImVec2 wp = g_map_origin_valid ? g_map_origin : ImGui::GetWindowPos();
            uint8_t cr = (uint8_t)c.text[0], cg = (uint8_t)c.text[1], cb = (uint8_t)c.text[2];
            if(UiLook::HasLogin() && strcmp(ImGui::GetCurrentWindow()->Name,"##login-menu")==0)break;   // its two dark discs
            if((UiPick::theme!=2||UiPick::lookOn) && strstr(ImGui::GetCurrentWindow()->Name,"login")){
                ImVec4 skin=c.f[3]<=10?UiPick::LoginTrim():UiPick::Surface(UiPick::P().chrome);
                if(UiPick::lookOn)skin=ImLerp(UiPick::Hex(UiPick::P().chrome),UiPick::Hex(UiPick::P().accent),.12f);   // two very large discs: a quiet tone
                cr=ImU8(skin.x*255+.5f);cg=ImU8(skin.y*255+.5f);cb=ImU8(skin.z*255+.5f);
            }
            dl->AddCircleFilled(ImVec2(wp.x + c.f[0], wp.y + c.f[1]), c.f[2],
                                IM_COL32(cr, cg, cb, 255));
            break;
        }
        case UI_DRAW_LINE: {
            ImDrawList* dl = ImGui::GetWindowDrawList();
            ImVec2 wp = g_map_origin_valid ? g_map_origin : ImGui::GetWindowPos();
            uint8_t cr = (uint8_t)c.text[0], cg = (uint8_t)c.text[1], cb = (uint8_t)c.text[2];
            if((UiPick::theme!=2||UiPick::lookOn) && strstr(ImGui::GetCurrentWindow()->Name,"login")){
                ImVec4 skin=c.f[3]<=10?UiPick::LoginTrim():UiPick::Surface(UiPick::P().chrome);
                cr=ImU8(skin.x*255+.5f);cg=ImU8(skin.y*255+.5f);cb=ImU8(skin.z*255+.5f);
            }
            dl->AddLine(ImVec2(wp.x + c.f[0], wp.y + c.f[1]),
                        ImVec2(wp.x + c.f[2], wp.y + c.f[3]),
                        IM_COL32(cr, cg, cb, 255));
            break;
        }
        case UI_INPUT_TEXT_PERSIST: {
            /* Persistent input text — retains content between frames (unlike UI_INPUT_TEXT which clears on enter) */
            const bool broadcastInput=c.id>=35540&&c.id<=35547;
            if(broadcastInput)ImGui::SetNextItemWidth(ImMax(1.f,ImGui::GetContentRegionAvail().x));
            /* PIN_RENDER (ImGui, hs-render). A live box (On Air, the INVSEARCH filter boxes) reports every
               edit and leaves g_last_input_text alone; its handler reads the box itself. */
            const bool live=UiInputs::liveInput(c.id);
            char* buf = g_input_buffers.get(c.id);
            char label[32];
            snprintf(label, sizeof(label), "##persist_%u", c.id);
            float w = c.f[0];
            if (w > 0.0f) ImGui::SetNextItemWidth(UiKit::fitWidth(w,ImGui::GetContentRegionAvail().x));
            if (ImGui::InputText(label, buf, UiInputs::Buffers::capacity(c.id),
                                  (live?ImGuiInputTextFlags_None:ImGuiInputTextFlags_EnterReturnsTrue)) && n < max_events) {
                if(!live){
                  strncpy(g_last_input_text, buf, sizeof(g_last_input_text) - 1);
                  g_last_input_text[sizeof(g_last_input_text) - 1] = '\0';
                }
                events_out[n] = {};
                events_out[n].type = EVT_TEXT_CHANGED;
                events_out[n].id = c.id;
                n++;
                /* Don't clear buffer — persistent */
            }
            break;
        }
        case UI_INPUT_PASSWORD: {
            const bool broadcastInput=c.id>=35540&&c.id<=35547;
            if(broadcastInput)ImGui::SetNextItemWidth(ImMax(1.f,ImGui::GetContentRegionAvail().x));
            char* buf = g_input_buffers.get(c.id);
            char label[32];
            snprintf(label, sizeof(label), "##pass_%u", c.id);
            float w = c.f[0];
            if (w > 0.0f) ImGui::SetNextItemWidth(UiKit::fitWidth(w,ImGui::GetContentRegionAvail().x));
            if (ImGui::InputText(label, buf, UiInputs::Buffers::capacity(c.id),
                                  (broadcastInput?ImGuiInputTextFlags_None:ImGuiInputTextFlags_EnterReturnsTrue) | ImGuiInputTextFlags_Password) && n < max_events) {
                if(!broadcastInput){
                  strncpy(g_last_input_text, buf, sizeof(g_last_input_text) - 1);
                  g_last_input_text[sizeof(g_last_input_text) - 1] = '\0';
                }
                events_out[n] = {};
                events_out[n].type = EVT_TEXT_CHANGED;
                events_out[n].id = c.id;
                n++;
            }
            break;
        }
        case UI_MAP_CLICK_AREA: {
            /* Invisible button area — fires EVT_MAP_DOUBLE_CLICKED on double-click,
               EVT_MAP_SCROLLED on mouse wheel (for zoom). */
            ImVec2 sz(c.f[0], c.f[1]);
            ImGui::InvisibleButton("##mapclick", sz);
            /* MAP-1: record this reserved rect's top-left as the map draw origin
               so the absolute map draws (rect/circle/line/image) that follow in
               this window anchor to the SAME spot the click area uses, instead of
               GetWindowPos() (window title-bar top). The map panel now emits this
               click area BEFORE the draws (see WorldMap.hs). */
            g_map_origin = ImGui::GetItemRectMin();
            g_map_origin_valid = true;
            if (ImGui::IsItemHovered() && ImGui::IsMouseDoubleClicked(ImGuiMouseButton_Left) && n < max_events) {
                ImVec2 mp = ImGui::GetMousePos();
                ImVec2 ip = ImGui::GetItemRectMin();
                events_out[n] = {};
                events_out[n].type = EVT_MAP_DOUBLE_CLICKED;
                events_out[n].id = c.id;
                events_out[n].f[0] = mp.x - ip.x;  /* relative x within area */
                events_out[n].f[1] = mp.y - ip.y;  /* relative y within area */
                n++;
            }
            /* Scroll wheel on map → zoom event.
               Draw command count clamped in WorldMap.hs (max 2000 region tiles,
               skip tiles entirely at cellSize < 4). */
            if (ImGui::IsItemHovered()) {
                float wheel = ImGui::GetIO().MouseWheel;
                if (wheel != 0.0f && n < max_events) {
                    events_out[n] = {};
                    events_out[n].type = EVT_MAP_SCROLLED;
                    events_out[n].id = c.id;
                    events_out[n].f[0] = wheel;
                    n++;
                }
            }
            break;
        }
        case UI_COLOR_BUTTON: {
            // Opt-in wrap flag; existing color-button bytes/behavior stay unchanged.
            if(c.f[3]>.5f)UiKit::wrapButton(ImGui::CalcTextSize(c.text).x+2*ImGui::GetStyle().FramePadding.x);
            ImVec4 col=UiPick::Red(ImVec4(c.f[0],c.f[1],c.f[2],1)) ? UiPick::ChoicePlate(ImVec4(c.f[0],c.f[1],c.f[2],1)) : UiPick::Surface(UiPick::P().selected);
            ImVec4 colHover=col;
            ImVec4 colActive=col;
            bool pickedBar=false,quietOn=false;
            if(UiPick::lookOn){
                col=colActive=UiPick::ChoicePlate(ImVec4(c.f[0],c.f[1],c.f[2],1));
                // On the bottom bar a colour is news (unread), not an open window: the tint of a picked row, not raised.
                if(g_in_toolbar_row&&UiPick::L().rowPick&&UiLook::IsRaised(ImGui::ColorConvertFloat4ToU32(col))){
                    col=colActive=UiPick::Hex(UiPick::L().rowPick);
                    // A bar in a colour of its own swallows that tint: a stronger one, and a line inside the button.
                    if(UiPick::L().bar){col=colActive=ImLerp(col,UiPick::Hex(UiPick::P().selected),.5f);quietOn=true;}
                }
                pickedBar=ImGui::GetColorU32(col)==ImGui::GetColorU32(UiPick::Hex(UiPick::P().selected));
                colHover=ImGui::GetColorU32(col)==ImGui::GetColorU32(UiPick::Hex(UiPick::P().button))?UiPick::Hex(UiPick::P().hover):col;
            }else if(UiLook::PartsOnly()&&(UiLook::inStrip||(c.id>=19090&&c.id<=19094))){
                // 19090-19094 = the time of day (Environment, Preferences): coloured there means picked, whatever the colour.
                // A tab: green = the picked one, any other colour = one of the others, flat like a plain button there.
                quietOn=!UiLook::inStrip||UiPick::Green(ImVec4(c.f[0],c.f[1],c.f[2],1));
                col=quietOn?UiLook::QuietTint(ImGuiCol_Button):ImGui::GetStyleColorVec4(ImGuiCol_Button);
                colHover=quietOn?UiLook::QuietTint(ImGuiCol_ButtonHovered):ImGui::GetStyleColorVec4(ImGuiCol_ButtonHovered);
                colActive=quietOn?UiLook::QuietTint(ImGuiCol_ButtonActive):ImGui::GetStyleColorVec4(ImGuiCol_ButtonActive);
            }else if(UiPick::theme==2){
                col=ImVec4(c.f[0],c.f[1],c.f[2],1);
                if(UiPick::Green(col))col=ImGui::GetStyleColorVec4(ImGuiCol_Header);
                colHover=ImVec4(ImMin(1.f,col.x*1.2f),ImMin(1.f,col.y*1.2f),ImMin(1.f,col.z*1.2f),1);
                colActive=ImVec4(col.x*.8f,col.y*.8f,col.z*.8f,1);
            }
            ImGui::PushStyleColor(ImGuiCol_Button, col);
            ImGui::PushStyleColor(ImGuiCol_ButtonHovered, colHover);
            ImGui::PushStyleColor(ImGuiCol_ButtonActive, colActive);
            ImVec4 lblCol;
            bool lblOv = filled_button_label_override(col, lblCol);
            if (UiPick::lookOn && UiPick::LinkButton(ImVec4(c.f[0], c.f[1], c.f[2], 1))) { lblCol = UiPick::Hex(UiPick::L().info); lblOv = true; }
            if (lblOv) ImGui::PushStyleColor(ImGuiCol_Text, lblCol);
            const float dotW = menubar_switches ? UiLook::SwitchDot(UiPick::Green(ImVec4(c.f[0], c.f[1], c.f[2], 1))) : 0.0f;
            if (dotW > 0) ImGui::PushStyleVar(ImGuiStyleVar_ButtonTextAlign, ImVec2(1.0f, 0.5f));   // the words right of the dot
            const bool cbClicked = UiMouseOnly::button(c.id, c.text, g_in_toolbar_row ? ImVec2(0.0f, g_toolbar_btn_h)
                : ImVec2(dotW > 0 ? ImGui::CalcTextSize(c.text, nullptr, true).x + 2 * ImGui::GetStyle().FramePadding.x + dotW : 0.0f, 0.0f));
            if (dotW > 0) {
                ImGui::PopStyleVar();
                const ImVec2 lo = ImGui::GetItemRectMin(), hi = ImGui::GetItemRectMax();
                ImGui::GetWindowDrawList()->AddCircleFilled(ImVec2(lo.x + ImGui::GetStyle().FramePadding.x + UiLook::SwitchDotR, (lo.y + hi.y) * 0.5f),
                    UiLook::SwitchDotR, ImGui::GetColorU32(UiPick::Hex(UiPick::P().accent)));
            }
            if (lblOv) ImGui::PopStyleColor();
            if (pickedBar) UiLook::PickedBar(ImGui::GetWindowDrawList(), ImGui::GetItemRectMin(), ImGui::GetItemRectMax());
            if (quietOn) UiLook::QuietLine(ImGui::GetWindowDrawList(), ImGui::GetItemRectMin(), ImGui::GetItemRectMax());
            if (cbClicked && n < max_events) {
                events_out[n] = {};
                events_out[n].type = EVT_BUTTON_CLICKED;
                events_out[n].id = c.id;
                n++;
            }
            if (ImGui::IsItemHovered() && ImGui::IsMouseClicked(ImGuiMouseButton_Right) && n < max_events) {
                events_out[n] = {};
                events_out[n].type = EVT_BUTTON_RIGHT_CLICKED;
                events_out[n].id = c.id;
                auto mp = ImGui::GetMousePos();
                events_out[n].f[0] = mp.x;
                events_out[n].f[1] = mp.y;
                n++;
            }
            ImGui::PopStyleColor(3);
            break;
        }
        case UI_SELECTABLE_TEXT: {
            /* Read-only multiline text with native Ctrl+C selection */
            float w = c.f[0] > 0.0f ? c.f[0] : -FLT_MIN;
            float h = c.f[1] > 0.0f ? c.f[1] : ImGui::GetTextLineHeight() * 6;
            char label[32];
            snprintf(label, sizeof(label), "##seltext_%u", c.id);
            /* Per-slot mutable buffer (ImGui needs char* even for ReadOnly) */
            static char sel_bufs[8][128];
            int slot = c.id % 8;
            strncpy(sel_bufs[slot], c.text, 127);
            sel_bufs[slot][127] = '\0';
            ImGui::InputTextMultiline(label, sel_bufs[slot], 128,
                ImVec2(w, h),
                ImGuiInputTextFlags_ReadOnly);
            break;
        }
        case UI_DRAW_IMAGE: {
            /* Draw a texture on the ImGui window draw list.
               ImGui texture ID (uint64) packed in text[0..7].
               f[0]=x, f[1]=y, f[2]=w, f[3]=h (relative to window pos). */
            ImDrawList* dl = ImGui::GetWindowDrawList();
            /* MAP-1: map JPEG tiles anchor to the reserved map canvas origin. */
            ImVec2 wp = g_map_origin_valid ? g_map_origin : ImGui::GetWindowPos();
            uint64_t picture;
            memcpy(&picture, c.text, sizeof(picture));
            const uint64_t imgui_tex_id = Renderer_UiPictureSet(picture);
            if (!imgui_tex_id) break;   /* destroyed, or no free descriptor set: binding a null set crashes the driver */
            float x = wp.x + c.f[0], y = wp.y + c.f[1];
            dl->AddImage((ImTextureID)imgui_tex_id,
                         ImVec2(x, y), ImVec2(x + c.f[2], y + c.f[3]));
            break;
        }
        case UI_HSPLITTER: {
            /* Horizontal splitter — full-width grab bar, drag up/down.
               id = c.id, f[0] = current value (0-1), f[1] = thickness (px).
               Fires EVT_SPLITTER_DRAGGED with delta in f[0] (pixels). */
            float thickness = c.f[1] > 0 ? c.f[1] : 8.0f;
            float avail_w = ImGui::GetContentRegionAvail().x;
            /* Splitter colors come from the theme's neutral button tiers (2026-07-03). */
            char splitter_label[32];
            snprintf(splitter_label, sizeof(splitter_label), "##hsplit_%u", c.id);
            ImGui::Button(splitter_label, ImVec2(avail_w, thickness));
            if (ImGui::IsItemActive() && n < max_events) {
                float delta = ImGui::GetIO().MouseDelta.y;
                if (delta != 0.0f) {
                    events_out[n] = {};
                    events_out[n].type = EVT_SPLITTER_DRAGGED;
                    events_out[n].id = c.id;
                    events_out[n].f[0] = delta;
                    n++;
                }
            }
            if (ImGui::IsItemHovered() || ImGui::IsItemActive())
                ImGui::SetMouseCursor(ImGuiMouseCursor_ResizeNS);
            break;
        }
        case UI_VSPLITTER: {
            /* Vertical splitter — tall grab bar, drag left/right.
               id = c.id, f[0] = current value (0-1), f[1] = thickness (px).
               Fires EVT_SPLITTER_DRAGGED with delta in f[0] (pixels). */
            float thickness = c.f[1] > 0 ? c.f[1] : 8.0f;
            float avail_h = ImGui::GetContentRegionAvail().y;
            /* Splitter colors come from the theme's neutral button tiers (2026-07-03). */
            char splitter_label[32];
            snprintf(splitter_label, sizeof(splitter_label), "##vsplit_%u", c.id);
            ImGui::Button(splitter_label, ImVec2(thickness, avail_h));
            if (ImGui::IsItemActive() && n < max_events) {
                float delta = ImGui::GetIO().MouseDelta.x;
                if (delta != 0.0f) {
                    events_out[n] = {};
                    events_out[n].type = EVT_SPLITTER_DRAGGED;
                    events_out[n].id = c.id;
                    events_out[n].f[0] = delta;
                    n++;
                }
            }
            if (ImGui::IsItemHovered() || ImGui::IsItemActive())
                ImGui::SetMouseCursor(ImGuiMouseCursor_ResizeEW);
            break;
        }
        case UI_SET_CURSOR_POS:
            ImGui::SetCursorPos(ImVec2(c.f[0], c.f[1]));
            break;
        case UI_PUSH_FONT: {
            ImFont* font = c.f[1] > 0.5f
                ? OverlaySystem_GetFontSemibold()
                : OverlaySystem_GetFontBody();
            ImGui::PushFont(font, c.f[0] > 0.0f ? c.f[0] : 0.0f);
            pushed_font_count++;
            break;
        }
        case UI_POP_FONT:
            if (pushed_font_count > 0) {
                ImGui::PopFont();
                pushed_font_count--;
            }
            break;
        case UI_COLOR_BUTTON_SIZED: {
            if(UiPick::theme==2&&!UiPick::lookOn){
            /* RGB travels as an exactly-representable 24-bit integer in f[2],
             * leaving f[0]/f[1] for deliberate width and height. */
            uint32_t rgb = (uint32_t)(c.f[2] + 0.5f);
            ImVec4 col(
                ((rgb >> 16) & 0xff) / 255.0f,
                ((rgb >> 8) & 0xff) / 255.0f,
                (rgb & 0xff) / 255.0f,
                1.0f);
            ImVec4 colHover(
                col.x * 1.16f > 1.0f ? 1.0f : col.x * 1.16f,
                col.y * 1.16f > 1.0f ? 1.0f : col.y * 1.16f,
                col.z * 1.16f > 1.0f ? 1.0f : col.z * 1.16f,
                1.0f);
            ImVec4 colActive(col.x * 0.82f, col.y * 0.82f, col.z * 0.82f, 1.0f);
            if(UiPick::Green(col)){
                col=ImGui::GetStyleColorVec4(ImGuiCol_Header);
                colHover=ImGui::GetStyleColorVec4(ImGuiCol_HeaderHovered);colActive=col;
            }
            ImGui::PushStyleColor(ImGuiCol_Button, col);
            ImGui::PushStyleColor(ImGuiCol_ButtonHovered, colHover);
            ImGui::PushStyleColor(ImGuiCol_ButtonActive, colActive);
            /* Optional LABEL colour (owner 09-27, status-bar HUDs toggle: a normal/muted plate with only the
             * letters green/red). f[3] = packed 24-bit RGB + 1; 0 = the theme's text colour (every existing
             * ColorButtonSized sends 0, so it is unchanged). 2^24 is exact in a float. */
            const bool txtCol = c.f[3] > 0.5f;
            ImVec4 autoLbl;
            const bool autoOv = !txtCol && filled_button_label_override(col, autoLbl);
            if (autoOv) ImGui::PushStyleColor(ImGuiCol_Text, autoLbl);
            if (txtCol) {
                uint32_t trgb = (uint32_t)(c.f[3] - 1.0f + 0.5f);
                ImGui::PushStyleColor(ImGuiCol_Text, UiPick::TextColor(ImVec4(((trgb >> 16) & 0xff) / 255.0f,
                                                             ((trgb >> 8) & 0xff) / 255.0f,
                                                             (trgb & 0xff) / 255.0f, 1.0f)));
            }
            bool clicked = ImGui::Button(c.text, ImVec2(c.f[0], c.f[1]));
            ImGui::PopStyleColor((txtCol || autoOv) ? 4 : 3);
            if (clicked && n < max_events) {
                events_out[n] = {};
                events_out[n].type = EVT_BUTTON_CLICKED;
                events_out[n].id = c.id;
                n++;
            }
            break;
                    }

            /* RGB travels as an exactly-representable 24-bit integer in f[2],
             * leaving f[0]/f[1] for deliberate width and height. */
            uint32_t rgb = (uint32_t)(c.f[2] + 0.5f);
            ImVec4 col(
                ((rgb >> 16) & 0xff) / 255.0f,
                ((rgb >> 8) & 0xff) / 255.0f,
                (rgb & 0xff) / 255.0f,
                1.0f);
            ImVec4 colHover(
                col.x * 1.16f > 1.0f ? 1.0f : col.x * 1.16f,
                col.y * 1.16f > 1.0f ? 1.0f : col.y * 1.16f,
                col.z * 1.16f > 1.0f ? 1.0f : col.z * 1.16f,
                1.0f);
            ImVec4 colActive(col.x * 0.82f, col.y * 0.82f, col.z * 0.82f, 1.0f);
            const bool labelKnown=c.f[3]>.5f;
            uint32_t labelRGB=labelKnown?uint32_t(c.f[3]-1.f+.5f):0;
            ImVec4 suppliedLabel=UiPick::Hex(labelRGB);
            col=UiPick::ChoicePlate(col,labelKnown,suppliedLabel);
            colHover=UiLook::IsRaised(ImGui::ColorConvertFloat4ToU32(col))?col:ImLerp(col,UiPick::Ink(col).x>.5f?UiPick::Hex(0):UiPick::Hex(0xFFFFFF),.06f);colActive=col;
            ImGui::PushStyleColor(ImGuiCol_Button,col);
            ImGui::PushStyleColor(ImGuiCol_ButtonHovered,colHover);
            ImGui::PushStyleColor(ImGuiCol_ButtonActive,colActive);
            // Black/white ink follows the chosen plate; an ON cue also gets a
            // small accent underline, never a green label/fill.
            ImGui::PushStyleColor(ImGuiCol_Text,UiPick::Ink(col));
            bool clicked = ImGui::Button(c.text, ImVec2(c.f[0], c.f[1]));
            if(labelKnown && UiPick::Green(suppliedLabel) && !UiLook::IsRaised(ImGui::ColorConvertFloat4ToU32(col))){
                ImVec2 lo=ImGui::GetItemRectMin(),hi=ImGui::GetItemRectMax();
                ImGui::GetWindowDrawList()->AddRectFilled(ImVec2(lo.x+4,hi.y-3),ImVec2(hi.x-4,hi.y-1),ImGui::ColorConvertFloat4ToU32(UiPick::Hex(UiPick::P().hint)),1);
            }
            ImGui::PopStyleColor(4);
            if (clicked && n < max_events) {
                events_out[n] = {};
                events_out[n].type = EVT_BUTTON_CLICKED;
                events_out[n].id = c.id;
                n++;
            }
            break;
        }
        case UI_DRAW_RECT_FILLED_ROUNDED: {
            ImDrawList* dl = ImGui::GetWindowDrawList();
            ImVec2 wp = g_map_origin_valid ? g_map_origin : ImGui::GetWindowPos();
            float x = wp.x + c.f[0], y = wp.y + c.f[1];
            uint8_t cr = (uint8_t)c.text[0], cg = (uint8_t)c.text[1];
            uint8_t cb = (uint8_t)c.text[2], rounding = (uint8_t)c.text[3];
            if(UiLook::HasLogin() && strcmp(ImGui::GetCurrentWindow()->Name,"##login-menu")==0){
                if(cr>240)UiLook::LoginPicture(dl,ImVec2(x,y),ImVec2(x+c.f[2],y+c.f[3]));   // the plate behind the picture
                else if(cr<150)UiLook::loginCardH=c.f[3];                                     // the dark card: its size gives the scale
                break;
            }
            if((UiPick::theme!=2||UiPick::lookOn) && strstr(ImGui::GetCurrentWindow()->Name,"login")){
                ImVec4 skin=cr>240?UiPick::Surface(UiPick::P().input):cr>150?UiPick::LoginTrim():UiPick::Surface(UiPick::P().body);
                cr=ImU8(skin.x*255+.5f);cg=ImU8(skin.y*255+.5f);cb=ImU8(skin.z*255+.5f);
            }
            dl->AddRectFilled(ImVec2(x, y), ImVec2(x + c.f[2], y + c.f[3]),
                              IM_COL32(cr, cg, cb, 255), (float)rounding);
            break;
        }
        case UI_SPACER:
            ImGui::Dummy(ImVec2(0.0f, c.f[1]));
            break;
        case UI_DRAW_TEXT_AT: {
            /* PIN_RENDER: world labels sit behind ImGui panels. The viewer projects
               eyes + 0.25m; center the larger text on that anchor, with no plate. */
            if (c.text[0] == '\0') break;
            ImDrawList* dl = ImGui::GetBackgroundDrawList();
            if (!dl) break;
            ImFont* font = ImGui::GetFont();
            /* f[2] = font-size multiplier (2026-09-13 name-tag size preference,
               Avatars panel steps 1..5 -> 0.72/0.96/1.20/1.50/1.92). WIRE-COMPATIBLE:
               an older viewer sends 0 here, which falls through to the historical
               1.5f, so step 4 == exactly what this drew before. */
            const float mul = (c.f[2] >= 0.05f && c.f[2] <= 8.0f) ? c.f[2] : 1.5f;
            const float sz = ImGui::GetFontSize() * mul;
            const float hx = c.f[0], hy = c.f[1];
            const ImVec2 ext = font->CalcTextSizeA(sz, FLT_MAX, 0.0f, c.text);
            const ImVec2 pos(hx - ext.x * 0.5f, hy - ext.y * 0.5f);
            dl->AddText(font, sz, pos, IM_COL32(120, 255, 120, 255), c.text);
            break;
        }
        // ui_upload_widgets.h. None of the three touches g_map_origin: what is drawn after them stays where it was.
        case UI_DRAG_AREA:      n = UiUpload::dragArea(c, events_out, n, max_events); break;
        case UI_PICTURE:        UiUpload::picture(c); break;
        case UI_PICTURE_BUTTON: n = UiUpload::pictureButton(c, events_out, n, max_events); break;
        default:
            break;
        }
    }
    while (pushed_font_count > 0) {
        ImGui::PopFont();
        pushed_font_count--;
    }
    // TOAST PILE F4 cap (PIN_RENDER): from this frame's natural toast heights, how many toasts stack
    // NEXT frame. The greedy stack (what fits) gives up toasts to the pile until the whole pile
    // cascade fits under it - the newest member on the band bottom, each older one a title bar
    // higher (or bottom-aligned if it is taller) - else 1. Everything fits = no cap. It depends
    // on heights only, so an unchanged toast set keeps its cap; a frame with a brand-new
    // (unmeasured) toast keeps the old cap, and the squeeze above covers that one frame.
    if (toast_names.empty()) s_toast_cap = -1;
    else if (toast_y0 >= 0.0f && toast_h.size() == toast_names.size()) {
        bool measured = true;
        for (float h : toast_h) measured = measured && h > 0.0f;
        if (measured) {
            const float gap = ImGui::GetStyle().ItemSpacing.y;
            const int nt = (int)toast_h.size();
            std::vector<float> bot(nt, 0.0f);
            bot[0] = toast_y0 + toast_h[0];
            int greedy = 1;
            while (greedy < nt && bot[greedy - 1] + gap + toast_h[greedy] <= toast_max_y) {
                bot[greedy] = bot[greedy - 1] + gap + toast_h[greedy];
                ++greedy;
            }
            int cap = -1;
            if (greedy < nt) {
                cap = 1;
                for (int s = greedy; s >= 1; --s) {
                    float top = toast_max_y - toast_h[s];
                    for (int k = s + 1; k < nt; ++k) top = ImMin(toast_max_y - toast_h[k], top - toast_tbh);
                    if (top >= bot[s - 1] + gap) { cap = s; break; }
                }
            }
            s_toast_cap = cap;
        }
    }
    UiUnasked::frontAfterList();
    // TOAST PILE z order (PIN_RENDER): toasts never take focus on appearing, so ImGui alone would
    // leave a toast that comes back into the cap wherever it was, and a wave that arrives in ONE
    // frame in creation order, its last-submitted (oldest) toast in front. On a frame where a
    // toast (re)appears, re-front every toast
    // oldest-first, so the newest is in front and newer stacked toasts sit over the older pile,
    // whatever the arrival timing. Then re-front open popups (menus, modals), which stay above
    // toasts. Other frames are untouched, so a click-to-front order holds.
    if (toast_appeared) {
        for (auto it = toast_names.rbegin(); it != toast_names.rend(); ++it)
            if (ImGuiWindow* w = ImGui::FindWindowByName(*it))
                ImGui::BringWindowToDisplayFront(w);
        for (ImGuiPopupData& popup : ImGui::GetCurrentContext()->OpenPopupStack)
            if (popup.Window)
                ImGui::BringWindowToDisplayFront(popup.Window);
    }
    /* bug-im-tabs-v3: commit this frame's selected-tab set as the baseline for
     * next frame's edge-detect. Tabs that disappear (panel closed, session
     * removed) drop out naturally; tabs that remain stay marked. */
    s_tab_selected_last_frame = std::move(tab_selected_this_frame);
    // Native first-frame witness also covers original Goth, which has no texture upload.
    static int witnessedTheme=-1;
    static float witnessedScale=-1;
    if(witnessedTheme!=UiPick::theme || witnessedScale!=ImGui::GetStyle().FontScaleMain){
        witnessedTheme=UiPick::theme;witnessedScale=ImGui::GetStyle().FontScaleMain;
        std::printf("[UI-PS2-FRAME] theme=%d scale=%.3f\n",witnessedTheme,witnessedScale);
        std::fflush(stdout);
    }

    return n;
}

/* The viewer's own pictures (ui_upload_widgets.h). PIN_RENDER; they touch ImGui only, so no caller barrier. */
uint8_t renderer_ui_picture_set(uint32_t slot, uint32_t width, uint32_t height, const void* rgba) {
    return UiUpload::pictureSet(slot, width, height, rgba) ? 1 : 0;
}

void renderer_ui_picture_clear(uint32_t slot) {
    UiUpload::pictureClear(slot);
}

/* ---- Oracle: G-buffer readback ---- */

void renderer_capture_gbuffer(const char* output_dir) {
    Renderer_CaptureGBuffer(output_dir);
}

void renderer_capture_screenshot(const char* path) {
    Renderer_CaptureScreenshot(path);
}

/* [S2G-PET] per-owner S2G coverage witness watch set (report-only; renderer_c_api.h). */
void renderer_s2g_pet_watch(const uint64_t* hiLo, uint32_t n) {
    Renderer_S2gPetWatch(hiLo, n);
}

void renderer_read_world_position(int x, int y, float* out_xyz) {
    Renderer_ReadWorldPosition(x, y, out_xyz);
}

float renderer_read_depth_at(int x, int y) {
    return Renderer_ReadDepthAt(x, y);
}

float renderer_hiz_depth_at_ndc(float ndc_x, float ndc_y) {
    return Renderer_HiZDepthAtNDC(ndc_x, ndc_y);
}

void renderer_set_hover_hash(uint32_t hash, uint32_t enable) {
    Renderer_SetHoverHash(hash, enable);
}

void renderer_set_hover_hash_set(const uint32_t* hashes, uint32_t count) {
    Renderer_SetHoverHashSet(hashes, count);
}

void renderer_reset_hover_pixel_count(void) {
    Renderer_ResetHoverPixelCount();
}

uint32_t renderer_get_hover_pixel_count(void) {
    return Renderer_GetHoverPixelCount();
}

void renderer_get_visible_mesh_hashes(uint32_t* outHashes, float* outScreenAreas,
                                       uint32_t* outCount, uint32_t maxCount) {
    Renderer_GetVisibleMeshHashes(outHashes, outScreenAreas, outCount, maxCount);
}

uint64_t renderer_get_engine_frame_count(void) {
    return Renderer_GetEngineFrameCount();
}

/* BLINK-CATCHER: see renderer_c_api.h. Deliberately does NOT go through renderer_api.cpp /
 * callerMutationBarrier -- it touches no engine state, only a relaxed atomic in the blink
 * module, and it runs on every frame. */
void renderer_blink_frame(uint64_t haskell_frame) {
    blink::SetHaskellFrame(haskell_frame);
}

uint32_t renderer_sample_mesh_hash_at(int32_t x, int32_t y) {
    return Renderer_SampleMeshHashAt(static_cast<int>(x), static_cast<int>(y));
}

int32_t renderer_readback_gbuffer_position_hash(float* pos_out, uint32_t* hash_out,
                                                 int32_t* out_width, int32_t* out_height) {
    int w = 0, h = 0;
    int rc = Renderer_ReadbackGBufferPositionHash(pos_out, hash_out, &w, &h);
    if (out_width)  *out_width = static_cast<int32_t>(w);
    if (out_height) *out_height = static_cast<int32_t>(h);
    return static_cast<int32_t>(rc);
}

uint32_t renderer_sizeof_ui_command(void) { return sizeof(UICommand_C); }
uint32_t renderer_sizeof_ui_event(void)   { return sizeof(UIEvent_C); }

/* ---- Particle system ---- */

ParticleSourceHandle_C renderer_create_particle_source(const ParticleSourceParams_C* params) {
    ParticleSourceParams cpp;
    memcpy(cpp.position, params->position, sizeof(float) * 3);
    memcpy(cpp.velocity, params->velocity, sizeof(float) * 3);
    memcpy(cpp.acceleration, params->acceleration, sizeof(float) * 3);
    memcpy(cpp.startColor, params->startColor, sizeof(float) * 4);
    memcpy(cpp.endColor, params->endColor, sizeof(float) * 4);
    cpp.startSize = params->startSize;
    cpp.endSize = params->endSize;
    cpp.lifetime = params->lifetime;
    cpp.burstRate = params->burstRate;
    cpp.burstRadius = params->burstRadius;
    cpp.burstSpeedMin = params->burstSpeedMin;
    cpp.burstSpeedMax = params->burstSpeedMax;
    cpp.windWeight = params->windWeight;
    cpp.texture = params->texture;
    cpp.maxParticles = params->maxParticles;
    cpp.flags = params->flags;
    return Renderer_CreateParticleSource(cpp);
}

void renderer_update_particle_source(ParticleSourceHandle_C handle, const ParticleSourceParams_C* params) {
    ParticleSourceParams cpp;
    memcpy(cpp.position, params->position, sizeof(float) * 3);
    memcpy(cpp.velocity, params->velocity, sizeof(float) * 3);
    memcpy(cpp.acceleration, params->acceleration, sizeof(float) * 3);
    memcpy(cpp.startColor, params->startColor, sizeof(float) * 4);
    memcpy(cpp.endColor, params->endColor, sizeof(float) * 4);
    cpp.startSize = params->startSize;
    cpp.endSize = params->endSize;
    cpp.lifetime = params->lifetime;
    cpp.burstRate = params->burstRate;
    cpp.burstRadius = params->burstRadius;
    cpp.burstSpeedMin = params->burstSpeedMin;
    cpp.burstSpeedMax = params->burstSpeedMax;
    cpp.windWeight = params->windWeight;
    cpp.texture = params->texture;
    cpp.maxParticles = params->maxParticles;
    cpp.flags = params->flags;
    Renderer_UpdateParticleSource(handle, cpp);
}

void renderer_destroy_particle_source(ParticleSourceHandle_C handle) {
    Renderer_DestroyParticleSource(handle);
}

uint32_t renderer_get_active_particle_count(void) {
    return Renderer_GetActiveParticleCount();
}

uint32_t renderer_get_particle_source_count(void) {
    return Renderer_GetParticleSourceCount();
}

bool renderer_set_cloud_particle_texture(uint64_t textureHandle) {
    return Renderer_SetCloudParticleTexture(static_cast<TextureHandle>(textureHandle));
}

void renderer_sync_cloud_particle_sources(const uint8_t* uuids, const float* positions, uint32_t count) {
    Renderer_SyncCloudParticleSources(uuids, positions, count);
}

void renderer_stamp_visible_textures(const uint8_t* uuids, uint32_t count, int protect) {
    Renderer_StampVisibleTextures(uuids, count, protect != 0);
}

// [BLURFIX] (lane B 2026-10-01): see TextureManager::drainDiscardEvents / updateDistances.
uint32_t renderer_drain_texture_discard_events(uint8_t* uuidsOut, uint8_t* levelsOut, uint32_t cap) {
    return Renderer_DrainTextureDiscardEvents(uuidsOut, levelsOut, cap);
}
void renderer_update_texture_distances(const uint8_t* uuids, const float* distSq, uint32_t count) {
    Renderer_UpdateTextureDistances(uuids, distSq, count);
}

/* ---- Struct size verification ---- */

uint32_t renderer_sizeof_draw_command(void)    { return sizeof(DrawCommand); }
uint32_t renderer_sizeof_skinned_draw_command(void) { return sizeof(SkinnedDrawCommand); }
uint32_t renderer_sizeof_camera_params(void)   { return sizeof(CameraParams); }
uint32_t renderer_sizeof_material_params(void) { return sizeof(MaterialParams); }
uint32_t renderer_sizeof_renderer_config(void) { return sizeof(RendererConfig); }
uint32_t renderer_sizeof_pbr_vertex(void)      { return sizeof(PBRVertex); }
uint32_t renderer_sizeof_sky_params(void)      { return sizeof(SkyParams); }
uint32_t renderer_sizeof_water_params(void)    { return sizeof(WaterParams); }
uint32_t renderer_sizeof_light_data(void)      { return sizeof(LightData); }

// ======================================================================
// New subsystem C API wrappers
// ======================================================================

// Floating object text (hovertext) show/hide, F8 / status-bar button.
void renderer_set_hovertext_visible(uint8_t visible) {
    s_hvUserVisible.store(visible ? 1 : 0, std::memory_order_relaxed);
}

// SSAO
void renderer_set_ssao_enabled(uint8_t enabled) {
    Renderer_SetSSAOEnabled(enabled != 0);
}

// OPENGIRL_GPU_SKIN_SPLIT: fill-path gate (Haskell calls this once at init).
void renderer_set_gpu_skin_split(uint8_t enabled) {
    Renderer_SetGpuSkinSplit(enabled != 0);
}

// P0 (parallel-safety brick): real DLL export — replaces the cbits no-op stub
// (cbits/imgui_stubs.c renderer_set_parallel_mode). The FFI now resolves to this
// exported symbol (RENDERER_API via renderer_c_api.h). Routes to Renderer_SetParallelMode
// which sets g_rendererParallelMode. This brick leaves the flag false; do not flip globally.
void renderer_set_parallel_mode(uint8_t mode) {
    Renderer_SetParallelMode(mode != 0);
}

void renderer_set_ssao_quality(uint32_t quality) {
    Renderer_SetSSAOQuality(quality);
}

// Portal effect
uint32_t renderer_create_portal(float x, float y, float z, float dx, float dy, float dz) {
    return Renderer_CreatePortal(x, y, z, dx, dy, dz);
}

void renderer_update_portal(uint32_t portal_id, float delta_time) {
    Renderer_UpdatePortal(portal_id, delta_time);
}

void renderer_destroy_portal(uint32_t portal_id) {
    Renderer_DestroyPortal(portal_id);
}

uint32_t renderer_get_portal_state(uint32_t portal_id) {
    return Renderer_GetPortalState(portal_id);
}

// Ray Tracing
uint8_t renderer_rt_supported(void) {
    return Renderer_RTSupported() ? 1 : 0;
}

void renderer_set_rt_shadows_enabled(uint8_t enabled) {
    Renderer_SetRTShadowsEnabled(enabled != 0);
}

void renderer_set_rt_reflections_enabled(uint8_t enabled) {
    Renderer_SetRTReflectionsEnabled(enabled != 0);
}

void renderer_set_rt_shadow_quality(RTQuality_C quality) {
    Renderer_SetRTShadowQuality(quality);
}

void renderer_set_rt_reflection_quality(RTQuality_C quality) {
    Renderer_SetRTReflectionQuality(quality);
}

// Upscale
void renderer_set_upscale_enabled(uint8_t enabled) {
    Renderer_SetUpscaleEnabled(enabled != 0);
}

void renderer_set_upscale_sharpness(float sharpness) {
    Renderer_SetUpscaleSharpness(sharpness);
}

// ======================================================================
// Engine Scene Graph
// ======================================================================

uint8_t renderer_scene_add(uint32_t objectId, const DrawCommand_C* cmd) {
    return Renderer_SceneAdd(objectId, reinterpret_cast<const DrawCommand*>(cmd)) ? 1 : 0;
}

uint8_t renderer_scene_add_multi(uint32_t objectId, const DrawCommand_C* cmds, uint32_t count) {
    return Renderer_SceneAddMulti(objectId, reinterpret_cast<const DrawCommand*>(cmds), count) ? 1 : 0;
}

void renderer_scene_update_transform(uint32_t objectId, const float modelMatrix[16]) {
    Renderer_SceneUpdateTransform(objectId, modelMatrix);
}

void renderer_scene_update_transforms_batch(const uint32_t* objectIds,
                                            const float* matrices, uint32_t count) {
    Renderer_SceneUpdateTransformsBatch(objectIds, matrices, count);
}

void renderer_scene_update_material(uint32_t objectId, uint32_t faceIndex, MaterialHandle_C material) {
    Renderer_SceneUpdateMaterial(objectId, faceIndex, material);
}

void renderer_scene_remove(uint32_t objectId) {
    Renderer_SceneRemove(objectId);
}

void renderer_scene_clear(void) {
    Renderer_SceneClear();
}

uint8_t renderer_scene_add_skinned(uint32_t avatarId, uint32_t meshId, const void* cmd) {
    return Renderer_SceneAddSkinned(avatarId, meshId,
        reinterpret_cast<const SkinnedDrawCommand*>(cmd)) ? 1 : 0;
}

void renderer_scene_update_skinned_transform(uint32_t avatarId, const float modelMatrix[16]) {
    Renderer_SceneUpdateSkinnedTransform(avatarId, modelMatrix);
}

void renderer_scene_update_skinned_mesh_transform(uint32_t avatarId, uint32_t meshId, const float modelMatrix[16]) {
    Renderer_SceneUpdateSkinnedMeshTransform(avatarId, meshId, modelMatrix);
}

// drawLoop lever #2 (skinned-transform batch FFI, 2026-07-11). Apply every item's
// avatar root + up-to-3 mesh transforms through the SAME single-call primitives
// (Renderer_SceneUpdateSkinnedTransform / ..._mesh_transform) so committed scene
// state is provably identical to N single FFI calls — pure crossing elision.
// wantChecksum!=0 also returns an FNV-1a-64 over every field READ from the buffer
// (canonical order) so the caller can assert transport integrity (the [SKINPOKE-BATCH]
// oracle); 0 when wantChecksum==0 (zero cost on the default path).
/* Default-off named-avatar eyes-test, defined in draw_builder.cpp (same DLL). */
extern "C" void engine_avatar_hilite_refresh_bias(void);

uint64_t renderer_scene_update_skinned_transforms_batch(
        const SkinnedXformItem_C* items, uint32_t count, uint8_t wantChecksum) {
    // Compile-time lock on the POD layout the Haskell marshaller mirrors (byte
    // offsets are hard-coded in submitSkinnedXformBatch). Drift here == the
    // stride/layout transport bug the oracle guards against.
    static_assert(sizeof(SkinnedXformItem_C) == 276, "SkinnedXformItem_C stride");
    static_assert(offsetof(SkinnedXformItem_C, meshIds) == 8,  "meshIds offset");
    static_assert(offsetof(SkinnedXformItem_C, rootMM)  == 20, "rootMM offset");
    static_assert(offsetof(SkinnedXformItem_C, meshMM)  == 84, "meshMM offset");
    if (!items) return 0ull;
    engine_avatar_hilite_refresh_bias();
    uint64_t h = 0xcbf29ce484222325ULL;
    const uint64_t P = 0x100000001b3ULL;
    auto mix = [&h, P](uint32_t w) { h = (h ^ static_cast<uint64_t>(w)) * P; };
    for (uint32_t i = 0; i < count; ++i) {
        const SkinnedXformItem_C& it = items[i];
        Renderer_SceneUpdateSkinnedTransform(it.avatarLID, it.rootMM);
        uint32_t mc = it.meshCount > 3u ? 3u : it.meshCount;
        for (uint32_t m = 0; m < mc; ++m)
            Renderer_SceneUpdateSkinnedMeshTransform(it.avatarLID, it.meshIds[m], it.meshMM[m]);
        if (wantChecksum) {
            mix(it.avatarLID);
            mix(it.meshCount);
            for (uint32_t m = 0; m < mc; ++m) mix(it.meshIds[m]);
            for (int k = 0; k < 16; ++k) { uint32_t w; memcpy(&w, &it.rootMM[k], 4); mix(w); }
            for (uint32_t m = 0; m < mc; ++m)
                for (int k = 0; k < 16; ++k) { uint32_t w; memcpy(&w, &it.meshMM[m][k], 4); mix(w); }
        }
    }
    return wantChecksum ? h : 0ull;
}

void renderer_scene_update_joints(uint32_t avatarId, const float* jointMatrices, uint32_t jointCount) {
    Renderer_SceneUpdateJoints(avatarId, jointMatrices, jointCount);
}

void renderer_scene_remove_skinned(uint32_t avatarId) {
    Renderer_SceneRemoveSkinned(avatarId);
}

void renderer_scene_remove_skinned_mesh_range(uint32_t avatarId, uint32_t meshIdBase, uint32_t count) {
    Renderer_SceneRemoveSkinnedMeshRange(avatarId, meshIdBase, count);
}

void renderer_scene_set_enabled(uint8_t enabled) {
    Renderer_SceneSetEnabled(enabled != 0);
}

uint8_t renderer_scene_is_enabled(void) {
    return Renderer_SceneIsEnabled() ? 1 : 0;
}

uint32_t renderer_scene_get_object_count(void) {
    return Renderer_SceneGetObjectCount();
}

uint32_t renderer_scene_get_skinned_count(void) {
    return Renderer_SceneGetSkinnedCount();
}

uint8_t renderer_scene_skinned_dirty(void) {
    return Renderer_SceneSkinnedDirty();
}

uint32_t renderer_scene_committed_skinned_count(void) {
    return Renderer_SceneCommittedSkinnedCount();
}

uint32_t renderer_scene_snapshot_committed_skinned_body_avatar_ids(uint32_t* out, uint32_t cap) {
    return Renderer_SceneSnapshotCommittedSkinnedBodyAvatarIds(out, cap);
}

uint32_t renderer_scene_snapshot_committed_skinned_avatar_ids(uint32_t* out,
                                                              uint32_t cap) {
    return Renderer_SceneSnapshotCommittedSkinnedAvatarIds(out, cap);
}

// Dirty-set Stage 4 (eviction delta) freed-buffer oracle: count committed-draw handles
// that no longer name a live buffer. Thin wrapper over Renderer_CommittedHandlesValidate.
uint32_t engine_committed_handles_validate(uint32_t* first_bad_idx_out, uint32_t* bad_lane_out) {
    return Renderer_CommittedHandlesValidate(first_bad_idx_out, bad_lane_out);
}

uint8_t renderer_scene_add_skinned_with_palette(uint32_t avatarId,
    uint32_t meshId, const void* cmd, uint32_t paletteId) {
    return Renderer_SceneAddSkinnedWithPalette(avatarId, meshId,
        reinterpret_cast<const SkinnedDrawCommand*>(cmd), paletteId) ? 1 : 0;
}

// ======================================================================
// Palette Manager
// ======================================================================

uint32_t renderer_palette_register(const float* joints, uint32_t jointCount) {
    return Renderer_PaletteRegister(joints, jointCount);
}

void renderer_palette_update(uint32_t paletteId, const float* joints, uint32_t jointCount) {
    Renderer_PaletteUpdate(paletteId, joints, jointCount);
}

void renderer_palette_update_range(uint32_t paletteId, const float* joints,
                                   uint32_t firstJoint, uint32_t count) {
    Renderer_PaletteUpdateRange(paletteId, joints, firstJoint, count);
}

void renderer_palette_update_gather(uint32_t paletteId, const float* worldMatsRowMajor,
                                    uint32_t firstJoint, uint32_t count) {
    Renderer_PaletteUpdateGather(paletteId, worldMatsRowMajor, firstJoint, count);
}

void renderer_palette_gather_clear(uint32_t paletteId) {
    Renderer_PaletteGatherClear(paletteId);
}

// S0 (palette-engine port): forward the boot-time skeleton store/echo (defined in
// anim_solve.cpp) across the extern-C boundary to the Haskell FFI. Byte-inert.
void renderer_skeleton_register(const int32_t* parent, const float* restPos,
    const float* cvBaseScales, uint32_t cvBaseStart, uint32_t numBones, uint32_t numCv) {
    Renderer_SkeletonRegister(parent, restPos, cvBaseScales, cvBaseStart, numBones, numCv);
}

void renderer_skeleton_echo(int32_t* parentOut, float* restPosOut,
    float* cvScalesOut, uint32_t* metaOut) {
    Renderer_SkeletonEcho(parentOut, restPosOut, cvScalesOut, metaOut);
}

// S1c (palette-engine port): forward the once-per-anim asset registry (defined in
// anim_solve.cpp) across the extern-C boundary to the Haskell FFI. Byte-inert.
uint32_t renderer_anim_register(uint64_t uuidHi, uint64_t uuidLo,
    const uint8_t* blob, uint32_t byteLen) {
    return Renderer_AnimRegister(uuidHi, uuidLo, blob, byteLen);
}

void renderer_anim_query(uint64_t uuidHi, uint64_t uuidLo, uint32_t* outMeta) {
    Renderer_AnimQuery(uuidHi, uuidLo, outMeta);
}

uint32_t renderer_anim_echo(uint64_t uuidHi, uint64_t uuidLo,
    uint8_t* outBlob, uint32_t cap) {
    return Renderer_AnimEcho(uuidHi, uuidLo, outBlob, cap);
}

void renderer_anim_registry_stats(uint32_t* out) {
    Renderer_AnimRegistryStats(out);
}

// S1b (palette-engine port): forward the per-avatar appearance slot (distortions +
// joint-position overrides, defined in anim_solve.cpp) across the extern-C boundary
// to the Haskell FFI. Byte-inert (nothing consumes the slot yet).
void renderer_avatar_slot_feed(uint64_t uuidHi, uint64_t uuidLo,
    const float* distortions, uint32_t distFloatCount,
    const int32_t* ovIdx, const float* ovPos, uint32_t ovCount) {
    Renderer_AvatarSlotFeed(uuidHi, uuidLo, distortions, distFloatCount, ovIdx, ovPos, ovCount);
}

void renderer_avatar_slot_query(uint64_t uuidHi, uint64_t uuidLo, uint32_t* outMeta) {
    Renderer_AvatarSlotQuery(uuidHi, uuidLo, outMeta);
}

uint32_t renderer_avatar_slot_echo(uint64_t uuidHi, uint64_t uuidLo,
    float* distOut, uint32_t distCap, int32_t* ovIdxOut, float* ovPosOut, uint32_t ovCap) {
    return Renderer_AvatarSlotEcho(uuidHi, uuidLo, distOut, distCap, ovIdxOut, ovPosOut, ovCap);
}

void renderer_avatar_slot_free(uint64_t uuidHi, uint64_t uuidLo) {
    Renderer_AvatarSlotFree(uuidHi, uuidLo);
}

void renderer_avatar_slot_stats(uint32_t* out) {
    Renderer_AvatarSlotStats(out);
}

// S1d (palette-engine port): forward the SHADOW pose eval (defined in
// anim_solve.cpp) across the extern-C boundary to the Haskell harness.
uint32_t renderer_anim_eval_shadow(uint64_t avatarHi, uint64_t avatarLo,
    const struct AnimPlaybackFeed* feed, uint32_t feedCount,
    float* poseOut, uint32_t* outMeta) {
    return Renderer_AnimEvalShadow(avatarHi, avatarLo, feed, feedCount, poseOut, outMeta);
}

// S1e (palette-engine port, the arc PRIZE): forward the FUSED eval+solve entry +
// its solve-oracle sibling (defined in anim_solve.cpp) across the extern-C boundary.
uint32_t renderer_anim_unit_run(uint64_t avatarHi, uint64_t avatarLo,
    const struct AnimPlaybackFeed* feed, uint32_t feedCount,
    uint32_t paletteId, float* mirrorOut, uint32_t* outMeta) {
    return Renderer_AnimUnitRun(avatarHi, avatarLo, feed, feedCount, paletteId, mirrorOut, outMeta);
}

uint32_t renderer_anim_unit_solve_oracle(
    const struct AnimPlaybackFeed* feed, uint32_t feedCount,
    const float* distortions, uint32_t distFloatCount,
    const int32_t* ovIdx, const float* ovPos, uint32_t ovCount,
    float* outWorldMats, uint32_t* outMeta) {
    return Renderer_AnimUnitSolveOracle(feed, feedCount, distortions, distFloatCount,
                                        ovIdx, ovPos, ovCount, outWorldMats, outMeta);
}

// PALSOLVE-MT (the first threading increment): forward the batched eval+solve island +
// its Amdahl stats getter (defined in anim_solve.cpp) across the extern-C boundary.
uint32_t renderer_anim_unit_run_batch(
    const struct AnimUnitFeed* items, uint32_t count, uint32_t* outMetaFlat) {
    return Renderer_AnimUnitRunBatch(items, count, outMetaFlat);
}

void renderer_pal_solve_mt_stats(uint32_t* outMeta) {
    Renderer_PalSolveMtStats(outMeta);
}

// PALSOLVE-MT integration bridge (merge-gate, 2026-07-11): the Haskell T5 side imports
// this name/signature (3 ms-doubles, take-and-reset) while the engine T1 shipped the
// us-uint32 stats getter above — the one contract point the parallel split diverged on.
// Conversion lives here so both sides survive as-is.
void renderer_palsolve_amdahl_take(double* outMath, double* outCopy, double* outGather) {
    uint32_t m[4] = {0, 0, 0, 0};
    Renderer_PalSolveMtStats(m);
    if (outMath)   *outMath   = (double)m[0] / 1000.0;
    if (outCopy)   *outCopy   = (double)m[1] / 1000.0;
    if (outGather) *outGather = (double)m[2] / 1000.0;
}

// Thread-throughput ledger (directive ③): forward the register / pull entry points
// (defined in thread_ledger.cpp) across the extern-C boundary to the Haskell FFI.
void renderer_thread_register(const char* name) {
    ThreadLedger_RegisterThisThread(name);
}

void renderer_thread_ledger_sample(uint32_t* outMeta) {
    ThreadLedger_SampleSummary(outMeta);
}

// [BMAP] full-window row pull. Pure forwarding; the -1 "nothing new" fast path lives
// in the ledger so the per-frame poll costs one relaxed atomic load and a compare.
int renderer_thread_ledger_rows(uint32_t haveSeq, char* outNames, uint32_t* outVals,
                                int maxRows, uint32_t* outMeta) {
    return ThreadLedger_ExportRows(haveSeq, outNames, outVals, maxRows, outMeta);
}

void renderer_palette_clear(void) {
    Renderer_PaletteClear();
    /* W2: this exported wrapper is the live Haskell TP choke point. Keep the
     * draw-builder reset here rather than making sl-engine-lib depend on a
     * symbol implemented only by the DLL's draw_builder.cpp TU. */
    engine_draw_builder_tp_reset();
}

uint32_t renderer_palette_count(void) {
    return Renderer_PaletteCount();
}

// ======================================================================
// Descriptor Pool Telemetry (session-16 T1+FFI)
// ======================================================================

uint32_t renderer_get_descriptor_set_count(void) {
    return Renderer_GetDescriptorSetCount();
}

uint32_t renderer_get_descriptor_set_max(void) {
    return Renderer_GetDescriptorSetMax();
}

uint8_t renderer_is_descriptor_pool_near_full(void) {
    return Renderer_IsDescriptorPoolNearFull() ? 1 : 0;
}

uint8_t renderer_is_descriptor_pool_full(void) {
    return Renderer_IsDescriptorPoolFull() ? 1 : 0;
}

// Session-36 Item 5: ImagePool state log for TP-disconnect leak verification.
void renderer_log_imagepool_state(const char* label) {
    Renderer_LogImagePoolState(label);
}

// ======================================================================
// Frame Stats (session-28 Tier 0 instrumentation)
// Flat-POD wrapper over Renderer_GetFrameStats() so Haskell can read
// per-pass GPU timings + draw-call counts + Hi-Z stats per frame.
// ======================================================================

// Session-37 Phase A: 172 bytes of declared fields; uint64_t frameNumber forces
// 8-byte struct alignment, which rounds the total to 176 (4 bytes of tail padding).
// Haskell's Storable sizeOf MUST mirror the C++ sizeof, including tail padding,
// so the alloca buffer is large enough — peek/poke only touch declared offsets.
static_assert(sizeof(FrameStats_C) == 200, "FrameStats_C size mismatch (expected 200 = 172 prior bytes + 16 VRAM-budget bytes (s40 Phase 3) + 12 vk-call timestamp bytes (s40 Phase 3); 8-aligned, no padding needed)");

void renderer_get_frame_stats(FrameStats_C* out) {
    if (!out) return;
    // Renderer_GetFrameStats() returns a zero-initialized FrameStats
    // when the engine is not yet initialized — no separate guard needed.
    FrameStats fs = Renderer_GetFrameStats();
    out->frameNumber           = fs.frameNumber;
    out->shadowMs              = fs.gpuTiming.shadowMs;
    out->gbufferMs             = fs.gpuTiming.gbufferMs;
    out->lightingMs            = fs.gpuTiming.lightingMs;
    out->forwardMs             = fs.gpuTiming.forwardMs;
    out->bloomMs               = fs.gpuTiming.bloomMs;
    out->compositeMs           = fs.gpuTiming.compositeMs;
    out->totalGpuMs            = fs.gpuTiming.totalGpuMs;
    out->gpuValid              = fs.gpuTiming.valid ? 1 : 0;
    out->usingIndirectDraw     = fs.usingIndirectDraw ? 1 : 0;
    out->_pad0[0]              = 0;
    out->_pad0[1]              = 0;
    out->drawCallsOpaque       = fs.drawCallsOpaque;
    out->drawCallsTransparent  = fs.drawCallsTransparent;
    out->drawCallsSkinned      = fs.drawCallsSkinned;
    out->drawCallsTerrain      = fs.drawCallsTerrain;
    out->drawCallsWater        = fs.drawCallsWater;
    out->batchCountOpaque      = fs.batchCountOpaque;
    out->batchCountShadow      = fs.batchCountShadow;
    out->indirectGroupsOpaque  = fs.indirectGroupsOpaque;
    out->indirectGroupsShadow  = fs.indirectGroupsShadow;
    out->hizCulled             = fs.hizCulled;
    out->hizCulledTerrain      = fs.hizCulledTerrain;
    out->hizCulledTransparent  = fs.hizCulledTransparent;
    // Step 0c (session-34): gbuffer + shadow sub-pass timings.
    out->gbufStaticMs          = fs.gpuTiming.gbufStaticMs;
    out->gbufSkinnedMs         = fs.gpuTiming.gbufSkinnedMs;
    out->gbufTerrainMs         = fs.gpuTiming.gbufTerrainMs;
    out->shadowStaticMs        = fs.gpuTiming.shadowStaticMs;
    out->shadowSkinnedMs       = fs.gpuTiming.shadowSkinnedMs;
    out->shadowTerrainMs       = fs.gpuTiming.shadowTerrainMs;
    // Session-36 Item 4: cull-pipeline I/O counters.
    out->cullTested            = fs.hizTested;
    out->cullOccluded          = fs.hizOccludedRaw;
    // Session-37 Phase A axis-1: HiZ skip-reason breakdown (already populated by
    // engine in vk_engine.cpp:2922-2930 + 3256-3264 from gpu_culling debug stats).
    out->hizSkipNoData         = fs.hizSkipNoData;
    out->hizSkipTinyRadius     = fs.hizSkipTinyRadius;
    out->hizSkipBehindCamera   = fs.hizSkipBehindCamera;
    out->hizSkipOffscreen      = fs.hizSkipOffscreen;
    out->hizSkipTooClose       = fs.hizSkipTooClose;
    out->hizSkipSkyTile        = fs.hizSkipSkyTile;
    out->hizSkipNearTile       = fs.hizSkipNearTile;
    out->hizSkipNearDist       = fs.hizSkipNearDist;
    out->hizFailThreshold      = fs.hizFailThreshold;
    // Session-37 Phase A axis-2: texture-upload-pipeline frustum-awareness counters.
    // These are atomic per-frame counters in TextureManager; the consumer API
    // exchanges each with 0 so each FrameStats_C read returns the delta since
    // last call. (getTextureManager() is file-static in renderer_api.cpp, so the
    // Renderer_* shim is the public surface.)
    Renderer_ConsumeTextureFrustumCounters(
        &out->texUploadsInFrustum,
        &out->texUploadsOutOfFrustum,
        &out->texUploadsCompletedInFrustum,
        &out->texUploadsCompletedOutOfFrustum);
    // Session-40 Phase 3 RCA: VRAM budget snapshot (queries Vulkan via
    // VK_EXT_memory_budget, fallback to vkGetPhysicalDeviceMemoryProperties).
    Renderer_QueryVRAMStats(&out->vramUsageDeviceMB,
                            &out->vramBudgetDeviceMB,
                            &out->vramUsageHostMB,
                            &out->vramHeapCount);
    // Session-40 Phase 3 RCA: vk-call CPU-wall timestamps (forwarded from
    // pre-existing CpuTiming captures in vk_engine.cpp:2903-2905 / 3223-3225).
    // (ii')-probe gate: env var S40_DISABLE_VK_TIMING=1 zeros these fields
    // so CSV format stays stable while attributing residual cost.
    {
        const char* timingGate = og_getenv("S40_DISABLE_VK_TIMING");
        if (timingGate && timingGate[0] == '1') {
            out->vkSubmitMs  = 0.0f;
            out->vkPresentMs = 0.0f;
            out->vkAcquireMs = 0.0f;
        } else {
            out->vkSubmitMs  = fs.cpuTiming.queueSubmitMs;
            out->vkPresentMs = fs.cpuTiming.queuePresentMs;
            out->vkAcquireMs = fs.cpuTiming.acquireMs;
        }
    }
}

uint32_t renderer_sizeof_frame_stats(void) { return sizeof(FrameStats_C); }

// Rung 0c (2026-07-11 bottleneck report): endFrame CPU-split getter. Exposes the
// already-captured CpuTiming ssbo/cmd/submit spans (filled each frame in
// VulkanEngine::endFrame and mirrored to the overlay FrameStats) so the perf-trace
// can bracket the ~11.7 ms endFrame body. Declared extern "C" via renderer_c_api.h
// (unmangled export — the Haskell import needs the plain C symbol, not a C++ mangle).
void renderer_get_endframe_split(double* ssboMs, double* cmdMs, double* submitMs) {
    FrameStats fs = Renderer_GetFrameStats();
    if (ssboMs)   *ssboMs   = static_cast<double>(fs.cpuTiming.ssboUpdateMs);
    if (cmdMs)    *cmdMs    = static_cast<double>(fs.cpuTiming.cmdRecordMs);
    if (submitMs) *submitMs = static_cast<double>(fs.cpuTiming.queueSubmitMs);
}

// [IN1] cmdRecordMs SUB-SPANS — rung B3, render-thread campaign 2026-08-12.
// See renderer_c_api.h for the per-field semantics and the tiling identity.
//
// Every one of these is already computed EVERY FRAME (vk_engine.cpp:8445-8452 and
// :9133-9139) and then discarded at this boundary: renderer_c_api exported only
// submit/present/acquire, leaving ~3 ms of cmdRecordMs unattributed on the
// second-largest engine-frame phase. Nothing new is measured here. It stops being
// thrown away.
//
// ⚠ READS THE SAME Renderer_GetFrameStats() SNAPSHOT AS renderer_get_endframe_split
// ABOVE, deliberately: the sub-spans and their parent cmdRecordMs must be SAME-FRAME
// or a per-frame join silently misaligns. That is exactly the defect that gave the
// legacy fenceWaitMs column its one-frame lag (r=0.837 at lag -1 vs 0.042 at lag 0),
// and the pre-registration's lag-0 / lag-(-1) residual report is the guard against
// reintroducing it here.
//
// New symbol, not a widened signature -- a DLL/exe mismatch must fail LOUDLY at load,
// not silently at measurement time inside a judged column.
void renderer_get_cmdrecord_spans(double* rgBuildMs, double* texCopyMs,
                                  double* parOverheadMs, double* imguiMs,
                                  double* mtParallelMs, double* mtSerialMs,
                                  double* tailMs, uint32_t* mtEnabled) {
    FrameStats fs = Renderer_GetFrameStats();
    if (rgBuildMs)     *rgBuildMs     = static_cast<double>(fs.cpuTiming.renderGraphBuildMs);
    if (texCopyMs)     *texCopyMs     = static_cast<double>(fs.cpuTiming.textureCopyMs);
    if (parOverheadMs) *parOverheadMs = static_cast<double>(fs.cpuTiming.parallelOverheadMs);
    if (imguiMs)       *imguiMs       = static_cast<double>(fs.cpuTiming.imguiMs);
    if (mtParallelMs)  *mtParallelMs  = static_cast<double>(fs.cpuTiming.mtCmdRecordParallelMs);
    if (mtSerialMs)    *mtSerialMs    = static_cast<double>(fs.cpuTiming.mtCmdRecordSerialMs);
    // Shipped as its own column, not folded into a sum: mtEnabled can flip mid-leg, and
    // a tiling check that guessed which of the two MT spans was live would silently
    // double-count or drop ~3 ms on exactly the frames where the path changed.
    // [IN1] the fifth span: cpuEnd - _cpuAfterImguiSaved. The other four stop at ImGui
    // while cmdRecordMs runs to cpuEnd; without this the tiling is short by ~0.28 ms
    // BY CONSTRUCTION. Added because the tiling bar caught exactly that.
    if (tailMs)        *tailMs        = static_cast<double>(fs.cpuTiming.cmdRecordTailMs);
    if (mtEnabled)     *mtEnabled     = fs.cpuTiming.mtEnabled ? 1u : 0u;
}

// Instrument-patch item (c) (2026-07-25): fenceWaitMs -> the perf CSV.
// cpuTiming.fenceWaitMs has existed since renderer_types.h:303 and is filled every
// frame (vk_engine.cpp:6775) but has NEVER been plumbed to the trace, so the CSV
// could never separate "the GPU is genuinely busy" from "the CPU is blocked in
// vkWaitForFences" -- which is the entire question behind the gpuPhaseMs tail.
//
// DELIBERATELY A NEW EXPORT rather than a 4th out-pointer on
// renderer_get_endframe_split above. Widening an existing exported signature makes
// a DLL/exe version mismatch fail SILENTLY AT MEASUREMENT TIME -- the callee writes
// three values, the caller reads four, and the fourth column is garbage in exactly
// the field the tail thesis gets judged on. A NEW symbol makes the same mismatch
// fail LOUDLY AT LOAD (unresolved import). For an instrument patch that
// distinction is the whole point.
void renderer_get_fence_wait_ms(double* fenceWaitMs) {
    if (!fenceWaitMs) return;
    FrameStats fs = Renderer_GetFrameStats();
    *fenceWaitMs = static_cast<double>(fs.cpuTiming.fenceWaitMs);
}

// [FSPAN] 2026-08-11. See renderer_c_api.h for the mechanism split and for why these are
// current-frame while the getter above is last-completed-frame. The legacy column above is
// left exactly as it is so the existing corpus stays comparable -- it keeps its one-frame
// lag as its documented meaning, and the two must not be pooled.
void renderer_get_fence_spans(double* handoffMs, double* fenceOnlyMs,
                              double* atlasDrainMs, double* prepOtherMs) {
    Renderer_GetFenceSpans(handoffMs, fenceOnlyMs, atlasDrainMs, prepOtherMs);
}

// [JOINWAIT] 2026-10-30. See renderer_c_api.h. New symbol, not a widened signature.
void renderer_take_join_wait_ms(double* joinWaitMs) {
    Renderer_TakeJoinWaitMs(joinWaitMs);
}

// [BODYVIEW] 2026-11-01. See renderer_c_api.h. New symbol, not a widened signature.
void renderer_take_body_view(double* bodyMs, double* bodyBuildMs, double* wakeMs,
                             double* doneWakeMs, double* bodyMcyc, double* bodyCpuMs) {
    Renderer_TakeBodyView(bodyMs, bodyBuildMs, wakeMs, doneWakeMs, bodyMcyc, bodyCpuMs);
}

// [SUBMITLAT] 2026-08-11 (STALL348 Phase 2, instrument A). A NEW SYMBOL, for the same
// reason renderer_get_fence_spans is one: a widened signature makes a DLL/exe mismatch
// fail SILENTLY at measurement time, in the exact columns the stall thesis is judged on.
// A new symbol fails LOUDLY at load. RENDERER_API handles the export — no .def edit.
void renderer_get_submit_latency(double* preMs, double* execMs, double* postMs,
                                 double* cpuToFenceMs, double* maxDevMs,
                                 double* qpcFrameMs) {
    Renderer_GetSubmitLatency(preMs, execMs, postMs, cpuToFenceMs, maxDevMs, qpcFrameMs);
}

// [PROV] host topology + swapchain extent (rung A2, 2026-08-12). See renderer_c_api.h for
// the per-field semantics and for why the physical count is a forwarded call rather than a
// local query. New symbol, not a widened signature -- same discipline as the two above.
void renderer_host_topology(uint32_t* outLogical, uint32_t* outPhysical,
                            uint32_t* outSwapW, uint32_t* outSwapH) {
    Renderer_GetHostTopology(outLogical, outPhysical, outSwapW, outSwapH);
}

void renderer_present_extent(uint32_t* outPresentW, uint32_t* outPresentH) {
    Renderer_GetPresentExtent(outPresentW, outPresentH);
}

// C3 pool sizing (2026-08-13). See renderer_c_api.h for the field order and for why it
// is a length-checked array rather than a struct. New symbols, not widened signatures.
uint32_t renderer_pool_sizing(uint32_t* out, uint32_t n) {
    return Renderer_GetPoolSizing(out, n);
}

void renderer_pool_sizing_audit(void) {
    Renderer_PoolSizingAudit();
}

// VRAM auto-scale provenance (2026-08-12). See renderer_c_api.h. New symbol, not a
// widened signature -- same discipline as the neighbours: a DLL/exe mismatch must fail
// loudly at LOAD, not silently at measurement time.
void renderer_vram_scale(uint32_t* outTotalMB, uint32_t* outBudgetMB,
                         uint32_t* outVertexAtlasMB, uint32_t* outIndexAtlasMB,
                         uint32_t* outFlags) {
    Renderer_GetVramScale(outTotalMB, outBudgetMB, outVertexAtlasMB, outIndexAtlasMB, outFlags);
}

// V1-f GPU-span integrity (board 2026-08-10  4.1 row V1-f, bar P7). New symbol,
// not a widened signature: a DLL/exe mismatch must fail loudly at LOAD, not
// silently at measurement time with garbage in a judged column.
void renderer_get_gpu_span_integrity(uint32_t* frameSubmits, uint32_t* auxSubmits,
                                     double* gpuBubbleMs, double* gpuShadowRawMs) {
    Renderer_GetGpuSpanIntegrity(frameSubmits, auxSubmits, gpuBubbleMs, gpuShadowRawMs);
}

// [VOLUMETRIC V1 2026-10-03] GPU ms of the volumetric-beams pass (perf.csv
// gpuVolumetric). New symbol, not a widened signature: a DLL/exe mismatch must fail
// loudly at LOAD.
void renderer_get_gpu_volumetric_ms(double* volumetricMs) {
    Renderer_GetGpuVolumetricMs(volumetricMs);
}

// [GBSPAN] lane-HP 11-21 (perf.csv gbStIdx / gbStDraws / gbSkIdx / gbSkDraws). New symbol, not a
// widened signature: a DLL/exe mismatch must fail loudly at LOAD.
void renderer_get_gbuf_span_counts(double* stIdx, double* stDraws, double* skIdx, double* skDraws) {
    Renderer_GetGbufSpanCounts(stIdx, stDraws, skIdx, skDraws);
}

// VRAM residency arc (P0): fast synchronous texture-byte sensor + in-frustum
// completeness snapshot (standalone exports; no FrameStats_C layout change).
uint64_t renderer_texture_live_bytes(void) {
    return Renderer_GetLiveTextureSizeBytes();
}

// [SENSOR-TRUTH] F2 (lane-BUG 2026-10-19). New symbol: a DLL/exe mismatch fails loudly at LOAD.
int32_t renderer_texture_device_frac(float* outUsedFrac, float* outReleaseFrac) {
    return Renderer_GetTextureDeviceFrac(outUsedFrac, outReleaseFrac);
}

void renderer_texture_residency(uint32_t* outInFrustumTotal, uint32_t* outInFrustumResident) {
    Renderer_GetTextureResidency(outInFrustumTotal, outInFrustumResident);
}

uint32_t renderer_get_texture_resolution(const uint8_t* uuid) {
    return Renderer_GetTextureResolution(uuid);
}

// C0 (cache-lineage migration): engine-authoritative texture resolved-state.
uint8_t renderer_get_texture_state(const uint8_t* uuid) {
    return Renderer_GetTextureState(uuid);
}

uint32_t renderer_snapshot_resolved_textures(uint8_t* out_buf, uint32_t max_out) {
    return Renderer_SnapshotResolvedTextures(out_buf, max_out);
}

// C1 (cache-lineage migration): engine-owned texture worker-claim / in-flight set.
uint8_t renderer_texture_try_claim(const uint8_t* uuid) {
    return Renderer_TextureTryClaim(uuid);
}

void renderer_texture_release_claim(const uint8_t* uuid) {
    Renderer_TextureReleaseClaim(uuid);
}

void renderer_demand_numeric_texture(const uint8_t* uuid) {
    Renderer_DemandWaveTexture(uuid);
}

void renderer_texture_clear_claims(void) {
    Renderer_TextureClearClaims();
}

// [UPLGATE row 69, 2026-12-17] pending-upload backlog bytes + cap for the Haskell fetch gate. Atomic read only,
// no lock, any thread (PIN class FREE). NOT stubbed in cbits/imgui_stubs.c on purpose: a stub there shadows the
// DLL export in the viewer exe (renderer_get_pending_texture_upload_count is such a stub and reads 0 there).
uint64_t renderer_get_pending_texture_upload_bytes(void) {
    return Renderer_GetPendingTextureUploadBytes();
}
uint64_t renderer_get_pending_texture_upload_bytes_cap(void) {
    return Renderer_GetPendingTextureUploadBytesCap();
}
// [BAKE-OVERCAP] / [UPLREJECT-SRC] row 69 v4 (2026-12-18). Lock-free, any thread (PIN class FREE). Same stub rule
// as above: link stubs live in test/Gate/ffi_stubs.c only, never in cbits/imgui_stubs.c.
void renderer_texture_mark_bake(const uint8_t* uuid) {
    Renderer_MarkTextureBake(uuid);
}
uint32_t renderer_get_upload_reject_diag(uint64_t* out, uint32_t n) {
    return Renderer_GetUploadRejectDiag(out, n);
}

uint32_t renderer_snapshot_inflight_textures(uint8_t* out_buf, uint32_t max_out) {
    return Renderer_SnapshotInFlightTextures(out_buf, max_out);
}

// C1 review-fix (MAJOR 1): bulk resolution snapshot (uuid[16]+res:u32 = 20B records).
uint32_t renderer_snapshot_resolution(uint8_t* out_buf, uint32_t max_out) {
    return Renderer_SnapshotResolution(out_buf, max_out);
}

// C1 review-fix (MAJOR 2): bulk permanent-drop snapshot (raw 16-byte UUIDs).
uint32_t renderer_snapshot_permanently_dropped(uint8_t* out_buf, uint32_t max_out) {
    return Renderer_SnapshotPermanentlyDropped(out_buf, max_out);
}

// C4 (cache-lineage migration): engine-owned terminal-FAILED (given-up) texture set.
void renderer_texture_mark_failed(const uint8_t* uuid) {
    Renderer_TextureMarkFailed(uuid);
}
uint32_t renderer_snapshot_failed_textures(uint8_t* out_buf, uint32_t max_out) {
    return Renderer_SnapshotFailedTextures(out_buf, max_out);
}
void renderer_texture_clear_failed(void) {
    Renderer_TextureClearFailed();
}

// ======================================================================
// Material-Destroy Queue (session-17 Option E)
// ======================================================================

uint64_t renderer_get_descriptor_set_created_total(void) {
    return Renderer_GetDescriptorSetCreatedTotal();
}

uint64_t renderer_get_descriptor_set_destroyed_total(void) {
    return Renderer_GetDescriptorSetDestroyedTotal();
}

void renderer_queue_material_destroy_batch(const uint64_t* handles, uint32_t count) {
    // MaterialHandle is typedef uint64_t — direct pass-through (no conversion).
    Renderer_QueueMaterialDestroyBatch(reinterpret_cast<const MaterialHandle*>(handles), count);
}

uint32_t renderer_get_descriptor_destroy_failure_count(void) {
    return Renderer_GetDescriptorDestroyFailureCount();
}

// ======================================================================
// Teleport Handler
// ======================================================================

#include "teleport_handler.h"

void teleport_set_requested(void) {
    getTeleportHandler().setRequested();
}

void teleport_set_pending(const char* sim_ip, uint16_t sim_port,
    uint64_t region_handle, const char* seed_cap,
    uint8_t sim_access, uint32_t flags) {
    getTeleportHandler().setPending(sim_ip, sim_port, region_handle,
                                    seed_cap, sim_access, flags);
}

uint8_t teleport_has_pending(void) {
    return getTeleportHandler().hasPending() ? 1 : 0;
}

uint8_t teleport_is_active(void) {
    return getTeleportHandler().isActive() ? 1 : 0;
}

uint32_t teleport_get_phase(void) {
    return static_cast<uint32_t>(getTeleportHandler().getPhase());
}

void teleport_advance_phase(uint32_t new_phase) {
    getTeleportHandler().advancePhase(static_cast<TeleportPhase>(new_phase));
}

void teleport_clear_engine_state(void) {
    ladder_pool::note_load_start();   /* [LOAD-WINDOW lane-LB] a TP opens the ladder load window */
    getTeleportHandler().clearEngineState();
    // Clear ALL textures — schedules deferred destruction of every GPU texture.
    // This is now safe because draw_builder caches are flushed immediately after,
    // so no material will hold a stale texture handle.  Without this, ImagePool
    // blocks fragment across TPs and VRAM grows unbounded → OOM crash.
    Renderer_TextureClearAll();
    // Flush draw_builder's UUID→Handle and material caches.
    // Without this, stale texture handles from the old sim persist in
    // g_textureCache/g_materialCache → white/corrupt rendering post-TP.
    engine_draw_builder_flush_caches();
}

void ladder_tp_probe(uint32_t* out4) {   /* [TPMIN] PIN_RENDER caller, POD out, no lock */
    ladder_pool::tp_probe(out4);
}

void engine_disk_cache_totals(uint64_t* out4) {   /* [DISKCAP-SCOPE] FREE: POD out, read-only loads, no lock */
    if (!out4) return;
    bool bc7Seeded = false, ldrPrepared = false;
    out4[0] = tam::diskBytes(&bc7Seeded);
    out4[1] = bc7Seeded ? 1u : 0u;
    out4[2] = ladder_pool::disk_ldr_bytes(&ldrPrepared);
    out4[3] = ldrPrepared ? 1u : 0u;
}

const char* teleport_get_sim_ip(void) {
    return getTeleportHandler().getSimIp();
}

uint16_t teleport_get_sim_port(void) {
    return getTeleportHandler().getSimPort();
}

uint64_t teleport_get_region_handle(void) {
    return getTeleportHandler().getRegionHandle();
}

const char* teleport_get_seed_cap(void) {
    return getTeleportHandler().getSeedCap();
}

float teleport_get_phase_elapsed(void) {
    return getTeleportHandler().getPhaseElapsed();
}

uint32_t teleport_get_count(void) {
    return getTeleportHandler().getTpCount();
}

void teleport_reset(void) {
    getTeleportHandler().reset();
}

/* ---- Mesh Cache off-heap (variant B, session-22) ----
 * Thin extern "C" wrappers forwarding to mesh_cache.cpp internal impl. */

MeshBuffersHandle_C mesh_buffers_create(
    BufferHandle_C vertex_buffer,
    BufferHandle_C index_buffer,
    uint32_t index_count,
    const MeshBuffersRange_C* submesh_ranges,
    uint32_t submesh_count,
    uint8_t is_rigged,
    const float* bind_shape_matrix_16f,
    uint32_t skin_joint_count,
    const char* const* skin_joint_names,
    const float* skin_inv_bind_matrices,
    const float* skin_alt_inv_bind_matrices,
    const LODBuffersC_C* medium_lod,
    const LODBuffersC_C* low_lod,
    const LODBuffersC_C* lowest_lod)
{
    return mesh_buffers_create_impl(
        vertex_buffer, index_buffer, index_count,
        submesh_ranges, submesh_count,
        is_rigged,
        bind_shape_matrix_16f,
        skin_joint_count, skin_joint_names,
        skin_inv_bind_matrices, skin_alt_inv_bind_matrices,
        medium_lod, low_lod, lowest_lod);
}

/* Stage 7: decode a complete SL .mesh asset in C++ (parse + inflate + dequantize)
 * straight into GPU buffers — vertex data never touches the Haskell heap. Returns
 * NULL on failure or on a rigged mesh (non-rigged-first cutover: caller falls back
 * to the Haskell decode). Impl in engine/mesh_decode.cpp. */
MeshBuffersC_S* mesh_buffers_create_from_asset_impl(const unsigned char* asset, unsigned int len);
int mesh_asset_is_rigged_impl(const unsigned char* asset, unsigned int len);
void mesh_decode_set_skeleton_impl(const char* const* names, unsigned int count);

MeshBuffersHandle_C mesh_buffers_create_from_asset(const unsigned char* asset, unsigned int len) {
    return mesh_buffers_create_from_asset_impl(asset, len);
}

/* M79 Step 2 queue/ABI seam. The worker decode has the written
 * PIN_SOLE_FORCER(initial-mesh-payload) claim; validation/free are FREE POD
 * operations. All implementations are noexcept, and these exact C-linkage names
 * are the append-only boundary consumed by the later Haskell wiring rung. */
uint8_t* mesh_create_decode_to_blob(const uint8_t* asset, uint32_t len,
                                    uint32_t* out_len, int32_t* out_reason) {
    return mesh_create_decode_to_blob_impl(asset, len, out_len, out_reason);
}

int32_t mesh_create_blob_validate(const uint8_t* blob, uint32_t len,
                                  uint32_t* out_reason) {
    return validate_mesh_create_blob_structure_impl(blob, len, out_reason);
}

void mesh_create_blob_free(uint8_t* blob) {
    mesh_create_blob_free_impl(blob);
}

MeshBuffersHandle_C mesh_buffers_create_from_blob(const uint8_t* blob,
                                                  uint32_t len) {
    try { return mesh_buffers_create_from_blob_impl(blob, len); }
    FFI_CATCH_RET("mesh_buffers_create_from_blob", nullptr)
}

void mesh_create_async_stats(MeshCreateAsyncStats* out) {
    try { mesh_create_async_stats_impl(out); }
    FFI_CATCH_VOID("mesh_create_async_stats")
}

/* [MeshFail] discriminator (2026-06-10): reason for the most recent
 * mesh_buffers_create_from_asset nullptr on THIS thread's call sequence.
 * 0=none/success, 1=parse fail (terminal), 2=buffer-create/atlas-capacity
 * (RETRYABLE), 3=handle-create fail. Render-thread only. */
int mesh_decode_last_fail_reason_impl(void);
int mesh_decode_last_fail_reason(void) {
    return mesh_decode_last_fail_reason_impl();
}

int mesh_asset_is_rigged(const unsigned char* asset, unsigned int len) {
    return mesh_asset_is_rigged_impl(asset, len);
}

/* Stage 7 RIGGED: install the skeleton joint-name -> index table consumed by the
 * rigged path of mesh_buffers_create_from_asset. See renderer_c_api.h. */
void mesh_decode_set_skeleton(const char* const* names, unsigned int count) {
    mesh_decode_set_skeleton_impl(names, count);
}

void mesh_buffers_retain(MeshBuffersHandle_C h) {
    mesh_buffers_retain_impl(h);
}

void mesh_buffers_release(MeshBuffersHandle_C h) {
    mesh_buffers_release_impl(h);
}

// C2 cache-migration (additive): engine UUID -> MeshBuffersC_S* map. Direct
// *_impl wrappers (MeshBuffersHandle_C IS MeshBuffersC_S*, no cast). register
// ships default-ON; lookup/map_size are oracle-only readers in C2.
void mesh_register_uuid(const uint8_t* uuid, MeshBuffersHandle_C h) {
    mesh_register_uuid_impl(uuid, h);
}

MeshBuffersHandle_C mesh_lookup_by_uuid(const uint8_t* uuid) {
    return mesh_lookup_by_uuid_impl(uuid);
}

uint32_t mesh_map_size(void) {
    return mesh_map_size_impl();
}

// Dirty-set Stage 4 (eviction delta): warm-release buffer-swapped accumulator. Thin
// direct *_impl wrappers. The render thread drains the retired-mesh UUIDs each frame
// (drainBufferSwapped) → folds the affected LIDs into evictDelta so a release frame
// re-emits those objects' draws; reset drops the accumulator on TP.
uint32_t mesh_cache_drain_buffer_swapped(uint8_t* out16, uint32_t max_out) {
    return mesh_cache_drain_buffer_swapped_impl(out16, max_out);
}
void mesh_cache_reset_buffer_swapped(void) {
    mesh_cache_reset_buffer_swapped_impl();
}

// Stage-4 freed-buffer FIX (2026-06-21): drain the avatar LIDs touched by
// engine_scene_remove_skinned_by_buffer (accumulated at the retire chokepoints). Thin direct
// *_impl wrapper. The render thread folds these into evictDelta so an erased in-visible
// avatar re-dispatches its skinned draws fresh.
uint32_t mesh_cache_drain_skinned_redispatch(uint32_t* out, uint32_t max_out) {
    return mesh_cache_drain_skinned_redispatch_impl(out, max_out);
}

// Stage-4 freed-buffer FIX (2026-06-21): NON-RIGGED sibling drain (thin direct *_impl wrapper).
// The render thread folds these LIDs into evictDelta so a KEPT in-frustum object whose buffer
// was freed re-dispatches its draws fresh.
uint32_t mesh_cache_drain_nonrigged_redispatch(uint32_t* out, uint32_t max_out) {
    return mesh_cache_drain_nonrigged_redispatch_impl(out, max_out);
}

// C5 cache-migration: engine-owned mesh LRU (retires Haskell mcEntries). Thin direct
// *_impl wrappers. The render thread re-keys its eviction orchestration off the engine
// last_used_frame field via these queries (policy stays Haskell; engine = passive store).
void mesh_touch_batch(const uint8_t* uuids, uint32_t n, uint64_t frame) {
    mesh_touch_batch_impl(uuids, n, frame);
}
uint32_t mesh_query_oldest_hot(uint32_t n, uint64_t min_age, uint64_t cur_frame,
                               const uint8_t* protect, uint32_t protect_n,
                               uint8_t* out_uuids, uint64_t* out_frames) {
    return mesh_query_oldest_hot_impl(n, min_age, cur_frame, protect, protect_n,
                                      out_uuids, out_frames);
}
uint32_t mesh_query_oldest_warm(uint32_t n, uint64_t min_age, uint64_t cur_frame,
                                uint8_t* out_uuids) {
    return mesh_query_oldest_warm_impl(n, min_age, cur_frame, out_uuids);
}
void mesh_count_by_tier(uint32_t* out_hot, uint32_t* out_warm) {
    mesh_count_by_tier_impl(out_hot, out_warm);
}
// rung 3b (2026-07-11): batched WARM-membership query (thin *_impl wrapper). Collapses
// the kept-touch warm-promote recovery pass's per-candidate mesh_lookup_by_uuid+get_tier
// scan into ONE crossing (one g_live_mesh_mutex acquisition for the batch).
uint64_t mesh_warm_members_batch(const uint8_t* uuids, uint32_t n,
                                 uint8_t* out_warm, uint8_t want_checksum) {
    return mesh_warm_members_batch_impl(uuids, n, out_warm, want_checksum);
}
void mesh_release_all(void) {
    mesh_release_all_impl();
}

// C4 cache-migration: engine-authoritative RESOLVED + worker-CLAIM + terminal-DROP
// sets (mirror the C1 texture claim/perm-drop). Thin direct *_impl wrappers. The
// requestMeshesPump `needed` filter consumes these (resolved ∪ in-flight ∪ dropped)
// so the render thread is off the shared mcEntries TVar for the CLAIM/DROP classes.
uint32_t mesh_snapshot_resolved(uint8_t* out_buf, uint32_t max_out) {
    return mesh_snapshot_resolved_impl(out_buf, max_out);
}
uint32_t mesh_pump_filter(const uint8_t* wanted, uint32_t n,
                          const uint8_t* admit, uint32_t n_admit,
                          const uint8_t* retry, uint32_t n_retry,
                          uint32_t use_fp_gate, uint32_t park_over,
                          uint8_t* out_mask, uint32_t* out_resolved_n,
                          uint32_t* out_inflight_n, uint32_t* out_fp_n) {
    try {
        return mesh_pump_filter_impl(wanted, n, admit, n_admit, retry, n_retry,
                                     use_fp_gate, park_over, out_mask,
                                     out_resolved_n, out_inflight_n, out_fp_n);
    } catch (...) { return 0xFFFFFFFFu; }   /* loud in Haskell: the arm falls back */
}
/* [lane-HPSCENE RQM-L2 fused 2026-11-29] runMeshRedrive's per-uuid membership flags (PIN_RENDER). */
uint32_t mesh_redrive_flags(const uint8_t* uuids, uint32_t n, uint32_t n_fp,
                            uint8_t* out_flags, uint32_t* out_fp_n) {
    try {
        return mesh_redrive_flags_impl(uuids, n, n_fp, out_flags, out_fp_n);
    } catch (...) { return 0xFFFFFFFFu; }   /* counted in Haskell: that pass runs the Haskell arm */
}
uint8_t mesh_try_claim(const uint8_t* uuid) {
    return mesh_try_claim_impl(uuid);
}
void mesh_release_claim(const uint8_t* uuid) {
    mesh_release_claim_impl(uuid);
}
void mesh_clear_claims(void) {
    mesh_clear_claims_impl();
}
uint32_t mesh_snapshot_inflight(uint8_t* out_buf, uint32_t max_out) {
    return mesh_snapshot_inflight_impl(out_buf, max_out);
}
void mesh_mark_dropped(const uint8_t* uuid) {
    mesh_mark_dropped_impl(uuid);
}
uint32_t mesh_snapshot_dropped(uint8_t* out_buf, uint32_t max_out) {
    return mesh_snapshot_dropped_impl(out_buf, max_out);
}
void mesh_clear_dropped(void) {
    mesh_clear_dropped_impl();
}
uint32_t mesh_staging_snapshot_uuids(uint8_t* out_buf, uint32_t max_out) {
    try { return mesh_staging_snapshot_uuids_impl(out_buf, max_out); }
    FFI_CATCH_RET("mesh_staging_snapshot_uuids", 0)
}

// C3 cache-migration (the [MIP-BLIT] AV-KILL core): mesh worker->render STAGING
// QUEUE. Thin direct *_impl wrappers. Ships default-ON (the queue IS the C3
// deliverable). See mesh_cache.h for the backpressure + ownership + lock contract.
uint8_t mesh_staging_push(const uint8_t* uuid, const uint8_t* bytes,
                          uint32_t len, uint32_t gen, uint8_t is_unparseable) {
    try {
        const uint8_t accepted =
            mesh_staging_push_impl(uuid, bytes, len, gen, is_unparseable);
        if (accepted)
            mesh_create_async_note_queued(bytes, len, is_unparseable);
        return accepted;
    }
    FFI_CATCH_RET("mesh_staging_push", 0)
}

uint8_t mesh_staging_push_prepared(const uint8_t* uuid, const uint8_t* blob,
                                   uint32_t blob_len, uint32_t source_len,
                                   uint32_t gen) {
    try {
        const uint8_t accepted = mesh_staging_push_prepared_impl(
            uuid, blob, blob_len, source_len, gen);
        if (accepted)
            mesh_create_async_note_queued(blob, blob_len, MESH_PAYLOAD_CPU_BLOB);
        return accepted;
    }
    FFI_CATCH_RET("mesh_staging_push_prepared", 0)
}

uint32_t mesh_staging_drain(uint32_t out_cap, MeshStagedItem* out) {
    try { return mesh_staging_drain_impl(out_cap, out); }
    FFI_CATCH_RET("mesh_staging_drain", 0)
}

void mesh_staging_requeue(const uint8_t* uuid, uint8_t* bytes,
                          uint32_t len, uint32_t gen, uint8_t is_unparseable) {
    try { mesh_staging_requeue_impl(uuid, bytes, len, gen, is_unparseable); }
    FFI_CATCH_VOID("mesh_staging_requeue")
}

uint8_t mesh_staging_requeue_prepared(uint8_t* blob) {
    try { return mesh_staging_requeue_prepared_impl(blob); }
    FFI_CATCH_RET("mesh_staging_requeue_prepared", 0)
}

void mesh_staging_free(uint8_t* bytes) {
    try { mesh_staging_free_impl(bytes); }
    FFI_CATCH_VOID("mesh_staging_free")
}

void mesh_staging_clear(void) {
    try { mesh_staging_clear_impl(); }
    FFI_CATCH_VOID("mesh_staging_clear")
}

uint64_t mesh_staging_bytes(void) {
    return mesh_staging_bytes_impl();
}

uint32_t mesh_staging_depth(void) {
    try { return mesh_staging_depth_impl(); }
    FFI_CATCH_RET("mesh_staging_depth", 0)
}

uint8_t mesh_staging_ownership_snapshot(MeshStagingOwnership* out) {
    if (!out) return 0u;
    *out = MeshStagingOwnership{};
    try { return mesh_staging_ownership_snapshot_impl(out); }
    FFI_CATCH_RET("mesh_staging_ownership_snapshot", 0)
}

// ---- Async LOD-swap pipeline (2026-06-24): thin extern "C" wrappers ----------
// Engine-internal impls live in mesh_lod_staging.cpp (the staging queue) +
// mesh_decode.cpp (the off-thread decode) + mesh_cache.cpp (the epoch accessor).
// The staging impls have no header (single-TU helpers); forward-declare them here.
// CpuMesh* is opaque across the FFI (void* in the C API); these wrappers carry the
// pointer through without dereferencing it. Ships default-ON (the queue IS the
// async-LOD deliverable).
uint8_t  lod_staging_push_impl(const uint8_t* uuid, CpuMesh* mesh, uint32_t gen,
                               int32_t level, uint32_t highCount, uint32_t epoch,
                               int32_t status);
uint32_t lod_staging_drain_impl(uint32_t out_cap, LodStagedItem* out);
int32_t  lod_staging_apply_impl(const LodStagedItem* item, MeshBuffersHandle_C* out_handle);
void     lod_staging_clear_impl(void);
uint32_t lod_staging_depth_impl(void);
uint64_t lod_staging_bytes_impl(void);

uint64_t mesh_buffers_promote_epoch(MeshBuffersHandle_C h) {
    return mesh_buffers_promote_epoch_impl(h);
}

void* lod_decode_to_cpu(const unsigned char* asset, uint32_t len,
                        int32_t target_level, int32_t* out_status) {
    return static_cast<void*>(
        lod_decode_to_cpu_impl(asset, (unsigned int)len, target_level, out_status));
}

uint8_t lod_staging_push(const uint8_t* uuid, void* mesh, uint32_t gen,
                         int32_t level, uint32_t high_count, uint32_t epoch,
                         int32_t status) {
    return lod_staging_push_impl(uuid, static_cast<CpuMesh*>(mesh), gen,
                                 level, high_count, epoch, status);
}

uint32_t lod_staging_drain(uint32_t out_cap, LodStagedItem* out) {
    return lod_staging_drain_impl(out_cap, out);
}

void mesh_lod_seed(MeshBuffersHandle_C h, int32_t n) { mesh_lod_seed_impl(h,n); }
uint32_t mesh_lod_snapshot(MeshLodState* p, uint32_t n) { return mesh_lod_snapshot_impl(p,n); }
void mesh_lod_memo(const uint8_t* u, int32_t b) { mesh_lod_memo_impl(u,b); }
void mesh_lod_inflight(const uint8_t* u) { mesh_lod_inflight_impl(u); }
void mesh_lod_outcome(const uint8_t* u, uint64_t f, int32_t rc) { mesh_lod_outcome_impl(u,f,rc); }
void mesh_lod_clear_all() { mesh_lod_clear_all_impl(); }
void mesh_lod_telemetry(uint64_t* p) { mesh_lod_telemetry_impl(p); }

/* PIN_RENDER, PIN_SEQ(lod-apply): bookkeeping on EVERY outcome. */
int32_t lod_staging_apply_frame(const LodStagedItem* item, MeshBuffersHandle_C* out_handle, uint64_t frame) {
    const int32_t rc = lod_staging_apply_impl(item, out_handle);
    if (item) mesh_lod_outcome(item->uuid, frame, rc);
    return rc;
}
int32_t mesh_buffers_swap_active_lod_level(MeshBuffersHandle_C h,
    BufferHandle_C vb, BufferHandle_C ib, uint32_t count,
    const MeshBuffersRange_C* ranges, uint32_t range_count, int32_t level) {
    return mesh_buffers_swap_active_lod_impl(h, vb, ib, count, ranges, range_count, level);
}
int32_t lod_staging_apply(const LodStagedItem* item, MeshBuffersHandle_C* out_handle) {
    return lod_staging_apply_impl(item, out_handle);
}

void lod_staging_clear(void) {
    lod_staging_clear_impl();
}

uint32_t lod_staging_depth(void) {
    return lod_staging_depth_impl();
}

uint64_t lod_staging_bytes(void) {
    return lod_staging_bytes_impl();
}

int32_t mesh_buffers_select_lod(
    MeshBuffersHandle_C h,
    float distance,
    float radius,
    BufferHandle_C* out_vertex_buffer,
    BufferHandle_C* out_index_buffer,
    uint32_t* out_index_count,
    const MeshBuffersRange_C** out_ranges,
    uint32_t* out_range_count)
{
    return mesh_buffers_select_lod_impl(
        h, distance, radius,
        out_vertex_buffer, out_index_buffer, out_index_count,
        out_ranges, out_range_count);
}

int32_t mesh_buffers_swap_active_lod(
    MeshBuffersHandle_C h,
    BufferHandle_C new_vertex_buffer,
    BufferHandle_C new_index_buffer,
    uint32_t new_index_count,
    const MeshBuffersRange_C* new_ranges,
    uint32_t new_range_count)
{
    return mesh_buffers_swap_active_lod_impl(
        h, new_vertex_buffer, new_index_buffer, new_index_count,
        new_ranges, new_range_count);
}

int32_t mesh_buffers_swap_active_lod_from_asset(
    MeshBuffersHandle_C h,
    const unsigned char* asset,
    uint32_t len,
    int32_t target_level,
    uint32_t expected_high_count)
{
    return mesh_buffers_swap_active_lod_from_asset_impl(
        h, asset, (unsigned int)len, target_level, expected_high_count);
}

uint8_t mesh_buffers_is_rigged(MeshBuffersHandle_C h) {
    return mesh_buffers_is_rigged_impl(h);
}

SkinInfoHandle_C mesh_buffers_get_skin_info(MeshBuffersHandle_C h) {
    /* const-cast: accessor returns `const SkinInfoC_S*` but the C API typedef
     * is non-const (Haskell holds Ptr SkinInfoC, immutability enforced by
     * accessor semantics in week-2 additions). */
    return const_cast<SkinInfoHandle_C>(mesh_buffers_get_skin_info_impl(h));
}

uint32_t mesh_buffers_get_index_count(MeshBuffersHandle_C h) {
    return mesh_buffers_get_index_count_impl(h);
}

const MeshBuffersRange_C* mesh_buffers_get_submesh_ranges(
    MeshBuffersHandle_C h, uint32_t* out_count)
{
    return mesh_buffers_get_submesh_ranges_impl(h, out_count);
}

uint32_t skin_info_get_joint_count(SkinInfoHandle_C s) {
    return skin_info_get_joint_count_impl(s);
}

const char* skin_info_get_joint_name(SkinInfoHandle_C s, uint32_t idx) {
    return skin_info_get_joint_name_impl(s, idx);
}

const float* skin_info_get_inv_bind_matrices_ptr(SkinInfoHandle_C s) {
    return skin_info_get_inv_bind_matrices_ptr_impl(s);
}

const float* skin_info_get_alt_inv_bind_matrices_ptr(SkinInfoHandle_C s) {
    return skin_info_get_alt_inv_bind_matrices_ptr_impl(s);
}

/* ---- Session-42 TAM Warm-tier wrappers (S2) ----
 * Public C API → engine-internal _impl. UMA path = atomic state update.
 * Discrete path = enqueued for next frame-boundary drain. See
 * engine/mesh_cache.h + memory/project_tam_warm_tier_design.md §6d. */

int32_t mesh_buffers_demote_to_warm(MeshBuffersHandle_C h) {
    return mesh_buffers_demote_to_warm_impl(h);
}

int32_t mesh_buffers_promote_to_hot(MeshBuffersHandle_C h) {
    return mesh_buffers_promote_to_hot_impl(h);
}

uint32_t mesh_buffers_get_tier(MeshBuffersHandle_C h) {
    return mesh_buffers_get_tier_impl(h);
}

void mesh_cache_drain_pending_tier_transitions(uint32_t demote_budget,
                                                 uint32_t promote_budget) {
    /* Atlas compaction (TP-chain residency arc, 2026-06-11): this wrapper IS
     * the per-frame render-thread drain path (MeshEviction.hs calls it 0/0
     * once per frame); the TP-boundary flush (renderer_api.cpp
     * Renderer_TextureClearAll) calls the _impl directly and therefore never
     * triggers compaction mid-teardown. Run the pass BEFORE the drain so any
     * compaction demotes it enqueues ride THIS frame's budgeted drain —
     * mirroring the "sequenced after the V2.0 fire sites" intent of the
     * Haskell call site. Inert unless the fragmentation watermark trips. */
    mesh_cache_run_atlas_compaction_impl();
    /* ROUND 5 [ATLAS-COMPACT]: the idle compaction pass rides the same per-frame
     * render-thread slot, right after the demand-driven carve so a frame that has
     * real fragmentation demand spends its relocation budget on THAT first. Inert
     * unless the engine tick published a window. */
    mesh_cache_run_atlas_idle_compaction_impl();
    /* [M1-PF lane M 10-03] Hand the drain its promote-rank provider (the scene store is DLL-only; see
     * mesh_cache.h). An idempotent pointer store on the render thread. */
    mesh_cache_set_promote_rank_fn_impl(&scene_mesh_owner_rank);
    mesh_cache_drain_pending_tier_transitions_impl(demote_budget, promote_budget);
}

uint32_t mesh_cache_get_pending_demote_count(void) {
    return mesh_cache_get_pending_demote_count_impl();
}

uint32_t mesh_cache_get_pending_promote_count(void) {
    return mesh_cache_get_pending_promote_count_impl();
}

uint32_t mesh_cache_get_warm_tier_path(void) {
    return mesh_cache_get_warm_tier_path_impl();
}

uint64_t mesh_cache_get_tier_transition_completed_gen(void) {
    return mesh_cache_get_tier_transition_completed_gen_impl();
}

/* CI-2 GENMEMO (2026-07-30): read-only mesh-inventory generation. Pure
 * forwarder to the acquire load in mesh_cache.cpp — no state of its own, so it
 * cannot desynchronize from the counter the engine's own refeed early-out
 * reads. See the header comment for the coverage contract. */
uint64_t mesh_inventory_gen(void) {
    return mesh_inventory_gen_impl();
}
