// ui_upload_widgets.cpp -- see ui_upload_widgets.h. Line numbers of other files below are those of master 4a53bb4d1.
#include "ui_upload_widgets.h"
#include "ui_pick_theme.h"
#include "renderer_types.h"   // kDeferredDestroyRing
#include <cstdio>
#include <cstring>

namespace UiUpload {

uint32_t metresSlider(const UICommand_C& c, UIEvent_C* events, uint32_t n, uint32_t maxEvents) {
    float v = c.f[0];
    // Logarithmic: the near distances matter most (3, 12, 22 m); 96 m is only the end. It shows no number: in the middle the knob
    // would lie on it, and the words beside it say the distance. That also makes it right for small things. How near to zero its
    // logarithm may go, ImGui takes from the decimals of this text: with "%.0f m" that was a whole metre, so for a cup the first
    // pixel jumped to 1 m. Without a text it is a millimetre, and nothing rounds the value.
    if (ImGui::SliderFloat(c.text, &v, c.f[1], c.f[2], "", ImGuiSliderFlags_Logarithmic) && n < maxEvents) {
        UIEvent_C& e = events[n++];
        e = {};
        e.type = EVT_SLIDER_CHANGED;
        e.id = c.id;
        e.f[0] = v;
    }
    return n;
}

uint32_t dragArea(const UICommand_C& c, UIEvent_C* events, uint32_t n, uint32_t maxEvents) {
    if (ImGui::GetCurrentWindow()->SkipItems) return n;   // collapsed or hidden: no item, "the last item" is another one
    char label[32];
    std::snprintf(label, sizeof(label), "##drag_%u", (unsigned)c.id);
    const ImGuiID id = ImGui::GetID(label);
    const ImGuiContext& g = *GImGui;
    // Read BEFORE the item. It lets go in the frame in which the button comes up, and the mouse may have moved in that frame too
    // (ImGui plays a move and the release after it in one frame, a move after a press in the next: imgui.cpp:11082, :11093).
    // In the frame of the press the item is not held yet: that way was made before the press. So all events together are exactly
    // the way from the press to the release.
    const bool held = g.ActiveId == id;
    const int button = g.ActiveIdMouseButton;
    // At least 1 px, as the pictures: ImGui asserts on a size of 0 and takes less than 0 as "up to the edge of the window".
    const ImVec2 size(ImMax(c.f[0], 1.0f), ImMax(c.f[1], 1.0f));
    ImGui::InvisibleButton(label, size, ImGuiButtonFlags_MouseButtonLeft | ImGuiButtonFlags_MouseButtonRight);
    const bool hovered = ImGui::IsItemHovered();
    // A step of the wheel is ours only if the wheel was ours when the frame began. NewFrame has scrolled the window with it
    // otherwise (UpdateMouseWheel, imgui.cpp:10938), and one step must not do both.
    const bool wheelIsOurs = ImGui::GetKeyOwner(ImGuiKey_MouseWheelY) == id;
    const float wheel = hovered && wheelIsOurs ? g.IO.MouseWheel : 0.0f;
    // From the next frame on the wheel is ours, and the window does not scroll under the mouse. But not while a window is being
    // scrolled: a page that brings the area under the mouse goes on. ImGui keeps WheelingWindow for 0.7 s after a step (shorter
    // after the small steps of a touchpad), or until the mouse is 6 px away from where the scrolling began (imgui.cpp:10867,
    // :10930). Once ours, it stays ours as long as the mouse is over the area, even if a tilted wheel moves the page sideways.
    if (wheelIsOurs || !g.WheelingWindow) ImGui::SetItemKeyOwner(ImGuiKey_MouseWheelY);
    const ImVec2 moved = held ? g.IO.MouseDelta : ImVec2(0.0f, 0.0f);
    if ((moved.x != 0.0f || moved.y != 0.0f || wheel != 0.0f) && n < maxEvents) {
        UIEvent_C& e = events[n++];
        e = {};
        e.type = EVT_DRAG_AREA;
        e.id = c.id;
        e.f[0] = moved.x;
        e.f[1] = moved.y;
        e.f[2] = wheel;
        e.f[3] = held ? (float)button : 0.0f;
    }
    if (hovered && ImGui::IsMouseDoubleClicked(ImGuiMouseButton_Left) && n < maxEvents) {
        UIEvent_C& e = events[n++];
        e = {};
        e.type = EVT_BUTTON_DOUBLE_CLICKED;
        e.id = c.id;
    }
    return n;
}

/* ---- The pictures ---------------------------------------------------------------------------------------------------------
 *
 * HOW LONG A PICTURE HAS TO LIVE. A frame is drawn from a clone of ImGui's draw data, on the engine's own thread. The clone does
 * not know our ImTextureData: finishAndClone first has the backend work off every texture of ImGui's list
 * (overlay_system.cpp:1635-1644) and then writes the plain Vulkan descriptor set into each command (:1670-1671). So the
 * ImTextureData must last until the end of the frame it is drawn in, and the descriptor set with its image as long as a clone or the
 * GPU uses it:
 *   - the clone of frame N is recorded, submitted and dropped by the engine thread (vk_engine.cpp:9186-9189), and frame N+1 does
 *     not start before that is done (prepareFrame waits for it, :8173 -> :12657): never more than one clone is alive;
 *   - the GPU is done with frame N when prepareFrame of frame N+2 has waited for the fence of the same slot (:8229; two frames in
 *     flight, renderer_types.h:60). After frames that were skipped (a minimized window) or failed the engine waits for the whole
 *     device before it draws again (tryRecreateSwapchain :1630, recreateFrameSync :9371).
 * Nobody uses a picture that was last drawn in frame N once frame N+2 has begun. We wait one frame more: kDeferredDestroyRing.
 *
 * WHO COUNTS. The backend destroys a texture only when it is told to AND UnusedFrames has reached its number of images
 * (imgui_impl_vulkan.cpp:1141; 8 as a rule, swapchain.cpp:85). ImGui counts UnusedFrames for the textures of a font atlas
 * (imgui_draw.cpp:2845), for the others nobody does (imgui.cpp:9556 only puts them on the list): newFrame() below counts ours.
 * WantDestroyNextFrame is set as well: without it ImGui turns "destroyed" into "make it again" (SetStatus, imgui.h:3657).
 *
 * NEW PIXELS WHILE AN OLDER FRAME IS STILL TO BE DRAWN do no harm. pictureSet writes only into our copy in memory; the GPU's copy is
 * changed in finishAndClone, when no clone is waiting (above). The GPU may still draw the older frame: the backend's copy waits
 * for those reads (barrier, imgui_impl_vulkan.cpp:1094), so the older frame shows the older picture. If a clone ever did wait, it
 * would show the newer picture, whole: it names the descriptor set, and that stays the same.
 *
 * THE PRICE. Each upload ends with vkQueueWaitIdle (imgui_impl_vulkan.cpp:1133): hs-render waits until the GPU has finished what
 * it was given. Fine for the picture of a model that somebody turns; not for a film, nor for 24 pictures in every frame.
 *
 * COLOUR. The backend makes R8G8B8A8_UNORM (imgui_impl_vulkan.cpp:958, :989), as renderer_create_texture_ui does
 * (renderer_api.cpp:281), and the overlay writes through a UNORM view (vk_engine.cpp:757): sRGB bytes reach the screen unchanged. */
namespace {

struct Picture {
    ImTextureData tex;           // the pixels, and what the backend is to do with them
    Picture* next = nullptr;     // in g_leaving
};

Picture*      g_slot[kPictureSlots] = {};   // what each slot shows; null = empty
Picture*      g_leaving = nullptr;          // no longer in a slot, kept until nobody can use them any more
ImGuiContext* g_context = nullptr;          // the ImGui context all of them belong to

void drop(Picture* p) {
    ImGui::UnregisterUserTexture(&p->tex);
    ImGui::GetPlatformIO().Textures.find_erase(&p->tex);   // the list of the last frame; EndFrame makes a new one
    IM_DELETE(p);
}

void leave(Picture* p) {
    p->tex.WantDestroyNextFrame = true;   // from here on ImGui asserts if somebody draws it; this frame's commands stay good
    p->tex.UnusedFrames = 0;
    p->next = g_leaving;
    g_leaving = p;
}

// Context hook: at the start of every ImGui frame.
void newFrame(ImGuiContext*, ImGuiContextHook*) {
    for (Picture** at = &g_leaving; *at;) {
        Picture* p = *at;
        if (p->tex.TexID == ImTextureID_Invalid && !p->tex.BackendUserData) {   // never came to the GPU, or is gone from it
            *at = p->next;
            drop(p);
            continue;
        }
        if (++p->tex.UnusedFrames >= (int)kDeferredDestroyRing) p->tex.SetStatus(ImTextureStatus_WantDestroy);
        at = &p->next;
    }
}

// Context hook: ImGui::DestroyContext. OverlaySystem::cleanup has shut the Vulkan backend down before (its textures are gone).
void shutDown(ImGuiContext*, ImGuiContextHook*) {
    for (Picture*& p : g_slot)
        if (p) { drop(p); p = nullptr; }
    while (Picture* p = g_leaving) { g_leaving = p->next; drop(p); }
    g_context = nullptr;
}

void hook(ImGuiContext* ctx) {
    ImGuiContextHook h;
    h.Type = ImGuiContextHookType_NewFramePre;
    h.Callback = newFrame;
    ImGui::AddContextHook(ctx, &h);
    h.Type = ImGuiContextHookType_Shutdown;
    h.Callback = shutDown;
    ImGui::AddContextHook(ctx, &h);
    g_context = ctx;
}

ImVec2 sizeOf(const UICommand_C& c) { return ImVec2(ImMax(c.f[1], 1.0f), ImMax(c.f[2], 1.0f)); }

// Over the item just added: the picture of its slot, or a plain box as long as there is none. The item is the same for both, so
// nothing moves when the first picture arrives. GetTexRef, never the id: that is 0 until the backend has made the texture.
void paintItem(float slot) {
    Picture* p = slot >= 0.0f && slot < (float)kPictureSlots ? g_slot[(uint32_t)slot] : nullptr;
    ImDrawList* dl = ImGui::GetWindowDrawList();
    const ImVec2 lo = ImGui::GetItemRectMin(), hi = ImGui::GetItemRectMax();
    if (p) dl->AddImage(p->tex.GetTexRef(), lo, hi, ImVec2(0, 0), ImVec2(1, 1), ImGui::GetColorU32(ImVec4(1, 1, 1, 1)));
    else dl->AddRectFilled(lo, hi, ImGui::GetColorU32(UiPick::Surface(UiPick::P().well)));
}

}  // namespace

bool pictureSet(uint32_t slot, uint32_t width, uint32_t height, const void* rgba) {
    ImGuiContext* ctx = ImGui::GetCurrentContext();
    if (!ctx || slot >= kPictureSlots || !rgba) return false;
    if (width == 0 || height == 0 || width > kPictureMaxSide || height > kPictureMaxSide) return false;
    if (!g_context) hook(ctx);
    if (g_context != ctx) return false;   // never in the viewer: it has one context at a time
    Picture* p = g_slot[slot];
    if (p && (p->tex.Width != (int)width || p->tex.Height != (int)height)) {
        leave(p);
        p = nullptr;
    }
    const ImTextureRect whole = {0, 0, (unsigned short)width, (unsigned short)height};
    if (!p) {
        p = g_slot[slot] = IM_NEW(Picture)();
        p->tex.Create(ImTextureFormat_RGBA32, (int)width, (int)height);   // WantCreate: the backend takes all of it
        p->tex.UniqueID = -1 - (int)slot;                                 // isPicture
        p->tex.UseColors = true;
        p->tex.UsedRect = whole;
        ImGui::RegisterUserTexture(&p->tex);
    }
    std::memcpy(p->tex.Pixels, rgba, (size_t)width * height * 4);
    // On the GPU already: have the backend copy UpdateRect again (imgui_impl_vulkan.cpp:1012). Otherwise it still has to come
    // for the picture and takes these pixels then.
    if (p->tex.Status == ImTextureStatus_OK) {
        p->tex.UpdateRect = whole;
        p->tex.Updates.resize(0);
        p->tex.Updates.push_back(whole);
        p->tex.SetStatus(ImTextureStatus_WantUpdates);
    }
    return true;
}

void pictureClear(uint32_t slot) {
    if (slot >= kPictureSlots || !g_slot[slot]) return;   // also after shutDown: every slot is empty then
    leave(g_slot[slot]);
    g_slot[slot] = nullptr;
}

void picture(const UICommand_C& c) {
    if (ImGui::GetCurrentWindow()->SkipItems) return;
    ImGui::Dummy(sizeOf(c));   // with the AddImage of paintItem this is ImGui::Image
    if (ImGui::IsItemVisible()) paintItem(c.f[0]);
}

uint32_t pictureButton(const UICommand_C& c, UIEvent_C* events, uint32_t n, uint32_t maxEvents) {
    if (ImGui::GetCurrentWindow()->SkipItems) return n;
    char label[32];
    std::snprintf(label, sizeof(label), "##picture_%u", (unsigned)c.id);
    const bool clicked = ImGui::InvisibleButton(label, sizeOf(c), ImGuiButtonFlags_EnableNav);   // keyboard too, like Button
    if (ImGui::IsItemVisible()) {
        paintItem(c.f[0]);
        const bool picked = c.f[3] > 0.5f, hovered = ImGui::IsItemHovered();
        if (picked || hovered) {
            // The colours of a text box's rim (ui_pick_theme.h): the theme's "this one" when picked, else its "under the mouse",
            // fainter. Not P().selected, the plate of a chosen button: as a line on the panel it has a contrast of 1.2 to 1.8 : 1,
            // nobody would see it. These are picked against the panel around them (3 : 1 at least; 5.6 and more in our themes).
            ImVec4 rim = UiPick::EntryEdgeColor(UiPick::EntryAdjacentPanel(ImGui::GetCurrentWindow()), hovered, picked);
            if (!picked) rim.w = 0.45f;
            // 3 px, inside the item: its size does not change. AddRect draws its line half a pixel further in.
            const ImVec2 lo = ImGui::GetItemRectMin(), hi = ImGui::GetItemRectMax();
            ImGui::GetWindowDrawList()->AddRect(ImVec2(lo.x + 1, lo.y + 1), ImVec2(hi.x - 1, hi.y - 1), ImGui::GetColorU32(rim), 0.0f,
                                                0, 3.0f);
        }
    }
    if (clicked && n < maxEvents) {
        UIEvent_C& e = events[n++];
        e = {};
        e.type = EVT_BUTTON_CLICKED;
        e.id = c.id;
    }
    return n;
}

}  // namespace UiUpload
