// ui_upload_widgets.h -- what a window needs that shows pictures the viewer draws itself and lets the user turn something
// with the mouse (lane-UPLOAD 2026-12-22; made for the mesh uploader's window, any window may use it). The switch in
// renderer_submit_ui (renderer_c_api.cpp) has one line for each:
//   metresSlider    UI_SLIDER_FLOAT with f[3] = 3: metres, from 1 mm on, logarithmic, without steps and without a number
//   dragArea        UI_DRAG_AREA -> EVT_DRAG_AREA (how far the mouse went, the wheel) and EVT_BUTTON_DOUBLE_CLICKED
//   picture         UI_PICTURE: a picture at the cursor, so it scrolls and clips with its window (UI_DRAW_IMAGE does not)
//   pictureButton   UI_PICTURE_BUTTON -> EVT_BUTTON_CLICKED
// and the pictures themselves are renderer_ui_picture_set / renderer_ui_picture_clear: pictureSet / pictureClear.
//
// PIN_RENDER: everything here runs on the thread that owns the ImGui context (hs-render), like renderer_submit_ui.
// Selftest: engine/tests/ui_upload_widgets_selftest.cpp (real ImGui frames; no Vulkan, no window).
#pragma once
#include "renderer_c_api.h"
#include "vendor/imgui/imgui.h"
#include <cstdint>

namespace UiUpload {

// Each takes its command, puts its events behind events[n] (never past maxEvents) and returns the new n.
uint32_t metresSlider(const UICommand_C& c, UIEvent_C* events, uint32_t n, uint32_t maxEvents);
uint32_t dragArea(const UICommand_C& c, UIEvent_C* events, uint32_t n, uint32_t maxEvents);
void     picture(const UICommand_C& c);
uint32_t pictureButton(const UICommand_C& c, UIEvent_C* events, uint32_t n, uint32_t maxEvents);

constexpr uint32_t kPictureSlots   = 24;
constexpr uint32_t kPictureMaxSide = 4096;   // pixels
bool pictureSet(uint32_t slot, uint32_t width, uint32_t height, const void* rgba);
void pictureClear(uint32_t slot);

// Our pictures stand in ImGui's one list of textures, next to the font atlas. UniqueID is for printing only: ImGui numbers the
// atlas from 1 up and leaves the rest at 0, ours are negative, so that the [UI-atlas] witness can tell them apart.
inline bool isPicture(const ImTextureData* t)   { return t->UniqueID < 0; }
inline int  pictureSlot(const ImTextureData* t) { return -1 - t->UniqueID; }

}  // namespace UiUpload
