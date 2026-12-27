# OpenGirl hooks in vendored ImGui

Inventory for Cottage production cfa38b19 and its initialization correction.
These are deliberate local hooks. Preserve their call-site scope when updating
ImGui; upstream replacement of these files must not silently remove them.
Line numbers below identify the cfa snapshot; function/anchor names are stable.

## imgui.cpp

- Include ../../ui_pick_theme.h beside imgui_internal.h (line 1216).
- RenderFrame Cottage branch (4021–4024): material behind eligible frame fills
  through UiPick::Paint, preserving ordinary ImGui frame behavior.
- CreateContext (4168): prepare the process-global Cottage field after
  Initialize, before any NewFrame. Its decoder temporarily selects Cottage
  and restores the caller's theme before returning, including exceptions.
  Context recreation reuses the completed field; theme switching does no bake.
- Window/child backdrop in RenderWindowDecorations (7530–7535): use
  IsChatHistory for vertical grain only on transcript children; call Paint.
  ##statsbar alone opts into Goth paper and original Cottage wood/cache key.
  Top-level ordinary windows then use WornFrame; children/popups do not.
- Title-bar backdrop (7552): Paint preserves the title material.
- Menu-bar backdrop (7561–7562): Cottage-only Paint, horizontal grain.
- RenderWindowTitleBarContents (7623–7624 and matching pop): Cottage cream
  title text via UiPick::Hex(CottageCream).
- NavUpdateCreateTabbingRequest (14760), 2026-12-21: `|| g.NavId == 0` in the choice of NavTabbingDir. Esc clears
  NavId and leaves NavCursorVisible set; Tab then looked for the item after one that isn't there and did nothing.
  Test: ui-command-loop-selftest, "after Esc, Tab shows the cursor again".

## imgui_widgets.cpp

- Include ../../ui_pick_theme.h for the entry-material hooks.
- InputTextEx adjacent-surface capture (4671): EntryAdjacentPanel(window).
- Multiline child creation (4701–4703): increment/decrement solidInputDepth
  around the internal child so text-entry backgrounds remain solid.
- Input frame (5618): EntryOutline uses the original parent, frame rectangle,
  adjacent material, hover and active state. Keep it inside the existing clip.
- ButtonEx: a disabled button is drawn solid with UiPick::GreyedButton() at the alpha from before BeginDisabled,
  same rectangle and label place; without a plate it takes TextDisabled. Other disabled widgets still fade.
- CloseButton: the X takes UiPick::MarkInk, so it stays readable on the hover plate.

## Upstream base (recorded 2026-11-05, lane-ALPHA)

The vendored files match upstream **docking 934c6a5f5ef2 .. aeaaee8090a7** (2026-02-25 .. 2026-03-09; the two
differ only in files not vendored here): 10 of the 15 vendored files have the same git blob at both. The 5 that
differ are the local changes listed in this file: imgui.cpp and imgui_widgets.cpp (above), imconfig.h and
the Vulkan backend (below).

## imconfig.h

- `#define IMGUI_USE_WCHAR32` (upstream ships it commented out), 2026-09-30: emoji above U+FFFF reach the
  font atlas (engine/overlay_system.cpp UI fonts).

## imgui_impl_vulkan.cpp / imgui_impl_vulkan.h (listed 2026-11-05; the changes predate this list)

- `.h`: two declarations after `ImGui_ImplVulkan_RenderDrawData`: `ImGui_ImplVulkan_GetDetachedState()` and
  `ImGui_ImplVulkan_RenderDrawDataDetached(state, draw_data, command_buffer, frame_slot, pipeline)` —
  context-detached replay: capture the backend state on the thread that owns the ImGui context, record the
  draw on another thread with an explicit frame-in-flight slot.
- `.cpp` (~210 lines after the upstream `RenderDrawData`): those two functions and their static helpers
  (`ImGui_ImplVulkan_Detached*`: memory type, error check, setup render state, create-or-resize buffer). The
  buffer helper is FAIL-CLOSED: on a create / allocate / bind failure it leaves the buffer and memory null with
  size 0 (the next frame retries) and the draw is skipped for that frame, instead of mapping a null pointer.
- `.cpp` `ImGui_ImplVulkan_AddTexture`, 2026-12-21: returns VK_NULL_HANDLE when the descriptor pool is full; writing
  the null set crashes the driver.
- `.cpp` `ImGui_ImplVulkan_DestroyDeviceObjects`: also destroys `bd->MainWindowRenderBuffers` (the detached
  path's per-slot buffers).

## misc/freetype/imgui_freetype.cpp / .h (added 2026-11-05, colour emoji)

- Vendored UNMODIFIED from the same upstream base (blobs 447afe25 / 85313699, identical at 934c6a5f and
  aeaaee80). `IMGUI_ENABLE_FREETYPE` is NOT defined: overlay_system.cpp sets this loader as the atlas loader
  and names stb_truetype on every font source except Segoe UI Emoji (a per-source loader with its own
  LoaderInit is unsupported, imgui_draw.cpp:3085). FreeType itself: engine/vendor/freetype/OPENGIRL_VENDOR.md.

## Upgrade checks

Inventory with git grep -n -e UiPick -e ui_pick_theme -e OpenGirl -- engine/vendor/imgui.
Review any added/removed call, not just compilation. Run material/cache/contrast,
pre-first-frame initialization and entry-outline CPU controls. Require unchanged
Goth/Baby native images and a zero-pixel Cottage status crop against the accepted
baseline. Separately review large Cottage panels and both transcript directions.
The original WoodField, original Field() and Goth expression are preserved.
No synthetic fixture belongs in the shipping branch or kit.
