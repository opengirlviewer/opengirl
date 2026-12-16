// blink_catcher.h — BLINK-CATCHER: a rolling ring of low-res frame screenshots that
// freezes and dumps to the Desktop on one keypress, plus one full-resolution trigger frame,
// so the owner's eyes can be anchored
// to exact frame numbers ("frames 1479-1483, these objects blink") and a later agent can
// re-run the deterministic replay to those frames with cull/eviction instruments open.
//
// Design + PIN classes: _BLINKCATCHER_DESIGN_2026-08-17.md
//
// Default-ON (both replay and live). OPENGIRL_BLINK=0 is the NEGCTL kill.
#pragma once

#include <vulkan/vulkan.h>
#include <cstdint>

namespace blink {

// True if the recorder is armed. Reads OPENGIRL_BLINK once, caches. When false every
// entry point below is a no-op that allocates nothing and records nothing.
bool Enabled();

// Publish the HASKELL render-loop frame counter — the operator-visible `f=N` that every
// witness line, the perf CSV and replay_bench.ps1 all speak. The dump is stamped with
// THIS number, not the engine's, so the frames it names are replayable. FREE (one store).
void SetHaskellFrame(uint64_t f);
uint64_t CurrentFrame();

struct FrameHook {
    VkDevice         device         = VK_NULL_HANDLE;
    VkPhysicalDevice physicalDevice = VK_NULL_HANDLE;
    VkCommandBuffer  cmd            = VK_NULL_HANDLE;
    VkImage          srcImage       = VK_NULL_HANDLE;  // swapchain image, in PRESENT_SRC_KHR
    VkFormat         srcFormat      = VK_FORMAT_UNDEFINED;
    VkExtent2D       srcExtent      = {0, 0};
    uint32_t         slot           = 0;               // _currentFrame (frame-in-flight slot)
    uint64_t         engineFrame    = 0;               // engineFrameCount(), for cross-reference
};

// PIN_RENDER. Call at the TOP of the engine frame (VulkanEngine::beginFrame), on the
// Haskell render thread, immediately before the ImGui NewFrame that will burn the number
// into the image. Snapshots the current Haskell frame for this slot.
//
// This exists because RecordFrame runs on the ENGINE thread at submit time, which with
// _engineThreadDepth==2 is up to one Haskell iteration LATER than the content it captures:
// stamping the live counter there labelled every image +1 (witnessed 2026-08-17 --
// blink_...1149.bmp carried an overlay reading f=1148) and aliased ~1 frame per 100 into a
// duplicate stamp. The latch makes the filename, the manifest and the burned-in overlay all
// name the same frame -- which is the entire point of the tool.
void LatchFrame(uint32_t slot);

// PIN_RENDER. Call AFTER the swapchain COLOR_ATTACHMENT -> PRESENT_SRC transition and
// BEFORE vkEndCommandBuffer. Harvests the previous capture that used this slot (its fence
// was already waited in prepareFrame, so it is provably complete — no added sync), then
// records this frame's low-res blit. Also polls the dump key and, only on an accepted trigger,
// records one native-resolution detail copy without changing the low-res ring path.
void RecordFrame(const FrameHook& h);

// PIN_RENDER. Call between ImGui::NewFrame() and ImGui::Render(). Draws the burned-in
// frame number on the foreground draw list, so it lands inside the captured image.
void DrawOverlay();

// ── ARM LABEL (owner ask, 2026-08-17, live) ──────────────────────────────────────────
// The owner gates A/B arms from the screen in seconds, and cannot tell arms apart by
// looking. On 2026-08-17 he reported "the lamp is oscillating again" on what was in fact
// the NEGCTL arm — correct behaviour, but an hour of his eyes was nearly spent on it.
// Draws one line naming every non-default arm. Silent when everything is default, so it
// never clutters a normal session; visible on EVERY experiment leg without being asked for.
void DrawArmLabel();

// Release Vulkan objects. Safe to call with a live device only.
void Shutdown(VkDevice device);

} // namespace blink
