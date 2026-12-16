#pragma once
//
// ============================================================================
// [VRAM-LEDGER] — every VkDeviceMemory this engine owns, attributed to the
// source line that asked for it. (2026-08-04, residaudit arc)
// ============================================================================
//
// WHY THIS EXISTS. The poolslack arc (merged a33efa43) split what the process
// holds on this 6GB card into three buckets and could only name two of them:
//
//     nonTex 3277MB = imgSlack 176 (5%) + atlasCmt 1792 (55%) + residual 1309 (40%)
//
// That 1309MB RESIDUAL is the largest unaudited block on the card, and it sits
// directly in front of two parked decisions: the texture-ledger re-fit (which
// needs to know the real headroom before eviction constants can be re-derived)
// and the storm kill. The candidates named in the war table — vb_manager's
// two-tier mesh cache, the 64MB staging slots, UBO/descriptor pools, the
// G-buffer/shadow/bloom attachments, the swapchain, driver overhead — were
// guesses. None of them were instrumented.
//
// HOW THIS DIFFERS FROM WRITING SIX MORE ACCESSORS. An accessor per subsystem
// gives a table that is only as complete as the list of subsystems you thought
// of, and a category you FORGET silently lands in "driver overhead" and makes
// the headline number wrong in the one direction that matters. This ledger is
// complete BY CONSTRUCTION instead: it interposes on the two Vulkan entry
// points through which device memory can enter or leave this process at all.
//
//     #define vkAllocateMemory(...)  -> slVramLedgerAlloc(..., __FILE__, __LINE__)
//     #define vkFreeMemory(...)      -> slVramLedgerFree(...)
//
// Any translation unit that includes this header has every one of its device
// allocations attributed, with no call-site edits and nothing to keep in sync.
// A file that does NOT include it keeps calling Vulkan directly and simply
// shows up inside the closing residual — the failure mode is "this category is
// unnamed", never "this category is double-counted or invented".
//
// ATTRIBUTION THROUGH THE CHOKEPOINTS. Four VulkanContext helpers
// (createVkBuffer / tryCreateVkBuffer / createImage / createCubemapImage) sit
// between most subsystems and the driver, so a naive __FILE__ would attribute
// the vertex atlas, every render target and every SSBO to the same four lines
// of vk_context.cpp. Those four take trailing `__builtin_FILE()` /
// `__builtin_LINE()` default arguments — evaluated at the CALL site, the same
// mechanism as std::source_location — and pass the caller's location down, so
// `createAtlas`'s 1536MB is billed to resource_manager.cpp, not to vk_context.
// Inside those helpers the real entry point is reached with the parenthesized
// form `(vkAllocateMemory)(...)`, which suppresses function-like macro
// expansion, so the allocation is recorded exactly once.
//
// WHAT IT COSTS. One linear scan over <=128 site records plus one hash-map
// insert or erase, per vkAllocateMemory / vkFreeMemory. Those calls are rare by
// design — the whole point of the image/buffer pools is that textures and
// meshes suballocate instead of allocating — so this is a few hundred map
// operations across a session, not a per-frame cost. Reporting is O(sites) and
// runs on the existing [TEX-AUDIT] 300-frame cadence.
//
// READ-ONLY WITH RESPECT TO EVERY POLICY. It records, it prints, it decides
// nothing. No threshold, no eviction, no admission, no residency decision reads
// any field of it. Removing it changes no behaviour.
//
// WHAT IT STRUCTURALLY CANNOT SEE, stated up front so the closing residual is
// read correctly. These are exactly the terms the residual is MADE of:
//   * SWAPCHAIN images — allocated by the driver inside vkCreateSwapchainKHR,
//     never surfaced as a VkDeviceMemory we own. Reported separately, computed
//     analytically from image count x extent x format.
//   * imgui's vendored backend — vendor/imgui/imgui_impl_vulkan.cpp does not
//     include this header (vendored code is left untouched on purpose). Its
//     font atlas plus per-frame vertex/index buffers are small and land in the
//     residual.
//   * DRIVER OVERHEAD — page tables, command-buffer backing, pipeline and
//     shader binaries, descriptor-pool backing store, and the driver's own
//     working set. This is the term the audit is trying to size, and it is
//     correct that it has no accessor: it is defined as what is left.
//
// This header is included FIRST in every translation unit it covers, so it must
// establish the same Vulkan configuration vk_context.h does — otherwise a file
// that expected the Win32 platform surface would get a vulkan.h without it and
// fail to compile for a reason that has nothing to do with this instrument.
#ifndef NOMINMAX
#define NOMINMAX
#endif
#ifndef VK_USE_PLATFORM_WIN32_KHR
#define VK_USE_PLATFORM_WIN32_KHR
#endif
#include <vulkan/vulkan.h>
#include <cstdint>

// ---------------------------------------------------------------------------
// Interposers. Declared BEFORE the macros so their own declarations are not
// rewritten; vulkan.h above is already included (and guarded), so the real
// prototypes are in scope and safe.
// ---------------------------------------------------------------------------

// Records the allocation, then forwards to the real vkAllocateMemory. On
// failure nothing is recorded and the driver's VkResult is returned unchanged,
// so every existing OOM / VK_CHECK path behaves exactly as before.
VkResult slVramLedgerAlloc(VkDevice device,
                           const VkMemoryAllocateInfo* pAllocateInfo,
                           const VkAllocationCallbacks* pAllocator,
                           VkDeviceMemory* pMemory,
                           const char* file, int line);

// Forgets the handle (crediting the free back to whichever site allocated it),
// then forwards to the real vkFreeMemory. VK_NULL_HANDLE is forwarded
// untouched, matching Vulkan's own no-op contract.
void slVramLedgerFree(VkDevice device,
                      VkDeviceMemory memory,
                      const VkAllocationCallbacks* pAllocator);

// Re-bills an already-recorded handle from the chokepoint that allocated it to
// the caller that asked for it. Called only by the four VulkanContext helpers.
void slVramLedgerReattribute(VkDeviceMemory memory, const char* file, int line);

// Supplies the VkPhysicalDeviceMemoryProperties used to classify each recorded
// memoryTypeIndex as DEVICE_LOCAL or not. Idempotent and cheap after the first
// call. There is deliberately no ordering requirement: allocations store their
// raw memoryTypeIndex and the DEVICE_LOCAL split is resolved at REPORT time, so
// an allocation made before this is bound is still classified correctly.
void slVramLedgerBindPhysicalDevice(VkPhysicalDevice phys);

// Records the swapchain's driver-side footprint, which never passes through
// vkAllocateMemory and would otherwise be invisible. Analytic:
// imageCount x width x height x bytesPerPixel.
void slVramLedgerNoteSwapchain(uint32_t imageCount, uint32_t width,
                               uint32_t height, VkFormat format);

// Prints [VRAM-LEDGER] / [VRAM-SITE] / [VRAM-CLOSE]. `driverUsedMB` is the
// lagged DXGI/VK_EXT_memory_budget sensor the eviction gates themselves read;
// passing the same vintage is what makes the closing arithmetic comparable to
// their behaviour. Read-only.
void slVramLedgerReport(float driverUsedMB, float driverBudgetMB, float texTrueMB);

// ---------------------------------------------------------------------------
// The interposition. Function-like macros, so only CALLS are rewritten — the
// declarations above, and every mention inside a comment or a string, are
// untouched. Use the parenthesized form `(vkAllocateMemory)(...)` to reach the
// real entry point from inside an interposer.
// ---------------------------------------------------------------------------
#define vkAllocateMemory(dev_, ai_, alloc_, pmem_) \
    slVramLedgerAlloc((dev_), (ai_), (alloc_), (pmem_), __FILE__, __LINE__)
#define vkFreeMemory(dev_, mem_, alloc_) \
    slVramLedgerFree((dev_), (mem_), (alloc_))

#include "diag_waits.h"   // [GI2 r8 DIAG, throwaway] blocking-call trace (OPENGIRL_LADDER_GPU_TRACE=1)
