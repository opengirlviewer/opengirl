#pragma once
// ===========================================================================
// [UMA-DEVTYPE] host-atlas UMA decision, as a pure function (lane-ALPHA 2026-10-29). Header-only so
// engine/tests/host_atlas_uma_policy_test.cpp drives the same decision hostAtlasDetectUmaMemoryType runs,
// without a device or the Vulkan headers.
//
// THE BUG IT CLOSES (memory/lanes/lane-ALPHA_GPU_LIMITS_AUDIT_2026-10-29.md item 5, Envy ruling E80993C4
// item 1): the warm tier ran UMA_UNIFIED on ANY device exposing a DEVICE_LOCAL+HOST_VISIBLE memory type on a
// heap of >= 2 GB. The size test assumed that type only sits on a ~256 MB BAR window on a discrete card. With
// resizable BAR on (the default on many current PCs) a discrete card exposes it on its WHOLE VRAM heap, so it
// passed and was run as UMA: demote/promote became metadata-only and the "warm" tier never left VRAM.
//
// THE RULE: UMA iff the size test passes (UNCHANGED) AND deviceType == INTEGRATED_GPU. The size test stays a
// REQUIREMENT, not a print: BoxName's Radeon 680M is integrated, but its only DEVICE_LOCAL+HOST_VISIBLE types sit on
// a 0.25 GB heap (memory/session_42_s4_amd_p2_memorytype_enumeration.md:27-47), so master runs it DISCRETE_SEPARATE,
// and a 2 GB + 512 MB host atlas cannot live there. For every integrated device the answer therefore equals
// master's by construction; the only outcome that moves is a non-integrated device passing the size test
// (resizable BAR, virtual/CPU/other types) -> DISCRETE_SEPARATE. Opt-out OPENGIRL_HOST_ATLAS_UMA_DEVTYPE=0 =
// master's size-only rule.
// ===========================================================================
#include <cstdint>

namespace umapolicy {

// Plain mirrors of the Vulkan fields the decision reads (values from the Vulkan spec; host_atlas.cpp
// static_asserts each one against the real enum, so a mismatch is a build error, not a silent wrong class).
inline constexpr uint32_t kDeviceLocalBit     = 0x1u;   // VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT
inline constexpr uint32_t kHostVisibleBit     = 0x2u;   // VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT
inline constexpr uint32_t kDeviceTypeIntegrated = 1u;   // VK_PHYSICAL_DEVICE_TYPE_INTEGRATED_GPU

// The size test's floor, unchanged from master (host_atlas.cpp MIN_HEAP_BYTES).
inline constexpr uint64_t kMinHeapBytes = 2ull * 1024ull * 1024ull * 1024ull;

struct MemType { uint32_t propertyFlags; uint32_t heapIndex; };

struct Decision {
    uint32_t typeIdx      = UINT32_MAX;  // the UMA memory type, UINT32_MAX = none (DISCRETE_SEPARATE)
    uint64_t heapBytes    = 0;           // its heap size, 0 = none
    bool     sizeEligible = false;       // the size test found a type (master's answer = UMA)
    bool     devTypeRefused = false;     // the size test passed but the device is not integrated
    bool     uma          = false;
};

// `devTypeOn` = the [UMA-DEVTYPE] rule (default); false = master's size-only rule.
inline Decision decide(const MemType* types, uint32_t typeCount,
                       const uint64_t* heapSizes, uint32_t heapCount,
                       uint32_t deviceType, bool devTypeOn) {
    constexpr uint32_t kRequired = kDeviceLocalBit | kHostVisibleBit;
    Decision d;
    for (uint32_t i = 0; i < typeCount; ++i) {
        const MemType& t = types[i];
        if ((t.propertyFlags & kRequired) != kRequired) continue;
        if (t.heapIndex >= heapCount) continue;
        const uint64_t heapBytes = heapSizes[t.heapIndex];
        if (heapBytes < kMinHeapBytes) continue;
        if (heapBytes > d.heapBytes) {   // prefer the larger heap if several are eligible (master's max-by-heap)
            d.typeIdx   = i;
            d.heapBytes = heapBytes;
        }
    }
    d.sizeEligible = d.typeIdx != UINT32_MAX;
    if (d.sizeEligible && devTypeOn && deviceType != kDeviceTypeIntegrated) {
        d.devTypeRefused = true;
        d.typeIdx   = UINT32_MAX;
        d.heapBytes = 0;
    }
    d.uma = d.typeIdx != UINT32_MAX;
    return d;
}

}  // namespace umapolicy
