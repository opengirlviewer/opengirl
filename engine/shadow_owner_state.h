#pragma once
#include <cstdint>

// Allocation/content-owner side of a shadow ticket. The Vulkan handle stays
// live while pinned, including after its caller requests destruction. The
// ResourceManager applies the deferred destroy on the last successful release.
struct ShadowOwnerState {
    uint32_t pins=0;
    bool destroyPending=false;
    bool destroyGpuIdle=false;
    bool pin() {
        if (destroyPending || pins==UINT32_MAX) return false;
        ++pins; return true;
    }
    bool requestDestroy(bool gpuIdle) {
        if (!pins) return false;
        destroyGpuIdle=destroyPending ? (destroyGpuIdle && gpuIdle) : gpuIdle;
        destroyPending=true; return true;
    }
    bool release(bool& gpuIdle) {
        if (!pins) return false;
        --pins;
        if (pins || !destroyPending) return false;
        gpuIdle=destroyGpuIdle;
        destroyPending=false; return true;
    }
};
