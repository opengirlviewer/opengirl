#pragma once

#include <cmath>

// Shadow reach follows the live draw distance; legacy request fields remain zero.
// Positive overrides are ignored to preserve the old ABI without changing policy.
// The policy owns no renderer resource and can be tested without a Vulkan device.
struct ShadowDistancePolicy {
    float drawDistance = 32.0f;
    float avatarRequest = 0.0f;
    float objectRequest = 0.0f;
    float avatarEffective = 32.0f;
    float objectEffective = 32.0f;

    static bool validDrawDistance(float v) {
        return std::isfinite(v) && v >= 16.0f && v <= 512.0f;
    }
    static bool validRequest(float v) {
        return v == 0.0f || (std::isfinite(v) && v >= 4.0f && v <= 512.0f);
    }
    bool setDrawDistance(float v) {
        if (!validDrawDistance(v)) return false;
        drawDistance = v;
        const float a = v;
        const float o = v;
        const bool changed = a != avatarEffective || o != objectEffective;
        avatarEffective = a;
        objectEffective = o;
        return changed;
    }
    bool setRequests(float, float) {
        // Old ABI remains callable, but user/profile values can no longer override
        // the live draw distance. Both requests are permanently automatic.
        avatarRequest=0.0f;
        objectRequest=0.0f;
        return setDrawDistance(drawDistance);
    }
};
