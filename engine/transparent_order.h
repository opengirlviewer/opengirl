#pragma once

#include "renderer_types.h"

// Pure transparent-order contract shared by production and the G2B-D witness.
// The key deliberately contains no material classification: legacy and PBR
// BLEND draws occupy one order and differ only in the fields already shipped.
// mode 0 = historical distance-only retreat, 1 = ascending firstIndex
// calibration, 2 = shipped descending firstIndex. All other tie fields retain
// their existing ascending polarity.
inline bool transparentOrderLess(float distanceSquaredA, const DrawCommand& a,
                                 float distanceSquaredB, const DrawCommand& b,
                                 int mode) noexcept {
    if (distanceSquaredA != distanceSquaredB)
        return distanceSquaredA > distanceSquaredB;
    if (mode == 0) return false;
    if (a.indexBuffer != b.indexBuffer) return a.indexBuffer < b.indexBuffer;
    if (a.firstIndex != b.firstIndex)
        return mode == 2 ? (a.firstIndex > b.firstIndex)
                         : (a.firstIndex < b.firstIndex);
    if (a.indexCount != b.indexCount) return a.indexCount < b.indexCount;
    if (a.vertexBuffer != b.vertexBuffer) return a.vertexBuffer < b.vertexBuffer;
    if (a.firstVertex != b.firstVertex) return a.firstVertex < b.firstVertex;
    return a.material < b.material;
}
