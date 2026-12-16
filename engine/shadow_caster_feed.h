#pragma once

#include <algorithm>
#include <cmath>
#include <cstdint>
#include <vector>

// CPU-only shadow producer admission. The renderer must not treat an incomplete
// ticket as complete coverage; material/geometry handles are resolved separately.
namespace shadow_feed {
enum class Kind : uint8_t { StaticMesh, Procedural, Skinned };
enum Gap : uint32_t {
    None = 0, InvalidSource = 1u << 0, Capacity = 1u << 1,
    MissingGeometry = 1u << 2, MissingPose = 1u << 3,
    SourceChanged = 1u << 4, MissingMaterial = 1u << 5
};
struct Source {
    uint32_t lid = 0;
    uint8_t fullId[16]{};
    uint8_t meshId[16]{};
    Kind kind = Kind::Procedural;
    float x = 0, y = 0, z = 0, radius = 0;
    uint32_t paletteId = 0;
    uint64_t materialGeneration = 0;
};
struct Ticket {
    uint64_t sceneGeneration = 0;
    uint64_t transformGeneration = 0;
    uint64_t poseGeneration = 0;
    float reach = 0;
    uint32_t gaps = None;
    uint32_t scanned = 0, selected = 0, outOfRange = 0;
    std::vector<Source> sources;
    bool complete() const { return gaps == None; }
};
inline bool castsSkinnedShadowLayer(uint32_t layer) { return layer == 0; }
inline bool castsStaticShadowLayer(uint32_t layer, bool alphaShadowOn) {
    return layer == 0 || (alphaShadowOn && layer == 1);
}
inline bool intersectsReach(float cx, float cy, float cz,
                            float reach, const Source& s) {
    if (!std::isfinite(reach) || reach <= 0 || !std::isfinite(s.radius) ||
        s.radius < 0 || !std::isfinite(s.x) || !std::isfinite(s.y) ||
        !std::isfinite(s.z)) return false;
    const double dx = double(s.x) - cx, dy = double(s.y) - cy,
                 dz = double(s.z) - cz;
    const double limit = double(reach) + s.radius;
    return dx*dx + dy*dy + dz*dz <= limit*limit;
}
inline bool append(Ticket& t, const Source& s, float cx, float cy, float cz,
                   size_t maximum) {
    ++t.scanned;
    if (s.lid == 0 || !std::isfinite(s.radius) || s.radius < 0 ||
        !std::isfinite(s.x) || !std::isfinite(s.y) || !std::isfinite(s.z) ||
        !std::isfinite(cx) || !std::isfinite(cy) || !std::isfinite(cz) ||
        !std::isfinite(t.reach) || t.reach <= 0) {
        t.gaps |= InvalidSource; return false;
    }
    if (!intersectsReach(cx, cy, cz, t.reach, s)) {
        ++t.outOfRange; return false;
    }
    if (t.sources.size() >= maximum) { t.gaps |= Capacity; return false; }
    t.sources.push_back(s);
    ++t.selected;
    return true;
}
inline bool validate(const Ticket& t, uint64_t scene, uint64_t transform,
                     uint64_t pose) {
    return t.complete() && t.sceneGeneration == scene &&
           t.transformGeneration == transform && t.poseGeneration == pose &&
           t.selected == t.sources.size();
}
} // namespace shadow_feed
