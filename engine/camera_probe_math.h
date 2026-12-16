#pragma once
// CAMERA-WALL: dependency-free conservative sphere sweep against a solid OBB.
// Inflating the slabs over-approximates rounded corners, intentionally stopping early.
#include <algorithm>
#include <cmath>
#include <limits>

namespace camera_probe {
struct V3 { float x, y, z; };
struct Q { float x, y, z, w; };
inline V3 v3add(V3 a, V3 b) { return {a.x+b.x, a.y+b.y, a.z+b.z}; }
inline V3 v3scale(float s, V3 v) { return {s*v.x, s*v.y, s*v.z}; }
inline V3 v3cross(V3 a, V3 b) {
    return {a.y*b.z - a.z*b.y, a.z*b.x - a.x*b.z, a.x*b.y - a.y*b.x};
}
// Same LEFT-assoc Rodrigues body as scene_resolve.cpp; never right-assoc quatRotate.
inline V3 rotateVectorL(Q q, V3 v) {
    V3 u = {q.x, q.y, q.z};
    V3 uv  = v3cross(u, v);
    V3 uuv = v3cross(u, uv);
    return v3add(v3add(v, v3scale(2.0f * q.w, uv)), v3scale(2.0f, uuv));
}
inline float length2(V3 v) { return v.x*v.x + v.y*v.y + v.z*v.z; }
inline float sizeMetric(V3 s, int metric) {
    const float lo = std::min({s.x,s.y,s.z}), hi = std::max({s.x,s.y,s.z});
    switch (metric) {
    case 0: return lo;
    case 2: return hi;
    case 3: return std::sqrt(length2(s));
    default: return s.x+s.y+s.z-lo-hi;
    }
}
struct Hit {
    bool hit = false, originInside = false, endInside = false;
    float fraction = 1;
    V3 normal = {0,0,0};
};
inline Hit sweep(V3 a, V3 b, V3 center, Q q, V3 half, float radius) {
    const Q inv = {-q.x,-q.y,-q.z,q.w};
    const V3 av = rotateVectorL(inv, {a.x-center.x,a.y-center.y,a.z-center.z});
    const V3 dv = rotateVectorL(inv, {b.x-a.x,b.y-a.y,b.z-a.z});
    const float al[3] = {av.x,av.y,av.z}, dl[3] = {dv.x,dv.y,dv.z};
    const float h[3] = {half.x,half.y,half.z};
    const float H[3] = {half.x+radius,half.y+radius,half.z+radius};
    Hit out;
    out.originInside = true;
    out.endInside = true;
    for (int i=0;i<3;++i) {
        out.originInside &= std::abs(al[i]) <= h[i];
        out.endInside &= std::abs(al[i]+dl[i]) <= H[i];
    }
    float enter = -std::numeric_limits<float>::infinity();
    float leave = std::numeric_limits<float>::infinity();
    int face = 0;
    float sign = 1;
    for (int i=0;i<3;++i) {
        if (std::abs(dl[i]) < 1e-8f) {
            if (std::abs(al[i]) > H[i]) return out;
        } else {
            float t1 = (-H[i]-al[i])/dl[i], t2 = (H[i]-al[i])/dl[i];
            const float nearT = std::min(t1,t2);
            if (nearT > enter) { enter=nearT; face=i; sign=dl[i]>0 ? -1.f : 1.f; }
            leave = std::min(leave,std::max(t1,t2));
        }
    }
    if (enter > leave || leave < 0 || enter > 1) return out;
    if (enter <= 0) {
        face=0;
        for (int i=1;i<3;++i)
            if (H[i]-std::abs(al[i]) < H[face]-std::abs(al[face])) face=i;
        sign=al[face]<0 ? -1.f : 1.f;
        // Within the shell, but outside solid: an outward/tangent boom is free.
        if (!out.originInside && dl[face]*sign >= 0) return out;
        enter=0;
    }
    float n[3] = {0,0,0}; n[face]=sign;
    out.normal=rotateVectorL(q,{n[0],n[1],n[2]});
    out.hit=true;
    out.fraction=enter;
    return out;
}
} // namespace camera_probe
