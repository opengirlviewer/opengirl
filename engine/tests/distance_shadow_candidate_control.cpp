#include "distance_shadow_candidate.h"
#include <cassert>
#include <cmath>
#include <cstdio>

using namespace distance_shadow;

static void close(float got, float expected, float eps = 0.02f) {
    if (std::abs(got-expected) > eps) {
        std::fprintf(stderr, "expected %.5f got %.5f\n", expected, got);
        std::abort();
    }
}
static bool inside(const Clip& c) {
    return std::abs(c.x)<1.0f && std::abs(c.y)<1.0f && c.z>=0.0f && c.z<=1.0f;
}
int main() {
    const Vec3 camera{10000.0f, 2002.0f, -5000.0f};
    // The shipping static/skinned caster radius is 24m. This is the failing
    // baseline even before the near map's projected 8% edge dissolution.
    const Vec3 receiver{camera.x+25.0f,camera.y,camera.z};
    assert(25.0f*25.0f > 24.0f*24.0f);
    const Vec3 baseCenter{std::round(camera.x/24.0f)*24.0f,
                          std::round(camera.y/24.0f)*24.0f,
                          std::round(camera.z/24.0f)*24.0f};
    const Mat4 baseVP=mat4Ortho(-48,48,-48,48,0.1f,250)
                    *mat4LookAt(baseCenter+Vec3{0,1,0}*100.0f,baseCenter,{0,1,0});
    const Vec3 baselineRight{baseVP.m[0],baseVP.m[4],baseVP.m[8]};
    assert(length(baselineRight)==0.0f); // source lookAt is polar-degenerate

    auto near = build(camera,{0,1,0},false,2048);
    auto far = build(camera,{0,1,0},true,2048);
    assert(inside(project(near,camera)));
    assert(inside(project(far,receiver)));
    std::printf("baseline caster cap 24m rejects receiver at 25m; candidate near texel %.6fm, far %.6fm\n",2*kNearHalf/2048.0f,2*kFarHalf/2048.0f);
    const Vec3 remote{camera.x+150.0f,camera.y,camera.z};
    assert(!inside(project(near,remote)));
    assert(inside(project(far,remote)));
    assert(coverage(project(far,remote))>0.99f);
    close(2*kNearHalf/2048.0f, 0.046875f, 1e-6f);
    close(2*kFarHalf/2048.0f, 0.375f, 1e-6f);

    // No hard lit line at near split; far PCF carries the shadow all the way
    // across the near map edge. At the far edge, fade gently to fully lit.
    for (float x=30.0f; x<65.0f; x+=0.25f) {
        Vec3 a{camera.x+x,camera.y,camera.z};
        Vec3 b{camera.x+x+0.25f,camera.y,camera.z};
        float va=combine(1.0f,1.0f,project(near,a),project(far,a));
        float vb=combine(1.0f,1.0f,project(near,b),project(far,b));
        assert(std::abs(va-vb)<0.03f);
        assert(va>0.99f);
    }
    // Translation and altitude are relative to the camera. Candidate far
    // receiver remains covered at both ground and elevated TestVenue-like levels.
    for (Vec3 c : {Vec3{0,0,0}, Vec3{-2000,0,3000},
                   Vec3{10000,2002,-5000}, Vec3{10000,2102,-5000}}) {
        auto p=build(c,{0.2f,0.95f,0.24f},true,2048);
        assert(inside(project(p,{c.x+100,c.y+10,c.z})));
        assert(inside(project(p,{c.x-100,c.y-10,c.z})));
    }
    // Live draw-distance changes must retain far receivers through the 8% fade.
    for (float reach : {16.0f,128.0f,512.0f}) {
        auto p=build(camera,{0.3f,0.8f,-0.5f},true,2048,reach);
        for (Vec3 direction : {Vec3{1,0,0},Vec3{-1,0,0},
                               Vec3{0,0,1},Vec3{0,0,-1}}) {
            Vec3 target=camera+direction*(reach-1.0f);
            assert(inside(project(p,target)));
            assert(coverage(project(p,target))>0.0f);
        }
    }
    // Vertical, tilted and near-polar light directions need finite bases.
    for (Vec3 sun : {Vec3{0,1,0},Vec3{0,-1,0},
                     Vec3{0.001f,1,0},Vec3{0.3f,0.8f,-0.5f}}) {
        auto p=build(camera,sun,true,2048);
        for (float f : p.vp.m) assert(std::isfinite(f));
        assert(inside(project(p,camera)));
    }
    // Cached VP is reused until BOTH maps are redrawn; otherwise their
    // projected lookup and depth contents diverge (integration requirement).
    auto moved=build({camera.x+0.5f,camera.y,camera.z},{0,1,0},true,2048);
    assert(inside(project(far,remote)));
    assert(inside(project(moved,remote)));
    std::puts("distance-shadow geometry controls: PASS");
}
