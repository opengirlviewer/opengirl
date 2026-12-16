// Standalone CAMERA-WALL regression/ABI fixture, linked to the freshly built DLL.
#include "camera_probe_math.h"
#include "scene_object_manager.h"
#include <cstdio>
#include <cstdlib>
#include <cmath>

static int checks = 0;
static void check(bool ok, const char* what) {
    ++checks;
    if (!ok) { std::fprintf(stderr,"CAMERA-PROBE FAIL: %s\n",what); std::exit(1); }
}
static bool near(float a,float b) { return std::abs(a-b)<1e-4f; }
static CSceneObject prim(uint32_t id,float x,float y,float z,float sx,float sy,float sz) {
    CSceneObject o{}; o.localId=id; o.fullId[0]=static_cast<uint8_t>(id);
    o.pcode=9; o.posX=x; o.posY=y; o.posZ=z; o.rotW=1;
    o.scaleX=sx; o.scaleY=sy; o.scaleZ=sz;
    return o;
}
static CameraProbeParams params{.2f,1.f,.1f,1,0,1};
static CameraProbeResult probe(camera_probe::V3 a,camera_probe::V3 b) {
    const float ae[3]={-a.y,a.z,-a.x}, be[3]={-b.y,b.z,-b.x};
    CameraProbeResult out{};
    check(scene_camera_probe(ae,be,&params,&out)==1,"valid FFI call");
    return out;
}
int main() {
    using namespace camera_probe;
    const Q identity{0,0,0,1};
    auto h=sweep({0,0,0},{10,0,0},{5,0,0},identity,{.5f,3,3},.3f);
    check(h.hit && near(h.fraction,.42f) && near(h.normal.x,-1),"flat wall exact standoff");
    h=sweep({0,0,0},{10,0,0},{5,0,0},identity,{.05f,3,3},.3f);
    check(h.hit && near(h.fraction,.465f),"thin fence sphere sweep");
    h=sweep({0,0,0},{10,0,0},{0,0,0},identity,{1,1,1},.3f);
    check(h.hit && h.originInside && h.fraction==0,"solid containment");
    h=sweep({1.2f,0,0},{4,0,0},{0,0,0},identity,{1,3,3},.3f);
    check(!h.hit && !h.originInside,"shell outward is clear");
    h=sweep({1.2f,0,0},{1.2f,2,0},{0,0,0},identity,{1,3,3},.3f);
    check(!h.hit,"shell tangent is clear");
    h=sweep({1.2f,0,0},{-4,0,0},{0,0,0},identity,{1,3,3},.3f);
    check(h.hit && !h.originInside && h.fraction==0,"shell inward blocks");
    // 90-degree rotation around Z turns the short local X side into world Y.
    const float s=std::sqrt(.5f);
    h=sweep({0,0,0},{0,10,0},{0,5,0},{0,0,s,s},{.5f,3,3},.3f);
    check(h.hit && near(h.fraction,.42f) && near(h.normal.y,-1),"rotated OBB conjugate");
    h=sweep({0,1.29f,1.29f},{10,1.29f,1.29f},{5,0,0},identity,{1,1,1},.3f);
    check(h.hit,"inflated corner over-approximation is conservative");
    check(near(sizeMetric({.1f,1.2f,3},1),1.2f),"mid-axis fence admission");
    check(near(sizeMetric({.1f,.1f,3},1),.1f),"mid-axis pole exclusion");
    scene_clear(); scene_camera_probe_set_draw_distance(32);
    auto wall=prim(1,5,0,0,.1f,4,4); scene_insert(&wall);
    auto r=probe({0,0,0},{10,0,0});
    check(r.hit && r.hitLocalId==1 && near(r.allowedDist,4.65f),"real engine wall + 24/36 byte ABI");
    check(near(r.hitPointZ,-4.65f) && near(r.hitNormalZ,1),"engine-space result point and normal");
    wall.updateFlags=0x400; scene_insert(&wall);
    check(!probe({0,0,0},{10,0,0}).hit,"phantom 0x400 passes through");
    wall.updateFlags=0x10; scene_insert(&wall);
    check(probe({0,0,0},{10,0,0}).hit,"ANY_OWNER 0x10 still collides");
    auto second=prim(2,7,0,0,1,4,4); scene_insert(&second);
    check(probe({0,0,0},{10,0,0}).hitLocalId==1,"only first stacked occluder");
    params.flags=0;
    check(!probe({0,0,0},{10,0,0}).hit,"occlusion off permits clear endpoint beyond wall");
    check(probe({0,0,0},{5,0,0}).hit,"occlusion off still blocks endpoint penetration");
    params.flags=1;
    scene_clear(); wall.pcode=47; wall.updateFlags=0; scene_insert(&wall);
    second.parentId=1; second.posX=0; scene_insert(&second);
    auto grandchild=prim(3,0,0,0,4,4,4); grandchild.parentId=2; scene_insert(&grandchild);
    check(!probe({0,0,0},{10,0,0}).hit,"all avatar/attachment descendants excluded");
    scene_clear(); auto root=prim(4,25,0,0,.1f,.1f,.1f); root.rotZ=s; root.rotW=s; scene_insert(&root);
    auto child=prim(5,0,20,0,4,.1f,4); child.parentId=4; scene_insert(&child);
    r=probe({0,0,0},{10,0,0});
    check(r.hitLocalId==5 && near(r.allowedDist,4.65f),"distant root + rotated near child, independent of frustum");
    scene_camera_probe_set_draw_distance(16);
    check(!probe({0,0,0},{10,0,0}).hit,"runtime draw-distance admission");
    scene_clear(); auto giant=prim(6,40,0,0,80,4,4); scene_insert(&giant);
    check(probe({.1f,0,0},{10,0,0}).originInside,"root half-extent admission retained");
    check(probe({.1f,0,0},{.1f,0,0}).originInside,"zero-length boom still reports solid containment");
    scene_clear(); auto small=prim(7,5,0,0,.1f,.1f,3); scene_insert(&small);
    check(!probe({0,0,0},{10,0,0}).hit,"size threshold filters skinny pole");
    params.sizeMetric=2;
    check(probe({0,0,0},{10,0,0}).hit,"live max-axis knob admits pole");
    params.minObstacle=3;
    check(!probe({0,0,0},{10,0,0}).hit,"threshold strictly larger than 1 metre / runtime value");
    check(scene_camera_probe(nullptr,nullptr,nullptr,nullptr)==0,"bad args rejected");
    // Low enclosed room: default 15-degree orbit + 0.75m bias heads into
    // the ceiling clearance shell, although the focus is outside the solid.
    scene_clear(); params={.2f,1.f,.1f,1,0,1};
    auto ceiling=prim(20,0,0,2,12,12,1.2f); scene_insert(&ceiling);
    auto floor=prim(21,0,0,-.8f,12,12,1.2f); scene_insert(&floor);
    auto rear=prim(22,4,0,1,1.2f,12,4); scene_insert(&rear);
    const V3 eye{0,0,1.2f}, raised{2.897777f,0,2.726457f};
    auto jam=probe(eye,raised);
    // 2026-09-13: ceiling undersides (SL-space normal pointing down) never
    // shorten the boom; the raised boom into the ceiling shell is now clear.
    check(!jam.hit && !jam.originInside && jam.allowedDist>3.2f,
          "low ceiling underside is ignored: raised boom stays clear");
    auto lowered=probe(eye,{3.275f,0,1.2f});
    check(lowered.allowedDist>3 && !lowered.originInside,
          "same enclosed room has usable horizontal boom");
    auto solid=probe({0,0,1.5f},{3,0,1.5f});
    check(solid.originInside && near(solid.allowedDist,3),"containment is reported but no longer zeroes the boom (room prim)");
    std::printf("LOW-CEILING REPRO: raised=%.3fm inside=%u normalY=%.1f lowered=%.3fm solidInside=%u\n",
        jam.allowedDist,unsigned(jam.originInside),jam.hitNormalY,
        lowered.allowedDist,unsigned(solid.originInside));
    scene_clear();
    std::printf("CAMERA-PROBE: PASS (%d checks)\n",checks);
}
