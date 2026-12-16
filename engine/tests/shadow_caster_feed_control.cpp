#include "../shadow_caster_feed.h"
#include <cassert>
#include <cstdio>

int main() {
    using namespace shadow_feed;
    assert(castsSkinnedShadowLayer(0));
    assert(!castsSkinnedShadowLayer(1));
    assert(castsStaticShadowLayer(0, false));
    assert(!castsStaticShadowLayer(1, false));
    assert(castsStaticShadowLayer(1, true));
    Ticket t; t.sceneGeneration=7; t.transformGeneration=9;
    t.poseGeneration=11; t.reach=128;
    Source near{}; near.lid=1; near.x=30; near.radius=2;
    Source offCamera{}; offCamera.lid=2; offCamera.x=-90;
    offCamera.radius=3; offCamera.kind=Kind::Skinned; offCamera.paletteId=81;
    Source tooFar{}; tooFar.lid=3; tooFar.x=135; tooFar.radius=2;
    std::vector<Source> ordinaryVisible{near}; // forward camera excludes negative X
    assert(ordinaryVisible.size()==1 && ordinaryVisible[0].lid==1);
    assert(append(t,near,0,0,0,2));
    assert(append(t,offCamera,0,0,0,2)); // behind the camera still casts
    assert(!append(t,tooFar,0,0,0,2));
    assert(t.selected==2 && t.outOfRange==1 && t.complete());
    assert(ordinaryVisible.size()==1 && ordinaryVisible[0].lid==1);
    assert(validate(t,7,9,11));
    assert(!validate(t,7,10,11)); // moving caster invalidates the ticket
    assert(!validate(t,7,9,12)); // pose update invalidates the ticket
    Source cap=near; cap.lid=4;
    assert(!append(t,cap,0,0,0,2));
    assert((t.gaps&Capacity)!=0 && !t.complete());
    Ticket invalid; invalid.reach=128;
    Source nan=near; nan.x=__builtin_nanf("");
    assert(!append(invalid,nan,0,0,0,2));
    assert(invalid.outOfRange==0 && (invalid.gaps & InvalidSource));
    Ticket invalidCamera; invalidCamera.reach=128;
    assert(!append(invalidCamera,near,__builtin_nanf(""),0,0,2));
    assert(invalidCamera.outOfRange==0 && (invalidCamera.gaps & InvalidSource));
    std::puts("shadow_caster_feed_control PASS");
}
