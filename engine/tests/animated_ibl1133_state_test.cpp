
#include "../reflection_probe_state.h"
#include <cassert>
#include <cstdio>
#include "../texture_atlas_material.h"
using namespace rp977;
static void finish(State& s,const Ticket& t) {for(unsigned f=0;f<6;++f)assert(s.face(t,f));assert(s.complete(t,true,true));}
static State initialized() {
 State s;assert(s.reset(1)==0);RP977Probe p{};p.size=sizeof(p);p.version=1;
 p.sceneEpoch=1;p.objectGeneration=1;p.sourceRevision=1;p.localID=44;p.uuid[0]=7;p.radius=30;p.shape=RP977_STATIC_SPHERE;
 assert(s.upsert(p)==0);RP977Publication c{};c.size=sizeof(c);c.version=1;c.sceneEpoch=1;c.publication=1;
 assert(s.commit(c)==0);return s;
}
int main(){

 MaterialParams source{};source.isPBR=true;
 assert(textureAtlasMaterialSupported(source));
 MaterialParams captured=source;applyTextureAtlasUV(captured,source,5);
 assert(captured.uvTransform[3].scale[0]==.25f);
 const auto frozen=captured;
 applyTextureAtlasUV(captured,source,15);
 assert(frozen.uvTransform[3].offset[0]!=captured.uvTransform[3].offset[0]);
 assert(source.uvTransform[3].scale[0]==1.f);
 applyTextureAtlasUV(captured,source,-1);
 assert(captured.uvTransform[3].scale[0]==1.f);
 source.uvTransform[3].rotation=.1f;assert(!textureAtlasMaterialSupported(source));
 auto s=initialized();Ticket a,b;
 assert(s.begin(0,a));finish(s,a);assert(!s.begin(0,b)); // unchanged static, default path
 s.observeAnimation(0,11,1);assert(s.begin(0,a,1000000000));assert(a.animationPhase==1);
 s.observeAnimation(0,11,2);s.observeAnimation(0,11,3);
 assert(s.current(a));assert(!s.begin(0,b,1900000000)); // no overlap, latest pending
 finish(s,a);assert(s.entries()[0].state==RP977_PENDING);
 assert(s.entries()[0].readyAnimationPhase==1);
 assert(!s.begin(0,b,1499999999));assert(s.begin(0,b,1500000000));assert(b.animationPhase==3);
 for(unsigned f=0;f<5;++f)assert(s.face(b,f));assert(!s.complete(b,true,true));
 assert(s.face(b,5));assert(!s.complete(b,false,true));assert(!s.complete(b,true,false));
 assert(s.complete(b,true,true));
 s.observeAnimation(0,11,4);assert(s.begin(0,a,2000000000));
 s.observeAnimation(0,0,0);assert(!s.current(a));assert(s.entries()[0].readyGeneration==0);
 assert(!s.begin(0,b,2499999999));assert(s.begin(0,b,2500000000));finish(s,b);
 s.observeAnimation(0,12,1);assert(s.begin(0,a,3000000000));
 s.nativeRefresh();assert(!s.current(a));assert(!s.begin(0,b,3499999999));assert(s.begin(0,b,3500000000));
 RP977Key k{};k.size=sizeof(k);k.version=1;k.sceneEpoch=1;k.objectGeneration=1;k.uuid[0]=7;
 assert(s.remove(k)==0);assert(!s.current(b));assert(s.entries()[0].readyGeneration==0);
 assert(!s.begin(0,a,4000000000));assert(s.reset(2)==0);assert(!s.current(b));
 auto t=initialized();t.observeAnimation(0,5,1);
 uint64_t admissions=0;
 for(uint64_t ns=1000000000;ns<11000000000ull;ns+=10000000) {
  t.observeAnimation(0,5,ns);if(t.begin(0,a,ns)){++admissions;finish(t,a);}
 }
 assert(admissions==20); // 1000 observations, exactly 2Hz over ten seconds
 auto u=initialized();u.observeAnimation(0,8,1);assert(u.begin(0,a,1000000000));
 finish(u,a);u.observeAnimation(0,8,2);assert(!u.begin(0,b,900000000)); // clock reversal
 std::puts("PASS static/coalescing/midflight/500ms/partial/filter/fence/clear/resource/delete/reset/cap/clock");
}
