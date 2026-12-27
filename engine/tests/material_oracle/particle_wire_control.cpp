#include <vector>
#include <string>
#include <algorithm>
#include <cmath>
#include <cstring>
#include <cstdio>
#include <cstdlib>
#include <cstddef>
#define private public
#include "particle_system.h"
#undef private
static_assert(sizeof(GPUParticle)==80,"GPU particle stride");
static_assert(sizeof(GPUEmitterParams)==208,"GPU emitter stride (176 + v2 rotation/cone, grate fog 11-04)");
static_assert(offsetof(GPUEmitterParams,generation)==128,"generation offset");
static_assert(offsetof(GPUEmitterParams,rotation)==176&&offsetof(GPUEmitterParams,cone)==192,"particle_sim.comp Emitter tail");
static_assert(offsetof(ParticleWireV1,burstCount)==140,"C/Haskell count offset");
static_assert(offsetof(ParticleWireV1,rotation)==164&&offsetof(ParticleWireV1,reserved)==180,"C/Haskell v2 pose offset");
struct ParticleRenderPushConstants{float v[16],p[16],r[4],u[4];};
unsigned dispatches=0,draws=0,barriers=0;
extern "C" {
VKAPI_ATTR void VKAPI_CALL vkCmdCopyBuffer(VkCommandBuffer,VkBuffer,VkBuffer,uint32_t,const VkBufferCopy*){}
VKAPI_ATTR void VKAPI_CALL vkCmdPipelineBarrier(VkCommandBuffer,VkPipelineStageFlags,VkPipelineStageFlags,VkDependencyFlags,uint32_t,const VkMemoryBarrier*,uint32_t,const VkBufferMemoryBarrier*,uint32_t,const VkImageMemoryBarrier*){++barriers;}
VKAPI_ATTR void VKAPI_CALL vkCmdBindPipeline(VkCommandBuffer,VkPipelineBindPoint,VkPipeline){}
VKAPI_ATTR void VKAPI_CALL vkCmdBindDescriptorSets(VkCommandBuffer,VkPipelineBindPoint,VkPipelineLayout,uint32_t,uint32_t,const VkDescriptorSet*,uint32_t,const uint32_t*){}
VKAPI_ATTR void VKAPI_CALL vkCmdPushConstants(VkCommandBuffer,VkPipelineLayout,VkShaderStageFlags,uint32_t,uint32_t,const void*){}
VKAPI_ATTR void VKAPI_CALL vkCmdDispatch(VkCommandBuffer,uint32_t x,uint32_t,uint32_t){if(x!=(MAX_PARTICLES+255)/256)std::abort();++dispatches;}
VKAPI_ATTR void VKAPI_CALL vkCmdDraw(VkCommandBuffer,uint32_t,uint32_t,uint32_t,uint32_t){++draws;}
}
// Same names/layout as the production local push struct.
#define viewMatrix v
#define projMatrix p
#define cameraRight r
#define cameraUp u
#include "particle_wire_actual.inc"
#undef viewMatrix
#undef projMatrix
#undef cameraRight
#undef cameraUp
unsigned logLines=0;   // of particle_wire_methods.inc (stepWireShare)
#define fprintf ++logLines,std::fprintf
#include "../../particle_wire_methods.inc"
#undef fprintf
unsigned tests=0;void check(bool x,const char*s){++tests;if(!x){printf("FAIL %s\n",s);exit(2);}}
// CPU mirror of particle_sim.comp's wire direction (pcg_hash, random_float, quat_rotate, the ANGLE_CONE branch).
// EDIT TOGETHER with the shader.
static uint32_t pcg(uint32_t v){uint32_t s=v*747796405u+2891336453u;uint32_t x=((s>>((s>>28u)+4u))^s)*277803737u;return (x>>22u)^x;}
static float rnd(uint32_t s){return float(pcg(s))/4294967295.0f;}
struct WVec{double x,y,z;};
static WVec cross3(WVec a,WVec b){return WVec{a.y*b.z-a.z*b.y,a.z*b.x-a.x*b.z,a.x*b.y-a.y*b.x};}
static double dot3(WVec a,WVec b){return a.x*b.x+a.y*b.y+a.z*b.z;}
static WVec qrot(const float q[4],WVec v){WVec u{q[1],q[2],q[3]};WVec t=cross3(u,v);t.x+=q[0]*v.x;t.y+=q[0]*v.y;t.z+=q[0]*v.z;
 WVec c=cross3(u,t);return WVec{v.x+2*c.x,v.y+2*c.y,v.z+2*c.z};}
static WVec slToEngine(WVec v){return WVec{-v.y,v.z,-v.x};}   // the wire's axis map (ParticleWire.hs)
static WVec coneDir(const GPUEmitterParams& em,uint32_t generation,uint32_t birth,uint32_t k){
 uint32_t seed=pcg(generation^pcg(birth)^pcg(k));
 float phi=6.28318530718f*rnd(seed+1u);
 float cz=em.cone[1]+(em.cone[0]-em.cone[1])*rnd(seed);   // mix(cone.y,cone.x,r)
 float sz=std::sqrt(std::max(0.0f,1.0f-cz*cz));
 WVec l{sz*std::cos(phi),sz*std::sin(phi),cz};
 return qrot(em.rotation,WVec{-l.y,l.z,-l.x});
}
// Fraction of 2 x births directions whose angle from `axis` lies inside the emitter's band.
static double inBandShare(const GPUEmitterParams& em,WVec axis,uint32_t births){
 uint32_t in=0;for(uint32_t b=0;b<births;++b)for(uint32_t k=0;k<2;++k){
  const double c=dot3(coneDir(em,7,b,k),axis);if(c<=em.cone[0]+1e-4&&c>=em.cone[1]-1e-4)++in;}
 return double(in)/(2.0*births);
}
// CPU mirror of particle_sim.comp's ring (phase, birth, age), EDIT TOGETHER with the shader: at this age of the source
// every burst that is still alive has its own place, and no place shows a burst twice or a dead one.
static bool everyBurstOnce(const ParticleWireV1& x,double age){
 const uint32_t ring=uint32_t(ParticleSystem::wireBursts(x));
 const double end=x.sourceMaxAge>0?std::min(age,std::nextafter(double(x.sourceMaxAge),0.0)):age;
 const uint32_t last=uint32_t(std::floor(end/double(x.burstPeriod)));
 const float burstAge=float(age-double(last)*x.burstPeriod);
 auto alive=[&](uint32_t b){return burstAge+float(last-b)*x.burstPeriod<x.particleLifetime;};
 std::vector<uint32_t> shown,want;
 for(uint32_t phase=0;phase<ring&&phase<=last;++phase){const uint32_t birth=last-(last-phase)%ring;if(alive(birth))shown.push_back(birth);}
 for(uint32_t b=0;b<=last;++b)if(alive(b))want.push_back(b);
 std::sort(shown.begin(),shown.end());return shown==want;
}
// CPU mirror of the shader's lot: squares of this source that show at this age. EDIT TOGETHER with the shader.
static uint32_t shownSquares(const GPUEmitterParams& em,float share,double* side=nullptr,double* speed=nullptr){
 const uint32_t ring=em.maxParticles/em.burstCount;uint32_t n=0;
 for(uint32_t phase=0;phase<ring&&phase<=em.lastBurst;++phase){
  const uint32_t birth=em.lastBurst-(em.lastBurst-phase)%ring;
  if(em.burstAge+float(em.lastBurst-birth)*em.burstPeriod>=em.particleLifetime)continue;
  for(uint32_t k=0;k<em.burstCount;++k){const uint32_t seed=pcg(em.generation^pcg(birth)^pcg(k));if(rnd(seed+3u)>share)continue;
   ++n;if(side)*side+=rnd(seed);if(speed)*speed+=rnd(seed+2u);}
 }
 return n;
}
// particle_wire_actual.inc is a HAND copy of production methods (no generator). Read a source with CR dropped and
// a final newline ensured, and split the copy into its methods: column-0 header .. column-0 "}" line.
static std::string slurp(const std::string& p){
 FILE* f=fopen(p.c_str(),"rb");if(!f)return {};
 std::string s;char buf[65536];size_t n;while((n=fread(buf,1,sizeof buf,f))>0)s.append(buf,n);fclose(f);
 s.erase(std::remove(s.begin(),s.end(),'\r'),s.end());if(!s.empty()&&s.back()!='\n')s+='\n';return s;
}
static std::string dirOf(const std::string& p){const size_t k=p.find_last_of("/\\");return k==std::string::npos?".":p.substr(0,k);}
static std::vector<std::string> methodChunks(const std::string& s){
 std::vector<std::string> out;size_t at=0;
 for(size_t end;(end=s.find("\n}\n",at))!=std::string::npos;at=end+3)out.push_back(s.substr(at,end+3-at));
 if(s.find_first_not_of(" \t\n",at)!=std::string::npos)out.push_back(s.substr(at));   // a stray tail is checked too
 return out;
}
int main(int argc,char** argv){
 ParticleWireV1 w{};w.version=1;w.bytes=sizeof(w);w.uuid[0]=1;w.texture=123;w.pattern=2;w.flags=3;
 w.particleLifetime=2.5f;w.burstPeriod=1.0f/128;w.burstCount=2;w.speedMin=.796875f;w.speedMax=.109375f;w.endScale[0]=2;w.endScale[1]=3;
 w.startColor[0]=.5f;w.startColor[3]=.2f;uint32_t cap=0;
 check(ParticleSystem::validateWire(w,cap)==PW_OK&&cap==642,"642 exact admission including burst headroom");
 auto bad=w;bad.flags=11;check(ParticleSystem::validateWire(bad,cap)==PW_UNSUPPORTED,"captured WIND rejected intact");
 bad=w;bad.reserved[0]=1;check(ParticleSystem::validateWire(bad,cap)==PW_INVALID,"reserved");
 bad=w;bad.pattern=4;check(ParticleSystem::validateWire(bad,cap)==PW_UNSUPPORTED,"unsupported cone");
 bad=w;bad.angularVelocity[2]=.1f;check(ParticleSystem::validateWire(bad,cap)==PW_UNSUPPORTED,"moving source unsupported");
 bad=w;bad.burstPeriod=0;check(ParticleSystem::validateWire(bad,cap)==PW_INVALID,"zero period");
 bad=w;bad.startColor[0]=NAN;check(ParticleSystem::validateWire(bad,cap)==PW_INVALID,"nan");
 bad=w;bad.burstCount=255;bad.particleLifetime=255;bad.burstPeriod=1.f/256;const ParticleWireV1 flood=bad;
 // ---- one source shows at most MAX_WIRE_PARTICLES squares (C2-L1: one prim could make the card draw 99,840 of 4 m) ----
 auto thin=[](ParticleWireV1 x){ParticleSystem::thinWire(x);return x;};
 auto same=[](const ParticleWireV1& a,const ParticleWireV1& b){return a.burstCount==b.burstCount&&a.burstPeriod==b.burstPeriod;};
 check(MAX_WIRE_PARTICLES==4096,"the limit of one source");
 ParticleWireV1 big=w;big.pattern=1;big.flags=0;big.particleLifetime=30;big.burstPeriod=1.f/128;big.burstCount=26;
 check(ParticleSystem::validateWire(big,cap)==PW_OK&&cap==3841,"26 per 1/128 s for 30 s: 3,841 places, not 99,866");
 check(thin(big).burstCount==1&&thin(big).burstPeriod==big.burstPeriod,"thinned per burst, the rhythm stays");
 ParticleWireV1 fog=big;fog.burstPeriod=26.f/256;fog.burstCount=100;
 check(ParticleSystem::validateWire(fog,cap)==PW_OK&&cap==297*13,"100 per 0.1 s for 30 s: 13 per burst");
 check(ParticleSystem::validateWire(flood,cap)==PW_OK&&cap>3*MAX_WIRE_PARTICLES/4&&cap<=MAX_WIRE_PARTICLES,"over the whole pool: thinned, not refused");
 check(thin(flood).burstCount==1&&thin(flood).burstPeriod>flood.burstPeriod&&thin(flood).particleLifetime==flood.particleLifetime,"one per burst and still over: slower bursts");
 check(same(thin(w),w),"an ordinary source is not touched");
 ParticleWireV1 full=big;full.burstCount=1;full.particleLifetime=4095.f/128;
 check(ParticleSystem::validateWire(full,cap)==PW_OK&&cap==MAX_WIRE_PARTICLES&&same(thin(full),full),"exactly at the limit: not touched");
 full.burstCount=2;check(ParticleSystem::validateWire(full,cap)==PW_OK&&cap==MAX_WIRE_PARTICLES&&thin(full).burstCount==1,"twice the limit: half");
 ParticleWireV1 brief=big;brief.burstPeriod=.125f;brief.burstCount=100;brief.sourceMaxAge=1;
 check(ParticleSystem::validateWire(brief,cap)==PW_OK&&cap==800&&same(thin(brief),brief),"a source that ends after 8 bursts needs 8, and is not thinned");
 ParticleWireV1 both=flood;both.particleLifetime=30;both.burstPeriod=1.f/128;both.sourceMaxAge=10;
 check(ParticleSystem::validateWire(both,cap)==PW_OK&&cap==1280*3,"a source that ends and is over the limit: 1,280 bursts of 3");
 check(ParticleSystem::wireBursts(w,0)==320&&ParticleSystem::wireBursts(brief,0)==8&&ParticleSystem::wireBursts(brief)==8,"alive at once: without the spare burst");
 for(const auto& x:{w,thin(big),thin(fog),thin(flood),full,thin(full),brief,thin(both)})for(double age:{0.0,0.3,0.999,1.0,2.6,7.7,29.99,30.0,31.3,64.1,256.5,700.2})
  check(everyBurstOnce(x,age),"every living burst has its place");
 { // NEGCTL (must fire): a ring one burst short loses a living burst.
  ParticleWireV1 x=w;const double age=9.999;const uint32_t ring=uint32_t(ParticleSystem::wireBursts(x))-2,last=uint32_t(std::floor(age/x.burstPeriod));
  uint32_t living=0;for(uint32_t b=0;b<=last;++b)living+=float(age-double(b)*x.burstPeriod)<x.particleLifetime;
  check(living>ring,"NEGCTL: two bursts fewer are too few");
 }

 // ---- wire v2 + ANGLE_CONE (TestVenue grate fog, lane-GRATE 2026-11-04) ----
 // The grate system as decoded from both TestVenue captures: pattern 8, angles 6.1875/0.0625, 2 per 25/256 s, life 5 s,
 // pose (0.5,0.5,0.5,0.5) (already unit, so its engine-basis form is unit too).
 ParticleWireV1 g=w;g.version=2;g.pattern=8;g.rotation[0]=g.rotation[1]=g.rotation[2]=g.rotation[3]=.5f;
 g.innerAngle=6.1875f;g.outerAngle=.0625f;g.particleLifetime=5;g.burstPeriod=25.f/256;g.burstCount=2;
 check(ParticleSystem::validateWire(g,cap)==PW_OK&&cap==106,"v2 ANGLE_CONE grate admitted, 106 slots");
 bad=g;bad.version=1;for(float& q:bad.rotation)q=0;check(ParticleSystem::validateWire(bad,cap)==PW_UNSUPPORTED,"v1 cannot aim a cone");
 bad=w;bad.rotation[1]=.5f;check(ParticleSystem::validateWire(bad,cap)==PW_INVALID,"v1 pose words stay reserved");
 bad=g;bad.rotation[0]=1;check(ParticleSystem::validateWire(bad,cap)==PW_INVALID,"v2 non-unit pose");
 bad=g;bad.rotation[2]=NAN;check(ParticleSystem::validateWire(bad,cap)==PW_INVALID,"v2 nan pose");
 bad=g;bad.reserved[2]=1;check(ParticleSystem::validateWire(bad,cap)==PW_INVALID,"v2 tail reserved");
 bad=g;bad.pattern=4;check(ParticleSystem::validateWire(bad,cap)==PW_UNSUPPORTED,"2D ANGLE still unsupported");
 bad=g;bad.pattern=16;check(ParticleSystem::validateWire(bad,cap)==PW_UNSUPPORTED,"ANGLE_CONE_EMPTY still unsupported");
 bad=w;bad.version=2;bad.rotation[0]=1;check(ParticleSystem::validateWire(bad,cap)==PW_OK&&cap==642,"v2 EXPLODE identity pose unchanged");
 {
  ParticleSource s{};GPUEmitterParams d{};
  ParticleSystem::packWirePose(s,d);check(d.rotation[0]==1&&d.rotation[3]==0&&d.cone[0]==1&&d.cone[1]==-1,"non-wire: identity, whole sphere");
  s.wire=true;s.wireParams=w;ParticleSystem::packWirePose(s,d);check(d.rotation[0]==1&&d.rotation[1]==0,"v1 wire: identity pose");
  s.wireParams=g;ParticleSystem::packWirePose(s,d);
  check(d.rotation[1]==.5f&&std::fabs(d.cone[0]-std::cos(.0625f))<1e-6f&&std::fabs(d.cone[1]+1.0f)<1e-6f,
        "grate band = [0.0625, pi] after order + clamp (6.1875 > pi)");
 }
 // The Haskell sender converts an SL pose q to the engine basis as (w,-qy,qz,-qx). Identity under test:
 // rotate(q_e, M l) == M rotate(q, l) for the wire's axis map M. 500 random poses x directions.
 {
  uint32_t ok=0;
  for(uint32_t i=0;i<500;++i){
   float q[4]={rnd(4*i)-.5f,rnd(4*i+1)-.5f,rnd(4*i+2)-.5f,rnd(4*i+3)-.5f};
   const float n=std::sqrt(q[0]*q[0]+q[1]*q[1]+q[2]*q[2]+q[3]*q[3]);for(float& c:q)c/=n;
   const float qe[4]={q[0],-q[2],q[3],-q[1]};
   const WVec l{rnd(9000+i)-.5,rnd(9500+i)-.5,rnd(9900+i)-.5};
   const WVec lhs=qrot(qe,slToEngine(l)),rhs=slToEngine(qrot(q,l));
   if(std::fabs(lhs.x-rhs.x)+std::fabs(lhs.y-rhs.y)+std::fabs(lhs.z-rhs.z)<1e-5)++ok;
  }
  check(ok==500,"engine-basis pose conversion commutes with the axis map");
 }
 // Cone sampler: the grate (near-whole sphere about its rotated local +Z), then a narrow cone on a 90 deg pose.
 {
  ParticleSource s{};s.wire=true;s.wireParams=g;GPUEmitterParams ge{};ParticleSystem::packWirePose(s,ge);
  const WVec gAxis=qrot(ge.rotation,slToEngine(WVec{0,0,1}));
  check(inBandShare(ge,gAxis,50000)==1.0,"grate: every birth inside the band about the posed axis");
  ParticleWireV1 nw=g;nw.innerAngle=0;nw.outerAngle=.3f;
  const float h=std::sqrt(.5f);const float slQ[4]={h,h,0,0};   // +90 deg about SL X: SL +Z -> SL -Y
  nw.rotation[0]=slQ[0];nw.rotation[1]=-slQ[2];nw.rotation[2]=slQ[3];nw.rotation[3]=-slQ[1];
  check(ParticleSystem::validateWire(nw,cap)==PW_OK,"narrow posed cone admitted");
  s.wireParams=nw;GPUEmitterParams ne{};ParticleSystem::packWirePose(s,ne);
  const WVec posed=qrot(ne.rotation,slToEngine(WVec{0,0,1}));
  check(std::fabs(posed.x-1)<1e-6&&std::fabs(posed.y)<1e-6&&std::fabs(posed.z)<1e-6,"SL -Y is engine +X");
  check(inBandShare(ne,posed,50000)==1.0,"narrow cone: every birth within 0.3 rad of the posed axis");
  // NEGCTL (must fire): judge the same births against the UNposed axis (engine up). None may pass.
  check(inBandShare(ne,slToEngine(WVec{0,0,1}),50000)==0.0,"NEGCTL: an unposed axis rejects every birth");
 }

 VulkanContext ctx{};ParticleSystem ps;ps._ctx=&ctx;ps._sources.resize(MAX_PARTICLE_SOURCES);for(unsigned i=MAX_PARTICLE_SOURCES;i--;)ps._freeSlots.push_back(i);
 GPUEmitterParams params[PARTICLE_FRAMES][MAX_PARTICLE_SOURCES]{};for(unsigned f=0;f<PARTICLE_FRAMES;++f)ps._emitterStagingMapped[f]=params[f];
 uint64_t a=999;bad=w;bad.flags=11;check(ps.createWire(&bad,&a)==PW_UNSUPPORTED&&a==999&&ps._activeSourceCount==0,"failure atomic");
 check(ps.createWire(&w,&a)==PW_OK,"create");auto slot=uint32_t(a);auto gen=uint32_t(a>>32);
 check(ps._sources[slot].params.maxParticles==642,"range not390");uint64_t dup=999;check(ps.createWire(&w,&dup)==PW_INVALID&&dup==999,"duplicate uuid");
 ps.update(0,0,0);check(params[0][0].lastBurst==0&&params[0][0].burstAge==0&&params[0][0].scales[3]==3,"initial burst rectangular scales");
 ps.update(.015625f,99,1);check(params[1][0].lastBurst==2&&params[1][0].burstAge==0,"exact period not stochastic rate");
 check(ps._computedGeneration[0][slot]==0,"before compute unavailable");ps.recordCompute((VkCommandBuffer)1,0,0,0);
 check(ps._computedGeneration[0][slot]==gen&&ps._computedGeneration[1][slot]==0,"slot0 only compute provenance");
 ps.recordCompute((VkCommandBuffer)1,0,0,1);check(ps._computedGeneration[1][slot]==gen,"second buffer provenance");
 check(ps.destroyWire(a)==PW_OK&&ps.destroyWire(a)==PW_STALE,"destroy once");
 ps.recordCompute((VkCommandBuffer)1,0,0,0);check(ps._computedGeneration[0][slot]==0,"idle invalidates draw provenance");
 for(unsigned f=0;f<PARTICLE_FRAMES;++f)ps._spriteReady[f][slot]=true;
 w.uuid[0]=2;uint64_t b=0;check(ps.createWire(&w,&b)==PW_OK&&uint32_t(b)==slot&&b!=a,"immediate range reuse new generation");
 check(!ps._spriteReady[0][slot]&&!ps._spriteReady[1][slot],"reused source cannot borrow predecessor sprite readiness");
 check(ps.wireStatus(a)==PW_STALE&&ps.destroyWire(a)==PW_STALE,"stale handle cannot kill new owner");
 check(ps._computedGeneration[1][slot]!=uint32_t(b>>32),"old pingpong generation not accepted");
 ps.update(0,0,0);ps.recordCompute((VkCommandBuffer)1,0,0,0);check(params[0][0].generation==uint32_t(b>>32),"new generation uploaded");
 ParticleSourceParams cloud{};cloud.maxParticles=8;auto c=ps.createSource(cloud);ps._sources[c].cloud=true;
 auto base=ps._sources[c].baseIndex;check(base>=642&&ps._sources[c].params.maxParticles==8,"unrelated cloud range distinct");
 ps.destroyWire(b);w.uuid[0]=3;uint64_t e;check(ps.createWire(&w,&e)==PW_OK&&ps._sources[c].baseIndex==base,"reuse preserves unrelated range");

 auto beforeDispatch=dispatches;
 ps.recordCompute((VkCommandBuffer)1,0,0,1);
 check(dispatches==beforeDispatch&&ps._computedGeneration[1][slot]==0,"stale packed upload cannot certify replacement");
 ps.update(0,0,1);ps.recordCompute((VkCommandBuffer)1,0,0,1);
 check(dispatches==beforeDispatch+1,"fresh upload permits replacement");
 auto savedNext=ps._nextGeneration;ps._nextGeneration=0;w.uuid[0]=4;uint64_t exhausted=777;
 check(ps.createWire(&w,&exhausted)==PW_CAPACITY&&exhausted==777,"generation exhaustion fails atomically");
 ps._nextGeneration=savedNext;
 uint32_t range=0;check(!ps.findRange(MAX_PARTICLES,range),"global capacity cannot overlap occupied range");
 { // The thinned numbers are the ones the engine keeps and uploads: the ring of the shader (places / count) and the period agree.
  ParticleWireV1 f=flood;f.uuid[0]=5;uint64_t t=0;check(ps.createWire(&f,&t)==PW_OK,"thinned source created");const auto& s=ps._sources[uint32_t(t)];
  check(s.params.maxParticles==ParticleSystem::wireBursts(s.wireParams)*s.wireParams.burstCount&&same(s.wireParams,thin(flood)),"kept as thinned");
  ps.update(0,0,1);const GPUEmitterParams* up=nullptr;for(const auto& d:params[1])if(d.generation==s.generation)up=&d;
  check(up&&up->maxParticles<=MAX_WIRE_PARTICLES&&up->burstCount==1&&up->burstPeriod==s.wireParams.burstPeriod&&up->burstPeriod>flood.burstPeriod,"uploaded as thinned");
  check(ps.destroyWire(t)==PW_OK,"thinned source gone");ps.update(0,0,1);
 }
 { // ---- all sources together: one common share over MAX_WIRE_DRAWN (24 prims at the limit of one source) ----
  check(MAX_WIRE_DRAWN==8192,"the limit of all sources");
  static GPUEmitterParams cp[PARTICLE_FRAMES][MAX_PARTICLE_SOURCES];ParticleSystem crowd;crowd._ctx=&ctx;crowd._sources.resize(MAX_PARTICLE_SOURCES);
  for(unsigned i=MAX_PARTICLE_SOURCES;i--;)crowd._freeSlots.push_back(i);for(unsigned f=0;f<PARTICLE_FRAMES;++f)crowd._emitterStagingMapped[f]=cp[f];
  auto shown=[&](unsigned n,bool withShare){uint32_t s=0;for(unsigned i=0;i<n;++i)s+=shownSquares(cp[0][i],withShare?cp[0][i].wireAlive:1.0f);return s;};
  uint64_t h[25]{};ParticleWireV1 x=big;
  for(unsigned i=0;i<2;++i){x.uuid[0]=uint8_t(i+1);check(crowd.createWire(&x,&h[i])==PW_OK,"crowd");}
  crowd.update(40,0,0);check(cp[0][0].wireAlive==1.0f&&cp[0][1].wireAlive==1.0f&&shown(2,true)==2*3840,"two big sources, 7,680 squares: everything shows");
  // A geyser beside them, 2,040 squares for 3 s, again and again: the others are thinned once, slowly, and come back slowly 30 s after the last one.
  float jump=0;auto run=[&](float seconds){jump=0;for(int i=0;i<int(seconds*60);++i){const float was=cp[0][0].wireAlive;crowd.update(1.f/60,0,0);jump=std::max(jump,std::fabs(cp[0][0].wireAlive-was));}return cp[0][0].wireAlive;};
  ParticleWireV1 puff=big;puff.uuid[0]=99;puff.burstPeriod=.125f;puff.burstCount=255;puff.sourceMaxAge=1;puff.particleLifetime=2;const float low=float(MAX_WIRE_DRAWN/9720.0);
  check(crowd.createWire(&puff,&h[24])==PW_OK&&run(1)>low&&jump<.0018f&&run(1)==low&&jump<.0018f,"a new source: the share falls, but slowly");
  check(crowd.wireLiving()==9720,"its last squares still count");check(run(2)==low&&crowd.wireLiving()==7680,"a source that has run out does not count");
  for(int i=0;i<5;++i){check(crowd.destroyWire(h[24])==PW_OK&&crowd.createWire(&puff,&h[24])==PW_OK&&run(20)==low&&jump==0,"it comes again: nothing blinks");}
  check(run(12)==low&&jump==0,"29 s after its last square: still the lower share");
  const float half=run(2);check(half>low&&half<1&&jump<.0018f,"then it rises, slowly");check(run(3)==1.0f&&jump<.0018f,"up to everything");
  check(crowd.destroyWire(h[24])==PW_OK,"the geyser is gone");
  for(unsigned i=2;i<24;++i){x.uuid[0]=uint8_t(i+1);check(crowd.createWire(&x,&h[i])==PW_OK,"crowd");}
  const float share=float(MAX_WIRE_DRAWN/(24*3840.0));crowd.update(1.f/60,0,0);
  check(cp[0][0].wireAlive>share&&cp[0][0].wireAlive<=1.5f*share,"22 more at once: never more than 1.5 times the limit");
  crowd.update(40,0,0);for(unsigned i=0;i<24;++i)check(cp[0][i].wireAlive==share,"8,192 of 92,160 squares, the same share for every source");
  check(shown(24,true)>7500&&shown(24,true)<8800,"24 big sources show about 8,192 squares");
  check(shown(24,false)==24*3840,"NEGCTL: without the share they show 92,160");
  double side=0,speed=0,n=0;for(unsigned i=0;i<24;++i)n+=shownSquares(cp[0][i],share,&side,&speed);
  check(std::fabs(side/n-.5)<.03&&std::fabs(speed/n-.5)<.03,"the squares that are left go every way, fast and slow");
  for(unsigned i=0;i<200;++i){crowd.update(.0173f,0,0);check(cp[0][0].wireAlive==share,"births and deaths do not move the share");}
  ParticleWireV1 lamp=big;lamp.uuid[0]=99;lamp.burstPeriod=5;lamp.burstCount=1;lamp.particleLifetime=5;
  check(crowd.createWire(&lamp,&h[24])==PW_OK,"a lamp of one square");crowd.update(.01f,0,0);
  check(cp[0][24].wireAlive==1.0f&&cp[0][0].wireAlive<=share,"the glow of a lamp is never thinned");
  crowd.update(NAN,0,0);check(cp[0][0].wireAlive==0.0f&&std::isfinite(crowd._wireShare),"a broken clock still shows nothing");
  for(auto y:h)check(crowd.destroyWire(y)==PW_OK,"crowd gone");crowd.update(.01f,0,0);check(crowd._wireShare==1.0f,"nobody left (a teleport): the next place starts with everything");
  // The log: a line when squares are left out, at most one a minute.
  auto said=[&](float seconds){const unsigned was=logLines;for(int i=0;i<int(seconds*10+.5f);++i)crowd.update(.1f,0,0);return logLines-was;};
  auto put=[&](unsigned i){x.uuid[0]=uint8_t(i+1);return crowd.createWire(&x,&h[i])==PW_OK;};
  check(said(70)==0&&put(0)&&put(1)&&said(70)==0,"everything shows: no line");
  check(put(2)&&said(.1f)==1&&said(59)==0&&said(2)==1,"squares are left out: a line at once, the next after a minute");
  check(crowd.destroyWire(h[2])==PW_OK&&said(30)==0&&put(2)&&said(20)==0&&said(15)==1,"it stops and comes again: one line a minute");
  for(unsigned i=0;i<3;++i)check(crowd.destroyWire(h[i])==PW_OK,"three gone");
  check(said(70)==0&&put(0)&&put(1)&&put(2)&&said(.1f)==1,"the next place, two minutes later: a line at once");
  for(unsigned i=0;i<3;++i)check(crowd.destroyWire(h[i])==PW_OK,"three gone");
 }
 auto& wire=ps._sources[uint32_t(e)];wire.wireParams.sourceMaxAge=1.f/64;wire.wireAge=1.f/64;
 ps.uploadEmitterParams(0);
 check(params[0][0].lastBurst==1,"finite source half-open burst cutoff");
 ps.update(NAN,0,0);check(ps.wireStatus(e)==PW_CLOCK_RANGE,"clock failure explicit");
 check(dispatches==4&&barriers==8,"actual compute boundary calls");
 // ---- actual.inc vs production (Envy [eed5ee] 11-04): every method in the hand copy must appear byte-for-byte (CR
 // ignored) in particle_system.cpp, else the controls above prove the copy, not the engine. Engine dir = argv[1],
 // else ../.. from this file's compile path. Unreadable = FAIL, never a skip.
 {
  const std::string here=dirOf(__FILE__),engine=argc>1?std::string(argv[1]):here+"/../..";
  const std::string copy=slurp(here+"/particle_wire_actual.inc"),prod=slurp(engine+"/particle_system.cpp");
  check(slurp(engine+"/vk_engine.cpp").find("\n        } else _particles.stepWireShare(dt);")!=std::string::npos,"the engine steps the share without a source, too");
  const std::string shader=slurp(engine+"/shaders/particle_sim.comp");
  check(shader.find("\n        if(SHARE_RULE!=0u && random_float(seed+3u)>em.wireAlive) {p.lifetime=0.0;particles[gid]=p;return;}\n")!=std::string::npos,"the shader draws the lot of shownSquares");
  // An old .spv beside a new engine: the shader's mark, how it is found, and that the engine looks for it.
  check(shader.find("\nlayout(constant_id = 7) const uint SHARE_RULE = 1u;\n")!=std::string::npos,"the shader carries the mark");
  check(prod.find("\n    if (!hasShareRule(compCode))\n        fprintf(stderr,")!=std::string::npos,"the engine looks for the mark at the start");
  const uint32_t deco=(4u<<16)|71u,head=0x07230203u;using Words=std::vector<uint32_t>;
  check(ParticleSystem::hasShareRule(Words{head,0,0,9,0,(2u<<16)|17u,1,deco,5,1,7,(1u<<16)|56u}),"the mark is found");
  check(!ParticleSystem::hasShareRule(Words{head,0,0,9,0,(2u<<16)|17u,1,deco,5,1,8,deco,7,33,7,(1u<<16)|56u}),"NEGCTL: another constant or a binding 7 is not the mark");
  Words cut{head,0,0,9,0,deco,5,1,7};cut.pop_back();   // its 7 still lies behind the end
  check(!ParticleSystem::hasShareRule(Words{})&&!ParticleSystem::hasShareRule(Words{head,0,0,9,0,0,deco,5,1,7})&&!ParticleSystem::hasShareRule(cut),"an empty, broken or cut file");
  if(argc>3) {   // the shader of this tree, compiled, and the file of the build before the rule
   auto words=[](const char* name){Words w;if(FILE* f=fopen(name,"rb")){uint32_t x;while(fread(&x,4,1,f)==1)w.push_back(x);fclose(f);}return w;};
   const Words now=words(argv[2]),old=words(argv[3]);
   check(now.size()>100&&old.size()>100&&now[0]==head&&old[0]==head&&ParticleSystem::hasShareRule(now)&&!ParticleSystem::hasShareRule(old),"the real files, new and old, are told apart");
  } else printf("NOT CHECKED: the real .spv files (argv[2] new, argv[3] old)\n");
  if(copy.empty()||prod.empty())printf("cannot read %s/particle_wire_actual.inc or %s/particle_system.cpp (pass the engine dir as argv[1])\n",here.c_str(),engine.c_str());
  check(!copy.empty()&&!prod.empty(),"copy + production sources readable");
  const auto chunks=methodChunks(copy);size_t found=0,renderAt=chunks.size();
  for(size_t i=0;i<chunks.size();++i){
   const auto& c=chunks[i];if(c.find("ParticleSystem::recordRender(")!=std::string::npos)renderAt=i;
   const size_t at=prod.find(c);
   if(at!=std::string::npos&&(at==0||prod[at-1]=='\n'))++found;else printf("drifted from production: %s",c.substr(0,c.find('\n')+1).c_str());
  }
  check(chunks.size()==7&&found==7,"actual.inc: all 7 hand-copied methods byte-equal to particle_system.cpp");
  check(renderAt<chunks.size(),"recordRender is among the copied methods");
  // NEGCTL (must fire): recordRender's copy with one byte changed is NOT found in production.
  std::string mut=chunks[renderAt];mut[mut.size()/2]^=1;check(prod.find(mut)==std::string::npos,"NEGCTL: a one-byte drift is caught");
 }
 printf("PASS %u actual-method controls; fake Vulkan only\n",tests);
 printf("STORAGE system=%zu source=%zu particle=%zu emitter=%zu frame=%u totalParticles=%u\n",sizeof(ParticleSystem),sizeof(ParticleSource),sizeof(GPUParticle),sizeof(GPUEmitterParams),PARTICLE_FRAMES,MAX_PARTICLES);
}
