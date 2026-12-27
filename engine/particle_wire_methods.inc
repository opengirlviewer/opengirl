// Included by the production TU and actual-method CPU harness.
bool ParticleSystem::findRange(uint32_t count, uint32_t& base) const {
 if (!count || count > MAX_PARTICLES) return false;
 base=0;
 // At most one move per occupied range; no allocation or global cap change.
 for (uint32_t pass=0;pass<=MAX_PARTICLE_SOURCES;++pass) {
  if (base > MAX_PARTICLES-count) return false;
  uint32_t next=base;
  for (const auto& s:_sources) if(s.active && base < s.baseIndex+s.params.maxParticles && s.baseIndex < base+count)
   next=std::max(next,s.baseIndex+s.params.maxParticles);
  if(next==base) return true;
  base=next;
 }
 return false;
}
// How many bursts of a source can be alive at once: those of one particle life, or all it ever makes when it ends
// sooner (its last burst by the formula of uploadEmitterParams). One place per square of each and a spare burst (the
// newest is born before the oldest dies): the ring of the shader.
double ParticleSystem::wireBursts(const ParticleWireV1& w, int spare) {
 const double ring=std::ceil(double(w.particleLifetime)/w.burstPeriod)+spare;
 if(w.sourceMaxAge<=0) return ring;
 return std::min(ring,std::floor(std::nextafter(double(w.sourceMaxAge),0.0)/double(w.burstPeriod))+1);
}
// A source over MAX_WIRE_PARTICLES keeps its rhythm, life, size and colours and gets fewer squares per burst: how
// Linden's viewer thins one (llviewerpartsource.cpp:298). If one per burst is still too many, the bursts come slower.
void ParticleSystem::thinWire(ParticleWireV1& w) {
 const double bursts=wireBursts(w);
 if(bursts*w.burstCount<=MAX_WIRE_PARTICLES) return;
 w.burstCount=uint32_t(std::max(1.0,std::floor(MAX_WIRE_PARTICLES/bursts)));
 if(bursts>MAX_WIRE_PARTICLES) w.burstPeriod=float(w.burstPeriod*(bursts/(MAX_WIRE_PARTICLES-2)));
}
// The most squares that all sources together can have alive. Not the number that live now: this one changes only when a
// source comes, goes or has run out.
double ParticleSystem::wireLiving() const {
 double most=0;
 for(const auto& s:_sources) if(s.active&&s.wire&&(s.wireParams.sourceMaxAge<=0||
  s.wireAge<double(s.wireParams.sourceMaxAge)+s.wireParams.particleLifetime)) most+=wireBursts(s.wireParams,0)*s.wireParams.burstCount;
 return most;
}
// Over MAX_WIRE_DRAWN every source shows the same share of its squares; Linden's viewer has one common rate, too
// (llviewerpartsim.cpp:840). The share moves by 0.1 a second, so that living squares of the others don't vanish or pop up
// all in one frame, but the card never gets more than 1.5 times the limit. It rises only when the lower one has not been
// needed for 30 s: a geyser that comes again and again thins the others once. The log says it when squares have to be
// left out: at once, then at most once a minute as long as it lasts.
void ParticleSystem::stepWireShare(float deltaTime) {
 const double most=wireLiving();
 const float dt=deltaTime>0?deltaTime:0.0f;   // 0 for a broken clock (NaN)
 if(_wireShareQuiet>0) _wireShareQuiet-=dt;
 if(most<=0) {_wireShare=1;_wireShareHold=0;return;}
 const float want=float(std::min(1.0,MAX_WIRE_DRAWN/most));
 if(want<1&&_wireShareQuiet<=0) {
  _wireShareQuiet=60;
  fprintf(stdout,"[PARTICLE] the in-world sources ask for %.0f squares at once, the limit is %u: each shows %.1f %% of its own now "
   "(at least about %u)\n",most,MAX_WIRE_DRAWN,100.0*want,MIN_WIRE_SHOWN);
 }
 if(want<=_wireShare) {_wireShare=std::max(want,std::min(_wireShare,1.5f*want)-0.1f*dt);_wireShareHold=30;}
 else if(_wireShareHold>0) _wireShareHold-=dt;
 else _wireShare=std::min(want,_wireShare+0.1f*dt);
}
// Does this particle_sim.comp.spv know the share? An older file beside a new engine draws every square of every source, and
// nothing else would show it. The mark is the shader's SHARE_RULE: OpDecorate (71, four words) <id> SpecId (1) 7.
bool ParticleSystem::hasShareRule(const std::vector<uint32_t>& spirv) {
 for(size_t i=5;i+3<spirv.size()&&(spirv[i]>>16);i+=spirv[i]>>16)
  if(spirv[i]==((4u<<16)|71u)&&spirv[i+2]==1&&spirv[i+3]==7) return true;
 return false;
}
int32_t ParticleSystem::validateWire(const ParticleWireV1& w, uint32_t& required) {
 required=0;
 if((w.version!=1 && w.version!=2) || w.bytes!=sizeof(w)) return PW_INVALID;
 for(auto r:w.reserved) if(r) return PW_INVALID;
 auto finite=[](const float* a,size_t n){for(size_t i=0;i<n;++i)if(!std::isfinite(a[i]))return false;return true;};
 if(w.version==1) { for(float q:w.rotation) if(q!=0) return PW_INVALID; }   // v1: these words were reserved
 else {
  if(!finite(w.rotation,4)) return PW_INVALID;
  const double n=std::sqrt(double(w.rotation[0])*w.rotation[0]+double(w.rotation[1])*w.rotation[1]+
                           double(w.rotation[2])*w.rotation[2]+double(w.rotation[3])*w.rotation[3]);
  if(std::fabs(n-1.0)>1e-3) return PW_INVALID;   // the sender normalizes; a non-unit pose is a marshal fault
 }
 bool uuid=false;for(auto b:w.uuid) uuid|=b!=0;
 if(!uuid || !w.texture) return PW_INVALID;
 // ANGLE_CONE needs the v2 pose to aim its band; v1 cannot express it.
 if((w.pattern!=1 && w.pattern!=2 && !(w.pattern==8 && w.version==2)) || (w.flags & ~3u)) return PW_UNSUPPORTED;
 // Explicit frozen world-space source. Angular/source-follow/target/wind are not Stage A.
 for(float f:w.angularVelocity) if(!std::isfinite(f) || f!=0) return PW_UNSUPPORTED;
 if(!finite(w.position,3)||!finite(w.acceleration,3)||!finite(w.startColor,4)||!finite(w.endColor,4)||
    !finite(w.startScale,2)||!finite(w.endScale,2)) return PW_INVALID;
 for(float x:w.position)if(std::fabs(x)>10000000)return PW_INVALID;
 for(float x:w.acceleration)if(std::fabs(x)>256)return PW_INVALID;
 const float scalars[]={w.sourceMaxAge,w.sourceStartAge,w.particleLifetime,w.burstPeriod,w.burstRadius,w.speedMin,w.speedMax,w.innerAngle,w.outerAngle};
 if(!finite(scalars,9)) return PW_INVALID;
 for(float c:w.startColor)if(c<0||c>1)return PW_INVALID;
 for(float c:w.endColor)if(c<0||c>1)return PW_INVALID;
 for(float x:w.startScale)if(x<0||x>8)return PW_INVALID;
 for(float x:w.endScale)if(x<0||x>8)return PW_INVALID;
 if(w.sourceMaxAge<0||w.sourceMaxAge>65535||w.sourceStartAge<0||w.sourceStartAge>65535||
    w.particleLifetime<=0||w.particleLifetime>255.99609375f||w.burstPeriod<0.00390625f||w.burstPeriod>255.99609375f||
    w.burstRadius<0||w.burstRadius>255.99609375f||w.speedMin<0||w.speedMax<0||w.speedMin>256||w.speedMax>256||!w.burstCount||w.burstCount>255) return PW_INVALID;
 ParticleWireV1 kept=w;thinWire(kept);
 required=uint32_t(wireBursts(kept)*kept.burstCount);return PW_OK;
}
void ParticleSystem::packWirePose(const ParticleSource& src, GPUEmitterParams& d) {
 d.rotation[0]=1;d.rotation[1]=d.rotation[2]=d.rotation[3]=0;
 d.cone[0]=1;d.cone[1]=-1;d.cone[2]=d.cone[3]=0;
 if(!src.wire) return;
 const auto& w=src.wireParams;
 if(w.version==2) std::copy(w.rotation,w.rotation+4,d.rotation);
 // ANGLE_CONE band, measured from the emitter's local +Z: order the two angles, clamp each to [0,pi] (the
 // 1/32-rad wire field reaches ~8 rad), and hand the shader cosines; cos(theta) is sampled uniformly between them.
 const float pi=3.14159265358979f;
 const float nearEdge=std::min(std::max(std::min(w.innerAngle,w.outerAngle),0.0f),pi);
 const float farEdge=std::min(std::max(std::max(w.innerAngle,w.outerAngle),0.0f),pi);
 d.cone[0]=std::cos(nearEdge);d.cone[1]=std::cos(farEdge);
}
int32_t ParticleSystem::createWire(const ParticleWireV1* ptr, uint64_t* result) {
 if(!ptr||!result)return PW_INVALID;
 uint32_t count=0;const int32_t status=validateWire(*ptr,count);if(status!=PW_OK)return status;
 if(!_ctx || _sources.size()!=MAX_PARTICLE_SOURCES)return PW_NOT_INITIALIZED;
 for(const auto& s:_sources)if(s.active&&s.wire&&!memcmp(s.wireParams.uuid,ptr->uuid,16))return PW_INVALID;
 uint32_t base=0;if(_freeSlots.empty()||!_nextGeneration||!findRange(count,base))return PW_CAPACITY;
 const uint32_t slot=_freeSlots.back();_freeSlots.pop_back();auto& s=_sources[slot];
 for(uint32_t f=0;f<PARTICLE_FRAMES;++f) { _spriteReady[f][slot]=false; _computedGeneration[f][slot]=0; }
 s=ParticleSource{};s.active=true;s.wire=true;s.generation=_nextGeneration++;s.baseIndex=base;s.wireParams=*ptr;thinWire(s.wireParams);
 s.wireAge=ptr->sourceStartAge;s.wireStatus=PW_OK;s.params.maxParticles=count;s.params.texture=ptr->texture;
 std::copy(ptr->position,ptr->position+3,s.params.position);std::copy(ptr->acceleration,ptr->acceleration+3,s.params.acceleration);
 std::copy(ptr->startColor,ptr->startColor+4,s.params.startColor);std::copy(ptr->endColor,ptr->endColor+4,s.params.endColor);
 s.params.burstRadius=ptr->burstRadius;s.params.burstSpeedMin=ptr->speedMin;s.params.burstSpeedMax=ptr->speedMax;
 s.params.flags=ptr->flags; ++_activeSourceCount;
 *result=(uint64_t(s.generation)<<32)|slot;return PW_OK;
}
int32_t ParticleSystem::destroyWire(uint64_t handle) {
 const uint32_t slot=uint32_t(handle),gen=uint32_t(handle>>32);
 if(slot>=_sources.size()||!gen||!_sources[slot].active||!_sources[slot].wire||_sources[slot].generation!=gen)return PW_STALE;
 _sources[slot].wire=false;destroySource(slot);return PW_OK;
}
int32_t ParticleSystem::wireStatus(uint64_t handle) const {
 const uint32_t slot=uint32_t(handle),gen=uint32_t(handle>>32);
 if(slot>=_sources.size()||!gen||!_sources[slot].active||!_sources[slot].wire||_sources[slot].generation!=gen)return PW_STALE;
 return _sources[slot].wireStatus;
}
