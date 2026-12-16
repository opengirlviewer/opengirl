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
 const double slots=(std::ceil(double(w.particleLifetime)/w.burstPeriod)+1)*w.burstCount;
 if(slots>MAX_PARTICLES) return PW_CAPACITY;
 required=uint32_t(slots);return PW_OK;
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
 s=ParticleSource{};s.active=true;s.wire=true;s.generation=_nextGeneration++;s.baseIndex=base;s.wireParams=*ptr;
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
