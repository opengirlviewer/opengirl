#include "reflection_lifetime_trace.h"
#include "reflection_owner.h"
#include "reflection_atlas_preflight.h"
#include <stdexcept>
namespace rp977 {
void Owner::retired(unsigned slot){
 if(slot>=frames_.size())throw std::runtime_error("RP977 frame slot");
 auto& f=frames_[slot];
 lifetimeTrace(23,{slot,f.work?traceBits(&f.work->cube):0,f.last,f.submitted});
 if(f.last&&f.submitted&&f.work&&pending_==f.work){
  auto completed=f.work;
  if(completed->sky){if(completed->skyKey==expectedSky_)sky_=completed;pending_.reset();}
  else {
   std::lock_guard<std::mutex> lock(registryMutex);
   if(registry.complete(completed->ticket,completed->cube.recordedComplete(),true)){
    completed->ready=registry.entries()[completed->ticket.slot].readyGeneration;
    lifetimeTrace(20,{traceBits(&completed->cube),completed->ticket.serial,completed->ready,slot});

    lifetimeTrace(51,{completed->ticket.serial,completed->ready,completed->ticket.animationPhase});
    published_[completed->ticket.slot]=completed;
   }
   pending_.reset();
  }
  pendingInputs_.reset();
 }
 // Other slots continue to own any cube referenced by their descriptors or work.
 f={};currentSlot_=slot;recorded_=false;
}
void Owner::failPending(uint32_t status){
 if(pending_&&!pending_->sky){std::lock_guard<std::mutex> lock(registryMutex);registry.fail(pending_->ticket,status);}
 pending_.reset();pendingInputs_.reset();
}
bool Owner::start(VulkanContext& ctx,ResourceManager& resources,DeferredRenderer& renderer,const SceneUBOData& scene,const LightBufferData& lights,VkDescriptorSet source,unsigned slot,
 const DrawFaces& draws,const float* center,float farClip,bool celestial,bool pbrCull,const Ticket* ticket,uint64_t skyKey){
 if(pending_||slot>=frames_.size()||frames_[slot].submitted)return false;
 if(!atlasCapturePreflight(draws,resources,slot))return false;
 auto generation=std::make_shared<Generation>();auto inputs=std::make_shared<Inputs>();
 if(!generation->cube.init(&ctx,renderer.forwardRenderPass()))return false;
 if(!inputs->scene.init(&ctx,&resources,draws,scene,lights,source,slot,center,farClip,celestial,pbrCull,bool(sky_)))return false;
 if(ticket)retainResidentCoverage(draws,ticket->serial);

 if(ticket && ticket->animationLife)
  lifetimeTrace(50,{ticket->serial,ticket->animationLife,ticket->animationPhase,ticket->admittedNs,draws.atlas.size()});
 generation->sky=ticket==nullptr;generation->skyKey=skyKey;if(ticket)generation->ticket=*ticket;
 pending_=std::move(generation);pendingInputs_=std::move(inputs);
 lifetimeTrace(21,{traceBits(&pending_->cube),ticket?ticket->serial:0,slot,skyKey});
 if(ticket){uint64_t uuid[2];std::memcpy(uuid,ticket->source.uuid,16);const auto& p=ticket->source;
 lifetimeTrace(24,{traceBits(&pending_->cube),ticket->serial,ticket->epoch,p.objectGeneration,p.sourceRevision,p.sceneRevision,p.materialRevision,p.environmentRevision,p.localID,uuid[0],uuid[1]});}
 return true;
}
bool Owner::startSky(VulkanContext& c,ResourceManager& r,DeferredRenderer& d,const SceneUBOData& s,const LightBufferData& l,VkDescriptorSet set,unsigned slot,uint64_t key,bool celestial){
 if(!key||key==skyKey())return false;
 DrawFaces empty;const float origin[3]={};return start(c,r,d,s,l,set,slot,empty,origin,512,celestial,false,nullptr,key);
}
bool Owner::startLocal(VulkanContext& c,ResourceManager& r,DeferredRenderer& d,const SceneUBOData& s,const LightBufferData& l,VkDescriptorSet set,unsigned slot,const PreparedCapture& p,bool celestial,bool cull){
 {std::lock_guard<std::mutex> lock(registryMutex);if(!registry.current(p.ticket))return false;}
 if(!sky_)return false;
 return start(c,r,d,s,l,set,slot,p.draws,p.ticket.source.centerEngine,p.farClip,celestial,cull,&p.ticket,sky_->skyKey);
}
void Owner::bind(unsigned slot,VkDescriptorSet set,Selection& selection,const float camera[3]){
 if(slot>=frames_.size()||frames_[slot].submitted)throw std::runtime_error("RP977 unretired descriptor slot");
 auto& frame=frames_[slot];frame.sky=sky_;selection.disable(slot);
 // Publish active sky only after its entire filter generation completed.
 if(sky_){VkDescriptorImageInfo info[2]={{sky_->cube.sampler(),sky_->cube.irradiance(),VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL},{sky_->cube.sampler(),sky_->cube.prefiltered(),VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL}};
  // Device updates are performed by Selection so this owner does not retain an
  // unbound context pointer. Fallback writes update both IBL and local slots.
  selection.sky(slot,set,info[0],info[1]);}
 std::lock_guard<std::mutex> lock(registryMutex);
 for(unsigned i=0;i<MaxSources;++i){
  const auto& entry=registry.entries()[i];auto cube=published_[i];
  if(!entry.occupied||entry.retired||!entry.committed||!cube||!entry.readyGeneration
    ||cube->ready!=entry.readyGeneration||cube->ticket.epoch!=registry.epoch())continue;
  SelectionData data{};std::memcpy(data.centerRadius,entry.source.centerEngine,12);data.centerRadius[3]=entry.source.radius;
  data.generationFlags[0]=uint32_t(cube->ready);data.generationFlags[1]=uint32_t(cube->ready>>32);data.generationFlags[2]=1;
  lifetimeTrace(25,{slot,i,traceBits(set),traceBits(&cube->cube),cube->ready,traceBits(cube->cube.irradiance()),traceBits(cube->cube.prefiltered()),registry.epoch()});
  frame.local[i]=cube;selection.update(slot,i,set,data,cube->cube.sampler(),cube->cube.irradiance(),cube->cube.prefiltered());
 }
}
void Owner::record(VkCommandBuffer command,unsigned slot,DeferredRenderer& renderer,SkySystem& sky){
 if(slot>=frames_.size()||recorded_)throw std::runtime_error("RP977 duplicate frame record");
 recorded_=true;if(!pending_||pending_->cube.recordedComplete())return;
 if(!pending_->sky){std::lock_guard<std::mutex> lock(registryMutex);if(!registry.current(pending_->ticket)){pending_.reset();pendingInputs_.reset();return;}}
 auto& f=frames_[slot];f.work=pending_;
 if(!pending_->cube.faceMask()){
  f.inputs=pendingInputs_;
  pending_->cube.recordFaces(command,[&](VkCommandBuffer cmd,unsigned face){f.inputs->scene.record(cmd,face,renderer,sky);});
  if(!pending_->sky){std::lock_guard<std::mutex> lock(registryMutex);for(unsigned face=0;face<6;++face)if(!registry.face(pending_->ticket,face))throw std::runtime_error("RP977 stale face generation");}
  pendingInputs_.reset(); // raw submission's Frame now owns the borrowed inputs
 }else pending_->cube.recordFilterStep(command);
 f.last=pending_->cube.recordedComplete();
}
void Owner::submitted(unsigned slot,bool success){
 if(slot>=frames_.size())throw std::runtime_error("RP977 submission slot");
 frames_[slot].submitted=success;
 lifetimeTrace(22,{slot,success,frames_[slot].work?traceBits(&frames_[slot].work->cube):0,frames_[slot].last});
 if(!success)failPending(RP977_NOT_READY); // retain possible failed-submit uses until fence/recovery or device teardown
}
void Owner::abortedRecording(unsigned slot){
 if(slot>=frames_.size())throw std::runtime_error("RP977 abort slot");
 failPending(RP977_NOT_READY);frames_[slot]={};
}
void Owner::cleanupAfterIdle(){lifetimeTrace(42,{});frames_={};pendingInputs_.reset();pending_.reset();published_={};sky_.reset();lifetimeTrace(43,{});}
}
