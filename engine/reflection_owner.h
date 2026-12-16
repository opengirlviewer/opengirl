#pragma once
#include "reflection_scene_gpu.h"
#include "reflection_selection.h"
#include "reflection_probe_runtime.h"
#include <memory>
namespace rp977 {
struct PreparedCapture { Ticket ticket;DrawFaces draws;float farClip=0; };
// GPU-lane owner. Every call is serialized by the existing engine frame lane.
// retired(slot) is legal only after its actual successful fence wait; submission
// failure is a separate path. No raw VkFence handle is treated as a generation.
class Owner {
 struct Generation { Cube cube;~Generation(){cube.cleanup();} Ticket ticket{};uint64_t skyKey=0,ready=0;bool sky=false; };
 struct Inputs { SceneGPU scene;~Inputs(){scene.cleanup();} };
 struct Frame {
  std::shared_ptr<Generation> sky,work;
  std::array<std::shared_ptr<Generation>,MaxSources> local{};
  std::shared_ptr<Inputs> inputs;
  bool submitted=false,last=false;
 };
 std::array<Frame,kEngineFramesInFlight> frames_{};
 std::array<std::shared_ptr<Generation>,MaxSources> published_{};
 std::shared_ptr<Generation> sky_,pending_;
 std::shared_ptr<Inputs> pendingInputs_;
 unsigned currentSlot_=0;
 bool recorded_=false;uint64_t expectedSky_=0;
public:
 void retired(unsigned slot);
 void expectSky(uint64_t key){expectedSky_=key;if(pending_&&pending_->sky&&pending_->skyKey!=key)failPending(RP977_STALE);}
 bool busy()const{return bool(pending_);}
 uint64_t skyKey()const{return sky_?sky_->skyKey:0;}
 bool startSky(VulkanContext&,ResourceManager&,DeferredRenderer&,const SceneUBOData&,const LightBufferData&,VkDescriptorSet,unsigned,uint64_t,bool);
 bool startLocal(VulkanContext&,ResourceManager&,DeferredRenderer&,const SceneUBOData&,const LightBufferData&,VkDescriptorSet,unsigned,const PreparedCapture&,bool,bool);
 void bind(unsigned slot,VkDescriptorSet,Selection&,const float camera[3]);
 void record(VkCommandBuffer,unsigned,DeferredRenderer&,SkySystem&);
 void submitted(unsigned slot,bool success);
 void abortedRecording(unsigned slot);
 void cleanupAfterIdle();
private:
 bool start(VulkanContext&,ResourceManager&,DeferredRenderer&,const SceneUBOData&,const LightBufferData&,VkDescriptorSet,unsigned,const DrawFaces&,const float*,float,bool,bool,const Ticket*,uint64_t);
 void failPending(uint32_t status);
};
}
