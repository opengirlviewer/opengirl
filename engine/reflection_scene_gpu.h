#pragma once
#include "reflection_draws.h"
#include "reflection_cube.h"
#include "resource_manager.h"
#include "deferred_renderer.h"
#include "sky_system.h"
namespace rp977 {
// One immutable capture input generation. Borrowed material/image resources
// belong to the containing engine frame slot through that frame's actual fence.
// This object may be destroyed only after that completion (or before submit).
class SceneGPU {
public:
 bool init(VulkanContext*,ResourceManager*,const DrawFaces&,const SceneUBOData&,
           const LightBufferData&,VkDescriptorSet sourceScene,unsigned frameSlot,
           const float center[3],float farClip,bool celestial,bool pbrCull,bool completedSky);
 void record(VkCommandBuffer,unsigned face,DeferredRenderer&,SkySystem&);
 void cleanup();
private:
 struct Buffer { VkBuffer buffer=VK_NULL_HANDLE;VkDeviceMemory memory=VK_NULL_HANDLE;void* mapped=nullptr; };
 struct Draw { VkBuffer vb,ib;VkDeviceSize vertexOffset,indexOffset;VkDescriptorSet material;
               uint32_t firstIndex,indexCount,firstInstance;int32_t baseVertex;bool index32,blend,cull;float distance; };
 VulkanContext* ctx_=nullptr;VkDescriptorPool pool_=VK_NULL_HANDLE;
 std::array<VkDescriptorSet,6> sets_{};std::array<Buffer,6> scene_{},models_{};
 Buffer atlasUbo_{};VkDescriptorPool atlasPool_=VK_NULL_HANDLE;
 Buffer lights_{},selection_{};std::array<std::vector<Draw>,6> draws_;
 bool celestial_=false;
 void buffer(Buffer&,VkDeviceSize,VkBufferUsageFlags);
};
}
