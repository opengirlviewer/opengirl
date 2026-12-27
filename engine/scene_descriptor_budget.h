#pragma once
#include <vulkan/vulkan.h>
#include "reflection_bindings.h"
// Existing GPU-A/PBR scene prefix plus five position16 storage descriptors.
// Logical entries22-26 carry physical binding numbers24-28;22-23 stay unused.
constexpr uint32_t SCENE_LAYOUT_BINDING_COUNT=RP977_SCENE_BINDING_COUNT+5;
inline uint32_t sceneStorageDescriptorBudget(uint32_t sets){return 17*sets;}
// [POOLFULL] How many descriptors of one type a set of this layout takes.
inline uint32_t layoutDescriptorCount(const VkDescriptorSetLayoutBinding* bindings,size_t count,VkDescriptorType type){
 uint32_t n=0;for(size_t i=0;i<count;++i)if(bindings[i].descriptorType==type)n+=bindings[i].descriptorCount;return n;
}
// [POOLFULL] The driver's two ways to say "this pool has no room for the set". Every other error (device lost, out of
// memory) is not about the pool and keeps stopping the viewer.
inline bool descriptorPoolSaysFull(VkResult r){return r==VK_ERROR_OUT_OF_POOL_MEMORY||r==VK_ERROR_FRAGMENTED_POOL;}
inline void appendSkinPositionBindings(VkDescriptorSetLayoutBinding* bindings){
 for(uint32_t i=0;i<5;++i)bindings[RP977_SCENE_BINDING_COUNT+i]={24+i,VK_DESCRIPTOR_TYPE_STORAGE_BUFFER,1,VK_SHADER_STAGE_VERTEX_BIT,nullptr};
}
