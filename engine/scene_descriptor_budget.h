#pragma once
#include <vulkan/vulkan.h>
#include "reflection_bindings.h"
// Existing GPU-A/PBR scene prefix plus five position16 storage descriptors.
// Logical entries22-26 carry physical binding numbers24-28;22-23 stay unused.
constexpr uint32_t SCENE_LAYOUT_BINDING_COUNT=RP977_SCENE_BINDING_COUNT+5;
inline uint32_t sceneStorageDescriptorBudget(uint32_t sets){return 17*sets;}
inline void appendSkinPositionBindings(VkDescriptorSetLayoutBinding* bindings){
 for(uint32_t i=0;i<5;++i)bindings[RP977_SCENE_BINDING_COUNT+i]={24+i,VK_DESCRIPTOR_TYPE_STORAGE_BUFFER,1,VK_SHADER_STAGE_VERTEX_BIT,nullptr};
}
