#pragma once
#include "joint_inputs.h"
namespace jr {
void ownershipAllocation(uint64_t material,uint64_t set,uint64_t pool,uint64_t slot,int32_t result,bool allocate);
uint64_t ownershipWrites(VkDevice,uint32_t,const VkWriteDescriptorSet*,uint64_t material,uint64_t slot,const void* ubo,uint64_t bytes,const uint64_t* textures,uint64_t branch);
void ownershipWriteComplete(uint64_t call,uint64_t material,uint64_t slot);
void ownershipUse(uint64_t set);
uint64_t ownershipStorageBytes();
VkResult materialAllocateSets(VkDevice,const VkDescriptorSetAllocateInfo*,VkDescriptorSet*,uint64_t material);
VkResult materialFreeSet(VkDevice,VkDescriptorPool,const VkDescriptorSet*,uint64_t material,uint64_t slot);
VkResult materialResetPool(VkDevice,VkDescriptorPool,VkDescriptorPoolResetFlags);
void materialDestroyPool(VkDevice,VkDescriptorPool,const VkAllocationCallbacks*);

}
