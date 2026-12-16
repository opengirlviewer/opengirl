#pragma once
#include "joint_inputs.h"
namespace jr {
// Native kind40/version2. Selected root set is fixed before any collection.
enum OwnershipEvent:uint64_t { OWNERSHIP=40 };
uint64_t transformStorageBytes();
void transformOwner(JRRecord,uint64_t source,uint64_t destination,uint64_t bytes,bool staged);
void transformWrite(uint64_t slot,uint64_t source,uint64_t destination,uint64_t index,const void*,uint64_t reason);
void transformCopy(uint64_t slot,uint64_t sourceSlot,uint64_t source,uint64_t destination,uint64_t deviceDestination,uint64_t bytes,const void*);
void transformUpload(VkCommandBuffer,uint64_t slot,uint64_t source,uint64_t destination,uint64_t bytes,const void*,bool staged);
// Version2/subtype27: final selected UUID-hash upload source bytes at binding9.
// Reuses transform membership; no new metadata, no invented CPU assignment event.
void transformHashUpload(VkCommandBuffer,uint64_t slot,uint64_t source,uint64_t destination,uint64_t bytes,const void*,bool staged);
void transformBarrier(VkCommandBuffer,VkPipelineStageFlags,VkPipelineStageFlags,const VkMemoryBarrier&);
}
