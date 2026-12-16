#pragma once
#include "reflection_probe_state.h"
#include <mutex>
namespace rp977 {
extern State registry;
extern std::mutex registryMutex;
// Snapshot-only access. Never retain an Entry reference across a mutex release.
inline bool nextTicket(Ticket& ticket,uint64_t nowNs=0){
 std::lock_guard<std::mutex> lock(registryMutex);
 // Scheduling order is independent of receiver selection. Each pending
 // generation is captured; the shader admits only a unique containing volume.
 for(unsigned i=0;i<MaxSources;++i)if(registry.begin(i,ticket,nowNs))return true;
 return false;
}
}
