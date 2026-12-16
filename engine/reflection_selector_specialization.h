#pragma once
#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include <vulkan/vulkan.h>
#include <cstdlib>
#include <cstring>
namespace rp977 {
// Matches Viewer.ReflectionFrame's exact startup opt-in. The opt-out retains
// the original selector even when the application publishes no local probes.
inline uint32_t fullLocalSelectorRequired(const char* local,const char* fast) {
 return (local&&std::strcmp(local,"1")==0)||(fast&&std::strcmp(fast,"0")==0)?1u:0u;
}
struct SelectorSpecialization {
 uint32_t enabled=fullLocalSelectorRequired(og_getenv("OPENGIRL_LOCAL_PROBES"),og_getenv("OPENGIRL_PBR_PROBE_FASTPATH"));
 uint32_t data[2]={enabled, fullLocalSelectorRequired(nullptr,og_getenv("OPENGIRL_PBR_CLEARCOAT_FASTPATH"))?0u:1u};
 VkSpecializationMapEntry entries[2]={{31,0,sizeof(uint32_t)},{32,sizeof(uint32_t),sizeof(uint32_t)}};
 VkSpecializationInfo info{2,entries,sizeof(data),data};
 SelectorSpecialization()=default;
 SelectorSpecialization(const SelectorSpecialization&)=delete;
 SelectorSpecialization& operator=(const SelectorSpecialization&)=delete;
};
}
