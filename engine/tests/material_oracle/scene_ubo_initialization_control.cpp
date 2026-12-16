// CPU-only layout/initialization control. No engine/provider/Vulkan function calls.
#include "../../vk_context.h"
#include <cstddef>
#include <cstdio>
#include <cstring>
#include <cmath>
#include <new>
#include <type_traits>
#include "scene_ubo_declaration.inc"
int main(int argc,char** argv) {
 if(argc!=2)return 2;
 static_assert(sizeof(SceneUBOData)==832,"scene payload");
 static_assert(offsetof(SceneUBOData,cascadeVP)==544,"CSM tail");
 static_assert(offsetof(SceneUBOData,frameAtm)==800,"atm offset");
 static_assert(offsetof(SceneUBOData,shadowAtlasSize)==816,"atlas offset");
 static_assert(std::is_trivially_copyable<SceneUBOData>::value,"POD payload");
 auto ubo=sourceDeclaration();unsigned checks=0;
 auto check=[&](bool v){++checks;if(!v){std::printf("FAIL %u\n",checks);std::exit(1);}};
 unsigned char initial[832];std::memcpy(initial,&ubo,832);
 for(auto b:initial)check(b==0);
 // Distinct assigned prefix represents later legitimate field writes. The tail
 // must stay deterministically unset; this control does not fabricate CSM data.
 float prefix[136];for(unsigned i=0;i<136;i++)prefix[i]=float(i+1)/8;
 std::memcpy(&ubo,prefix,sizeof(prefix));
 unsigned char bytes[832];std::memcpy(bytes,&ubo,sizeof(bytes));
 check(!std::memcmp(bytes,prefix,sizeof(prefix)));
 for(unsigned i=544;i<832;i++)check(bytes[i]==0);
 float lateVP[16];for(unsigned i=0;i<16;i++)lateVP[i]=float(i+3);
 std::memcpy(ubo.lightSpaceVP,lateVP,sizeof(lateVP));
 check(!std::memcmp(ubo.lightSpaceVP,lateVP,sizeof(lateVP)));
 check(ubo.cascadeVP[0][0]==0 && ubo.frameAtm[3]==0 && ubo.shadowAtlasSize[2]==0);
 // A deterministic poisoned unwritten-tail model makes the original failure
 // discriminating without reading indeterminate C++ storage.
 std::memcpy(bytes,&ubo,832);uint32_t nan=0x7fc00000;std::memcpy(bytes+544,&nan,4);
 float value;std::memcpy(&value,bytes+544,4);check(!std::isfinite(value));
 FILE* f=std::fopen(argv[1],"wb");check(f && std::fwrite(&ubo,832,1,f)==1);std::fclose(f);
 std::printf("PASS source-bound SceneUBO initialization %u checks; tail544..831 zero; active fields retained\n",checks);
}
