#include "joint_graph_barrier.h"
#include <cstdio>
#include <cstdlib>
namespace {JRRecord rows[512]{};unsigned used=0,calls=0,checks=0;uint64_t seq=0;bool on=true,fail=false;const VkImageMemoryBarrier* expected=nullptr;uint32_t expectedCount=0;
void check(bool b,const char* n){++checks;printf("%s %s\n",b?"OK":"FAIL",n);if(!b)exit(1);}
template<class T>T h(uint64_t n){return (T)n;}}
namespace jr {
bool enabled(){return on;}uint64_t nextId(){return ++seq;}uint64_t generation(uint64_t c){return c==99?17:0;}
uint64_t objectResolve(uint64_t type,uint64_t raw,uint64_t){return type==2 && raw>=100 && raw<228?raw+400:0;}
JRRecord record(uint64_t k){JRRecord r{};r.kind=k;return r;}
uint64_t emit(JRRecord r){if(fail && r.data[2]==1)return 0;r.eventOrdinal=++seq;rows[used++]=r;return seq;}
void gap(uint64_t a,uint64_t b,uint64_t c){auto r=record(19);r.data[0]=a;r.data[1]=b;r.data[2]=c;emit(r);}
}
extern "C" VKAPI_ATTR void VKAPI_CALL vkCmdPipelineBarrier(VkCommandBuffer,VkPipelineStageFlags s,VkPipelineStageFlags d,VkDependencyFlags f,uint32_t,const VkMemoryBarrier*,uint32_t,const VkBufferMemoryBarrier*,uint32_t n,const VkImageMemoryBarrier* p){++calls;check(p==expected && n==expectedCount && s==769 && d==8320 && f==0,"one actual unchanged call arguments");}
int main(){VkImageMemoryBarrier b[129]{};for(unsigned i=0;i<129;i++){b[i].sType=VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;b[i].image=h<VkImage>(100+i);b[i].oldLayout=VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL;b[i].newLayout=VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;b[i].srcAccessMask=1024;b[i].dstAccessMask=32;b[i].srcQueueFamilyIndex=b[i].dstQueueFamilyIndex=~0u;b[i].subresourceRange={2,0,1,0,1};}
auto run=[&](uint32_t n,VkCommandBuffer cmd=h<VkCommandBuffer>(99)){used=0;calls=0;expected=b;expectedCount=n;jr::graphBarrier(cmd,769,8320,0,0,nullptr,0,nullptr,n,b);check(calls==1,"exactly one Vulkan call");};
run(3);check(used==5,"header three images completion no drop");for(unsigned i=0;i<3;i++){check(rows[i+1].data[4]==i && rows[i+1].data[5]==3 && rows[i+1].data[7]==500+i,"ordered image generation and total");check(rows[i+1].data[14]==2 && rows[i+1].data[16]==1 && rows[i+1].commandGeneration==17,"range and command generation");}check(rows[4].data[5]==3 && rows[4].data[6]==0,"complete multi-image status");
run(128);check(used==130 && rows[129].data[5]==128,"finite maximum lossless");
run(129);check(used==3 && rows[1].data[6]&4,"over-limit explicit no partial images");
run(1,h<VkCommandBuffer>(98));check(rows[2].data[6]&1 && rows[3].kind==19,"unknown command explicit");
b[0].image=h<VkImage>(999);run(1);check(rows[2].data[6]&16,"unknown image explicit");b[0].image=h<VkImage>(100);
b[0].pNext=&b[1];run(1);check(rows[2].data[6]&32,"unsupported extension explicit");b[0].pNext=nullptr;
fail=true;run(1);check(rows[1].data[5]==0 && rows[1].data[7]==0 && rows[2].kind==19,"failed emission cannot complete");fail=false;
on=false;run(1);check(used==0,"disabled preserves call no records");printf("PASS %u actual graph helper checks; fake Vulkan and resolver, image size is never a filter\n",checks);
}
