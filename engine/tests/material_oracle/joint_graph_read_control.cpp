#define JOINT_NATIVE_RECORDER 1

#include "joint_graph_barrier.h"
#include <cstdio>
#include <cstdlib>
#include <queue>
#include <algorithm>
#include <unordered_set>
#include <unordered_map>
#include <functional>
#include <vector>
#include <string>
#include "../../renderer_types.h"
#define private public
#include "../../render_graph.h"
#undef private
namespace { JRRecord records[4096]{};unsigned used=0,count=0,checks=0,cached=0;uint64_t seq=0;
struct Call {uint32_t src,dst;std::vector<VkImageMemoryBarrier> images;};std::vector<Call> captured;
void check(bool ok,const char*n){++checks;printf("%s %s\n",ok?"OK":"FAIL",n);if(!ok)exit(1);}
template<class T>T h(uint64_t x){return (T)x;}
}
namespace jr {
bool enabled(){return true;}uint64_t nextId(){return ++seq;}
uint64_t generation(uint64_t c){return c==99?17:0;}
uint64_t objectResolve(uint64_t type,uint64_t raw,uint64_t){return type==2&&raw>=100&&raw<110?raw+400:0;}
JRRecord record(uint64_t k){JRRecord r{};r.kind=k;return r;}
uint64_t emit(JRRecord r){check(used<4096,"bounded record");r.eventOrdinal=++seq;records[used++]=r;return seq;}
void gap(uint64_t a,uint64_t b,uint64_t c){auto r=record(19);r.data[0]=a;r.data[1]=b;r.data[2]=c;emit(r);}
void execute(uint64_t,uint64_t,bool reuse,uint64_t){if(reuse)++cached;}
}
extern "C" {
VKAPI_ATTR void VKAPI_CALL vkCmdPipelineBarrier(VkCommandBuffer,VkPipelineStageFlags a,VkPipelineStageFlags b,VkDependencyFlags,uint32_t,const VkMemoryBarrier*,uint32_t,const VkBufferMemoryBarrier*,uint32_t n,const VkImageMemoryBarrier*v){++count;captured.push_back({a,b,{v,v+n}});}
VKAPI_ATTR VkResult VKAPI_CALL vkCreateCommandPool(VkDevice,const VkCommandPoolCreateInfo*,const VkAllocationCallbacks*,VkCommandPool*p){*p=h<VkCommandPool>(77);return VK_SUCCESS;}
VKAPI_ATTR VkResult VKAPI_CALL vkAllocateCommandBuffers(VkDevice,const VkCommandBufferAllocateInfo*,VkCommandBuffer*p){*p=h<VkCommandBuffer>(99);return VK_SUCCESS;}
VKAPI_ATTR VkResult VKAPI_CALL vkResetCommandBuffer(VkCommandBuffer,VkCommandBufferResetFlags){return VK_SUCCESS;}
VKAPI_ATTR VkResult VKAPI_CALL vkBeginCommandBuffer(VkCommandBuffer,const VkCommandBufferBeginInfo*){return VK_SUCCESS;}
VKAPI_ATTR VkResult VKAPI_CALL vkEndCommandBuffer(VkCommandBuffer){return VK_SUCCESS;}
VKAPI_ATTR void VKAPI_CALL vkCmdExecuteCommands(VkCommandBuffer,uint32_t,const VkCommandBuffer*){}
VKAPI_ATTR void VKAPI_CALL vkCmdBeginRenderPass(VkCommandBuffer,const VkRenderPassBeginInfo*,VkSubpassContents){}
VKAPI_ATTR void VKAPI_CALL vkCmdEndRenderPass(VkCommandBuffer){}
}
#define vkCmdPipelineBarrier jr::graphBarrier
#define JR_vkCmdBeginRenderPass vkCmdBeginRenderPass
#define JR_vkCmdEndRenderPass vkCmdEndRenderPass
#define JR_HOOK(x) x
#ifdef JR_OLD_SOURCE
#include "joint_graph_read_old_methods.inc"
#else
#include "joint_graph_read_methods.inc"
#endif
// Imported test images avoid managed allocation; real compile/sort/plan execute above.
void RenderGraph::createManagedResources(){}
void seed(RenderGraph&g){
 for(unsigned i=0;i<2;i++){RenderGraph::Texture t;t.image=h<VkImage>(100+i);t.desc.aspect=i?1:6;t.desc.format=i?VK_FORMAT_R8G8B8A8_UNORM:VK_FORMAT_D32_SFLOAT_S8_UINT;t.desc.width=t.desc.height=64;t.imported=true;g._textures.push_back(t);}
}
void writer(RenderGraph&g,const char*name="write"){g.addPass(name).write(0,VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL,1024,768).write(1,VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,256,1024);}
void reader(RenderGraph&g,uint32_t stage,const char*name){g.addPass(name).read(0,VK_IMAGE_LAYOUT_DEPTH_STENCIL_READ_ONLY_OPTIMAL,32,stage);}

// Explicit legal pass schedule fixture. Real planner and parallel insertion
// execute it; this tests dependency operands, not topological-sort WAR policy.
void schedule(RenderGraph&g){
 g._sortedOrder.clear();for(unsigned i=0;i<g._passes.size();++i)g._sortedOrder.push_back(i);
 g.planReadScopes();g._compiled=true;
}
void run(RenderGraph&g){for(unsigned i=0;i<g._sortedOrder.size();++i)g.insertBarriersForPass(h<VkCommandBuffer>(99),i);}
int main(int argc,char**argv){
 check(argc==2,"fresh output");
 RenderGraph g;seed(g);
 g.addPass("color").write(1,VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,256,1024);
 g.addPass("compute").read(1,VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,32,2048);
 g.addPass("fragment").read(1,VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,32,128);
 g.addPass("repeat").read(1,VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,32,128);
 g.addPass("rewrite").write(1,VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,256,1024);
 schedule(g);run(g);
 check(captured.size()==3,"covered repeated reader emits no extra barrier");
 check((captured[1].dst&2176)==2176&&captured[1].images[0].srcAccessMask==256,"writer scope and destination union preserved");
#ifdef JR_OLD_SOURCE
 check((captured.back().src&2176)==128,"d012 reproduces omitted compute source");
 printf("PASS preserved d012 omission\n");return 0;
#else
 check((captured.back().src&2176)==2176&&captured.back().images[0].srcAccessMask==32,"color read-to-write carries both readers");
 FILE*f=fopen(argv[1],"wb");check(f&&fwrite(records,sizeof(JRRecord),used,f)==used,"real color observer rows");fclose(f);
 check(g._textures[1].visibleReadStages==0&&g._textures[1].pendingWriteStages==1024,"write boundary clears readers retains writer");
 captured.clear();
 RenderGraph change;seed(change);
 change.addPass("read5").read(1,VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,32,2048);
 change.addPass("transfer").read(1,VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,2048,4096);
 change.addPass("write").write(1,VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,256,1024);
 schedule(change);run(change);
 check((captured[1].src&2048)&&captured[1].images[0].srcAccessMask==32,"read layout change carries compute");
 check((captured[2].src&4096)&&captured[2].images[0].srcAccessMask==2048,"transfer read source survives layout switch");
 captured.clear();
 RenderGraph isolated;seed(isolated);
 isolated.addPass("compute").read(1,VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL,32,2048);
 isolated.addPass("depth").write(0,VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL,1024,768);
 schedule(isolated);run(isolated);
 check(!(captured.back().src&2048)&&captured.back().images[0].image==h<VkImage>(100),"unrelated image does not inherit reader scope");
 isolated.reset();seed(isolated);
 isolated.addPass("new").write(1,VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,256,1024);
 schedule(isolated);captured.clear();run(isolated);
 check(!(captured.back().src&2048)&&captured.back().images[0].srcAccessMask==0,"reset imported generation clears prior reader");
 printf("PASS reader-source %u checks; attachment=%zu texture=%zu graph=%zu\n",checks,sizeof(RGPassAttachment),sizeof(RenderGraph::Texture),sizeof(RenderGraph));
#endif
}
