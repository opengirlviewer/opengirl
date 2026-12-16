#include <windows.h>
#include <vector>
#include <string>
#include <atomic>
#include <mutex>
#include <shared_mutex>
#include <map>
#include <unordered_map>
#include <algorithm>
#include <cstdio>
#include <cstring>
#define private public
#include "particle_system.h"
#undef private
#include "handle_pool.h"
struct TextureManager {
    std::map<int,TextureHandle> m_textureMap;
    mutable std::shared_mutex m_lookupMutex;
    bool isPublishedTextureHandle(TextureHandle) const;
    static constexpr size_t kPublishedBatchMax = 256;
    void publishedTextureHandles(const TextureHandle*, size_t, bool*) const;
};
struct ResourceManager {
    std::map<TextureHandle,VkImageView> views;
    VkSampler sampler=(VkSampler)77;
    VkImageView resolveTextureView(TextureHandle h,VkImageView fallback) {
        auto it=views.find(h);return it==views.end()?fallback:it->second;
    }
    VkSampler defaultSampler(){return sampler;}
};
#include "particle_sprite_residency.inc"
struct ParticleRenderPushConstants {float viewMatrix[16],projMatrix[16],cameraRight[4],cameraUp[4];};
struct Write {VkDescriptorSet set;VkImageView view;VkSampler sampler;};
struct Draw {VkDescriptorSet set;uint32_t count,first;};
std::vector<Write> writes;std::vector<Draw> draws;VkDescriptorSet bound;
unsigned allocated=0,poolDestroyed=0,idle=0;VkDescriptorPoolCreateInfo poolInfo{};uint32_t poolSamplers=0;uintptr_t nextSet=2000;
extern "C" {
VKAPI_ATTR VkResult VKAPI_CALL vkCreateDescriptorPool(VkDevice,const VkDescriptorPoolCreateInfo* info,const VkAllocationCallbacks*,VkDescriptorPool* out){poolInfo=*info;poolSamplers=info->pPoolSizes[1].descriptorCount;*out=(VkDescriptorPool)1;return VK_SUCCESS;}
VKAPI_ATTR VkResult VKAPI_CALL vkCreateDescriptorSetLayout(VkDevice,const VkDescriptorSetLayoutCreateInfo*,const VkAllocationCallbacks*,VkDescriptorSetLayout* out){*out=(VkDescriptorSetLayout)1;return VK_SUCCESS;}
VKAPI_ATTR VkResult VKAPI_CALL vkAllocateDescriptorSets(VkDevice,const VkDescriptorSetAllocateInfo* info,VkDescriptorSet* out){for(uint32_t i=0;i<info->descriptorSetCount;++i){out[i]=(VkDescriptorSet)nextSet++;++allocated;}return VK_SUCCESS;}
VKAPI_ATTR VkResult VKAPI_CALL vkDeviceWaitIdle(VkDevice){++idle;return VK_SUCCESS;}
VKAPI_ATTR void VKAPI_CALL vkDestroyPipeline(VkDevice,VkPipeline,const VkAllocationCallbacks*){}
VKAPI_ATTR void VKAPI_CALL vkDestroyPipelineLayout(VkDevice,VkPipelineLayout,const VkAllocationCallbacks*){}
VKAPI_ATTR void VKAPI_CALL vkDestroyDescriptorSetLayout(VkDevice,VkDescriptorSetLayout,const VkAllocationCallbacks*){}
VKAPI_ATTR void VKAPI_CALL vkDestroyDescriptorPool(VkDevice,VkDescriptorPool,const VkAllocationCallbacks*){++poolDestroyed;}
VKAPI_ATTR void VKAPI_CALL vkDestroyBuffer(VkDevice,VkBuffer,const VkAllocationCallbacks*){}
VKAPI_ATTR void VKAPI_CALL vkFreeMemory(VkDevice,VkDeviceMemory,const VkAllocationCallbacks*){}

VKAPI_ATTR void VKAPI_CALL vkUpdateDescriptorSets(VkDevice,uint32_t n,const VkWriteDescriptorSet* w,uint32_t,const VkCopyDescriptorSet*) {
 for(uint32_t i=0;i<n;++i) if(w[i].pImageInfo) writes.push_back({w[i].dstSet,w[i].pImageInfo->imageView,w[i].pImageInfo->sampler});
}
VKAPI_ATTR void VKAPI_CALL vkCmdBindPipeline(VkCommandBuffer,VkPipelineBindPoint,VkPipeline){}
VKAPI_ATTR void VKAPI_CALL vkCmdBindDescriptorSets(VkCommandBuffer,VkPipelineBindPoint,VkPipelineLayout,uint32_t first,uint32_t,const VkDescriptorSet* set,uint32_t,const uint32_t*){if(first==2)bound=*set;}
VKAPI_ATTR void VKAPI_CALL vkCmdPushConstants(VkCommandBuffer,VkPipelineLayout,VkShaderStageFlags,uint32_t,uint32_t,const void*){}
VKAPI_ATTR void VKAPI_CALL vkCmdDraw(VkCommandBuffer,uint32_t n,uint32_t instances,uint32_t first,uint32_t firstInstance){if(instances!=1||firstInstance)std::abort();draws.push_back({bound,n,first});}
}
#include "particle_sprite_methods.inc"
static unsigned checks;
void check(bool v,const char* what){++checks;if(!v){fprintf(stderr,"FAIL %s\n",what);std::exit(2);}}
int main(){
 VulkanContext ctx{};ctx.device=(VkDevice)1;ParticleSystem p;p._ctx=&ctx;
 p._sources.assign(MAX_PARTICLE_SOURCES,ParticleSource{});
 for(uint32_t i=MAX_PARTICLE_SOURCES;i>0;--i)p._freeSlots.push_back(i-1);
 p._texDescSet=(VkDescriptorSet)900;
 for(uint32_t f=0;f<PARTICLE_FRAMES;++f)for(uint32_t s=0;s<MAX_PARTICLE_SOURCES;++s)p._spriteSets[f][s]=(VkDescriptorSet)(uintptr_t)(1000+f*256+s);
 ResourceManager rm;TextureManager tm;tm.m_textureMap={{1,0x1000200000001ULL},{2,0x1000200000002ULL}};
 auto a=tm.m_textureMap[1],b=tm.m_textureMap[2];rm.views[a]=(VkImageView)101;rm.views[b]=(VkImageView)102;
 ParticleSourceParams params{};params.texture=a;params.maxParticles=3;
 auto x=p.createSource(params);params.texture=b;auto y=p.createSource(params);
 params.texture=INVALID_TEXTURE;auto c=p.createCloudSource(params);auto missing=p.createSource(params);
 p.setCloudTexture((VkImageView)103,(VkSampler)78);writes.clear();
 p.prepareSprites(rm,tm,0);
 check(writes.size()==2,"exact two source writes");
 check(writes[0].view==(VkImageView)101&&writes[1].view==(VkImageView)102,"distinct views");
 check(writes[0].set!=writes[1].set&&writes[0].sampler==(VkSampler)77,"distinct sets/shared resource sampler");
 check(!p._spriteReady[0][missing],"invalid generic does not become cloud");
 float m[16]={};auto render=[&](uint32_t f){draws.clear();p.recordRender((VkCommandBuffer)1,(VkDescriptorSet)2,m,m,m,f);};
 render(0);check(draws.size()==3,"two generic plus cloud");
 check(draws[0].set==p._spriteSets[0][x]&&draws[0].first==x*PARTICLES_PER_SOURCE*6&&draws[0].count==18,"source A exact range");
 check(draws[1].set==p._spriteSets[0][y]&&draws[1].first==y*PARTICLES_PER_SOURCE*6,"source B exact range");
 check(draws[2].set==p._texDescSet,"cloud retains original sampler set");
 writes.clear();p.prepareSprites(rm,tm,1);
 check(writes.size()==2&&writes[0].set==p._spriteSets[1][x],"next slot independent descriptor");
 params.texture=b;p.updateSource(x,params);writes.clear();p.prepareSprites(rm,tm,1);
 check(writes[0].view==(VkImageView)102,"updated source resolved");
 check(p._spriteReady[0][x],"other slot host state unchanged");
 tm.m_textureMap.erase(2);writes.clear();p.prepareSprites(rm,tm,0);
 check(writes.empty()&&!p._spriteReady[0][x]&&!p._spriteReady[0][y],"deferred live views excluded after map erase");
 render(0);check(draws.size()==1&&draws[0].set==p._texDescSet,"unready sources skip without cloud substitution");
 auto b2=b+0x1000000000000ULL;tm.m_textureMap[2]=b2;rm.views[b2]=(VkImageView)202;
 p.prepareSprites(rm,tm,0);check(!p._spriteReady[0][y],"old generation not resurrected by replacement");
 params.texture=b2;p.updateSource(y,params);rm.views.erase(b2);p.prepareSprites(rm,tm,0);
 check(!p._spriteReady[0][y],"published handle missing actual view rejected");
 rm.views[b2]=(VkImageView)202;rm.sampler=VK_NULL_HANDLE;p.prepareSprites(rm,tm,0);
 check(!p._spriteReady[0][y],"missing sampler rejected");
 rm.sampler=(VkSampler)77;p.prepareSprites(rm,tm,0);check(p._spriteReady[0][y],"readiness recovery");
 p.destroySource(y);p.prepareSprites(rm,tm,0);check(!p._spriteReady[0][y],"destroy clears slot admission");
 params.texture=INVALID_TEXTURE;auto reused=p.createSource(params);check(reused==y&&!p._sources[y].cloud,"source slot reuse clears cloud identity");
 p.prepareSprites(rm,tm,0);render(0);check(draws.size()==1,"reuse has no stale descriptor draw");
 writes.clear();p.prepareSprites(rm,tm,PARTICLE_FRAMES);render(PARTICLE_FRAMES);
 check(writes.empty()&&draws.empty(),"invalid frame rejects before writes/binds");
 p._cloudTextureBound=false;render(0);check(draws.empty(),"unbound cloud unavailable");
 params.texture=a;p.updateSource(x,params);p.prepareSprites(rm,tm,0);render(0);
 check(draws.size()==1&&draws[0].set==p._spriteSets[0][x],"generic works without any cloud");
 {auto z=p.createSource(params);p.prepareSprites(rm,tm,0);
  check(p._spriteReady[0][x]&&p._spriteReady[0][z],"C1 two sources sharing one handle both admitted");p.destroySource(z);}
 {std::vector<TextureHandle> hs;for(uint32_t i=0;i<300;++i)hs.push_back(i%3==0?a:(i%3==1?(TextureHandle)0x77:INVALID_TEXTURE));
  bool small[256],big[300];tm.publishedTextureHandles(hs.data(),256,small);tm.publishedTextureHandles(hs.data(),300,big);
  bool same=true;for(uint32_t i=0;i<300;++i){bool e=tm.isPublishedTextureHandle(hs[i]);if(big[i]!=e||(i<256&&small[i]!=e))same=false;}
  check(same&&small[0]&&!small[1]&&!small[2]&&big[297],"C1 batch == per-handle (dup, unpublished, invalid, n>256 fallback)");}
 printf("layout gpuParticle=%zu gpuEmitter=%zu\n",sizeof(GPUParticle),sizeof(GPUEmitterParams));check(sizeof(GPUParticle)==80&&sizeof(GPUEmitterParams)==208,"actual unchanged GPU layouts"); // 208 (was 128): stale since 8c0082a08, not C1
 check(sizeof(p._spriteSets)==PARTICLE_FRAMES*MAX_PARTICLE_SOURCES*sizeof(VkDescriptorSet),"fixed descriptor handle storage");
 check(sizeof(p._spriteReady)==PARTICLE_FRAMES*MAX_PARTICLE_SOURCES,"fixed readiness storage");
 ParticleSystem q;q._ctx=&ctx;q.createDescriptors();q.createTexDescriptors();
 check(allocated==PARTICLE_FRAMES+1+PARTICLE_FRAMES*MAX_PARTICLE_SOURCES,"exact allocated set count");
 check(poolInfo.maxSets==allocated&&poolSamplers==1+PARTICLE_FRAMES*MAX_PARTICLE_SOURCES,"exact pool capacity");
 check(q._spriteSets[0][255]!=q._spriteSets[1][255]&&!q._spriteReady[1][255],"upper slot allocated and unwritten unavailable");
 q.cleanup();check(idle==1&&poolDestroyed==1&&q._ctx==nullptr&&q._spriteSets[1][255]==VK_NULL_HANDLE,"cleanup drops identities after existing idle");
 q.cleanup();check(idle==1&&poolDestroyed==1,"cleanup not repeated");
 q.prepareSprites(rm,tm,0);check(!q._spriteReady[0][0],"post cleanup unavailable");
 printf("PASS %u checks; source=%zu gpuParticle=%zu gpuEmitter=%zu system=%zu sets=%zu readiness=%zu\n",checks,sizeof(ParticleSource),sizeof(GPUParticle),sizeof(GPUEmitterParams),sizeof(ParticleSystem),sizeof(p._spriteSets),sizeof(p._spriteReady));
}
