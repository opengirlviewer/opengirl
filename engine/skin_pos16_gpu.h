#pragma once
#include "skin_pos16.h"
#include "vk_context.h"

// PIN_RENDER uploads retain optional fp32 reference positions in host memory.
// PIN_ENGINE writes only its fenced per-frame draw records. No texture locks.
class SkinPosition16 {
    struct Buffer { VkBuffer b{}; VkDeviceMemory m{}; void* p{}; VkDeviceSize size{}; };
    VulkanContext* ctx{};
    Buffer draws[kEngineFramesInFlight], staging[kEngineFramesInFlight], originals[4];
    uint32_t used[4]{};
    static constexpr VkDeviceSize DrawBytes=sizeof(SkinPositionRecord)*MAX_TRANSFORMS;
    void make(Buffer& b,VkDeviceSize n,bool host) {
        b.size=n;
        ctx->createVkBuffer(n,VK_BUFFER_USAGE_STORAGE_BUFFER_BIT|VK_BUFFER_USAGE_TRANSFER_SRC_BIT|VK_BUFFER_USAGE_TRANSFER_DST_BIT,
            host ? VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT|VK_MEMORY_PROPERTY_HOST_COHERENT_BIT:VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,b.b,b.m);
        if(host){VK_CHECK(vkMapMemory(ctx->device,b.m,0,n,0,&b.p));std::memset(b.p,0,size_t(n));}
    }
public:
    uint32_t pixelSamples=0;
    uint64_t lastPixelSample=0;
    uint64_t nextPixelCandidate=2200;
    bool probeDue(uint64_t frame) const {
        return skinPos16Oracle() && skinPos16Enabled() && pixelSamples<3 && frame>=nextPixelCandidate && frame>=lastPixelSample+450;
    }
    void probed(uint64_t frame) { nextPixelCandidate=frame+13+((uint32_t(frame)*1103515245u+12345u)>>16)%19; }
    void init(VulkanContext* c,const VkDescriptorSet* scene,const VkDescriptorSet* hud) {
        ctx=c;
        VkPhysicalDeviceProperties props{};vkGetPhysicalDeviceProperties(ctx->physicalDevice,&props);
        const VkDeviceSize chunk=std::min<VkDeviceSize>(128ull*1024*1024,props.limits.maxStorageBufferRange);
        const VkDeviceSize drawBytes=skinPos16Enabled()?DrawBytes:16;
        for(auto& b:originals)make(b,skinPos16Enabled()&&skinPos16Oracle()?chunk:16,true);
        for(uint32_t f=0;f<kEngineFramesInFlight;++f){
            make(draws[f],drawBytes,false);make(staging[f],drawBytes,true);
            VkDescriptorBufferInfo infos[5]{};infos[0]={draws[f].b,0,drawBytes};
            for(int i=0;i<4;++i)infos[i+1]={originals[i].b,0,originals[i].size};
            for(auto set:{scene[f],hud[f]}){VkWriteDescriptorSet writes[5]{};
                for(uint32_t i=0;i<5;++i){auto& w=writes[i];w.sType=VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;w.dstSet=set;w.dstBinding=24+i;w.descriptorCount=1;w.descriptorType=VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;w.pBufferInfo=&infos[i];}
                vkUpdateDescriptorSets(ctx->device,5,writes,0,nullptr);}
        }
        std::printf("[SKIN-POS16] enabled=%d stride=80 fp32Stride=84 thresholdM=2 oracle=%d referenceMiB=%llu bindings=24-28\n",skinPos16Enabled(),skinPos16Oracle(),(unsigned long long)(originals[0].size*4/1024/1024));
    }
    bool retain(const SkinnedPBRVertex* src,uint32_t n,SkinPositionRecord& r) {
        if(!skinPos16Oracle())return true;
        for(uint32_t c=0;c<4;++c)if(uint64_t(used[c])+uint64_t(n)*3<=originals[c].size/4){
            r.reference[0]=c;r.reference[1]=used[c];float* dst=static_cast<float*>(originals[c].p)+used[c];
            for(uint32_t i=0;i<n;++i)std::memcpy(dst+i*3,src[i].pos,12);
            used[c]+=n*3;return true;
        }
        std::fprintf(stderr,"[SKIN-POS16] diagnostic reference capacity exhausted; admission INVALID\n");
        std::abort(); // Diagnostics may never silently test a subset.
    }
    SkinPositionRecord* mapped(uint32_t f){return static_cast<SkinPositionRecord*>(staging[f].p);}
    void carry(uint32_t dst,uint32_t src,uint32_t count){if(skinPos16Enabled())std::memcpy(mapped(dst),mapped(src),size_t(count)*sizeof(SkinPositionRecord));}
    void record(VkCommandBuffer cmd,uint32_t f,uint32_t count){
        if(!count)return;VkBufferCopy cp{0,0,VkDeviceSize(count)*sizeof(SkinPositionRecord)};
        VkMemoryBarrier before{VK_STRUCTURE_TYPE_MEMORY_BARRIER};before.srcAccessMask=VK_ACCESS_SHADER_READ_BIT|VK_ACCESS_HOST_WRITE_BIT;before.dstAccessMask=VK_ACCESS_TRANSFER_READ_BIT|VK_ACCESS_TRANSFER_WRITE_BIT;
        vkCmdPipelineBarrier(cmd,VK_PIPELINE_STAGE_VERTEX_SHADER_BIT|VK_PIPELINE_STAGE_HOST_BIT,VK_PIPELINE_STAGE_TRANSFER_BIT,0,1,&before,0,nullptr,0,nullptr);
        vkCmdCopyBuffer(cmd,staging[f].b,draws[f].b,1,&cp);
        VkMemoryBarrier b{VK_STRUCTURE_TYPE_MEMORY_BARRIER};b.srcAccessMask=VK_ACCESS_TRANSFER_WRITE_BIT;b.dstAccessMask=VK_ACCESS_SHADER_READ_BIT;
        vkCmdPipelineBarrier(cmd,VK_PIPELINE_STAGE_TRANSFER_BIT,VK_PIPELINE_STAGE_VERTEX_SHADER_BIT,0,1,&b,0,nullptr,0,nullptr);
    }
    void oracleMode(uint32_t f,uint32_t count,float mode){for(uint32_t i=0;i<count;++i)mapped(f)[i].radius[3]=mode;}
    void cleanup(){if(!ctx)return;auto free=[&](Buffer& b){if(b.p)vkUnmapMemory(ctx->device,b.m);if(b.b)vkDestroyBuffer(ctx->device,b.b,nullptr);if(b.m)vkFreeMemory(ctx->device,b.m,nullptr);b={};};
        for(auto& b:draws)free(b);for(auto& b:staging)free(b);for(auto& b:originals)free(b);ctx=nullptr;}
};
