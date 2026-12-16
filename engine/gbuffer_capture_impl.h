#pragma once
#include "gbuffer_capture_contract.h"
#include "ladder_gpu.h"   /* [GI2 r4] device_wait_idle: the builder queue's host sync */
#include <filesystem>
#include <fstream>
#include <stdexcept>
#include <array>
#include <sstream>

// Explicit utility invocation only. Caller has already crossed callerMutationBarrier.
namespace gbuffer_capture {
// width/height 0 = the frame's render extent (every target before [VOLUMETRIC]); non-zero = the
// target's own extent (the half-res volumetric in-scatter), also written into its json entry.
struct Target { VkImage image; VkFormat format; const char* name; VkImageLayout layout; bool normal;
                 uint32_t width = 0; uint32_t height = 0; };
inline VkExtent2D targetExtent(const Target& t,VkExtent2D frame){return (t.width&&t.height)?VkExtent2D{t.width,t.height}:frame;}
inline void check(VkResult r,const char* operation) {
    if(r!=VK_SUCCESS)throw std::runtime_error(std::string(operation)+" VkResult="+std::to_string(int(r)));
}
struct Staging {
    VkDevice device{};VkBuffer buffer{};VkDeviceMemory memory{};void* mapped{};
    ~Staging(){if(mapped)vkUnmapMemory(device,memory);if(buffer)vkDestroyBuffer(device,buffer,nullptr);if(memory)vkFreeMemory(device,memory,nullptr);}
    void create(VulkanContext& ctx,uint64_t bytes){
        device=ctx.device;VkBufferCreateInfo bi{VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO};bi.size=bytes;bi.usage=VK_BUFFER_USAGE_TRANSFER_DST_BIT;bi.sharingMode=VK_SHARING_MODE_EXCLUSIVE;
        check(vkCreateBuffer(device,&bi,nullptr,&buffer),"capture create buffer");
        VkMemoryRequirements req{};vkGetBufferMemoryRequirements(device,buffer,&req);
        VkPhysicalDeviceMemoryProperties props{};vkGetPhysicalDeviceMemoryProperties(ctx.physicalDevice,&props);
        uint32_t type=UINT32_MAX;const auto flags=VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT|VK_MEMORY_PROPERTY_HOST_COHERENT_BIT;
        for(uint32_t i=0;i<props.memoryTypeCount;i++)if((req.memoryTypeBits&(1u<<i))&&(props.memoryTypes[i].propertyFlags&flags)==flags){type=i;break;}
        if(type==UINT32_MAX)throw std::runtime_error("capture: no coherent staging memory");
        VkMemoryAllocateInfo ai{VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO};ai.allocationSize=req.size;ai.memoryTypeIndex=type;
        check(vkAllocateMemory(device,&ai,nullptr,&memory),"capture allocate");check(vkBindBufferMemory(device,buffer,memory,0),"capture bind");
    }
};
struct Commands {
    VulkanContext& ctx;VkCommandBuffer cmd{};VkFence fence{};bool pending=false;
    ~Commands(){if(pending)ladder_gpu::device_wait_idle(ctx.device);if(fence)vkDestroyFence(ctx.device,fence,nullptr);if(cmd)vkFreeCommandBuffers(ctx.device,ctx.commandPool,1,&cmd);}
    void begin(){VkCommandBufferAllocateInfo a{VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO};a.commandPool=ctx.commandPool;a.level=VK_COMMAND_BUFFER_LEVEL_PRIMARY;a.commandBufferCount=1;check(vkAllocateCommandBuffers(ctx.device,&a,&cmd),"capture command allocation");VkCommandBufferBeginInfo b{VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO};b.flags=VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;check(vkBeginCommandBuffer(cmd,&b),"capture begin");}
    void finish(){check(vkEndCommandBuffer(cmd),"capture end");VkFenceCreateInfo f{VK_STRUCTURE_TYPE_FENCE_CREATE_INFO};check(vkCreateFence(ctx.device,&f,nullptr,&fence),"capture fence");VkSubmitInfo s{VK_STRUCTURE_TYPE_SUBMIT_INFO};s.commandBufferCount=1;s.pCommandBuffers=&cmd;VkResult result=VK_SUCCESS;
        ctx.withQueue([&]{result=vkQueueSubmit(ctx.graphicsQueue,1,&s,fence);});
        if(result==VK_ERROR_DEVICE_LOST)ctx.deviceLostSeen.store(true,std::memory_order_release);
        check(result,"capture submit");pending=true;result=vkWaitForFences(ctx.device,1,&fence,VK_TRUE,UINT64_MAX);
        if(result==VK_ERROR_DEVICE_LOST)ctx.deviceLostSeen.store(true,std::memory_order_release);
        check(result,"capture wait");pending=false;
    }
};
inline void writeFile(const std::filesystem::path& p,const void* bytes,size_t count){
    std::ofstream out(p,std::ios::binary|std::ios::trunc);out.exceptions(std::ios::badbit|std::ios::failbit);out.write(static_cast<const char*>(bytes),std::streamsize(count));out.close();
}
inline uint8_t byte(float v){if(!std::isfinite(v))return 0;return uint8_t(std::max(0.f,std::min(1.f,v))*255.f);}
template<size_t N>
inline void run(VulkanContext& ctx,VkExtent2D extent,const std::array<Target,N>& targets,const char* directory){
    if(!directory||!*directory)throw std::runtime_error("capture: empty output directory");
    std::filesystem::path dir(directory);if(!std::filesystem::is_directory(dir))throw std::runtime_error("capture: output directory does not exist");
    // The success marker is published last; failure cannot leave this invocation marked complete.
    std::filesystem::remove(dir/"gbuf_capture.json");
    std::array<uint64_t,N> sizes{};uint64_t total=0;
    for(size_t i=0;i<targets.size();i++){
        const VkExtent2D te=targetExtent(targets[i],extent);
        if(!targets[i].image||!checkedSize(te.width,te.height,targets[i].format,sizes[i]))throw std::runtime_error("capture: unsupported format, image or extent");
        if(sizes[i]>maxCaptureBytes-total)throw std::runtime_error("capture: aggregate size exceeds 1GiB");total+=sizes[i];
    }
    // Fail inaccessible paths before GPU allocations or transitions.
    {std::ofstream probe(dir/"gbuf_capture.json.tmp",std::ios::binary|std::ios::trunc);probe.exceptions(std::ios::badbit|std::ios::failbit);probe.close();}
    check(ladder_gpu::device_wait_idle(ctx.device),"capture pre-copy idle");
    std::array<Staging,N> staging;
    for(size_t i=0;i<targets.size();i++)staging[i].create(ctx,sizes[i]);
    // Destruction order is deliberate: submitted commands finish before staging is freed.
    Commands commands{ctx};commands.begin();
    for(size_t i=0;i<targets.size();i++){
        const auto& t=targets[i];auto f=describe(t.format);const VkExtent2D te=targetExtent(t,extent);
        VkImageMemoryBarrier b{VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER};b.oldLayout=t.layout;b.newLayout=VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;b.srcQueueFamilyIndex=b.dstQueueFamilyIndex=VK_QUEUE_FAMILY_IGNORED;b.image=t.image;b.subresourceRange={f.barrierAspect,0,1,0,1};b.srcAccessMask=VK_ACCESS_MEMORY_WRITE_BIT;b.dstAccessMask=VK_ACCESS_TRANSFER_READ_BIT;
        vkCmdPipelineBarrier(commands.cmd,VK_PIPELINE_STAGE_ALL_COMMANDS_BIT,VK_PIPELINE_STAGE_TRANSFER_BIT,0,0,nullptr,0,nullptr,1,&b);
        VkBufferImageCopy region{};region.imageSubresource={f.copyAspect,0,0,1};region.imageExtent={te.width,te.height,1};vkCmdCopyImageToBuffer(commands.cmd,t.image,VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,staging[i].buffer,1,&region);
        b.oldLayout=VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;b.newLayout=t.layout;b.srcAccessMask=VK_ACCESS_TRANSFER_READ_BIT;b.dstAccessMask=VK_ACCESS_MEMORY_READ_BIT|VK_ACCESS_MEMORY_WRITE_BIT;
        vkCmdPipelineBarrier(commands.cmd,VK_PIPELINE_STAGE_TRANSFER_BIT,VK_PIPELINE_STAGE_ALL_COMMANDS_BIT,0,0,nullptr,0,nullptr,1,&b);
    }
    commands.finish();
    std::ostringstream meta;meta<<"{\"schema\":1,\"complete\":true,\"width\":"<<extent.width<<",\"height\":"<<extent.height<<",\"byteOrder\":\"little-endian\",\"targets\":[";
    for(size_t i=0;i<targets.size();i++){
        auto& s=staging[i];const auto& t=targets[i];const auto f=describe(t.format);check(vkMapMemory(ctx.device,s.memory,0,sizes[i],0,&s.mapped),"capture map");
        const VkExtent2D te=targetExtent(t,extent);const size_t pixels=size_t(te.width)*te.height;
        const std::string stem=std::string("gbuf_")+t.name;
        writeFile(dir/(stem+".native"),s.mapped,size_t(sizes[i]));
        std::vector<uint8_t> rgb(pixels*3);std::vector<float> depth;
        if(f.depth)depth.resize(pixels);
        const auto* src=static_cast<const uint8_t*>(s.mapped);float lo=1.f,hi=0.f;
        for(size_t p=0;p<pixels;p++){
            if(f.depth){float z;memcpy(&z,src+p*4,4);depth[p]=z;if(std::isfinite(z)){lo=std::min(lo,z);hi=std::max(hi,z);}rgb[p*3]=rgb[p*3+1]=rgb[p*3+2]=byte(z);}
            else for(size_t c=0;c<3;c++){
                if(t.format==albedoFormat)rgb[p*3+c]=src[p*4+c];
                else if(t.format==vectorFormat){uint16_t bits;memcpy(&bits,src+p*8+c*2,2);float v=halfToFloat(bits);rgb[p*3+c]=byte(t.normal?v*.5f+.5f:v);}
                else if(t.format==VK_FORMAT_R32G32B32A32_SFLOAT){float v;memcpy(&v,src+p*16+c*4,4);rgb[p*3+c]=byte(v);}
                else throw std::runtime_error("capture: unsupported color decoder");
            }
        }
        std::string header="P6\n"+std::to_string(te.width)+" "+std::to_string(te.height)+"\n255\n";
        std::ofstream ppm(dir/(stem+".ppm"),std::ios::binary|std::ios::trunc);ppm.exceptions(std::ios::badbit|std::ios::failbit);ppm.write(header.data(),header.size());ppm.write(reinterpret_cast<const char*>(rgb.data()),rgb.size());ppm.close();
        if(f.depth){std::ofstream raw(dir/"gbuf_depth_raw.bin",std::ios::binary|std::ios::trunc);raw.exceptions(std::ios::badbit|std::ios::failbit);raw.write(reinterpret_cast<const char*>(&te.width),4);raw.write(reinterpret_cast<const char*>(&te.height),4);raw.write(reinterpret_cast<const char*>(&lo),4);raw.write(reinterpret_cast<const char*>(&hi),4);raw.write(reinterpret_cast<const char*>(depth.data()),depth.size()*4);raw.close();}
        if(i)meta<<',';meta<<"{\"name\":\""<<t.name<<"\"";
        if(t.width&&t.height)meta<<",\"width\":"<<t.width<<",\"height\":"<<t.height;   // own extent only: older entries unchanged
        meta<<",\"vkFormat\":"<<t.format<<",\"bytes\":"<<sizes[i]<<",\"copyAspect\":"<<f.copyAspect<<",\"restoredLayout\":"<<t.layout<<",\"numericFile\":\""<<stem<<".native\"}";
    }
    meta<<"]}\n";auto text=meta.str();writeFile(dir/"gbuf_capture.json.tmp",text.data(),text.size());std::filesystem::rename(dir/"gbuf_capture.json.tmp",dir/"gbuf_capture.json");
}
}
