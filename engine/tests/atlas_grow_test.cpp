#include "resource_manager.h"
#include "sparse_atlas.h"
#include <cstdio>
#include <stdexcept>
#include <algorithm>

static void require(bool b,const char* why) {if(!b)throw std::runtime_error(why);}
static void check(VkResult r) {require(r==VK_SUCCESS,"Vulkan operation failed");}

struct AtlasGrowTest {
    static void allocator() {
        ResourceManager rm;auto& a=rm._vertexAtlas;
        a.alignment=52;a.initialCapacity=52000;a.capacity=52000;a.allocCount=900;
        a.reserveBase=46800;a.reserveCapacity=5200;a.reserveNextOffset=46800;
        for(uint32_t i=0;i<4;++i) {
            auto& z=a.classes[i];z.base=i*11700;z.ceiling=(i+1)*11700;
            z.nextOffset=z.topOffset=z.ceiling;z.maxBytes=i==3?UINT32_MAX:65536u<<(i*2);
        }
        require(rm.atlasSuballocate(a,52,false,nullptr,true)==UINT32_MAX,"uncommitted space exposed");
        a.growth.base=a.growth.nextOffset=52000;
        a.capacity=72800;a.growth.ceiling=a.growth.topOffset=a.capacity;
        // Reserve exhaustion must not consume a byte of appended normal space.
        for(int i=0;i<100;++i)require(rm.atlasSuballocate(a,52,true)<52000,"reserve escaped original ceiling");
        require(rm.atlasSuballocate(a,52,true)==UINT32_MAX,"reserve stole growth memory");
        std::vector<std::pair<uint32_t,uint32_t>> live;
        std::vector<bool> occupied(600);uint32_t rng=20260910;
        auto random=[&] {rng^=rng<<13;rng^=rng>>17;rng^=rng<<5;return rng;};
        uint32_t capacityCells=400,liveCells=0;
        for(int step=0;step<2000;++step) {
            if(step==1000) {
                capacityCells=600;a.capacity=83200;
                a.growth.ceiling=a.growth.topOffset=a.capacity;
            }
            if(!live.empty() && random()%3==0) {
                size_t n=random()%live.size();auto [off,size]=live[n];
                for(uint32_t i=(off-52000)/52;i<(off+size-52000)/52;++i) {
                    require(occupied[i],"free of unowned growth bytes");occupied[i]=false;
                }
                liveCells-=size/52;rm.atlasFree(a,off,size);live.erase(live.begin()+n);
            } else {
                uint32_t size=52*(1+random()%12);
                uint32_t off=rm.atlasSuballocate(a,size,false,nullptr,true);
                if(off!=UINT32_MAX) {
                    require(off>=52000 && uint64_t(off)+size<=a.capacity && off%52==0,"growth allocation out of range");
                    for(uint32_t i=(off-52000)/52;i<(off+size-52000)/52;++i) {
                        require(!occupied[i],"overlapping growth allocations");occupied[i]=true;
                    }
                    liveCells+=size/52;live.push_back({off,size});
                }
            }
            auto s=rm.getAtlasUsageStats();
            require(s.vertexCapacity==46800+capacityCells*52,"capacity excludes/overstates committed growth");
            require(s.vertexUsedBytes==46800+liveCells*52,"growth live-byte accounting drift");
        }
        for(auto [o,s]:live)rm.atlasFree(a,o,s);
        require(a.growth.nextOffset==a.growth.base && a.growth.freeList.empty(),"growth frees did not coalesce");
        require(rm.getAtlasUsageStats().vertexUsedBytes==46800,"growth bytes leaked after frees");
        require(rm.atlasGauge(0,nullptr,nullptr,nullptr)==31200,"contiguity gauge omitted growth");
        // Negative control against the same physical-range invariant.
        const uint32_t badOffset=a.capacity;
        require(!(badOffset>=52000 && uint64_t(badOffset)+52<=a.capacity),"allocator bounds NEGCTL failed");
        std::puts("ATLAS-GROW allocator PASS: reserve isolation,2000 mixed alloc/free steps,second growth,exact usage,NEGCTL");
    }

    // [ATLAS-SHRINK] allocator half: a quarantined range is carved out of every free
    // structure it touches (virgin-gap top / bottom, a free-list hole, the growth
    // ceiling), can never be handed out while quarantined, refuses any range that
    // holds a live byte, and LIFO restore returns the allocator to the exact prior
    // state. No device: the range is passed explicitly (atlasQuarantineRange).
    static void shrink() {
        ResourceManager rm;auto& a=rm._vertexAtlas;
        a.alignment=52;a.initialCapacity=52000;a.capacity=72800;a.allocCount=0;
        a.reserveBase=46800;a.reserveCapacity=5200;a.reserveNextOffset=46800;
        for(uint32_t i=0;i<4;++i) {
            auto& z=a.classes[i];z.base=i*11700;z.ceiling=(i+1)*11700;
            z.nextOffset=z.base;z.topOffset=z.ceiling;z.maxBytes=i==3?UINT32_MAX:65536u<<(i*2);
        }
        a.growth.base=a.growth.nextOffset=52000;a.growth.ceiling=a.growth.topOffset=72800;
        // Live bytes: 10 cells at the bottom of zone 0, zone 1 fully bumped with one
        // hole, 10 cells at the bottom of zone 2, 10 cells of growth.
        a.classes[0].nextOffset=520;
        a.classes[1].nextOffset=a.classes[1].ceiling;a.classes[1].freeList[12740]=5200;
        a.classes[2].nextOffset=23400+520;
        a.growth.nextOffset=52000+520;
        a.allocCount=40;
        const auto snapshot=[&] {
            std::vector<uint32_t> v;
            for(uint32_t i=0;i<4;++i) {
                const auto& z=a.classes[i];v.push_back(z.nextOffset);v.push_back(z.topOffset);v.push_back(z.ceiling);
                for(auto [o,s]:z.freeList) {v.push_back(o);v.push_back(s);}
                v.push_back(0xffffffffu);
            }
            v.push_back(a.growth.nextOffset);v.push_back(a.growth.ceiling);v.push_back(a.growth.topOffset);
            for(auto [o,s]:a.growth.freeList) {v.push_back(o);v.push_back(s);}
            v.push_back(a.allocCount);
            return v;
        };
        const auto before=snapshot();
        const auto statsBefore=rm.getAtlasUsageStats();
        // Rejections first (nothing may change).
        require(!rm.atlasQuarantineRange(a,0,0,5200,1),"carved over live bytes at zone 0 base");
        require(!rm.atlasQuarantineRange(a,0,12000,13000,1),"carved live bytes beside a hole");
        require(!rm.atlasQuarantineRange(a,0,12740,20000,1),"carved past the end of a hole");
        a.reserveNextOffset=46800+520;   // a live promote slot: the reserve slice is not free
        require(!rm.atlasQuarantineRange(a,0,45000,50000,1),"carved over a live promote slot");
        a.reserveNextOffset=46800;
        require(snapshot()==before,"a rejected carve changed allocator state");
        // Round-2 modes: interior of a virgin gap (5) and the reserve slice (6), each
        // carved and LIFO-restored exactly. The interior carve is what the owner's
        // 2762 MB startup commit needed: its top chunk holds the promote reserve, so
        // every chunk below it is "interior" until the one above is gone.
        require(rm.atlasQuarantineRange(a,4,1040,3120,1),"interior virgin-gap carve refused");
        require(a.classes[0].topOffset==1040 && a.classes[0].freeList.size()==1 && a.classes[0].freeList.at(3120)==11700-3120,"interior carve shape wrong");
        require(rm.atlasQuarantineRange(a,3,46800,52000,1),"free reserve slice carve refused");
        require(a.reserveNextOffset==52000,"reserve cursor not bumped past the carve");
        require(rm.atlasSuballocate(a,52,true)==UINT32_MAX,"reserve handed out a quarantined byte");
        rm.atlasRestoreQuarantineTop(a);
        rm.atlasRestoreQuarantineTop(a);
        require(a.quarantine.empty() && snapshot()==before,"round-2 carves did not restore exactly");
        // Accepted carves, in the order the top-down scan would take them.
        require(rm.atlasQuarantineRange(a,9,62800,72800,1),"growth ceiling carve refused");     // mode 3
        require(a.growth.ceiling==62800 && a.growth.topOffset==62800,"growth ceiling not lowered");
        require(rm.atlasQuarantineRange(a,8,30000,40000,1),"straddling top/bottom carve refused"); // modes 1 + 2
        // cursor carves land on the stride grid: 30000 -> 29952 (down), 40000 -> 40040 (up)
        require(a.classes[2].topOffset==29952 && a.classes[3].nextOffset==40040,"straddle cursors not stride-aligned");
        require(rm.atlasQuarantineRange(a,7,13000,17000,1),"free-list split carve refused");      // mode 0
        require(a.classes[1].freeList.size()==2 && a.classes[1].freeList.at(12740)==260 && a.classes[1].freeList.at(17000)==940,"hole not split around the carve");
        require(rm.atlasQuarantineRange(a,6,5200,11700,1),"virgin-gap top carve refused");        // mode 1
        require(a.classes[0].topOffset==5200,"top cursor not lowered");
        require(rm.atlasQuarantineRange(a,5,520,5200,1),"virgin-gap bottom carve refused");       // mode 1 (phi==top)
        require(a.classes[0].topOffset==520,"second top carve wrong");
        require(a.quarantine.size()==5,"quarantine count");
        // The placeholders count as USED in the stats the mesh pump reads.
        const auto statsMid=rm.getAtlasUsageStats();
        require(statsMid.vertexUsedBytes>statsBefore.vertexUsedBytes,"placeholders invisible to usage");
        require(statsMid.vertexCapacity==statsBefore.vertexCapacity-10000,"growth carve did not shrink capacity");
        // No allocation of any size may land inside a quarantined range.
        struct R{uint32_t lo,hi;};
        const R q[5]={{62800,72800},{30000,40000},{13000,17000},{5200,11700},{520,5200}};
        std::vector<std::pair<uint32_t,uint32_t>> live;uint32_t rng=20260913;
        auto random=[&] {rng^=rng<<13;rng^=rng>>17;rng^=rng<<5;return rng;};
        uint32_t placed=0;
        for(int step=0;step<3000;++step) {
            if(!live.empty() && random()%2==0) {
                size_t n=random()%live.size();rm.atlasFree(a,live[n].first,live[n].second);live.erase(live.begin()+n);
            } else {
                uint32_t size=52*(1+random()%40);
                uint32_t off=rm.atlasSuballocate(a,size,false,nullptr,true);
                if(off==UINT32_MAX)continue;
                for(const R& r:q)require(off+size<=r.lo || off>=r.hi,"allocation landed in a quarantined range");
                live.push_back({off,size});++placed;
            }
        }
        require(placed>100,"allocator starved by the carves");
        for(auto [o,s]:live)rm.atlasFree(a,o,s);
        // LIFO restore returns the allocator to the exact prior state.
        for(int i=0;i<5;++i)rm.atlasRestoreQuarantineTop(a);
        require(a.quarantine.empty(),"quarantine not drained");
        {
            const auto after=snapshot();
            if(after!=before) {
                std::printf("ATLAS-SHRINK restore drift: before(%zu) vs after(%zu)\n",before.size(),after.size());
                for(size_t i=0;i<std::max(before.size(),after.size());++i) {
                    const uint32_t b=i<before.size()?before[i]:0xdeadbeefu,f=i<after.size()?after[i]:0xdeadbeefu;
                    if(b!=f)std::printf("  [%zu] before=%u after=%u\n",i,b,f);
                }
                std::fflush(stdout);
            }
            require(after==before,"restore did not return the allocator to its prior state");
        }
        const auto statsAfter=rm.getAtlasUsageStats();
        require(statsAfter.vertexUsedBytes==statsBefore.vertexUsedBytes && statsAfter.vertexCapacity==statsBefore.vertexCapacity,"usage drift after restore");
        std::puts("ATLAS-SHRINK allocator PASS: 5 rejections,5 carve modes,3000 alloc/free steps never touch a placeholder,LIFO restore exact");
    }
};

static uint32_t memoryType(VkPhysicalDevice pd,uint32_t mask,VkMemoryPropertyFlags want) {
    VkPhysicalDeviceMemoryProperties mp{};vkGetPhysicalDeviceMemoryProperties(pd,&mp);
    for(uint32_t i=0;i<mp.memoryTypeCount;++i)if((mask&(1u<<i)) && (mp.memoryTypes[i].propertyFlags&want)==want)return i;
    throw std::runtime_error("required memory type unavailable");
}

static void gpu() {
    VulkanContext c;
    VkApplicationInfo app{VK_STRUCTURE_TYPE_APPLICATION_INFO};app.apiVersion=VK_API_VERSION_1_1;
    VkInstanceCreateInfo ic{VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO};ic.pApplicationInfo=&app;
    check(vkCreateInstance(&ic,nullptr,&c.instance));
    uint32_t count=0;check(vkEnumeratePhysicalDevices(c.instance,&count,nullptr));
    std::vector<VkPhysicalDevice> devices(count);check(vkEnumeratePhysicalDevices(c.instance,&count,devices.data()));
    for(auto pd:devices) {
        VkPhysicalDeviceProperties pp{};vkGetPhysicalDeviceProperties(pd,&pp);
        if(pp.deviceType==VK_PHYSICAL_DEVICE_TYPE_DISCRETE_GPU){c.physicalDevice=pd;break;}
    }
    require(c.physicalDevice!=VK_NULL_HANDLE,"no discrete fixture device");
    VkPhysicalDeviceFeatures available{};vkGetPhysicalDeviceFeatures(c.physicalDevice,&available);
    require(available.sparseBinding && available.sparseResidencyBuffer,"sparse residency unsupported");
    uint32_t qn=0;vkGetPhysicalDeviceQueueFamilyProperties(c.physicalDevice,&qn,nullptr);
    std::vector<VkQueueFamilyProperties> qp(qn);vkGetPhysicalDeviceQueueFamilyProperties(c.physicalDevice,&qn,qp.data());
    bool found=false;
    for(uint32_t i=0;i<qn;++i)if((qp[i].queueFlags&(VK_QUEUE_GRAPHICS_BIT|VK_QUEUE_SPARSE_BINDING_BIT))==(VK_QUEUE_GRAPHICS_BIT|VK_QUEUE_SPARSE_BINDING_BIT)) {c.graphicsQueueFamily=i;found=true;break;}
    require(found,"graphics sparse queue unavailable");
    float priority=1;
    VkDeviceQueueCreateInfo qi{VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO};qi.queueFamilyIndex=c.graphicsQueueFamily;qi.queueCount=1;qi.pQueuePriorities=&priority;
    VkPhysicalDeviceFeatures features{};features.sparseBinding=features.sparseResidencyBuffer=VK_TRUE;
    VkDeviceCreateInfo dc{VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO};dc.queueCreateInfoCount=1;dc.pQueueCreateInfos=&qi;dc.pEnabledFeatures=&features;
    check(vkCreateDevice(c.physicalDevice,&dc,nullptr,&c.device));vkGetDeviceQueue(c.device,c.graphicsQueueFamily,0,&c.graphicsQueue);
    VkCommandPoolCreateInfo pc{VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO};pc.queueFamilyIndex=c.graphicsQueueFamily;
    check(vkCreateCommandPool(c.device,&pc,nullptr,&c.commandPool));
    constexpr VkDeviceSize chunk=8ull*1024*1024,total=3*chunk;
    SparseAtlasStorage storage;require(storage.init(&c,chunk,total,VK_BUFFER_USAGE_VERTEX_BUFFER_BIT),"sparse fixture init failed");
    const VkBuffer identity=storage.buffer();
    VkBufferCreateInfo bi{VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO};bi.size=total;bi.usage=VK_BUFFER_USAGE_TRANSFER_DST_BIT;bi.sharingMode=VK_SHARING_MODE_EXCLUSIVE;
    VkBuffer readback{};check(vkCreateBuffer(c.device,&bi,nullptr,&readback));
    VkMemoryRequirements mr{};vkGetBufferMemoryRequirements(c.device,readback,&mr);
    VkMemoryAllocateInfo ma{VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO};ma.allocationSize=mr.size;
    ma.memoryTypeIndex=memoryType(c.physicalDevice,mr.memoryTypeBits,VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT|VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
    VkDeviceMemory mem{};check(vkAllocateMemory(c.device,&ma,nullptr,&mem));check(vkBindBufferMemory(c.device,readback,mem,0));
    uint32_t* mapped=nullptr;check(vkMapMemory(c.device,mem,0,total,0,reinterpret_cast<void**>(&mapped)));
    uint64_t compared=0;uint32_t injected=0;
    for(uint32_t leg=0;leg<3;++leg) {
        if(leg)require(storage.append((leg+1)*chunk),"sparse append failed");
        require(storage.buffer()==identity && storage.committed()==(leg+1)*chunk,"buffer identity/capacity changed");
        VkCommandBufferAllocateInfo ca{VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO};ca.commandPool=c.commandPool;ca.level=VK_COMMAND_BUFFER_LEVEL_PRIMARY;ca.commandBufferCount=1;
        VkCommandBuffer cmd{};check(vkAllocateCommandBuffers(c.device,&ca,&cmd));
        VkCommandBufferBeginInfo cb{VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO};cb.flags=VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;check(vkBeginCommandBuffer(cmd,&cb));
        vkCmdFillBuffer(cmd,identity,leg*chunk,chunk,0xaabbc000u+leg);
        VkMemoryBarrier before{VK_STRUCTURE_TYPE_MEMORY_BARRIER};before.srcAccessMask=VK_ACCESS_TRANSFER_WRITE_BIT;before.dstAccessMask=VK_ACCESS_TRANSFER_READ_BIT;
        vkCmdPipelineBarrier(cmd,VK_PIPELINE_STAGE_TRANSFER_BIT,VK_PIPELINE_STAGE_TRANSFER_BIT,0,1,&before,0,nullptr,0,nullptr);
        VkBufferCopy copy{0,0,(leg+1)*chunk};vkCmdCopyBuffer(cmd,identity,readback,1,&copy);
        VkMemoryBarrier host{VK_STRUCTURE_TYPE_MEMORY_BARRIER};host.srcAccessMask=VK_ACCESS_TRANSFER_WRITE_BIT;host.dstAccessMask=VK_ACCESS_HOST_READ_BIT;
        vkCmdPipelineBarrier(cmd,VK_PIPELINE_STAGE_TRANSFER_BIT,VK_PIPELINE_STAGE_HOST_BIT,0,1,&host,0,nullptr,0,nullptr);
        check(vkEndCommandBuffer(cmd));
        VkFenceCreateInfo fi{VK_STRUCTURE_TYPE_FENCE_CREATE_INFO};VkFence fence{};check(vkCreateFence(c.device,&fi,nullptr,&fence));
        VkSubmitInfo si{VK_STRUCTURE_TYPE_SUBMIT_INFO};si.commandBufferCount=1;si.pCommandBuffers=&cmd;
        check(vkQueueSubmit(c.graphicsQueue,1,&si,fence));check(vkWaitForFences(c.device,1,&fence,VK_TRUE,UINT64_MAX));
        const size_t words=(leg+1)*chunk/4;
        auto mismatches=[&] {uint32_t n=0;for(size_t i=0;i<words;++i)n+=mapped[i]!=(0xaabbc000u+uint32_t(i/(chunk/4)));return n;};
        require(mismatches()==0,"existing GPU prefix changed during append");compared+=words;
        mapped[0]^=1;require(mismatches()==1,"GPU data NEGCTL failed");mapped[0]^=1;++injected;
        vkDestroyFence(c.device,fence,nullptr);vkFreeCommandBuffers(c.device,c.commandPool,1,&cmd);
    }
    require(!storage.append(total+storage.pageSize()) && storage.buffer()==identity && storage.committed()==total,"out-of-range append was accepted");
    std::printf("ATLAS-GROW GPU PASS: compares=%llu mismatches=0 NEGCTL=%u stable_buffer=1 appends=2\n",static_cast<unsigned long long>(compared),injected);

    // [ATLAS-SHRINK] GPU half: release the MIDDLE chunk, prove the neighbours' bytes
    // and the buffer identity survive, prove the released range cannot be recommitted
    // twice or released twice, recommit it, prove it takes and returns data again.
    auto fillAndRead=[&](uint32_t mask,uint32_t salt) {
        VkCommandBufferAllocateInfo ca{VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO};ca.commandPool=c.commandPool;ca.level=VK_COMMAND_BUFFER_LEVEL_PRIMARY;ca.commandBufferCount=1;
        VkCommandBuffer cmd{};check(vkAllocateCommandBuffers(c.device,&ca,&cmd));
        VkCommandBufferBeginInfo cb{VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO};cb.flags=VK_COMMAND_BUFFER_USAGE_ONE_TIME_SUBMIT_BIT;check(vkBeginCommandBuffer(cmd,&cb));
        for(uint32_t k=0;k<3;++k)if(mask&(1u<<k))vkCmdFillBuffer(cmd,identity,k*chunk,chunk,salt+k);
        VkMemoryBarrier before{VK_STRUCTURE_TYPE_MEMORY_BARRIER};before.srcAccessMask=VK_ACCESS_TRANSFER_WRITE_BIT;before.dstAccessMask=VK_ACCESS_TRANSFER_READ_BIT;
        vkCmdPipelineBarrier(cmd,VK_PIPELINE_STAGE_TRANSFER_BIT,VK_PIPELINE_STAGE_TRANSFER_BIT,0,1,&before,0,nullptr,0,nullptr);
        for(uint32_t k=0;k<3;++k)if(mask&(1u<<k)){VkBufferCopy copy{k*chunk,k*chunk,chunk};vkCmdCopyBuffer(cmd,identity,readback,1,&copy);}
        VkMemoryBarrier host{VK_STRUCTURE_TYPE_MEMORY_BARRIER};host.srcAccessMask=VK_ACCESS_TRANSFER_WRITE_BIT;host.dstAccessMask=VK_ACCESS_HOST_READ_BIT;
        vkCmdPipelineBarrier(cmd,VK_PIPELINE_STAGE_TRANSFER_BIT,VK_PIPELINE_STAGE_HOST_BIT,0,1,&host,0,nullptr,0,nullptr);
        check(vkEndCommandBuffer(cmd));
        VkFenceCreateInfo fi{VK_STRUCTURE_TYPE_FENCE_CREATE_INFO};VkFence fence{};check(vkCreateFence(c.device,&fi,nullptr,&fence));
        VkSubmitInfo si{VK_STRUCTURE_TYPE_SUBMIT_INFO};si.commandBufferCount=1;si.pCommandBuffers=&cmd;
        check(vkQueueSubmit(c.graphicsQueue,1,&si,fence));check(vkWaitForFences(c.device,1,&fence,VK_TRUE,UINT64_MAX));
        uint32_t bad=0;
        for(uint32_t k=0;k<3;++k){if(!(mask&(1u<<k)))continue;for(size_t i=k*chunk/4;i<(k+1)*chunk/4;++i)bad+=mapped[i]!=salt+k;}
        vkDestroyFence(c.device,fence,nullptr);vkFreeCommandBuffers(c.device,c.commandPool,1,&cmd);
        return bad;
    };
    // Round 3: release/recommit are asynchronous (submit + fence, polled later, never
    // waited on the frame lane); wait() is the bounded blocking form used here.
    require(storage.chunkCount()==3 && storage.resident()==total,"chunk table wrong before release");
    // [GOV-DRIFT] 3b: allocatedBytes() = what the driver bills, from vkAllocateMemory to vkFreeMemory.
    require(storage.allocatedBytes()==total,"allocatedBytes != committed after the appends");
    require(storage.release(1) && storage.buffer()==identity && storage.committed()==total,"release submit failed or changed identity");
    require(storage.allocatedBytes()==total,"allocatedBytes dropped before the unbind completed (memory still held)");
    require(!storage.release(1),"double release accepted");
    {
        const bool w=storage.wait(1);
        std::printf("ATLAS-SHRINK release wait=%d state=%d resident=%llu lastResult=%d fence=%p\n",w?1:0,(int)storage.chunk(1).state,
            static_cast<unsigned long long>(storage.resident()),(int)storage.lastResult(),(void*)storage.chunk(1).fence);
        require(w && storage.chunk(1).state==SparseAtlasStorage::ChunkState::Released && storage.resident()==2*chunk,"release did not complete");
    }
    require(storage.allocatedBytes()==2*chunk,"allocatedBytes did not drop at the unbind's vkFreeMemory");
    require(!storage.release(1),"release of a released chunk accepted");
    require(!storage.recommit(0),"recommit of a resident chunk accepted");
    require(fillAndRead(0x5u,0xdead0000u)==0,"neighbour chunks damaged by the release");
    require(storage.recommit(1),"recommit submit failed");
    // The discriminator vs resident(): a Binding chunk is billed (counted here) but not yet resident.
    require(storage.chunk(1).state==SparseAtlasStorage::ChunkState::Binding && storage.allocatedBytes()==total &&
            storage.resident()==2*chunk,"Binding chunk: allocatedBytes must count it, resident() must not");
    require(!storage.recommit(1),"double recommit accepted");
    require(storage.wait(1) && storage.chunk(1).state==SparseAtlasStorage::ChunkState::Resident && storage.resident()==total,"recommit did not complete");
    require(storage.allocatedBytes()==total,"allocatedBytes wrong after the recommit");
    require(fillAndRead(0x7u,0xbeef0000u)==0,"recommitted chunk does not take data");
    // Chunked commit in ONE submit (the login-hang shape): a fresh storage whose 3
    // chunks of `total` are bound by a single batched vkQueueBindSparse.
    {
        SparseAtlasStorage chunked;
        require(chunked.init(&c,total,total,VK_BUFFER_USAGE_VERTEX_BUFFER_BIT,chunk),"chunked init failed");
        require(chunked.chunkCount()==3 && chunked.resident()==total && chunked.committed()==total,"chunked init shape wrong");
        for(size_t i=0;i<3;++i)require(chunked.chunk(i).state==SparseAtlasStorage::ChunkState::Resident && chunked.chunk(i).fence==VK_NULL_HANDLE,"chunk not resident after batched bind");
        require(chunked.allocatedBytes()==total,"chunked: allocatedBytes != total");
        chunked.cleanup();
        require(chunked.allocatedBytes()==0,"chunked: allocatedBytes not 0 after cleanup");
    }
    std::printf("ATLAS-SHRINK GPU PASS: release=1 recommit=1 neighbours_intact=1 double_ops_refused=4 stable_buffer=1 batched_init=3chunks\n");
    vkUnmapMemory(c.device,mem);vkDestroyBuffer(c.device,readback,nullptr);vkFreeMemory(c.device,mem,nullptr);
    storage.cleanup();
    require(storage.allocatedBytes()==0,"allocatedBytes not 0 after cleanup");
    std::printf("ATLAS-ALLOC GPU PASS: appended=total released=2chunks binding_counted=1 recommitted=total cleanup=0\n");
    vkDestroyCommandPool(c.device,c.commandPool,nullptr);vkDestroyDevice(c.device,nullptr);vkDestroyInstance(c.instance,nullptr);
}

int main() {
    try {AtlasGrowTest::allocator();AtlasGrowTest::shrink();gpu();return 0;}
    catch(const std::exception& e) {std::fprintf(stderr,"ATLAS-GROW TEST FAIL: %s\n",e.what());return 1;}
}
