#include "vram_ledger.h"
#include "sparse_atlas.h"
#include <algorithm>
#include <cstdio>
#include "atlas_granule.h"   // [ATLAS-P1] stride-aligned chunk granule (pure; QC selftest)

bool SparseAtlasStorage::init(VulkanContext* ctx, VkDeviceSize initial,
                             VkDeviceSize maximum, VkBufferUsageFlags usage,
                             VkDeviceSize chunkBytes, VkDeviceSize alignGranule) {
    _ctx=ctx;
    VkBufferCreateInfo bi{VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO};
    bi.flags=VK_BUFFER_CREATE_SPARSE_BINDING_BIT | VK_BUFFER_CREATE_SPARSE_RESIDENCY_BIT;
    bi.size=maximum; bi.usage=usage | VK_BUFFER_USAGE_TRANSFER_DST_BIT | VK_BUFFER_USAGE_TRANSFER_SRC_BIT;
    bi.sharingMode=VK_SHARING_MODE_EXCLUSIVE;
    _lastResult=vkCreateBuffer(ctx->device,&bi,nullptr,&_buffer);
    if (_lastResult!=VK_SUCCESS) { _buffer=VK_NULL_HANDLE; return false; }
    VkMemoryRequirements req{};vkGetBufferMemoryRequirements(ctx->device,_buffer,&req);
    _pageSize=req.alignment;
    // Keep the allocator's public capacity representable and only expose whole
    // resident pages. The unused virtual tail may be less than one sparse page.
    _maximum=(maximum/_pageSize)*_pageSize;
    if (!initial || initial%_pageSize || initial>_maximum) {cleanup();return false;}
    // [ATLAS-SHRINK] chunk granule, page-rounded (0 = one allocation per append).
    // [ATLAS-P1 lane M 10-03] with alignGranule (the atlas stride) the granule is the smallest multiple of
    // lcm(page, stride) >= chunkBytes, so every chunk edge is stride-aligned and a carve never strands a sliver.
    _chunkBytes=static_cast<VkDeviceSize>(atlas_granule::chunk_bytes(_pageSize,alignGranule,chunkBytes,alignGranule>1));
    VkPhysicalDeviceMemoryProperties mp{};
    vkGetPhysicalDeviceMemoryProperties(ctx->physicalDevice,&mp);
    bool found=false;
    for (uint32_t i=0;i<mp.memoryTypeCount;++i) {
        if ((req.memoryTypeBits&(1u<<i)) && (mp.memoryTypes[i].propertyFlags&VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT)) {
            _memoryType=i;_heapIndex=mp.memoryTypes[i].heapIndex;found=true;break;
        }
    }
    if (!found) {cleanup();return false;}
    _chunks.reserve(64);
    if (!append(initial)) {cleanup();return false;}
    return true;
}

// Queue one vkQueueBindSparse for c's range -> mem (VK_NULL_HANDLE = unbind) with a
// fresh fence stored on the chunk. Returns as soon as the bind is QUEUED. This
// binding covers only this range; no other range is rebound, so older scene
// submissions keep using their original addresses.
bool SparseAtlasStorage::submitBind(Chunk& c, VkDeviceMemory mem) {
    VkFenceCreateInfo fi{VK_STRUCTURE_TYPE_FENCE_CREATE_INFO};VkFence fence{};
    _lastResult=vkCreateFence(_ctx->device,&fi,nullptr,&fence);
    if (_lastResult!=VK_SUCCESS)return false;
    VkSparseMemoryBind range{};
    range.resourceOffset=c.offset;range.size=c.size;range.memory=mem;range.memoryOffset=0;
    VkSparseBufferMemoryBindInfo bb{};bb.buffer=_buffer;bb.bindCount=1;bb.pBinds=&range;
    VkBindSparseInfo si{VK_STRUCTURE_TYPE_BIND_SPARSE_INFO};si.bufferBindCount=1;si.pBufferBinds=&bb;
    _lastResult=_ctx->withQueue([&] {return vkQueueBindSparse(_ctx->graphicsQueue,1,&si,fence);});
    if (_lastResult!=VK_SUCCESS) {
        vkDestroyFence(_ctx->device,fence,nullptr);
        if (_lastResult==VK_ERROR_DEVICE_LOST)_ctx->deviceLostSeen.store(true,std::memory_order_relaxed);
        return false;
    }
    c.fence=fence;
    return true;
}

void SparseAtlasStorage::freeChunkMemory(VkDeviceMemory mem, VkDeviceSize size) {
    vkFreeMemory(_ctx->device,mem,nullptr);
    _allocatedBytes.fetch_sub(size,std::memory_order_relaxed);
}

bool SparseAtlasStorage::poll(size_t i) {
    if (i>=_chunks.size()) return true;
    Chunk& c=_chunks[i];
    if (c.fence==VK_NULL_HANDLE) return true;          // nothing in flight
    const VkResult r=vkGetFenceStatus(_ctx->device,c.fence);
    if (r==VK_NOT_READY) return false;
    vkDestroyFence(_ctx->device,c.fence,nullptr);
    c.fence=VK_NULL_HANDLE;
    if (r!=VK_SUCCESS) {
        _lastResult=r;
        if (r==VK_ERROR_DEVICE_LOST)_ctx->deviceLostSeen.store(true,std::memory_order_relaxed);
        // Leave ownership consistent: an unbind that failed keeps its memory bound
        // (state back to Resident); a bind that failed frees what it allocated.
        if (c.state==ChunkState::Unbinding) c.state=ChunkState::Resident;
        else if (c.state==ChunkState::Binding) {
            if (c.memory!=VK_NULL_HANDLE) freeChunkMemory(c.memory,c.size);
            c.memory=VK_NULL_HANDLE;c.state=ChunkState::Released;
        }
        return true;
    }
    if (c.state==ChunkState::Unbinding) {
        freeChunkMemory(c.memory,c.size);
        c.memory=VK_NULL_HANDLE;
        c.state=ChunkState::Released;
    } else if (c.state==ChunkState::Binding) {
        c.state=ChunkState::Resident;
    }
    return true;
}

bool SparseAtlasStorage::wait(size_t i, uint64_t timeoutNs) {
    if (i>=_chunks.size()) return false;
    Chunk& c=_chunks[i];
    if (c.fence==VK_NULL_HANDLE) return true;
    _lastResult=VK_SUCCESS;   // report THIS wait, not a refused call that preceded it
    const VkResult r=vkWaitForFences(_ctx->device,1,&c.fence,VK_TRUE,timeoutNs);
    if (r==VK_TIMEOUT) {
        std::fprintf(stderr,"[VRAM-GOV] WAIT-TIMEOUT where=sparse-bind chunk=%zu state=%d offsetMB=%.0f sizeMB=%.0f -- treating as device loss\n",
            i,(int)c.state,c.offset/1048576.0,c.size/1048576.0);
        std::fflush(stderr);
        _ctx->deviceLostSeen.store(true,std::memory_order_relaxed);
        _lastResult=VK_ERROR_DEVICE_LOST;
        return false;
    }
    poll(i);
    return r==VK_SUCCESS && _lastResult==VK_SUCCESS;
}

bool SparseAtlasStorage::append(VkDeviceSize next) {
    if (!_buffer || next<=_committed || next>_maximum || next%_pageSize) {
        _lastResult=VK_ERROR_INITIALIZATION_FAILED;return false;
    }
    // Commit [_committed, next) as consecutive chunks of at most _chunkBytes -- one
    // VkDeviceMemory per chunk (that is what makes a chunk releasable later) but ONE
    // vkQueueBindSparse carrying every chunk's bind and ONE bounded fence wait.
    //
    // ROUND 3 (2026-09-13, owner's 3070, login at a club: the viewer re-creates the
    // engine at login, and the second instance never got past initAtlasBuffers --
    // nothing printed after the default-texture pool block, UDP alive for minutes).
    // Round 1 turned the single startup bind into 41 SEQUENTIAL binds, each with an
    // UNBOUNDED vkWaitForFences, on the freshly created device. The pre-round-1
    // shape -- one submit, one wait per atlas -- is restored here; the wait is now
    // bounded and a timeout is reported as [VRAM-GOV] WAIT-TIMEOUT and treated as
    // device loss (init fails -> createAtlas falls back to the plain buffer path),
    // never spun on.
    std::vector<VkSparseMemoryBind> binds;
    const size_t firstNew=_chunks.size();
    for (VkDeviceSize at=_committed; at<next;) {
        const VkDeviceSize size=_chunkBytes?std::min(_chunkBytes,next-at):(next-at);
        VkMemoryAllocateInfo ai{VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO};
        ai.allocationSize=size;ai.memoryTypeIndex=_memoryType;
        VkDeviceMemory mem{};
        _lastResult=vkAllocateMemory(_ctx->device,&ai,nullptr,&mem);
        if (_lastResult!=VK_SUCCESS) {
            for (size_t i=firstNew;i<_chunks.size();++i) freeChunkMemory(_chunks[i].memory,_chunks[i].size);
            _chunks.resize(firstNew);
            return false;
        }
        _allocatedBytes.fetch_add(size,std::memory_order_relaxed);
        Chunk c;c.offset=at;c.size=size;c.memory=mem;c.state=ChunkState::Binding;
        _chunks.push_back(c);
        VkSparseMemoryBind range{};
        range.resourceOffset=at;range.size=size;range.memory=mem;range.memoryOffset=0;
        binds.push_back(range);
        at+=size;
    }
    VkFenceCreateInfo fi{VK_STRUCTURE_TYPE_FENCE_CREATE_INFO};VkFence fence{};
    _lastResult=vkCreateFence(_ctx->device,&fi,nullptr,&fence);
    if (_lastResult==VK_SUCCESS) {
        VkSparseBufferMemoryBindInfo bb{};bb.buffer=_buffer;bb.bindCount=static_cast<uint32_t>(binds.size());bb.pBinds=binds.data();
        VkBindSparseInfo si{VK_STRUCTURE_TYPE_BIND_SPARSE_INFO};si.bufferBindCount=1;si.pBufferBinds=&bb;
        _lastResult=_ctx->withQueue([&] {return vkQueueBindSparse(_ctx->graphicsQueue,1,&si,fence);});
        if (_lastResult==VK_SUCCESS) {
            const VkResult wr=vkWaitForFences(_ctx->device,1,&fence,VK_TRUE,10ull*1000000000ull);
            if (wr==VK_TIMEOUT) {
                std::fprintf(stderr,"[VRAM-GOV] WAIT-TIMEOUT where=atlas-append chunks=%zu bytesMB=%.0f -- treating as device loss\n",
                    binds.size(),(next-_committed)/1048576.0);
                std::fflush(stderr);
                _ctx->deviceLostSeen.store(true,std::memory_order_relaxed);
                _lastResult=VK_ERROR_DEVICE_LOST;
            } else _lastResult=wr;
        }
        vkDestroyFence(_ctx->device,fence,nullptr);
    }
    if (_lastResult==VK_ERROR_DEVICE_LOST) {
        _ctx->deviceLostSeen.store(true,std::memory_order_relaxed);
        return false;   // keep ownership of the chunk memory; cleanup frees it
    }
    if (_lastResult!=VK_SUCCESS) {
        for (size_t i=firstNew;i<_chunks.size();++i) freeChunkMemory(_chunks[i].memory,_chunks[i].size);
        _chunks.resize(firstNew);
        return false;
    }
    for (size_t i=firstNew;i<_chunks.size();++i) _chunks[i].state=ChunkState::Resident;
    _committed=next;
    return true;
}

// [ATLAS-SHRINK] queue an unbind. The allocator must already hold the range as a
// placeholder (nothing lives there, nothing can be placed there).
bool SparseAtlasStorage::release(size_t i) {
    if (!_buffer || i>=_chunks.size()) { _lastResult=VK_ERROR_INITIALIZATION_FAILED;return false; }
    Chunk& c=_chunks[i];
    if (c.state!=ChunkState::Resident || c.fence!=VK_NULL_HANDLE || c.memory==VK_NULL_HANDLE) {
        _lastResult=VK_ERROR_INITIALIZATION_FAILED;return false;
    }
    if (!submitBind(c,VK_NULL_HANDLE)) return false;
    c.state=ChunkState::Unbinding;
    return true;
}

// [ATLAS-SHRINK] allocate + queue a bind of a released chunk. The range becomes
// usable when poll() reports Resident; the caller hands it back to the allocator
// only then.
bool SparseAtlasStorage::recommit(size_t i) {
    if (!_buffer || i>=_chunks.size()) { _lastResult=VK_ERROR_INITIALIZATION_FAILED;return false; }
    Chunk& c=_chunks[i];
    if (c.state!=ChunkState::Released || c.fence!=VK_NULL_HANDLE || c.memory!=VK_NULL_HANDLE) {
        _lastResult=VK_ERROR_INITIALIZATION_FAILED;return false;
    }
    VkMemoryAllocateInfo ai{VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO};
    ai.allocationSize=c.size;ai.memoryTypeIndex=_memoryType;
    VkDeviceMemory mem{};
    _lastResult=vkAllocateMemory(_ctx->device,&ai,nullptr,&mem);
    if (_lastResult!=VK_SUCCESS)return false;
    _allocatedBytes.fetch_add(c.size,std::memory_order_relaxed);
    if (!submitBind(c,mem)) { freeChunkMemory(mem,c.size); return false; }
    c.memory=mem;
    c.state=ChunkState::Binding;
    return true;
}

VkDeviceSize SparseAtlasStorage::resident() const {
    VkDeviceSize r=0;
    for (const auto& c:_chunks) if (c.memory!=VK_NULL_HANDLE && c.state!=ChunkState::Binding) r+=c.size;
    return r;
}

void SparseAtlasStorage::cleanup() {
    // Caller supplies the same idle-device lifetime fence as ordinary atlas teardown.
    if (!_ctx)return;
    if (_buffer)vkDestroyBuffer(_ctx->device,_buffer,nullptr);
    for (auto& c:_chunks) {
        if (c.fence!=VK_NULL_HANDLE) vkDestroyFence(_ctx->device,c.fence,nullptr);
        if (c.memory!=VK_NULL_HANDLE) freeChunkMemory(c.memory,c.size);
    }
    _chunks.clear();_buffer=VK_NULL_HANDLE;_committed=0;_maximum=0;_pageSize=0;_chunkBytes=0;_ctx=nullptr;
}
