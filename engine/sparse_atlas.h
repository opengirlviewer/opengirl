#pragma once
#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "vk_context.h"
#include <atomic>
#include <vector>

inline bool atlasGrowEnabled() {
    static const bool on=[] { const char* e=og_getenv("OPENGIRL_ATLAS_GROW"); return !e || e[0]!='0'; }();
    return on;
}

// Physical backing for the device vertex/index atlas. PIN_RENDER/PIN_ENGINE: the
// queue mutex protects binds; a completion fence makes each bound range usable
// before allocator publication. The VkBuffer handle and every allocator offset NEVER
// change. No aliases or holes are exposed to allocations. Sparse residency is
// required for the unused tail and for released chunks.
//
// COMMIT IS CHUNKED (2026-09-13, [ATLAS-SHRINK]). Every committed range is a list of
// consecutive chunks, each its own VkDeviceMemory of at most `chunkBytes`
// (0 = one allocation per append, the pre-shrink shape the GPU self-test pins). A
// chunk is the unit the atlas can give BACK to the driver. committed() stays the
// allocator's virtual ceiling (the high-water extent); resident() is what the
// driver actually bills.
//
// NO BLOCKING WAITS ON THE FRAME LANE (round 3, 2026-09-13). release() and
// recommit() SUBMIT the sparse bind with a fence and return; the caller polls
// poll() on later ticks and only then sees the state change (memory freed / range
// usable). wait() is the blocking form for the self-test and for init/append,
// and even that is bounded: a bind that has not completed in 10 s is reported as
// [VRAM-GOV] WAIT-TIMEOUT and treated as device loss, never spun on.
class SparseAtlasStorage {
public:
    enum class ChunkState : uint8_t { Resident, Unbinding, Released, Binding };
    struct Chunk {
        VkDeviceSize   offset = 0;
        VkDeviceSize   size   = 0;
        VkDeviceMemory memory = VK_NULL_HANDLE;   // VK_NULL_HANDLE while released
        VkFence        fence  = VK_NULL_HANDLE;   // in-flight bind/unbind, or null
        ChunkState     state  = ChunkState::Resident;
    };
    bool init(VulkanContext* ctx, VkDeviceSize initial, VkDeviceSize maximum,
              VkBufferUsageFlags usage, VkDeviceSize chunkBytes = 0,
              VkDeviceSize alignGranule = 0);   /* [ATLAS-P1] chunk = multiple of lcm(page, alignGranule) */
    bool append(VkDeviceSize newCommitted);
    // [ATLAS-SHRINK] submit an unbind (Resident -> Unbinding) / a bind
    // (Released -> Binding). The caller guarantees no live region overlaps a
    // released chunk and no GPU work still references it. Non-blocking.
    bool release(size_t i);
    bool recommit(size_t i);
    // Advance an in-flight chunk: Unbinding -> Released (memory freed) or
    // Binding -> Resident once its fence signals. Returns true when the chunk is
    // no longer in flight. Never blocks.
    bool poll(size_t i);
    // Blocking form of poll with a bound (self-test / append). false = timed out
    // or device lost; the chunk is then left exactly as poll would leave it.
    bool wait(size_t i, uint64_t timeoutNs = 10ull * 1000000000ull);
    void cleanup();
    VkBuffer buffer() const { return _buffer; }
    VkDeviceSize committed() const { return _committed; }
    VkDeviceSize resident() const;
    // [GOV-DRIFT] (FIX12 Amendment 2 item 3b) bytes the driver bills this storage: += at every vkAllocateMemory
    // success, -= at every vkFreeMemory. Unlike resident() it counts Binding chunks and needs no chunk walk.
    uint64_t allocatedBytes() const { return _allocatedBytes.load(std::memory_order_relaxed); }
    VkDeviceSize maximum() const { return _maximum; }
    VkDeviceSize pageSize() const { return _pageSize; }
    VkDeviceSize chunkBytes() const { return _chunkBytes; }
    uint32_t heapIndex() const { return _heapIndex; }
    VkResult lastResult() const { return _lastResult; }
    size_t chunkCount() const { return _chunks.size(); }
    const Chunk& chunk(size_t i) const { return _chunks[i]; }
private:
    bool submitBind(Chunk& c, VkDeviceMemory mem);
    void freeChunkMemory(VkDeviceMemory mem, VkDeviceSize size);   // vkFreeMemory + the counter
    // Written on hs-render today (prepareFrame's atlas lane, amendment sec 7); atomic so a later engine-thread
    // depth change cannot make it a race.
    std::atomic<uint64_t> _allocatedBytes{0};
    VulkanContext* _ctx=nullptr;
    VkBuffer _buffer=VK_NULL_HANDLE;
    std::vector<Chunk> _chunks;
    VkDeviceSize _committed=0, _maximum=0, _pageSize=0, _chunkBytes=0;
    uint32_t _memoryType=0, _heapIndex=0;
    VkResult _lastResult=VK_SUCCESS;
};
