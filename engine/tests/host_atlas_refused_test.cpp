// The driver refuses the memory of the host atlas (engine/host_atlas.cpp): the viewer goes on without it. Before, it ended
// at the start. No Vulkan driver here: the few functions host_atlas.cpp calls are answered by this file.
//   host-atlas-refused-selftest; exit 0 = PASS
#include "vk_context.h"
#include "vram_ledger.h"
#include "host_atlas.h"
#include <cstdint>
#include <cstdio>

namespace {

int g_checks = 0, g_failed = 0;
void check(bool ok, const char* where, const char* what) {
    ++g_checks;
    if (!ok) ++g_failed;
    std::printf("%s %s: %s\n", ok ? "ok  " : "FAIL", where, what);
    std::fflush(stdout);
}

enum Call { NONE, CREATE, ALLOCATE, BIND, MAP };
Call     g_refuse = NONE;                 // the call the driver says no to
int      g_letPass = 0, g_times = -1;     // after so many it allowed; how often it says no (-1 = always)
VkResult g_answer = VK_ERROR_OUT_OF_DEVICE_MEMORY;
int      g_asked = 0, g_buffers = 0, g_memories = 0;   // buffers asked for, alive
char     g_mapping[16];

VkResult answer(Call c) {
    if (g_refuse != c || g_times == 0) return VK_SUCCESS;
    if (g_letPass > 0) { --g_letPass; return VK_SUCCESS; }
    if (g_times > 0) --g_times;
    return g_answer;
}
template <class H> H handle(uintptr_t n) { return (H)n; }

}  // namespace

VKAPI_ATTR VkResult VKAPI_CALL vkCreateBuffer(VkDevice, const VkBufferCreateInfo*, const VkAllocationCallbacks*, VkBuffer* out) {
    ++g_asked;
    *out = handle<VkBuffer>(0x1001);      // a handle is written on a refusal too: it means nothing then
    const VkResult r = answer(CREATE);
    if (r == VK_SUCCESS) ++g_buffers;
    return r;
}
VKAPI_ATTR void VKAPI_CALL vkDestroyBuffer(VkDevice, VkBuffer, const VkAllocationCallbacks*) { --g_buffers; }
VKAPI_ATTR void VKAPI_CALL vkGetBufferMemoryRequirements(VkDevice, VkBuffer, VkMemoryRequirements* out) {
    out->size = 2048ull << 20;
    out->alignment = 256;
    out->memoryTypeBits = ~0u;
}
VKAPI_ATTR VkResult VKAPI_CALL vkBindBufferMemory(VkDevice, VkBuffer, VkDeviceMemory, VkDeviceSize) { return answer(BIND); }
VKAPI_ATTR VkResult VKAPI_CALL vkMapMemory(VkDevice, VkDeviceMemory, VkDeviceSize, VkDeviceSize, VkMemoryMapFlags, void** out) {
    *out = g_mapping;
    return answer(MAP);
}
VKAPI_ATTR void VKAPI_CALL vkUnmapMemory(VkDevice, VkDeviceMemory) {}
VKAPI_ATTR void VKAPI_CALL vkGetPhysicalDeviceMemoryProperties(VkPhysicalDevice, VkPhysicalDeviceMemoryProperties*) {}
VKAPI_ATTR void VKAPI_CALL vkGetPhysicalDeviceProperties(VkPhysicalDevice, VkPhysicalDeviceProperties*) {}
VkResult slVramLedgerAlloc(VkDevice, const VkMemoryAllocateInfo*, const VkAllocationCallbacks*, VkDeviceMemory* out, const char*,
                           int) {
    *out = handle<VkDeviceMemory>(0x2001);
    const VkResult r = answer(ALLOCATE);
    if (r == VK_SUCCESS) ++g_memories;
    return r;
}
void slVramLedgerFree(VkDevice, VkDeviceMemory, const VkAllocationCallbacks*) { --g_memories; }
uint32_t VulkanContext::findMemoryType(uint32_t, VkMemoryPropertyFlags) { return 0; }

int main() {
    alignas(VulkanContext) static unsigned char raw[sizeof(VulkanContext)]{};   // only `device` is looked at
    VulkanContext* const ctx = reinterpret_cast<VulkanContext*>(raw);
    static HostAtlasBuffer atlas;
    const auto init = [&] {
        hostAtlasInit(ctx, atlas, 2048u << 20, 256, VK_BUFFER_USAGE_VERTEX_BUFFER_BIT, HOST_ATLAS_PATH_DISCRETE_SEPARATE,
                      UINT32_MAX, "the test atlas");
    };

    const struct { Call call; VkResult answer; const char* name; } cases[] = {
        {CREATE, VK_ERROR_OUT_OF_DEVICE_MEMORY, "the buffer is refused"},
        {ALLOCATE, VK_ERROR_OUT_OF_DEVICE_MEMORY, "the memory is refused"},
        {ALLOCATE, VK_ERROR_OUT_OF_HOST_MEMORY, "the memory is refused (PC memory)"},
        {BIND, VK_ERROR_OUT_OF_DEVICE_MEMORY, "the binding is refused"},
        {MAP, VK_ERROR_MEMORY_MAP_FAILED, "the mapping is refused"},
    };
    for (const auto& c : cases) {
        g_refuse = c.call;
        g_answer = c.answer;
        init();
        hostAtlasEnsureMaterialized(atlas);     // ended the program before
        check(!atlas.materialized.load() && atlas.buffer == VK_NULL_HANDLE && !atlas.mapped, c.name, "there is no atlas");
        check(g_buffers == 0 && g_memories == 0, c.name, "nothing of it is left behind");
        const int asked = g_asked;
        const uint64_t full = atlas.fullCount.load();
        const uint32_t place = hostAtlasSuballocate(atlas, 4096);
        check(place == UINT32_MAX, c.name, "no place in it is given out");
        check(atlas.fullCount.load() == full + 1, c.name, "the request counts like one to a full atlas");
        hostAtlasEnsureMaterialized(atlas);
        check(g_asked == asked, c.name, "the driver is asked once");
        hostAtlasCleanup(ctx, atlas);
        check(g_buffers == 0 && g_memories == 0, c.name, "the clean-up frees nothing twice");
    }

    g_refuse = NONE;
    init();
    const uint32_t place = hostAtlasSuballocate(atlas, 4096);
    check(atlas.materialized.load() && atlas.buffer != VK_NULL_HANDLE && atlas.mapped == g_mapping && place == 0,
          "the driver says yes", "the atlas is there after refusals before it");
    check(g_buffers == 1 && g_memories == 1, "the driver says yes", "one buffer, one memory");
    hostAtlasCleanup(ctx, atlas);
    check(g_buffers == 0 && g_memories == 0, "the driver says yes", "all given back at the end");

    static HostAtlasBuffer second;
    const auto initBoth = [&] {
        init();
        hostAtlasInit(ctx, second, 512u << 20, 256, VK_BUFFER_USAGE_INDEX_BUFFER_BIT, HOST_ATLAS_PATH_DISCRETE_SEPARATE,
                      UINT32_MAX, "the second test atlas");
    };
    for (const int allowed : {0, 1}) {
        const char* const name = allowed ? "only the second of two is refused" : "only the first of two is refused";
        g_refuse = ALLOCATE;
        g_answer = VK_ERROR_OUT_OF_DEVICE_MEMORY;
        g_letPass = allowed;
        g_times = 1;
        initBoth();
        hostAtlasEnsureBothOrNone(atlas, second);
        check(g_buffers == 0 && g_memories == 0, name, "the other one is given back");
        const int asked = g_asked;
        check(hostAtlasSuballocate(atlas, 4096) == UINT32_MAX && hostAtlasSuballocate(second, 4096) == UINT32_MAX, name,
              "neither gives out a place");
        check(atlas.refused.load() && second.refused.load(), name, "the one given back counts as refused, too");
        check(g_asked == asked, name, "the driver is not asked again for either");
        hostAtlasCleanup(ctx, atlas);
        hostAtlasCleanup(ctx, second);
        check(g_buffers == 0 && g_memories == 0, name, "the clean-up frees nothing twice");
    }
    g_refuse = NONE;
    initBoth();
    hostAtlasEnsureBothOrNone(atlas, second);
    check(atlas.materialized.load() && second.materialized.load() && g_buffers == 2 && g_memories == 2, "both are allowed",
          "both are there");
    hostAtlasCleanup(ctx, atlas);
    hostAtlasCleanup(ctx, second);
    check(g_buffers == 0 && g_memories == 0, "both are allowed", "all given back at the end");

    std::printf("HOST-ATLAS-REFUSED: %s %d/%d\n", g_failed ? "FAIL" : "PASS", g_checks - g_failed, g_checks);
    return g_failed ? 1 : 0;
}
