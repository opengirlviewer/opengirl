#pragma once
#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "vk_context.h"
#include "renderer_types.h"
#include "skin_combined_plan.h"
#include <memory>
#include <vector>

class ResourceManager;

inline bool skinCombinedEnabled() {
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_SKIN_COMBINED"); return !e || e[0] != '0'; }();
    return on;
}
inline bool skinCombinedOracle() {
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_SKIN_COMBINED_ORACLE"); return e && e[0] == '1'; }();
    return on;
}
inline bool skinCombinedPlanReuseEnabled() {
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_SKIN_COMBINED_PLAN_REUSE"); return !e || e[0] != '0'; }();
    return on;
}

// PIN_ENGINE: serial plan over resolved device offsets; independent matrix
// products run on the GPU after both authoritative palette writers finish.
class SkinCombined {
public:
    void init(VulkanContext* ctx, ResourceManager& resources,
              const VkDescriptorSet* scene, const VkDescriptorSet* hud);
    void cleanup();
    void beginPlan();
    void addDraw(uint32_t instance, uint32_t joint, uint32_t inverseBind, uint32_t count) {
        if (_planner) _planner->gather(instance, joint, inverseBind, count);
    }
    void finishPlan();
    void record(VkCommandBuffer cmd, uint32_t slot, uint64_t frame, uint32_t transforms);
private:
    static constexpr uint32_t Slots = kEngineFramesInFlight;
    static constexpr uint32_t MatrixCap = SkinCombinedPlan::MatrixCap;
    static constexpr uint32_t DrawCap = SkinCombinedPlan::DrawCap;
    using Pair = SkinCombinedPlan::Pair;
    struct Buffer {
        VkBuffer buffer{}; VkDeviceMemory memory{}; void* mapped{};
        BufferHandle atlasHandle = INVALID_BUFFER;
        VkDeviceSize offset = 0;
    };
    VulkanContext* _ctx = nullptr;
    ResourceManager* _resources = nullptr;
    VkDescriptorSetLayout _layout{};
    VkPipelineLayout _pipelineLayout{};
    VkPipeline _pipeline{};
    VkDescriptorPool _pool{};
    VkDescriptorSet _sets[Slots]{};
    VkQueryPool _queries[Slots]{};
    bool _queryPending[Slots]{};
    Buffer _matrices[Slots], _plan[Slots], _staging[Slots], _stats[Slots];
    std::unique_ptr<SkinCombinedPlan> _planner;
    double _planMs = 0;
    uint64_t _planSerial = 0;
    uint64_t _compares = 0, _mismatches = 0, _injections = 0;
    bool _negative = false;
    void buffer(Buffer& b, VkDeviceSize bytes, VkBufferUsageFlags usage, bool host);
};
