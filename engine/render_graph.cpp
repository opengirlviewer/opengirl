#include "tests/material_oracle/joint_objects.h"
#ifdef JOINT_NATIVE_RECORDER
#define JR_vkCreateImage jr::objectCreateImage
#define JR_vkCreateImageView jr::objectCreateView
#define JR_vkDestroyImage jr::objectDestroyImage
#define JR_vkDestroyImageView jr::objectDestroyView
#define JR_vkCmdBeginRenderPass jr::objectBeginPass
#define JR_vkCmdEndRenderPass jr::objectEndPass
#else
#define JR_vkCreateImage vkCreateImage
#define JR_vkCreateImageView vkCreateImageView
#define JR_vkDestroyImage vkDestroyImage
#define JR_vkDestroyImageView vkDestroyImageView
#define JR_vkCmdBeginRenderPass vkCmdBeginRenderPass
#define JR_vkCmdEndRenderPass vkCmdEndRenderPass
#endif
#include "tests/material_oracle/joint_recorder_vulkan.h"
#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "render_graph.h"
#include "start_fail.h"    // [START-WORDS] words when the graphics cannot start

#include <algorithm>
#include <cstdio>
#include <cstdlib>
#include <queue>
#include <unordered_map>
#include <unordered_set>


#ifdef JOINT_NATIVE_RECORDER
#include "tests/material_oracle/joint_graph_barrier.h"
#define vkCmdPipelineBarrier jr::graphBarrier
#define vkBeginCommandBuffer jr::vkBegin
#define vkEndCommandBuffer jr::vkEnd
#endif
#define VK_CHECK(x)                                                              \
    do {                                                                          \
        VkResult err = (x);                                                      \
        if (err != VK_SUCCESS) {                                                 \
            fprintf(stderr, "Vulkan error %d at %s:%d\n", (int)err, __FILE__, __LINE__); \
            startfail::beforeAbort((int)err);                                     \
            abort();                                                              \
        }                                                                         \
    } while (0)

// ======================================================================
// Init / Cleanup
// ======================================================================

void RenderGraph::init(VkDevice device, VkPhysicalDevice physDevice, uint32_t graphicsQueueFamily) {
    _device = device;
    _physDevice = physDevice;
    _graphicsQueueFamily = graphicsQueueFamily;
}

void RenderGraph::cleanup() {
    // Destroy graph-managed textures
    for (auto& tex : _textures) {
        if (tex.managed) {
            if (tex.view != VK_NULL_HANDLE)
                JR_vkDestroyImageView(_device, tex.view, nullptr);
            if (tex.image != VK_NULL_HANDLE) {
                JR_vkDestroyImage(_device, tex.image, nullptr);
                vkFreeMemory(_device, tex.memory, nullptr);
            }
        }
    }
    _textures.clear();
    _passes.clear();
    _sortedOrder.clear();
    _compiled = false;
}

// ======================================================================
// Resource Registration
// ======================================================================

RGHandle RenderGraph::importTexture(const char* name, VkImage image, VkImageView view,
                                     VkFormat format, uint32_t width, uint32_t height,
                                     VkImageLayout currentLayout) {
    RGHandle handle = static_cast<RGHandle>(_textures.size());
    Texture tex;
    tex.name = name;
    tex.desc.width = width;
    tex.desc.height = height;
    tex.desc.format = format;
    tex.imported = true;
    tex.managed = false;
    tex.image = image;
    tex.view = view;
    tex.currentLayout = currentLayout;

    // Infer aspect mask from format — depth formats need DEPTH_BIT, not COLOR_BIT
    switch (format) {
    case VK_FORMAT_D16_UNORM:
    case VK_FORMAT_D32_SFLOAT:
    case VK_FORMAT_X8_D24_UNORM_PACK32:
        tex.desc.aspect = VK_IMAGE_ASPECT_DEPTH_BIT;
        break;
    case VK_FORMAT_D16_UNORM_S8_UINT:
    case VK_FORMAT_D24_UNORM_S8_UINT:
    case VK_FORMAT_D32_SFLOAT_S8_UINT:
        tex.desc.aspect = VK_IMAGE_ASPECT_DEPTH_BIT | VK_IMAGE_ASPECT_STENCIL_BIT;
        break;
    default:
        tex.desc.aspect = VK_IMAGE_ASPECT_COLOR_BIT;
        break;
    }

    _textures.push_back(std::move(tex));
    return handle;
}

RGHandle RenderGraph::createTexture(const char* name, const RGTextureDesc& desc) {
    // Check if this managed texture already exists (by name)
    for (uint32_t i = 0; i < static_cast<uint32_t>(_textures.size()); i++) {
        if (_textures[i].managed && _textures[i].name == name) {
            return i; // Reuse existing managed texture
        }
    }

    RGHandle handle = static_cast<RGHandle>(_textures.size());
    Texture tex;
    tex.name = name;
    tex.desc = desc;
    tex.imported = false;
    tex.managed = true;
    // Vulkan objects created during compile() → createManagedResources()
    _textures.push_back(std::move(tex));
    return handle;
}

// ======================================================================
// Resource Access
// ======================================================================

VkImageView RenderGraph::getView(RGHandle handle) const {
    return _textures[handle].view;
}

VkImage RenderGraph::getImage(RGHandle handle) const {
    return _textures[handle].image;
}

// ======================================================================
// Pass Builder
// ======================================================================

RenderGraph::PassBuilder RenderGraph::addPass(const char* name) {
    uint32_t index = static_cast<uint32_t>(_passes.size());
    _passes.push_back({});
    _passes.back().name = name;
    _compiled = false;
    return PassBuilder(this, index);
}

RenderGraph::PassBuilder& RenderGraph::PassBuilder::read(
    RGHandle texture, VkImageLayout layout,
    VkAccessFlags access, VkPipelineStageFlags stage) {
    _graph->_passes[_passIndex].inputs.push_back({texture, layout, access, stage});
    return *this;
}

RenderGraph::PassBuilder& RenderGraph::PassBuilder::write(
    RGHandle texture, VkImageLayout layout,
    VkAccessFlags access, VkPipelineStageFlags stage) {
    _graph->_passes[_passIndex].outputs.push_back({texture, layout, access, stage});
    return *this;
}

RenderGraph::PassBuilder& RenderGraph::PassBuilder::setRenderPass(VkRenderPass rp) {
    _graph->_passes[_passIndex].renderPass = rp;
    return *this;
}

RenderGraph::PassBuilder& RenderGraph::PassBuilder::setFramebuffer(VkFramebuffer fb) {
    _graph->_passes[_passIndex].framebuffer = fb;
    return *this;
}

RenderGraph::PassBuilder& RenderGraph::PassBuilder::setExtent(uint32_t width, uint32_t height) {
    _graph->_passes[_passIndex].extent = {width, height};
    return *this;
}

RenderGraph::PassBuilder& RenderGraph::PassBuilder::setClearValues(
    const std::vector<VkClearValue>& values) {
    _graph->_passes[_passIndex].clearValues = values;
    return *this;
}

RenderGraph::PassBuilder& RenderGraph::PassBuilder::setExecute(
    std::function<void(VkCommandBuffer)> fn) {
    _graph->_passes[_passIndex].execute = std::move(fn);
    return *this;
}

// ======================================================================
// Compile: create managed resources, topological sort
// ======================================================================

void RenderGraph::compile() {
    createManagedResources();
    topologicalSort();
    planReadScopes();
    _compiled = true;
}

void RenderGraph::createManagedResources() {
    for (auto& tex : _textures) {
        if (!tex.managed || tex.image != VK_NULL_HANDLE) continue;

        // Create VkImage
        VkImageCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO;
        ci.imageType = VK_IMAGE_TYPE_2D;
        ci.extent = {tex.desc.width, tex.desc.height, 1};
        ci.mipLevels = 1;
        ci.arrayLayers = 1;
        ci.format = tex.desc.format;
        ci.tiling = VK_IMAGE_TILING_OPTIMAL;
        ci.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;
        ci.usage = tex.desc.usage;
        ci.samples = VK_SAMPLE_COUNT_1_BIT;
        ci.sharingMode = VK_SHARING_MODE_EXCLUSIVE;
        VK_CHECK(JR_vkCreateImage(_device, &ci, nullptr, &tex.image));

        // Allocate memory
        VkMemoryRequirements reqs;
        vkGetImageMemoryRequirements(_device, tex.image, &reqs);

        VkMemoryAllocateInfo ai = {};
        ai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
        ai.allocationSize = reqs.size;
        ai.memoryTypeIndex = findMemoryType(reqs.memoryTypeBits,
                                            VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
        VK_CHECK(vkAllocateMemory(_device, &ai, nullptr, &tex.memory));
        VK_CHECK(vkBindImageMemory(_device, tex.image, tex.memory, 0));

        // Create VkImageView
        VkImageViewCreateInfo vci = {};
        vci.sType = VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO;
        vci.image = tex.image;
        vci.viewType = VK_IMAGE_VIEW_TYPE_2D;
        vci.format = tex.desc.format;
        vci.subresourceRange.aspectMask = tex.desc.aspect;
        vci.subresourceRange.levelCount = 1;
        vci.subresourceRange.layerCount = 1;
        VK_CHECK(JR_vkCreateImageView(_device, &vci, nullptr, &tex.view));

        tex.currentLayout = VK_IMAGE_LAYOUT_UNDEFINED;

        fprintf(stdout, "[RenderGraph] Created managed texture '%s' (%ux%u)\n",
                tex.name.c_str(), tex.desc.width, tex.desc.height);
    }
}

// ======================================================================
// Topological Sort (Kahn's algorithm)
//
// Build dependency edges: if pass A writes resource R, and pass B reads
// resource R, then A must execute before B (edge A → B).
// ======================================================================

void RenderGraph::topologicalSort() {
    uint32_t passCount = static_cast<uint32_t>(_passes.size());
    _sortedOrder.clear();

    if (passCount == 0) return;

    // Build writer map incrementally: process each pass's reads BEFORE
    // updating its writes. This avoids cycles with ping-pong resources
    // (e.g. bloom blur alternating between two targets).
    std::unordered_map<RGHandle, uint32_t> writerOf;
    std::vector<std::vector<uint32_t>> adj(passCount);
    std::vector<uint32_t> inDegree(passCount, 0);

    for (uint32_t p = 0; p < passCount; p++) {
        // FIRST: resolve reads against current writers
        for (auto& in : _passes[p].inputs) {
            auto it = writerOf.find(in.texture);
            if (it != writerOf.end() && it->second != p) {
                adj[it->second].push_back(p);
                inDegree[p]++;
            }
        }
        // THEN: update writer map with this pass's outputs
        for (auto& out : _passes[p].outputs) {
            writerOf[out.texture] = p;
        }
    }

    // BFS from nodes with in-degree 0
    std::queue<uint32_t> q;
    for (uint32_t p = 0; p < passCount; p++) {
        if (inDegree[p] == 0) q.push(p);
    }

    while (!q.empty()) {
        uint32_t p = q.front();
        q.pop();
        _sortedOrder.push_back(p);

        for (uint32_t next : adj[p]) {
            inDegree[next]--;
            if (inDegree[next] == 0) q.push(next);
        }
    }

    if (_sortedOrder.size() != passCount) {
        fprintf(stderr, "[RenderGraph] ERROR: Cycle detected in pass dependencies!\n");
        fprintf(stderr, "  Sorted %zu of %u passes\n", _sortedOrder.size(), passCount);
        abort();
    }
}

// Plan each read-only segment in actual compiled order. A write or different
// layout ends the segment; scopes never migrate between texture identities.
void RenderGraph::planReadScopes() {
    struct Scope { VkImageLayout layout = VK_IMAGE_LAYOUT_UNDEFINED;
        VkAccessFlags access = 0; VkPipelineStageFlags stages = 0; };
    std::vector<Scope> next(_textures.size());
    for (auto it = _sortedOrder.rbegin(); it != _sortedOrder.rend(); ++it) {
        auto& pass = _passes[*it];
        // Reads happen before this pass's writes, so do not include later readers.
        for (const auto& out : pass.outputs) next.at(out.texture) = {};
        for (auto& in : pass.inputs) {
            auto& scope = next.at(in.texture);
            if (scope.layout != in.requiredLayout) scope = {};
            scope.layout = in.requiredLayout;
            scope.access |= in.accessMask;
            scope.stages |= in.stageMask;
            in.plannedReadAccess = scope.access;
            in.plannedReadStages = scope.stages;
        }
    }
}

// ======================================================================
// Barrier Insertion
//
// Before each pass, for each resource it uses, if the tracked layout
// doesn't match the required layout, insert a VkImageMemoryBarrier.
// ======================================================================

void RenderGraph::insertBarriers(VkCommandBuffer cmd, uint32_t passIndex) {
    auto& pass = _passes[passIndex];
    std::vector<VkImageMemoryBarrier> barriers;

    VkPipelineStageFlags plannedSrcStages = 0, plannedDstStages = 0;
    auto addBarrier = [&](const RGPassAttachment& att, bool read) {
        auto& tex = _textures[att.texture];
        const VkAccessFlags access = read ? att.plannedReadAccess : att.accessMask;
        const VkPipelineStageFlags stages = read ? att.plannedReadStages : att.stageMask;
        if (tex.currentLayout == att.requiredLayout) {
            if (!read) return;
            if (!tex.pendingWriteAccess &&
                (tex.visibleReadAccess & access) == access &&
                (tex.visibleReadStages & stages) == stages) return;
        }

        VkImageMemoryBarrier barrier = {};
        barrier.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
        barrier.oldLayout = tex.currentLayout;
        barrier.newLayout = att.requiredLayout;
        barrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        barrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
        barrier.image = tex.image;
        barrier.subresourceRange.aspectMask = tex.desc.aspect;
        barrier.subresourceRange.levelCount = 1;
        barrier.subresourceRange.layerCount = 1;

        // Determine src access from the old layout
        switch (tex.currentLayout) {
        case VK_IMAGE_LAYOUT_UNDEFINED:
            barrier.srcAccessMask = 0;
            break;
        case VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL:
            barrier.srcAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
            break;
        case VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL:
            barrier.srcAccessMask = VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_WRITE_BIT;
            break;
        case VK_IMAGE_LAYOUT_DEPTH_STENCIL_READ_ONLY_OPTIMAL:
            barrier.srcAccessMask = VK_ACCESS_DEPTH_STENCIL_ATTACHMENT_READ_BIT | VK_ACCESS_SHADER_READ_BIT;
            break;
        case VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL:
            barrier.srcAccessMask = VK_ACCESS_SHADER_READ_BIT;
            break;
        case VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL:
            barrier.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
            break;
        case VK_IMAGE_LAYOUT_PRESENT_SRC_KHR:
            barrier.srcAccessMask = 0;
            break;
        default:
            barrier.srcAccessMask = 0;
            break;
        }

        if (read && tex.pendingWriteAccess && tex.currentLayout != VK_IMAGE_LAYOUT_UNDEFINED) {
            barrier.srcAccessMask = tex.pendingWriteAccess;
            plannedSrcStages |= tex.pendingWriteStages;
        }
        // Preserve the preceding readers' execution/access scope across a
        // subsequent layout or write boundary, before resetting visibility.
        if (tex.currentLayout != VK_IMAGE_LAYOUT_UNDEFINED) {
            barrier.srcAccessMask |= tex.visibleReadAccess;
            plannedSrcStages |= tex.visibleReadStages;
        }
        barrier.dstAccessMask = access;
        plannedDstStages |= stages;
        barriers.push_back(barrier);

        tex.currentLayout = att.requiredLayout;
        tex.visibleReadAccess = read ? access : 0;
        tex.visibleReadStages = read ? stages : 0;
        tex.pendingWriteAccess = 0;
        tex.pendingWriteStages = 0;
    };

    // Process all reads and writes
    for (auto& input : pass.inputs)   addBarrier(input, true);
    for (auto& output : pass.outputs) addBarrier(output, false);

    if (!barriers.empty()) {
        // Determine src/dst stage masks from the barriers
        VkPipelineStageFlags srcStage = VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT | plannedSrcStages;
        VkPipelineStageFlags dstStage = VK_PIPELINE_STAGE_BOTTOM_OF_PIPE_BIT | plannedDstStages;

        for (auto& input : pass.inputs)   dstStage |= input.stageMask;
        for (auto& output : pass.outputs) dstStage |= output.stageMask;

        // For src stage, look at what previous passes used these resources for
        // Use broad stages based on old layouts
        for (auto& b : barriers) {
            switch (b.oldLayout) {
            case VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL:
                srcStage |= VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
                break;
            case VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL:
                srcStage |= VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT |
                            VK_PIPELINE_STAGE_LATE_FRAGMENT_TESTS_BIT;
                break;
            case VK_IMAGE_LAYOUT_DEPTH_STENCIL_READ_ONLY_OPTIMAL:
                srcStage |= VK_PIPELINE_STAGE_EARLY_FRAGMENT_TESTS_BIT |
                            VK_PIPELINE_STAGE_LATE_FRAGMENT_TESTS_BIT |
                            VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT |
                            VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT;  // S44: Hi-Z compute reads depth
                break;
            case VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL:
                srcStage |= VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT;
                break;
            case VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL:
                srcStage |= VK_PIPELINE_STAGE_TRANSFER_BIT;
                break;
            default:
                break;
            }
        }

        vkCmdPipelineBarrier(cmd,
                             srcStage, dstStage,
                             0,
                             0, nullptr,
                             0, nullptr,
                             static_cast<uint32_t>(barriers.size()),
                             barriers.data());
    }
}

// ======================================================================
// Execute: walk sorted passes, insert barriers, run render passes
// ======================================================================

void RenderGraph::invalidateSecondaries() {
    // [NFLIGHT-2026-08-11] was an unrolled valid[0]/valid[1] against an array
    // sized RG_MAX_FRAMES (= kEngineFramesInFlight). At clock=3 slot 2 was never
    // invalidated, so a stale cached secondary -- the "shadow" pass is one of
    // these -- would be replayed on every third frame carrying baked
    // viewport/scissor and stale draw batches. Byte-identical at clock=2.
    // Reachable only on the serial recording path (OPENGIRL_ENGINE_PARREC=0 or
    // _mtWorkerCount==0); parallel recording re-records fresh every frame.
    for (auto& [name, cache] : _secondaryCache) {
        for (int f = 0; f < RG_MAX_FRAMES; ++f) cache.valid[f] = false;
    }
}

RenderGraph::PassBuilder& RenderGraph::PassBuilder::setDynamicSuffix(
    std::function<void(VkCommandBuffer)> fn) {
    _graph->_passes[_passIndex].dynamicSuffix = std::move(fn);
    return *this;
}

void RenderGraph::execute(VkCommandBuffer cmd) {
    if (!_compiled) {
        fprintf(stderr, "[RenderGraph] ERROR: execute() called before compile()\n");
        abort();
    }

    // Lazy-init secondary command pool
    if (_secondaryPool == VK_NULL_HANDLE && _device != VK_NULL_HANDLE) {
        VkCommandPoolCreateInfo poolInfo = {};
        poolInfo.sType = VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO;
        poolInfo.flags = VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT;
        poolInfo.queueFamilyIndex = _graphicsQueueFamily;
        vkCreateCommandPool(_device, &poolInfo, nullptr, &_secondaryPool);
    }

    int frame = _currentFrame;

    for (uint32_t passIndex : _sortedOrder) {
        auto& pass = _passes[passIndex];

        // Insert layout transition barriers (always needed)
        insertBarriers(cmd, passIndex);

        bool hasRP = pass.renderPass != VK_NULL_HANDLE && pass.framebuffer != VK_NULL_HANDLE;

        if (hasRP) {
            // Look up persistent secondary cache by pass name
            auto& sc = _secondaryCache[pass.name];
            bool canReuse = _reuseScene && sc.valid[frame];
            // This frame slot is fence-owned by the caller. Record the dynamic
            // suffix even on cache hits, including an empty/no-ready source set.
            if (pass.dynamicSuffix) {
                if (sc.dynamicBuf[frame] == VK_NULL_HANDLE) {
                    VkCommandBufferAllocateInfo ai = {};
                    ai.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO;
                    ai.commandPool = _secondaryPool;
                    ai.level = VK_COMMAND_BUFFER_LEVEL_SECONDARY;
                    ai.commandBufferCount = 1;
                    VK_CHECK(vkAllocateCommandBuffers(_device, &ai, &sc.dynamicBuf[frame]));
                }
                VkCommandBufferInheritanceInfo inh = {};
                inh.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_INHERITANCE_INFO;
                inh.renderPass = pass.renderPass;
                VkCommandBufferBeginInfo begin = {};
                begin.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
                begin.flags = VK_COMMAND_BUFFER_USAGE_RENDER_PASS_CONTINUE_BIT;
                begin.pInheritanceInfo = &inh;
                VK_CHECK(vkResetCommandBuffer(sc.dynamicBuf[frame], 0));
                VK_CHECK(vkBeginCommandBuffer(sc.dynamicBuf[frame], &begin));
                pass.dynamicSuffix(sc.dynamicBuf[frame]);
                VK_CHECK(vkEndCommandBuffer(sc.dynamicBuf[frame]));
            }
            auto executeDynamic = [&]() {
                if (!pass.dynamicSuffix) return;
#ifdef JOINT_NATIVE_RECORDER
                JR_HOOK(jr::execute(jr::bits(cmd),jr::bits(sc.dynamicBuf[frame]),false));
#endif
                vkCmdExecuteCommands(cmd, 1, &sc.dynamicBuf[frame]);
            };

            VkRenderPassBeginInfo rpBegin = {};
            rpBegin.sType = VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO;
            rpBegin.renderPass = pass.renderPass;
            rpBegin.framebuffer = pass.framebuffer;
            rpBegin.renderArea.offset = {0, 0};
            rpBegin.renderArea.extent = pass.extent;
            rpBegin.clearValueCount = static_cast<uint32_t>(pass.clearValues.size());
            rpBegin.pClearValues = pass.clearValues.data();

            if (canReuse) {
                // Fast path: execute cached secondary
                JR_vkCmdBeginRenderPass(cmd, &rpBegin, VK_SUBPASS_CONTENTS_SECONDARY_COMMAND_BUFFERS);

#ifdef JOINT_NATIVE_RECORDER
                JR_HOOK(jr::execute(jr::bits(cmd),jr::bits(sc.cmdBuf[frame]),true));
#endif
                vkCmdExecuteCommands(cmd, 1, &sc.cmdBuf[frame]);
                executeDynamic();
                JR_vkCmdEndRenderPass(cmd);
            } else {
                // Record new secondary for this frame index
                if (sc.cmdBuf[frame] == VK_NULL_HANDLE) {
                    VkCommandBufferAllocateInfo ai = {};
                    ai.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO;
                    ai.commandPool = _secondaryPool;
                    ai.level = VK_COMMAND_BUFFER_LEVEL_SECONDARY;
                    ai.commandBufferCount = 1;
                    vkAllocateCommandBuffers(_device, &ai, &sc.cmdBuf[frame]);
                }

                VkCommandBufferInheritanceInfo inheritance = {};
                inheritance.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_INHERITANCE_INFO;
                inheritance.renderPass = pass.renderPass;
                inheritance.subpass = 0;
                inheritance.framebuffer = VK_NULL_HANDLE;

                VkCommandBufferBeginInfo secBegin = {};
                secBegin.sType = VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
                secBegin.flags = VK_COMMAND_BUFFER_USAGE_RENDER_PASS_CONTINUE_BIT;
                secBegin.pInheritanceInfo = &inheritance;

                vkResetCommandBuffer(sc.cmdBuf[frame], 0);
                vkBeginCommandBuffer(sc.cmdBuf[frame], &secBegin);
                if (pass.execute) {
                    pass.execute(sc.cmdBuf[frame]);
                }
                vkEndCommandBuffer(sc.cmdBuf[frame]);
                sc.valid[frame] = true;

                JR_vkCmdBeginRenderPass(cmd, &rpBegin, VK_SUBPASS_CONTENTS_SECONDARY_COMMAND_BUFFERS);

#ifdef JOINT_NATIVE_RECORDER
                JR_HOOK(jr::execute(jr::bits(cmd),jr::bits(sc.cmdBuf[frame]),false));
#endif
                vkCmdExecuteCommands(cmd, 1, &sc.cmdBuf[frame]);
                executeDynamic();
                JR_vkCmdEndRenderPass(cmd);
            }
        } else {
            // No render pass (compute/barrier-only pass) — execute inline
            if (pass.execute) {
                pass.execute(cmd);
            }
        }

        // Update tracked layouts from outputs
        for (auto& output : pass.outputs) {
            auto& texture = _textures[output.texture];
            texture.currentLayout = output.requiredLayout;
            texture.pendingWriteAccess = output.accessMask;
            texture.pendingWriteStages = output.stageMask;
            texture.visibleReadAccess = 0;
            texture.visibleReadStages = 0;
        }
    }
}

// ======================================================================
// P12e-mt: Parallel execution support — extract pass info + barriers
// ======================================================================

std::vector<RenderGraph::PassExecInfo> RenderGraph::getPassesForParallelExec() {
    if (!_compiled) {
        fprintf(stderr, "[RenderGraph] ERROR: getPassesForParallelExec() called before compile()\n");
        abort();
    }

    std::vector<PassExecInfo> result;
    result.reserve(_sortedOrder.size());

    for (uint32_t passIndex : _sortedOrder) {
        auto& pass = _passes[passIndex];

        PassExecInfo info;
        info.passIndex = passIndex;
        info.renderPass = pass.renderPass;
        info.framebuffer = pass.framebuffer;
        info.extent = pass.extent;
        info.clearValues = pass.clearValues;
        info.callback = [body = pass.execute, suffix = pass.dynamicSuffix](VkCommandBuffer cmd) {
            if (body) body(cmd);
            if (suffix) suffix(cmd);
        };
        info.hasRenderPass = (pass.renderPass != VK_NULL_HANDLE && pass.framebuffer != VK_NULL_HANDLE);
        info.name = pass.name;   // TDR-HUNT: GPU checkpoint label

        result.push_back(std::move(info));
    }

    return result;
}

void RenderGraph::insertBarriersForPass(VkCommandBuffer cmd, uint32_t sortedIndex) {
    if (!_compiled || sortedIndex >= _sortedOrder.size()) return;

    uint32_t passIndex = _sortedOrder[sortedIndex];
    insertBarriers(cmd, passIndex);

    // Update tracked layouts from outputs (same as execute())
    for (auto& output : _passes[passIndex].outputs) {
        auto& texture = _textures[output.texture];
            texture.currentLayout = output.requiredLayout;
            texture.pendingWriteAccess = output.accessMask;
            texture.pendingWriteStages = output.stageMask;
            texture.visibleReadAccess = 0;
            texture.visibleReadStages = 0;
    }
}

// ======================================================================
// Reset: clear passes but keep resources and their tracked layouts
// ======================================================================

void RenderGraph::reset() {
    _passes.clear();
    _sortedOrder.clear();
    _compiled = false;

    // Remove imported textures (they're re-imported each frame with new handles).
    // Keep managed textures (they persist across frames).
    _textures.erase(
        std::remove_if(_textures.begin(), _textures.end(),
                        [](const Texture& t) { return t.imported; }),
        _textures.end());
}

// ======================================================================
// Helpers
// ======================================================================

uint32_t RenderGraph::findMemoryType(uint32_t typeFilter, VkMemoryPropertyFlags properties) {
    VkPhysicalDeviceMemoryProperties memProps;
    vkGetPhysicalDeviceMemoryProperties(_physDevice, &memProps);
    for (uint32_t i = 0; i < memProps.memoryTypeCount; i++) {
        if ((typeFilter & (1 << i)) &&
            (memProps.memoryTypes[i].propertyFlags & properties) == properties) {
            return i;
        }
    }
    fprintf(stderr, "[RenderGraph] Failed to find suitable memory type.\n");
    startfail::beforeAbort(VK_ERROR_FEATURE_NOT_PRESENT);
    abort();
}
