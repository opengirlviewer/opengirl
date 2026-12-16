#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "vram_ledger.h"
#include "tel_phase.h"     // [TELPHASE R5b] periodic-gate de-clustering (ids 60-89)
#include "skin_combined.h"
#include "resource_manager.h"
#include <algorithm>
#include <cstring>
#include <chrono>

namespace {
constexpr VkDeviceSize pairBytes = 65536 * 16;
constexpr VkDeviceSize planBytes = pairBytes + 131072 * sizeof(uint32_t);
}

void SkinCombined::buffer(Buffer& b, VkDeviceSize bytes, VkBufferUsageFlags usage, bool host) {
    _ctx->createVkBuffer(bytes, usage,
        host ? VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT : VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
        b.buffer, b.memory);
    if (host) VK_CHECK(vkMapMemory(_ctx->device, b.memory, 0, bytes, 0, &b.mapped));
}

void SkinCombined::init(VulkanContext* ctx, ResourceManager& resources,
                        const VkDescriptorSet* scene, const VkDescriptorSet* hud) {
    _ctx = ctx;
    _resources = &resources;
    const bool on = skinCombinedEnabled();
    const char* e = og_getenv("OPENGIRL_SKIN_COMBINED_NEGCTL");
    _negative = skinCombinedOracle() && e && e[0] == '1';
    VkDeviceSize matrixBytes = 64;
    bool atlasOutputs = on;
    if (on) {
        VkPhysicalDeviceProperties properties{};
        vkGetPhysicalDeviceProperties(ctx->physicalDevice, &properties);
        const VkDeviceSize alignment = std::max<VkDeviceSize>(1, properties.limits.minStorageBufferOffsetAlignment);
        const VkDeviceSize needed = MatrixCap * 64ull;
        const VkDeviceSize reserved = needed + alignment - 1;
        atlasOutputs = reserved <= UINT32_MAX && needed <= properties.limits.maxStorageBufferRange;
        for (uint32_t f = 0; atlasOutputs && f < Slots; ++f) {
            const auto h = resources.allocAtlasSlotForTier(BufferType::Vertex, static_cast<uint32_t>(reserved), false);
            auto* entry = resources.getBuffer(h);
            if (h == INVALID_BUFFER || !entry) { atlasOutputs = false; break; }
            // Snapshot immediately: subsequent pool allocation may move its entries.
            _matrices[f].buffer = entry->buffer;
            _matrices[f].atlasHandle = h;
            _matrices[f].offset = ((VkDeviceSize(entry->atlasOffset) + alignment - 1) / alignment) * alignment;
            if (_matrices[f].offset + needed > VkDeviceSize(entry->atlasOffset) + entry->slotSize)
                atlasOutputs = false;
            for (uint32_t previous = 0; previous < f; ++previous) {
                if (_matrices[previous].buffer == _matrices[f].buffer &&
                    _matrices[previous].offset < _matrices[f].offset + needed &&
                    _matrices[f].offset < _matrices[previous].offset + needed) atlasOutputs = false;
            }
            fprintf(stdout, "[SKIN-COMBINED] outputSlot=%u atlasOffset=%u descriptorOffset=%llu rangeBytes=%llu reservedBytes=%u alignment=%llu valid=%d\n",
                    f, entry->atlasOffset, (unsigned long long)_matrices[f].offset,
                    (unsigned long long)needed, entry->slotSize, (unsigned long long)alignment, atlasOutputs);
        }
        if (!atlasOutputs) {
            for (auto& b : _matrices) {
                if (b.atlasHandle != INVALID_BUFFER) resources.destroyBuffer(b.atlasHandle);
                b = {};
            }
        } else matrixBytes = needed;
        // Allocation failure keeps full-sized offset descriptors, all UINT32_MAX,
        // so the production shader fallback is valid for every transform.
        _planner = std::make_unique<SkinCombinedPlan>(atlasOutputs ? MatrixCap : 0, skinCombinedPlanReuseEnabled());
    }
    // OFF has only tiny valid descriptors; no plan, compute pipeline or atlas slots.
    for (uint32_t f = 0; f < Slots; ++f) {
        if (_matrices[f].atlasHandle == INVALID_BUFFER)
            buffer(_matrices[f], matrixBytes, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT, false);
        buffer(_plan[f], on ? planBytes : 64, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT, false);
        buffer(_stats[f], 16, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT, true);
        memset(_stats[f].mapped, 0, 16);
        if (on) buffer(_staging[f], planBytes, VK_BUFFER_USAGE_TRANSFER_SRC_BIT, true);
        VkDescriptorBufferInfo infos[3] = {
            {_matrices[f].buffer, _matrices[f].offset, matrixBytes},
            {_plan[f].buffer, on ? pairBytes : 0, on ? DrawCap * sizeof(uint32_t) : 64},
            {_stats[f].buffer, 0, 16}
        };
        for (VkDescriptorSet set : {scene[f], hud[f]}) {
            VkWriteDescriptorSet writes[3]{};
            for (uint32_t j = 0; j < 3; ++j) {
                writes[j].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
                writes[j].dstSet = set; writes[j].dstBinding = 16 + j;
                writes[j].descriptorCount = 1; writes[j].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
                writes[j].pBufferInfo = &infos[j];
            }
            vkUpdateDescriptorSets(ctx->device, 3, writes, 0, nullptr);
        }
    }
    fprintf(stdout, "[SKIN-COMBINED] init on=%d oracle=%d negctl=%d matrixCap=%u matrixMB=%.2f slots=%u atlasOutputs=%d newMatrixDeviceMB=%.3f\n",
            on, skinCombinedOracle(), _negative, atlasOutputs ? MatrixCap : 0, matrixBytes / 1048576.0, Slots,
            atlasOutputs, atlasOutputs ? 0.0 : Slots * matrixBytes / 1048576.0);
    if (!on) return;
    VkDescriptorSetLayoutBinding bindings[4]{};
    for (uint32_t i = 0; i < 4; ++i) {
        bindings[i].binding = i; bindings[i].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        bindings[i].descriptorCount = 1; bindings[i].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
    }
    VkDescriptorSetLayoutCreateInfo li{VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO};
    li.bindingCount = 4; li.pBindings = bindings;
    VK_CHECK(vkCreateDescriptorSetLayout(ctx->device, &li, nullptr, &_layout));
    VkPipelineLayoutCreateInfo pi{VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO};
    pi.setLayoutCount = 1; pi.pSetLayouts = &_layout;
    VK_CHECK(vkCreatePipelineLayout(ctx->device, &pi, nullptr, &_pipelineLayout));
    auto code = ctx->loadShaderFile("shaders/skin_combined.comp.spv");
    if (code.empty()) { fprintf(stderr, "[SKIN-COMBINED] missing compute shader; cannot render combined offsets\n"); abort(); }
    VkShaderModule module = ctx->createShaderModule(code);
    VkComputePipelineCreateInfo ci{VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO};
    ci.stage.sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    ci.stage.stage = VK_SHADER_STAGE_COMPUTE_BIT; ci.stage.module = module; ci.stage.pName = "main";
    ci.layout = _pipelineLayout;
    VK_CHECK(vkCreateComputePipelines(ctx->device, VK_NULL_HANDLE, 1, &ci, nullptr, &_pipeline));
    vkDestroyShaderModule(ctx->device, module, nullptr);
    VkDescriptorPoolSize size{VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, 4 * Slots};
    VkDescriptorPoolCreateInfo pool{VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO};
    pool.maxSets = Slots; pool.poolSizeCount = 1; pool.pPoolSizes = &size;
    VK_CHECK(vkCreateDescriptorPool(ctx->device, &pool, nullptr, &_pool));
    VkDescriptorSetLayout layouts[Slots];
    std::fill_n(layouts, Slots, _layout);
    VkDescriptorSetAllocateInfo ai{VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO};
    ai.descriptorPool = _pool; ai.descriptorSetCount = Slots; ai.pSetLayouts = layouts;
    VK_CHECK(vkAllocateDescriptorSets(ctx->device, &ai, _sets));
    for (uint32_t f = 0; f < Slots; ++f) {
        VkDescriptorBufferInfo infos[4] = {
            {resources.jointSSBOForFrame(f), 0, resources.jointSSBOSize()},
            {resources.invBindSSBOForFrame(f), 0, resources.invBindSSBOSize()},
            {_plan[f].buffer, 0, pairBytes}, {_matrices[f].buffer, _matrices[f].offset, matrixBytes}
        };
        VkWriteDescriptorSet writes[4]{};
        for (uint32_t j = 0; j < 4; ++j) {
            writes[j].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
            writes[j].dstSet = _sets[f]; writes[j].dstBinding = j;
            writes[j].descriptorCount = 1; writes[j].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
            writes[j].pBufferInfo = &infos[j];
        }
        vkUpdateDescriptorSets(ctx->device, 4, writes, 0, nullptr);
        if (ctx->timestampsSupported) {
            VkQueryPoolCreateInfo qi{VK_STRUCTURE_TYPE_QUERY_POOL_CREATE_INFO};
            qi.queryType = VK_QUERY_TYPE_TIMESTAMP; qi.queryCount = 2;
            VK_CHECK(vkCreateQueryPool(ctx->device, &qi, nullptr, &_queries[f]));
        }
    }
}

void SkinCombined::beginPlan() {
    if (_planner) _planner->begin();
}

void SkinCombined::finishPlan() {
    if (!_planner) return;
    const auto start = std::chrono::steady_clock::now();
    _planner->finish();
    _planMs = std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - start).count();
    ++_planSerial;
}

void SkinCombined::record(VkCommandBuffer cmd, uint32_t slot, uint64_t frame, uint32_t transforms) {
    if (!skinCombinedEnabled()) return;
    // The engine has waited this slot's frame fence. Harvest real vertex-output
    // comparisons before reusing the coherent counters; never wait on a new fence.
    auto* stats = static_cast<uint32_t*>(_stats[slot].mapped);
    _compares += stats[0]; _mismatches += stats[1]; _injections += stats[2];
    const uint32_t bad = stats[1];
    memset(stats, 0, 16);
    stats[3] = _negative ? 1u : 0u;
    double ms = -1;
    if (_queryPending[slot]) {
        uint64_t t[2]{};
        if (vkGetQueryPoolResults(_ctx->device, _queries[slot], 0, 2, sizeof(t), t, sizeof(uint64_t), VK_QUERY_RESULT_64_BIT) == VK_SUCCESS) {
            ms = (t[1] - t[0]) * _ctx->timestampPeriod / 1e6;
        }
    }
    // [TELPHASE R5b] site 89, P=120 (was residue 0). The `|| bad` mismatch escape is
    // untouched, so a real mismatch still prints on the frame it happens.
    if (telphase::due(120, 89, frame) || bad) {
        fprintf(stdout, "[SKIN-COMBINED] frame=%llu pairs=%zu matrices=%u usedMB=%.3f fallback=%u computeMs=%.4f cmp=%llu mism=%llu lastMism=%u negctl=%d distinctPairs=%u requestedMatrices=%llu injections=%llu planMs=%.4f planSerial=%llu planReuse=%d planHits=%llu planBuilds=%llu planRemaps=%llu planKeyDiff=%d planKeyDelta=%u planPrefix=%zu planPartialHits=%llu planFullBuilds=%llu\n",
                (unsigned long long)frame, _planner->pairs.size(), _planner->matrices, _planner->matrices * 64.0 / 1048576,
                _planner->fallback, ms, (unsigned long long)_compares, (unsigned long long)_mismatches, bad, _negative,
                _planner->distinct, (unsigned long long)_planner->requested, (unsigned long long)_injections,
                _planMs, (unsigned long long)_planSerial, _planner->lastReused,
                (unsigned long long)_planner->reuseHits, (unsigned long long)_planner->rebuilds,
                (unsigned long long)_planner->remapHits, _planner->lastKeyDifference, _planner->lastKeyDelta,
                _planner->lastPrefix, (unsigned long long)_planner->partialHits, (unsigned long long)_planner->fullRebuilds);
        fflush(stdout);
    }
    transforms = std::min(transforms, DrawCap);
    auto* stage = static_cast<char*>(_staging[slot].mapped);
    if (!_planner->pairs.empty()) memcpy(stage, _planner->pairs.data(), _planner->pairs.size() * sizeof(Pair));
    if (transforms) memcpy(stage + pairBytes, _planner->offsets.data(), transforms * sizeof(uint32_t));
    VkBufferCopy copies[2]{}; uint32_t n = 0;
    if (!_planner->pairs.empty()) copies[n++] = {0, 0, _planner->pairs.size() * sizeof(Pair)};
    if (transforms) copies[n++] = {pairBytes, pairBytes, transforms * sizeof(uint32_t)};
    if (n) vkCmdCopyBuffer(cmd, _staging[slot].buffer, _plan[slot].buffer, n, copies);
    // Includes S2G compute and palette/inverse-bind transfer writes, plus this
    // frame's plan copy. Read buffers were not modified or repurposed.
    VkMemoryBarrier before{VK_STRUCTURE_TYPE_MEMORY_BARRIER};
    before.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT | VK_ACCESS_SHADER_WRITE_BIT;
    before.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
    vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_TRANSFER_BIT | VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
                         VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT | VK_PIPELINE_STAGE_VERTEX_SHADER_BIT,
                         0, 1, &before, 0, nullptr, 0, nullptr);
    if (_queries[slot]) {
        vkCmdResetQueryPool(cmd, _queries[slot], 0, 2);
        vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT, _queries[slot], 0);
    }
    if (!_planner->pairs.empty()) {
        vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, _pipeline);
        vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, _pipelineLayout, 0, 1, &_sets[slot], 0, nullptr);
        vkCmdDispatch(cmd, static_cast<uint32_t>(_planner->pairs.size()), 1, 1);
    }
    if (_queries[slot]) {
        vkCmdWriteTimestamp(cmd, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT, _queries[slot], 1);
        _queryPending[slot] = true;
    }
    VkMemoryBarrier after{VK_STRUCTURE_TYPE_MEMORY_BARRIER};
    after.srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT;
    after.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
    vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT, VK_PIPELINE_STAGE_VERTEX_SHADER_BIT,
                         0, 1, &after, 0, nullptr, 0, nullptr);
}

void SkinCombined::cleanup() {
    if (!_ctx) return;
    if (_pipeline) vkDestroyPipeline(_ctx->device, _pipeline, nullptr);
    if (_pipelineLayout) vkDestroyPipelineLayout(_ctx->device, _pipelineLayout, nullptr);
    if (_pool) vkDestroyDescriptorPool(_ctx->device, _pool, nullptr);
    if (_layout) vkDestroyDescriptorSetLayout(_ctx->device, _layout, nullptr);
    for (uint32_t f = 0; f < Slots; ++f) {
        if (_queries[f]) vkDestroyQueryPool(_ctx->device, _queries[f], nullptr);
        for (Buffer* b : {&_matrices[f], &_plan[f], &_staging[f], &_stats[f]}) {
            if (b->atlasHandle != INVALID_BUFFER) {
                _resources->destroyBuffer(b->atlasHandle);
                *b = {};
                continue;
            }
            if (b->mapped) vkUnmapMemory(_ctx->device, b->memory);
            if (b->buffer) vkDestroyBuffer(_ctx->device, b->buffer, nullptr);
            if (b->memory) vkFreeMemory(_ctx->device, b->memory, nullptr);
            *b = {};
        }
    }
    _planner.reset(); _resources = nullptr; _ctx = nullptr;
}
