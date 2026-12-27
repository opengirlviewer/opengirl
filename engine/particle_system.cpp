#include "tests/material_oracle/joint_objects.h"
#ifdef JOINT_NATIVE_RECORDER
#define vkDestroyBuffer jr::objectDestroyBuffer
#endif
#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "particle_system.h"
#include "resource_manager.h"
#include "texture_manager.h"
#include "ladder_gpu.h"   /* [GI2 r4] device_wait_idle: the builder queue's host sync */

#include <cstdio>
#include <cstring>
#include <cmath>
#include <algorithm>

// ======================================================================
// ParticleSystem -- GPU compute particle simulation + billboard rendering
//
// Architecture:
//   1. CPU manages emitter sources (create/update/destroy)
//   2. Per-frame: upload emitter params to GPU SSBO
//   3. Compute shader simulates all particles (age, move, recycle)
//   4. Vertex shader expands point positions into camera-facing quads
//   5. Fragment shader applies color gradient + texture
// ======================================================================

// Render push constants (camera data for billboard expansion)
struct ParticleRenderPushConstants {
    float viewMatrix[16];
    float projMatrix[16];
    float cameraRight[4];   // view-space right vector for billboard
    float cameraUp[4];      // view-space up vector for billboard
};

void ParticleSystem::init(VulkanContext* ctx, VkDescriptorSetLayout sceneDescLayout,
                          VkRenderPass forwardPass) {
    // Guard against double-init (init() is called twice in VulkanEngine::init at the
    // moment — once early before the forward pass exists, once after). Only the call
    // that supplies a real forwardPass is honored; the earlier no-pass call is ignored.
    if (_renderPipeline != VK_NULL_HANDLE) return;
    if (forwardPass == VK_NULL_HANDLE) return;

    _ctx = ctx;
    _forwardPass = forwardPass;
    // Pre-size the source pool and seed the free-list (slots high→low so the first
    // create() pops slot 0). createSource returns the slot index AS the handle, so a
    // source's handle is stable for its lifetime and a destroyed slot is fully reclaimed.
    _sources.assign(MAX_PARTICLE_SOURCES, ParticleSource{});
    _freeSlots.clear();
    _freeSlots.reserve(MAX_PARTICLE_SOURCES);
    for (uint32_t s = MAX_PARTICLE_SOURCES; s-- > 0; ) _freeSlots.push_back(s);
    _activeSourceCount = 0;
    createBuffers();
    createDescriptors();
    createTexDescriptors();
    createComputePipeline();
    createRenderPipeline(sceneDescLayout);
    fprintf(stdout, "ParticleSystem initialized: %u max particles, %u max sources\n",
            MAX_PARTICLES, MAX_PARTICLE_SOURCES);
}

void ParticleSystem::setCloudTexture(VkImageView view, VkSampler sampler) {
    if (!_ctx || view == VK_NULL_HANDLE || sampler == VK_NULL_HANDLE) return;
    if (_texDescSet == VK_NULL_HANDLE) return;
    _cloudView = view;
    _cloudSampler = sampler;

    VkDescriptorImageInfo imgInfo = {};
    imgInfo.sampler     = sampler;
    imgInfo.imageView   = view;
    imgInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;

    VkWriteDescriptorSet write = {};
    write.sType           = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    write.dstSet          = _texDescSet;
    write.dstBinding      = 0;
    write.descriptorCount = 1;
    write.descriptorType  = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    write.pImageInfo      = &imgInfo;
    vkUpdateDescriptorSets(_ctx->device, 1, &write, 0, nullptr);
    _cloudTextureBound = true;
    fprintf(stdout, "ParticleSystem: cloud texture bound\n");
}

void ParticleSystem::cleanup() {
    if (!_ctx || _ctx->device == VK_NULL_HANDLE) return;
    ladder_gpu::device_wait_idle(_ctx->device);

    if (_computePipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(_ctx->device, _computePipeline, nullptr);
    if (_computePipelineLayout != VK_NULL_HANDLE)
        vkDestroyPipelineLayout(_ctx->device, _computePipelineLayout, nullptr);
    if (_renderPipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(_ctx->device, _renderPipeline, nullptr);
    if (_renderPipelineLayout != VK_NULL_HANDLE)
        vkDestroyPipelineLayout(_ctx->device, _renderPipelineLayout, nullptr);
    if (_computeDescLayout != VK_NULL_HANDLE)
        vkDestroyDescriptorSetLayout(_ctx->device, _computeDescLayout, nullptr);
    if (_texDescLayout != VK_NULL_HANDLE)
        vkDestroyDescriptorSetLayout(_ctx->device, _texDescLayout, nullptr);
    if (_descriptorPool != VK_NULL_HANDLE)
        vkDestroyDescriptorPool(_ctx->device, _descriptorPool, nullptr);

    for (uint32_t f = 0; f < PARTICLE_FRAMES; ++f) {
        if (_particleBuffer[f] != VK_NULL_HANDLE) {
            vkDestroyBuffer(_ctx->device, _particleBuffer[f], nullptr);
            vkFreeMemory(_ctx->device, _particleBufferMemory[f], nullptr);
        }
        if (_emitterBuffer[f] != VK_NULL_HANDLE) {
            vkDestroyBuffer(_ctx->device, _emitterBuffer[f], nullptr);
            vkFreeMemory(_ctx->device, _emitterBufferMemory[f], nullptr);
        }
        if (_emitterStagingBuffer[f] != VK_NULL_HANDLE) {
            vkDestroyBuffer(_ctx->device, _emitterStagingBuffer[f], nullptr);
            vkFreeMemory(_ctx->device, _emitterStagingMemory[f], nullptr);
        }
    }

    _sources.clear();
    _freeSlots.clear();
    _activeSourceCount = 0;
    const uint32_t retainedGeneration = _nextGeneration;
    *this = ParticleSystem{};
    _nextGeneration = retainedGeneration; // Drop all destroyed descriptor/cloud identities; safe re-init.
    fprintf(stdout, "ParticleSystem cleaned up.\n");
}

// ======================================================================
// Source management
// ======================================================================

ParticleSourceHandle ParticleSystem::createSource(const ParticleSourceParams& params) {
    if (_freeSlots.empty() || _nextGeneration == 0) {
        fprintf(stderr, "ParticleSystem: max sources (%u) reached\n", MAX_PARTICLE_SOURCES);
        return INVALID_PARTICLE_SOURCE;
    }

    // Pop a reclaimable slot. Each slot owns a fixed particle range, so its capacity is
    // PARTICLES_PER_SOURCE — clamp the request to it.
    uint32_t maxP = std::min(params.maxParticles, PARTICLES_PER_SOURCE);
    uint32_t base = 0;
    if (!maxP || !findRange(maxP, base)) return INVALID_PARTICLE_SOURCE;
    uint32_t slot = _freeSlots.back();
    _freeSlots.pop_back();

    ParticleSource& src = _sources[slot];
    src.params = params;
    src.params.maxParticles = maxP;
    src.baseIndex = base;
    src.generation = _nextGeneration++;
    src.wire = false;
    src.wireStatus = PW_OK;
    src.emitAccum = 0.0f;
    src.activeCount = 0;
    src.active = true;
    src.cloud = false;
    _activeSourceCount++;

    fprintf(stdout, "ParticleSystem: created source %u (base=%u, max=%u)\n",
            slot, src.baseIndex, maxP);
    return static_cast<ParticleSourceHandle>(slot);
}

void ParticleSystem::updateSource(ParticleSourceHandle handle, const ParticleSourceParams& params) {
    if (handle >= _sources.size() || !_sources[handle].active || _sources[handle].wire) return;
    // Update runtime params (position, colors, rates) but keep baseIndex/maxParticles
    auto& src = _sources[handle];
    uint32_t savedBase = src.baseIndex;
    uint32_t savedMax = src.params.maxParticles;
    src.params = params;
    src.params.maxParticles = savedMax;
    src.baseIndex = savedBase;
}

void ParticleSystem::destroySource(ParticleSourceHandle handle) {
    if (handle >= _sources.size()) return;
    if (!_sources[handle].active || _sources[handle].wire) return;   // guard double-destroy (would double-free the slot)
    _sources[handle].active = false;
    _sources[handle].activeCount = 0;
    _freeSlots.push_back(handle);           // reclaim the slot + its particle range
    if (_activeSourceCount > 0) _activeSourceCount--;
    // The compute shader orphan-kills any particle whose slot is no longer covered by an
    // active emitter (particle_sim.comp), so this source's particles vanish next dispatch.
}

uint32_t ParticleSystem::getSourceCount() const {
    return _activeSourceCount;
}

// ======================================================================
// Per-frame update
// ======================================================================

void ParticleSystem::update(float deltaTime, float totalTime, uint32_t frameIndex) {
    // Update emit accumulators on CPU side
    _totalActiveParticles = 0;
    for (auto& src : _sources) {
        if (!src.active) continue;
        if (src.wire) {
            if (!std::isfinite(deltaTime) || deltaTime < 0) src.wireStatus = PW_CLOCK_RANGE;
            else src.wireAge += double(deltaTime);
        } else src.emitAccum += src.params.burstRate * deltaTime;
        // Track approximate active count (compute shader does real lifecycle)
        _totalActiveParticles += src.activeCount;
    }
    stepWireShare(deltaTime);
    uploadEmitterParams(frameIndex);
}

void ParticleSystem::uploadEmitterParams(uint32_t frameIndex) {
    if (!_emitterStagingMapped[frameIndex]) return;

    auto* dst = static_cast<GPUEmitterParams*>(_emitterStagingMapped[frameIndex]);
    uint32_t idx = 0;
    for (auto& src : _sources) {
        if (!src.active) continue;
        if (idx >= MAX_PARTICLE_SOURCES) break;

        auto& p = src.params;
        auto& d = dst[idx];
        d.position[0] = p.position[0]; d.position[1] = p.position[1];
        d.position[2] = p.position[2]; d.position[3] = 0.0f;
        d.velocity[0] = p.velocity[0]; d.velocity[1] = p.velocity[1];
        d.velocity[2] = p.velocity[2]; d.velocity[3] = 0.0f;
        d.acceleration[0] = p.acceleration[0]; d.acceleration[1] = p.acceleration[1];
        d.acceleration[2] = p.acceleration[2]; d.acceleration[3] = 0.0f;
        memcpy(d.startColor, p.startColor, sizeof(float) * 4);
        memcpy(d.endColor, p.endColor, sizeof(float) * 4);
        d.startSize = p.startSize;
        d.endSize = p.endSize;
        d.lifetime = p.lifetime;
        d.burstRate = p.burstRate;
        d.burstRadius = p.burstRadius;
        d.burstSpeedMin = p.burstSpeedMin;
        d.burstSpeedMax = p.burstSpeedMax;
        d.windWeight = p.windWeight;
        d.baseIndex = src.baseIndex;
        d.maxParticles = src.params.maxParticles;
        d.activeCount = src.activeCount;
        d.flags = p.flags;
        d.generation = src.generation;
        d.wirePattern = 0;
        packWirePose(src, d);
        if (src.wire) {
            const auto& w = src.wireParams;
            d.wirePattern = w.pattern; d.burstCount = w.burstCount;
            const double end = w.sourceMaxAge > 0 ? std::min(src.wireAge, std::nextafter(double(w.sourceMaxAge), 0.0)) : src.wireAge;
            const double b = std::floor(end / double(w.burstPeriod));
            if (!std::isfinite(b) || b > 4294967294.0) src.wireStatus = PW_CLOCK_RANGE;
            d.lastBurst = src.wireStatus == PW_OK ? uint32_t(b) : 0;
            d.burstAge = float(src.wireAge - double(d.lastBurst)*w.burstPeriod);
            d.burstPeriod = w.burstPeriod; d.particleLifetime = w.particleLifetime;
            d.wireAlive = src.wireStatus == PW_OK ? std::max(_wireShare, std::min(1.0f, float(MIN_WIRE_SHOWN) / p.maxParticles)) : 0.0f;
            std::copy(w.startScale,w.startScale+2,d.scales);
            std::copy(w.endScale,w.endScale+2,d.scales+2);
        }
        idx++;
    }
}

void ParticleSystem::recordCompute(VkCommandBuffer cmd, float deltaTime, float totalTime, uint32_t frameIndex) {
    if (frameIndex >= PARTICLE_FRAMES) return;
    for (uint32_t i=0;i<MAX_PARTICLE_SOURCES;++i) _computedGeneration[frameIndex][i]=0;
    if (_activeSourceCount == 0) return;
    // Admission must match the exact packed upload which this command will copy.
    // A create/destroy between update and compute must not stamp a newer owner onto
    // stale emitter bytes or expose its predecessor in either frame buffer.
    const auto* uploaded = static_cast<const GPUEmitterParams*>(_emitterStagingMapped[frameIndex]);
    if (!uploaded) return;
    uint32_t packed = 0;
    for (const auto& source : _sources) if (source.active) {
        const auto& entry = uploaded[packed++];
        if (entry.generation != source.generation || entry.baseIndex != source.baseIndex ||
            entry.maxParticles != source.params.maxParticles) return;
    }

    // Copy emitter staging -> device (this frame's buffers)
    VkBufferCopy copyRegion = {};
    copyRegion.size = sizeof(GPUEmitterParams) * MAX_PARTICLE_SOURCES;
    vkCmdCopyBuffer(cmd, _emitterStagingBuffer[frameIndex], _emitterBuffer[frameIndex], 1, &copyRegion);

    // Barrier: transfer -> compute read
    VkBufferMemoryBarrier barrier = {};
    barrier.sType = VK_STRUCTURE_TYPE_BUFFER_MEMORY_BARRIER;
    barrier.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
    barrier.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;
    barrier.buffer = _emitterBuffer[frameIndex];
    barrier.offset = 0;
    barrier.size = VK_WHOLE_SIZE;
    barrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    barrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;

    VkBufferMemoryBarrier particleBarrier = {};
    particleBarrier.sType = VK_STRUCTURE_TYPE_BUFFER_MEMORY_BARRIER;
    particleBarrier.srcAccessMask = VK_ACCESS_SHADER_READ_BIT;  // vtx-shader SSBO read (prev frame)
    particleBarrier.dstAccessMask = VK_ACCESS_SHADER_WRITE_BIT | VK_ACCESS_SHADER_READ_BIT;
    particleBarrier.buffer = _particleBuffer[frameIndex];
    particleBarrier.offset = 0;
    particleBarrier.size = VK_WHOLE_SIZE;
    particleBarrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    particleBarrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;

    VkBufferMemoryBarrier barriers[] = { barrier, particleBarrier };
    vkCmdPipelineBarrier(cmd,
        VK_PIPELINE_STAGE_TRANSFER_BIT | VK_PIPELINE_STAGE_VERTEX_SHADER_BIT,
        VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
        0, 0, nullptr, 2, barriers, 0, nullptr);

    // Bind compute pipeline
    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, _computePipeline);
    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_COMPUTE,
        _computePipelineLayout, 0, 1, &_computeDescSet[frameIndex], 0, nullptr);

    // Push constants. The compacted emitter buffer (uploadEmitterParams) holds exactly
    // _activeSourceCount entries, indexed 0..count-1.
    uint32_t activeEmitterCount = _activeSourceCount;

    ParticleSimPushConstants pc;
    pc.deltaTime = deltaTime;
    pc.totalTime = totalTime;
    pc.emitterCount = activeEmitterCount;
    pc._pad = 0;
    vkCmdPushConstants(cmd, _computePipelineLayout, VK_SHADER_STAGE_COMPUTE_BIT,
                       0, sizeof(pc), &pc);

    // Dispatch: one workgroup per 256 particles
    uint32_t groupCount = (MAX_PARTICLES + 255) / 256;
    vkCmdDispatch(cmd, groupCount, 1, 1);
    for (uint32_t i=0;i<MAX_PARTICLE_SOURCES;++i)
        if (_sources[i].active) _computedGeneration[frameIndex][i]=_sources[i].generation;

    // Barrier: compute write -> vertex read
    VkBufferMemoryBarrier postBarrier = {};
    postBarrier.sType = VK_STRUCTURE_TYPE_BUFFER_MEMORY_BARRIER;
    postBarrier.srcAccessMask = VK_ACCESS_SHADER_WRITE_BIT;
    postBarrier.dstAccessMask = VK_ACCESS_SHADER_READ_BIT;  // read as SSBO in vertex shader
    postBarrier.buffer = _particleBuffer[frameIndex];
    postBarrier.offset = 0;
    postBarrier.size = VK_WHOLE_SIZE;
    postBarrier.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    postBarrier.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;

    vkCmdPipelineBarrier(cmd,
        VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,
        VK_PIPELINE_STAGE_VERTEX_SHADER_BIT,
        0, 0, nullptr, 1, &postBarrier, 0, nullptr);
}

void ParticleSystem::recordRender(VkCommandBuffer cmd, VkDescriptorSet sceneDescSet,
                                   const float* viewMatrix, const float* projMatrix,
                                   const float* cameraPos, uint32_t frameIndex) {
    // Nothing to draw until a source exists AND the cloud texture is bound (the set-2
    // sampler must be written or the draw samples an undefined descriptor). _sources is
    // pre-sized, so test the active count, not _sources.empty().
    if (_activeSourceCount == 0 || frameIndex >= PARTICLE_FRAMES) return;

    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _renderPipeline);

    // Bind scene descriptor set at set 0
    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
        _renderPipelineLayout, 0, 1, &sceneDescSet, 0, nullptr);

    // Bind particle descriptor set at set 1 (this frame's buffer)
    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
        _renderPipelineLayout, 1, 1, &_computeDescSet[frameIndex], 0, nullptr);

    // Push constants: camera right + up vectors extracted from view matrix
    ParticleRenderPushConstants rpc;
    memcpy(rpc.viewMatrix, viewMatrix, sizeof(float) * 16);
    memcpy(rpc.projMatrix, projMatrix, sizeof(float) * 16);

    // Extract camera right and up from view matrix (first two rows)
    rpc.cameraRight[0] = viewMatrix[0]; rpc.cameraRight[1] = viewMatrix[4];
    rpc.cameraRight[2] = viewMatrix[8]; rpc.cameraRight[3] = 0.0f;
    rpc.cameraUp[0] = viewMatrix[1]; rpc.cameraUp[1] = viewMatrix[5];
    rpc.cameraUp[2] = viewMatrix[9]; rpc.cameraUp[3] = 0.0f;

    vkCmdPushConstants(cmd, _renderPipelineLayout, VK_SHADER_STAGE_VERTEX_BIT,
                       0, sizeof(rpc), &rpc);

    // gl_VertexIndex / 6 addresses the fixed source range, including firstVertex.
    // Never draw another source's particles with this source's descriptor.
    for (uint32_t slot = 0; slot < MAX_PARTICLE_SOURCES; ++slot) {
        const auto& source = _sources[slot];
        if (!source.active || source.params.maxParticles == 0 ||
            _computedGeneration[frameIndex][slot] != source.generation) continue;
        if (source.cloud ? !_cloudTextureBound : !_spriteReady[frameIndex][slot]) continue;
        const VkDescriptorSet set = source.cloud ? _texDescSet : _spriteSets[frameIndex][slot];
        vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
            _renderPipelineLayout, 2, 1, &set, 0, nullptr);
        vkCmdDraw(cmd, source.params.maxParticles * 6, 1, source.baseIndex * 6, 0);
    }
}

// ======================================================================
// GPU resource creation
// ======================================================================

void ParticleSystem::createBuffers() {
    VkDeviceSize particleSize = sizeof(GPUParticle) * MAX_PARTICLES;
    VkDeviceSize emitterSize  = sizeof(GPUEmitterParams) * MAX_PARTICLE_SOURCES;

    for (uint32_t f = 0; f < PARTICLE_FRAMES; ++f) {
        // Particle SSBO (GPU-only, used by compute + vertex shaders)
        _ctx->createVkBuffer(particleSize,
            VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_VERTEX_BUFFER_BIT |
            VK_BUFFER_USAGE_TRANSFER_DST_BIT,
            VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
            _particleBuffer[f], _particleBufferMemory[f]);

        // Clear particle buffer to zero (all particles start dead)
        VkCommandBuffer cmd = _ctx->beginSingleTimeCommands();
        vkCmdFillBuffer(cmd, _particleBuffer[f], 0, particleSize, 0);
        _ctx->endSingleTimeCommands(cmd);

        // Emitter SSBO (device local, copied from staging each frame)
        _ctx->createVkBuffer(emitterSize,
            VK_BUFFER_USAGE_STORAGE_BUFFER_BIT | VK_BUFFER_USAGE_TRANSFER_DST_BIT,
            VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
            _emitterBuffer[f], _emitterBufferMemory[f]);

        // Emitter staging buffer (host visible, persistently mapped)
        _ctx->createVkBuffer(emitterSize,
            VK_BUFFER_USAGE_TRANSFER_SRC_BIT,
            VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
            _emitterStagingBuffer[f], _emitterStagingMemory[f]);

        vkMapMemory(_ctx->device, _emitterStagingMemory[f], 0, emitterSize, 0, &_emitterStagingMapped[f]);
        memset(_emitterStagingMapped[f], 0, static_cast<size_t>(emitterSize));
    }

    fprintf(stdout, "ParticleSystem: allocated %u x %.1f KB particle buffer, %u x %.1f KB emitter buffer\n",
            PARTICLE_FRAMES, particleSize / 1024.0f, PARTICLE_FRAMES, emitterSize / 1024.0f);
}

void ParticleSystem::createDescriptors() {
    // Descriptor pool
    VkDescriptorPoolSize poolSizes[] = {
        { VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, 2 * PARTICLE_FRAMES }, // particle + emitter SSBOs per frame
        { VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, 1 + PARTICLE_FRAMES * MAX_PARTICLE_SOURCES }           // cloud sprite texture
    };
    VkDescriptorPoolCreateInfo poolCI = {};
    poolCI.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
    poolCI.maxSets = PARTICLE_FRAMES + 1 + PARTICLE_FRAMES * MAX_PARTICLE_SOURCES;                // N SSBO sets + 1 texture set
    poolCI.poolSizeCount = 2;
    poolCI.pPoolSizes = poolSizes;
    VK_CHECK(vkCreateDescriptorPool(_ctx->device, &poolCI, nullptr, &_descriptorPool));

    // Descriptor set layout: binding 0 = particle SSBO, binding 1 = emitter SSBO
    VkDescriptorSetLayoutBinding bindings[2] = {};
    bindings[0].binding = 0;
    bindings[0].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    bindings[0].descriptorCount = 1;
    bindings[0].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT | VK_SHADER_STAGE_VERTEX_BIT;

    bindings[1].binding = 1;
    bindings[1].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
    bindings[1].descriptorCount = 1;
    bindings[1].stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;

    VkDescriptorSetLayoutCreateInfo layoutCI = {};
    layoutCI.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
    layoutCI.bindingCount = 2;
    layoutCI.pBindings = bindings;
    VK_CHECK(vkCreateDescriptorSetLayout(_ctx->device, &layoutCI, nullptr, &_computeDescLayout));

    // Allocate + write ONE descriptor set per frame-in-flight, each pointing at
    // that frame's particle + emitter buffer.
    for (uint32_t f = 0; f < PARTICLE_FRAMES; ++f) {
        VkDescriptorSetAllocateInfo allocInfo = {};
        allocInfo.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
        allocInfo.descriptorPool = _descriptorPool;
        allocInfo.descriptorSetCount = 1;
        allocInfo.pSetLayouts = &_computeDescLayout;
        VK_CHECK(vkAllocateDescriptorSets(_ctx->device, &allocInfo, &_computeDescSet[f]));

        VkDescriptorBufferInfo particleInfo = {};
        particleInfo.buffer = _particleBuffer[f];
        particleInfo.offset = 0;
        particleInfo.range = sizeof(GPUParticle) * MAX_PARTICLES;

        VkDescriptorBufferInfo emitterInfo = {};
        emitterInfo.buffer = _emitterBuffer[f];
        emitterInfo.offset = 0;
        emitterInfo.range = sizeof(GPUEmitterParams) * MAX_PARTICLE_SOURCES;

        VkWriteDescriptorSet writes[2] = {};
        writes[0].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        writes[0].dstSet = _computeDescSet[f];
        writes[0].dstBinding = 0;
        writes[0].descriptorCount = 1;
        writes[0].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        writes[0].pBufferInfo = &particleInfo;

        writes[1].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        writes[1].dstSet = _computeDescSet[f];
        writes[1].dstBinding = 1;
        writes[1].descriptorCount = 1;
        writes[1].descriptorType = VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
        writes[1].pBufferInfo = &emitterInfo;

        vkUpdateDescriptorSets(_ctx->device, 2, writes, 0, nullptr);
    }
}

void ParticleSystem::createTexDescriptors() {
    // Set 2, binding 0: combined image sampler for the cloud sprite (fragment stage).
    VkDescriptorSetLayoutBinding texBinding = {};
    texBinding.binding         = 0;
    texBinding.descriptorType  = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    texBinding.descriptorCount = 1;
    texBinding.stageFlags      = VK_SHADER_STAGE_FRAGMENT_BIT;

    VkDescriptorSetLayoutCreateInfo layoutCI = {};
    layoutCI.sType        = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
    layoutCI.bindingCount = 1;
    layoutCI.pBindings    = &texBinding;
    VK_CHECK(vkCreateDescriptorSetLayout(_ctx->device, &layoutCI, nullptr, &_texDescLayout));

    VkDescriptorSetAllocateInfo allocInfo = {};
    allocInfo.sType              = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
    allocInfo.descriptorPool     = _descriptorPool;
    allocInfo.descriptorSetCount = 1;
    allocInfo.pSetLayouts        = &_texDescLayout;
    VK_CHECK(vkAllocateDescriptorSets(_ctx->device, &allocInfo, &_texDescSet));
    for (uint32_t f = 0; f < PARTICLE_FRAMES; ++f) {
        for (uint32_t slot = 0; slot < MAX_PARTICLE_SOURCES; ++slot) {
            VK_CHECK(vkAllocateDescriptorSets(_ctx->device, &allocInfo, &_spriteSets[f][slot]));
            _spriteReady[f][slot] = false;
        }
    }
    // NOTE: not written until setCloudTexture() supplies a real view+sampler.
    // recordRender() guards on _cloudTextureBound so we never bind an unwritten set.
}

void ParticleSystem::createComputePipeline() {
    auto compCode = _ctx->loadShaderFile("shaders/particle_sim.comp.spv");
    if (!hasShareRule(compCode))
        fprintf(stderr, "[PARTICLE] WRONG FILE: shaders/particle_sim.comp.spv is older than this sl-engine-dll.dll. The limit for "
                        "all particle sources together does not work. Take both files from the same build.\n");
    VkShaderModule compModule = _ctx->createShaderModule(compCode);

    VkPipelineShaderStageCreateInfo stageCI = {};
    stageCI.sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    stageCI.stage = VK_SHADER_STAGE_COMPUTE_BIT;
    stageCI.module = compModule;
    stageCI.pName = "main";

    // Push constant range for compute
    VkPushConstantRange pushRange = {};
    pushRange.stageFlags = VK_SHADER_STAGE_COMPUTE_BIT;
    pushRange.offset = 0;
    pushRange.size = sizeof(ParticleSimPushConstants);

    VkPipelineLayoutCreateInfo layoutCI = {};
    layoutCI.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
    layoutCI.setLayoutCount = 1;
    layoutCI.pSetLayouts = &_computeDescLayout;
    layoutCI.pushConstantRangeCount = 1;
    layoutCI.pPushConstantRanges = &pushRange;
    VK_CHECK(vkCreatePipelineLayout(_ctx->device, &layoutCI, nullptr, &_computePipelineLayout));

    VkComputePipelineCreateInfo pipelineCI = {};
    pipelineCI.sType = VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO;
    pipelineCI.stage = stageCI;
    pipelineCI.layout = _computePipelineLayout;
    VK_CHECK(vkCreateComputePipelines(_ctx->device, VK_NULL_HANDLE, 1, &pipelineCI,
                                       nullptr, &_computePipeline));

    vkDestroyShaderModule(_ctx->device, compModule, nullptr);
    fprintf(stdout, "ParticleSystem: compute pipeline created\n");
}

void ParticleSystem::createRenderPipeline(VkDescriptorSetLayout sceneDescLayout) {
    auto vertCode = _ctx->loadShaderFile("shaders/particle.vert.spv");
    auto fragCode = _ctx->loadShaderFile("shaders/particle.frag.spv");
    VkShaderModule vertModule = _ctx->createShaderModule(vertCode);
    VkShaderModule fragModule = _ctx->createShaderModule(fragCode);

    VkPipelineShaderStageCreateInfo stages[2] = {};
    stages[0].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    stages[0].stage = VK_SHADER_STAGE_VERTEX_BIT;
    stages[0].module = vertModule;
    stages[0].pName = "main";
    stages[1].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    stages[1].stage = VK_SHADER_STAGE_FRAGMENT_BIT;
    stages[1].module = fragModule;
    stages[1].pName = "main";

    // No vertex input — we generate vertices from SSBO in vertex shader
    VkPipelineVertexInputStateCreateInfo vertexInput = {};
    vertexInput.sType = VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO;

    VkPipelineInputAssemblyStateCreateInfo inputAssembly = {};
    inputAssembly.sType = VK_STRUCTURE_TYPE_PIPELINE_INPUT_ASSEMBLY_STATE_CREATE_INFO;
    inputAssembly.topology = VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST;

    // Dynamic viewport + scissor
    VkPipelineViewportStateCreateInfo viewport = {};
    viewport.sType = VK_STRUCTURE_TYPE_PIPELINE_VIEWPORT_STATE_CREATE_INFO;
    viewport.viewportCount = 1;
    viewport.scissorCount = 1;

    VkPipelineRasterizationStateCreateInfo rasterizer = {};
    rasterizer.sType = VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_STATE_CREATE_INFO;
    rasterizer.polygonMode = VK_POLYGON_MODE_FILL;
    rasterizer.lineWidth = 1.0f;
    rasterizer.cullMode = VK_CULL_MODE_NONE;  // billboards face camera, no culling
    rasterizer.frontFace = VK_FRONT_FACE_COUNTER_CLOCKWISE;

    VkPipelineMultisampleStateCreateInfo multisampling = {};
    multisampling.sType = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO;
    multisampling.rasterizationSamples = VK_SAMPLE_COUNT_1_BIT;

    // Depth test but no depth write (particles are translucent)
    VkPipelineDepthStencilStateCreateInfo depthStencil = {};
    depthStencil.sType = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO;
    depthStencil.depthTestEnable = VK_TRUE;
    depthStencil.depthWriteEnable = VK_FALSE;
    depthStencil.depthCompareOp = VK_COMPARE_OP_GREATER_OR_EQUAL;  // reversed-Z

    // Alpha (premultiplied) blending — the fragment shader outputs premultiplied RGB.
    // A cloud must occlude what's behind it, not just add light, so use OVER, not ADD.
    VkPipelineColorBlendAttachmentState blendAttachment = {};
    blendAttachment.blendEnable = VK_TRUE;
    blendAttachment.srcColorBlendFactor = VK_BLEND_FACTOR_ONE;            // premultiplied
    blendAttachment.dstColorBlendFactor = VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA;
    blendAttachment.colorBlendOp = VK_BLEND_OP_ADD;
    blendAttachment.srcAlphaBlendFactor = VK_BLEND_FACTOR_ONE;
    blendAttachment.dstAlphaBlendFactor = VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA;
    blendAttachment.alphaBlendOp = VK_BLEND_OP_ADD;
    blendAttachment.colorWriteMask =
        VK_COLOR_COMPONENT_R_BIT | VK_COLOR_COMPONENT_G_BIT |
        VK_COLOR_COMPONENT_B_BIT | VK_COLOR_COMPONENT_A_BIT;

    VkPipelineColorBlendStateCreateInfo colorBlending = {};
    colorBlending.sType = VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO;
    colorBlending.attachmentCount = 1;
    colorBlending.pAttachments = &blendAttachment;

    VkDynamicState dynamicStates[] = { VK_DYNAMIC_STATE_VIEWPORT, VK_DYNAMIC_STATE_SCISSOR };
    VkPipelineDynamicStateCreateInfo dynamicState = {};
    dynamicState.sType = VK_STRUCTURE_TYPE_PIPELINE_DYNAMIC_STATE_CREATE_INFO;
    dynamicState.dynamicStateCount = 2;
    dynamicState.pDynamicStates = dynamicStates;

    // Pipeline layout: set 0 = scene UBO, set 1 = particle SSBOs, set 2 = cloud sampler
    VkDescriptorSetLayout setLayouts[3] = { sceneDescLayout, _computeDescLayout, _texDescLayout };

    VkPushConstantRange pushRange = {};
    pushRange.stageFlags = VK_SHADER_STAGE_VERTEX_BIT;
    pushRange.offset = 0;
    pushRange.size = sizeof(ParticleRenderPushConstants);

    VkPipelineLayoutCreateInfo pipelineLayoutCI = {};
    pipelineLayoutCI.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
    pipelineLayoutCI.setLayoutCount = 3;
    pipelineLayoutCI.pSetLayouts = setLayouts;
    pipelineLayoutCI.pushConstantRangeCount = 1;
    pipelineLayoutCI.pPushConstantRanges = &pushRange;
    VK_CHECK(vkCreatePipelineLayout(_ctx->device, &pipelineLayoutCI, nullptr, &_renderPipelineLayout));

    // Build the graphics pipeline DIRECTLY against the engine's forward render pass.
    // This is the fix for the depth-format incompatibility: the forward pass depth is
    // _ctx->depthFormat (D32_SFLOAT_S8_UINT), NOT the D32_SFLOAT the old throwaway pass
    // declared. Reusing the real pass guarantees render-pass compatibility at draw time.

    VkGraphicsPipelineCreateInfo pipelineCI = {};
    pipelineCI.sType = VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_CREATE_INFO;
    pipelineCI.stageCount = 2;
    pipelineCI.pStages = stages;
    pipelineCI.pVertexInputState = &vertexInput;
    pipelineCI.pInputAssemblyState = &inputAssembly;
    pipelineCI.pViewportState = &viewport;
    pipelineCI.pRasterizationState = &rasterizer;
    pipelineCI.pMultisampleState = &multisampling;
    pipelineCI.pDepthStencilState = &depthStencil;
    pipelineCI.pColorBlendState = &colorBlending;
    pipelineCI.pDynamicState = &dynamicState;
    pipelineCI.layout = _renderPipelineLayout;
    pipelineCI.renderPass = _forwardPass;
    pipelineCI.subpass = 0;

    VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pipelineCI,
                                        nullptr, &_renderPipeline));

    vkDestroyShaderModule(_ctx->device, vertModule, nullptr);
    vkDestroyShaderModule(_ctx->device, fragModule, nullptr);
    fprintf(stdout, "ParticleSystem: render pipeline created\n");
}


// Explicit cloud creation preserves the existing avatar path without treating a
// missing captured texture as permission to sample the cloud sprite.
ParticleSourceHandle ParticleSystem::createCloudSource(const ParticleSourceParams& params) {
    const auto handle = createSource(params);
    if (handle != INVALID_PARTICLE_SOURCE) _sources[handle].cloud = true;
    return handle;
}

void ParticleSystem::prepareSprites(ResourceManager& resources, TextureManager& textures,
                                    uint32_t frameIndex) {
    if (!_ctx || frameIndex >= PARTICLE_FRAMES) return;
    // [C1] One batched admission query (one lock, one m_textureMap pass) for all eligible
    // sources, instead of one lock + one linear walk per source. Same answers, same slot order.
    static_assert(MAX_PARTICLE_SOURCES <= TextureManager::kPublishedBatchMax,
                  "prepareSprites never takes the n > kPublishedBatchMax fallback");
    TextureHandle handles[MAX_PARTICLE_SOURCES];
    uint16_t slots[MAX_PARTICLE_SOURCES];
    bool published[MAX_PARTICLE_SOURCES];
    uint32_t n = 0;
    for (uint32_t slot = 0; slot < MAX_PARTICLE_SOURCES; ++slot) {
        _spriteReady[frameIndex][slot] = false;
        const auto& source = _sources[slot];
        if (!source.active || source.cloud || source.params.maxParticles == 0) continue;
        handles[n] = source.params.texture;
        slots[n] = (uint16_t)slot;
        ++n;
    }
    textures.publishedTextureHandles(handles, n, published);
    uint32_t ready = 0;
    for (uint32_t k = 0; k < n; ++k) {
        if (!published[k]) continue;
        const uint32_t slot = slots[k];
        const auto& source = _sources[slot];
        if (uafStampsEnabled()) resources.uafStampTexture(source.params.texture);   // [UAF-WIT] this frame samples it
        const auto view = resources.resolveTextureView(source.params.texture, VK_NULL_HANDLE);
        const auto sampler = resources.defaultSampler();
        if (!view || !sampler || !_spriteSets[frameIndex][slot]) continue;
        VkDescriptorImageInfo image = {};
        image.imageView = view;
        image.sampler = sampler;
        image.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        VkWriteDescriptorSet write = {};
        write.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        write.dstSet = _spriteSets[frameIndex][slot];
        write.dstBinding = 0;
        write.descriptorCount = 1;
        write.descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        write.pImageInfo = &image;
        vkUpdateDescriptorSets(_ctx->device, 1, &write, 0, nullptr);
        _spriteReady[frameIndex][slot] = true;
        ++ready;
    }
    // [C1] witness (i): change-driven, at most 5 prints per (ready, n) value.
    const uint32_t key = (ready << 16) | n;
    if (key != _spritesReadyLastKey) {
        _spritesReadyLastKey = key;
        uint8_t& printed = _spritesReadyPrints[key];
        if (printed < 5) {
            ++printed;
            fprintf(stdout, "[PARTICLE] sprites ready=%u of %u\n", ready, n);
        }
    }
}

#include "particle_wire_methods.inc"
