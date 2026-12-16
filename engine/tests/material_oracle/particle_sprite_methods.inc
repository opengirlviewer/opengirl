ParticleSourceHandle ParticleSystem::createSource(const ParticleSourceParams& params) {
    if (_freeSlots.empty()) {
        fprintf(stderr, "ParticleSystem: max sources (%u) reached\n", MAX_PARTICLE_SOURCES);
        return INVALID_PARTICLE_SOURCE;
    }

    // Pop a reclaimable slot. Each slot owns a fixed particle range, so its capacity is
    // PARTICLES_PER_SOURCE — clamp the request to it.
    uint32_t slot = _freeSlots.back();
    _freeSlots.pop_back();
    uint32_t maxP = std::min(params.maxParticles, PARTICLES_PER_SOURCE);

    ParticleSource& src = _sources[slot];
    src.params = params;
    src.params.maxParticles = maxP;
    src.baseIndex = slot * PARTICLES_PER_SOURCE;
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
    if (handle >= _sources.size() || !_sources[handle].active) return;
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
    if (!_sources[handle].active) return;   // guard double-destroy (would double-free the slot)
    _sources[handle].active = false;
    _sources[handle].activeCount = 0;
    _freeSlots.push_back(handle);           // reclaim the slot + its particle range
    if (_activeSourceCount > 0) _activeSourceCount--;
    // The compute shader orphan-kills any particle whose slot is no longer covered by an
    // active emitter (particle_sim.comp), so this source's particles vanish next dispatch.
}

ParticleSourceHandle ParticleSystem::createCloudSource(const ParticleSourceParams& params) {
    const auto handle = createSource(params);
    if (handle != INVALID_PARTICLE_SOURCE) _sources[handle].cloud = true;
    return handle;
}

void ParticleSystem::prepareSprites(ResourceManager& resources, TextureManager& textures,
                                    uint32_t frameIndex) {
    if (!_ctx || frameIndex >= PARTICLE_FRAMES) return;
    // [C1] mirror of production particle_system.cpp prepareSprites (UAF-WIT stamp line omitted: no fixture)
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
        if (!source.active || source.params.maxParticles == 0) continue;
        if (source.cloud ? !_cloudTextureBound : !_spriteReady[frameIndex][slot]) continue;
        const VkDescriptorSet set = source.cloud ? _texDescSet : _spriteSets[frameIndex][slot];
        vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
            _renderPipelineLayout, 2, 1, &set, 0, nullptr);
        vkCmdDraw(cmd, source.params.maxParticles * 6, 1, source.baseIndex * 6, 0);
    }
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
    vkDeviceWaitIdle(_ctx->device);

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
    *this = ParticleSystem{}; // Drop all destroyed descriptor/cloud identities; safe re-init.
    fprintf(stdout, "ParticleSystem cleaned up.\n");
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
