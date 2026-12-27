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
