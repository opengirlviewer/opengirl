void SSAOSystem::initDescriptorPool() {
    VkDescriptorPoolSize poolSizes[] = {
        {VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, 5 * kEngineFramesInFlight}  // three SSAO + two blur per slot
    };

    VkDescriptorPoolCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
    ci.maxSets = 2 * kEngineFramesInFlight;  // one SSAO/blur pair per engine slot
    ci.poolSizeCount = 1;
    ci.pPoolSizes = poolSizes;
    VK_CHECK(vkCreateDescriptorPool(_ctx->device, &ci, nullptr, &_descriptorPool));
}

void SSAOSystem::initDescriptorSets() {
    for (uint32_t frameSlot = 0; frameSlot < kEngineFramesInFlight; ++frameSlot) {
    // Allocate SSAO descriptor set
    {
        VkDescriptorSetAllocateInfo ai = {};
        ai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
        ai.descriptorPool = _descriptorPool;
        ai.descriptorSetCount = 1;
        ai.pSetLayouts = &_ssaoDescSetLayout;
        VK_CHECK(vkAllocateDescriptorSets(_ctx->device, &ai, &_ssaoDescSets.at(frameSlot)));
    }

    // Allocate blur descriptor set
    {
        VkDescriptorSetAllocateInfo ai = {};
        ai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
        ai.descriptorPool = _descriptorPool;
        ai.descriptorSetCount = 1;
        ai.pSetLayouts = &_blurDescSetLayout;
        VK_CHECK(vkAllocateDescriptorSets(_ctx->device, &ai, &_blurDescSets.at(frameSlot)));
    }
    }
}

void SSAOSystem::updateDescriptorSets(uint32_t frameSlot, VkImageView depthView, VkImageView normalView) {
    const VkDescriptorSet ssaoSet = _ssaoDescSets.at(frameSlot);
    const VkDescriptorSet blurSet = _blurDescSets.at(frameSlot);
    // SSAO descriptor set: depth (0), normal (1), noise (2)
    VkDescriptorImageInfo imageInfos[3] = {};
    imageInfos[0].imageLayout = VK_IMAGE_LAYOUT_DEPTH_STENCIL_READ_ONLY_OPTIMAL;
    imageInfos[0].imageView = depthView;
    imageInfos[0].sampler = _aoSampler;

    imageInfos[1].imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    imageInfos[1].imageView = normalView;
    imageInfos[1].sampler = _aoSampler;

    imageInfos[2].imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    imageInfos[2].imageView = _noiseView;
    imageInfos[2].sampler = _aoSampler;

    VkWriteDescriptorSet writes[3] = {};
    for (int i = 0; i < 3; i++) {
        writes[i].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        writes[i].dstSet = ssaoSet;
        writes[i].dstBinding = static_cast<uint32_t>(i);
        writes[i].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        writes[i].descriptorCount = 1;
        writes[i].pImageInfo = &imageInfos[i];
    }
    vkUpdateDescriptorSets(_ctx->device, 3, writes, 0, nullptr);

    // Blur descriptor set: raw AO (0), depth (1)
    VkDescriptorImageInfo blurInfos[2] = {};
    blurInfos[0].imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    blurInfos[0].imageView = _aoView;
    blurInfos[0].sampler = _aoSampler;

    blurInfos[1].imageLayout = VK_IMAGE_LAYOUT_DEPTH_STENCIL_READ_ONLY_OPTIMAL;
    blurInfos[1].imageView = depthView;
    blurInfos[1].sampler = _aoSampler;

    VkWriteDescriptorSet blurWrites[2] = {};
    for (int i = 0; i < 2; i++) {
        blurWrites[i].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        blurWrites[i].dstSet = blurSet;
        blurWrites[i].dstBinding = static_cast<uint32_t>(i);
        blurWrites[i].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        blurWrites[i].descriptorCount = 1;
        blurWrites[i].pImageInfo = &blurInfos[i];
    }
    vkUpdateDescriptorSets(_ctx->device, 2, blurWrites, 0, nullptr);
}

void SSAOSystem::recordSSAOPass(VkCommandBuffer cmd, uint32_t frameSlot, VkDescriptorSet sceneDescSet,
                                 VkImageView depthView, VkImageView normalView,
                                 uint32_t fullWidth, uint32_t fullHeight) {
    if (!_enabled) return;

    // Update descriptor sets with current G-buffer views
    updateDescriptorSets(frameSlot, depthView, normalView);

    // Begin SSAO render pass
    VkRenderPassBeginInfo rpInfo = {};
    rpInfo.sType = VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO;
    rpInfo.renderPass = _ssaoRenderPass;
    rpInfo.framebuffer = _ssaoFramebuffer;
    rpInfo.renderArea.extent = {_aoWidth, _aoHeight};
    VkClearValue clearVal = {};
    clearVal.color = {{1.0f, 1.0f, 1.0f, 1.0f}};  // default = no occlusion
    rpInfo.clearValueCount = 1;
    rpInfo.pClearValues = &clearVal;

    vkCmdBeginRenderPass(cmd, &rpInfo, VK_SUBPASS_CONTENTS_INLINE);

    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _ssaoPipeline);

    VkViewport viewport = {};
    viewport.width = static_cast<float>(_aoWidth);
    viewport.height = static_cast<float>(_aoHeight);
    viewport.maxDepth = 1.0f;
    vkCmdSetViewport(cmd, 0, 1, &viewport);

    VkRect2D scissor = {};
    scissor.extent = {_aoWidth, _aoHeight};
    vkCmdSetScissor(cmd, 0, 1, &scissor);

    // Bind SSAO descriptor set
    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                            _ssaoPipelineLayout, 0, 1, &_ssaoDescSets.at(frameSlot), 0, nullptr);

    // Push constants
    uint32_t sampleCounts[] = {4, 8, 16};
    SSAOPushConstants pc = {};
    pc.radius = _radius;
    pc.intensity = _intensity;
    pc.bias = _bias;
    pc.sampleCount = sampleCounts[_quality];
    pc.invWidth = 1.0f / static_cast<float>(_aoWidth);
    pc.invHeight = 1.0f / static_cast<float>(_aoHeight);
    pc.nearPlane = 0.1f;
    pc.farPlane = 1000.0f;
    vkCmdPushConstants(cmd, _ssaoPipelineLayout, VK_SHADER_STAGE_FRAGMENT_BIT,
                       0, sizeof(SSAOPushConstants), &pc);

    vkCmdDraw(cmd, 3, 1, 0, 0);

    vkCmdEndRenderPass(cmd);
}

void SSAOSystem::recordBlurPass(VkCommandBuffer cmd, uint32_t frameSlot, uint32_t fullWidth, uint32_t fullHeight) {
    if (!_enabled) return;
    const VkDescriptorSet blurSet = _blurDescSets.at(frameSlot);

    VkRenderPassBeginInfo rpInfo = {};
    rpInfo.sType = VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO;
    rpInfo.renderPass = _blurRenderPass;
    rpInfo.framebuffer = _blurFramebuffer;
    rpInfo.renderArea.extent = {_aoWidth, _aoHeight};
    VkClearValue clearVal = {};
    clearVal.color = {{1.0f, 1.0f, 1.0f, 1.0f}};
    rpInfo.clearValueCount = 1;
    rpInfo.pClearValues = &clearVal;

    vkCmdBeginRenderPass(cmd, &rpInfo, VK_SUBPASS_CONTENTS_INLINE);

    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _blurPipeline);

    VkViewport viewport = {};
    viewport.width = static_cast<float>(_aoWidth);
    viewport.height = static_cast<float>(_aoHeight);
    viewport.maxDepth = 1.0f;
    vkCmdSetViewport(cmd, 0, 1, &viewport);

    VkRect2D scissor = {};
    scissor.extent = {_aoWidth, _aoHeight};
    vkCmdSetScissor(cmd, 0, 1, &scissor);

    // Bind blur descriptor set
    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                            _blurPipelineLayout, 0, 1, &blurSet, 0, nullptr);

    // Push constants
    BlurPushConstants pc = {};
    pc.invWidth = 1.0f / static_cast<float>(_aoWidth);
    pc.invHeight = 1.0f / static_cast<float>(_aoHeight);
    pc.depthThreshold = 0.05f;  // bilateral depth sensitivity
    pc.pad = 0.0f;
    vkCmdPushConstants(cmd, _blurPipelineLayout, VK_SHADER_STAGE_FRAGMENT_BIT,
                       0, sizeof(BlurPushConstants), &pc);

    vkCmdDraw(cmd, 3, 1, 0, 0);

    vkCmdEndRenderPass(cmd);
}

void SSAOSystem::recreateOnResize(uint32_t fullWidth, uint32_t fullHeight) {
    cleanupResources();
    initResources(fullWidth, fullHeight);
    initFramebuffers();
    // PIN_ENGINE: Keep the lifetime-allocated descriptor sets across resize.
    // recordSSAOPass rewrites every extent-bound image view before binding them;
    // allocating replacement pairs here would exhaust the fixed per-slot pool.
    fprintf(stdout, "SSAO system resized (%ux%u quarter-res)\n", _aoWidth, _aoHeight);
}

void SSAOSystem::cleanup() {
    if (!_ctx) return;
    VkDevice device = _ctx->device;

    cleanupResources();

    // Pipelines
    if (_ssaoPipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(device, _ssaoPipeline, nullptr);
    if (_ssaoPipelineLayout != VK_NULL_HANDLE)
        vkDestroyPipelineLayout(device, _ssaoPipelineLayout, nullptr);
    if (_blurPipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(device, _blurPipeline, nullptr);
    if (_blurPipelineLayout != VK_NULL_HANDLE)
        vkDestroyPipelineLayout(device, _blurPipelineLayout, nullptr);

    // Descriptor layouts
    if (_ssaoDescSetLayout != VK_NULL_HANDLE)
        vkDestroyDescriptorSetLayout(device, _ssaoDescSetLayout, nullptr);
    if (_blurDescSetLayout != VK_NULL_HANDLE)
        vkDestroyDescriptorSetLayout(device, _blurDescSetLayout, nullptr);

    // Render passes
    if (_ssaoRenderPass != VK_NULL_HANDLE)
        vkDestroyRenderPass(device, _ssaoRenderPass, nullptr);
    if (_blurRenderPass != VK_NULL_HANDLE)
        vkDestroyRenderPass(device, _blurRenderPass, nullptr);

    // Noise texture
    if (_noiseView != VK_NULL_HANDLE)
        vkDestroyImageView(device, _noiseView, nullptr);
    if (_noiseImage != VK_NULL_HANDLE)
        vkDestroyImage(device, _noiseImage, nullptr);
    if (_noiseMemory != VK_NULL_HANDLE)
        vkFreeMemory(device, _noiseMemory, nullptr);

    // Descriptor pool
    if (_descriptorPool != VK_NULL_HANDLE)
        vkDestroyDescriptorPool(device, _descriptorPool, nullptr);

    // Sampler
    if (_aoSampler != VK_NULL_HANDLE)
        vkDestroySampler(device, _aoSampler, nullptr);

    _ssaoDescSets.fill(VK_NULL_HANDLE);
    _blurDescSets.fill(VK_NULL_HANDLE);
    _descriptorPool = VK_NULL_HANDLE;
    _ctx = nullptr;
    fprintf(stdout, "SSAO system cleaned up\n");
}
