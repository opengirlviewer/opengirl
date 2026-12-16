#include "tests/material_oracle/joint_objects.h"
#ifdef JOINT_NATIVE_RECORDER
#define vkDestroyImage jr::objectDestroyImage
#define vkDestroyImageView jr::objectDestroyView
#endif
#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "ui_renderer.h"

#include <cstdio>
#include <cstring>

// ======================================================================
// UIRenderer -- Top-level UI render pass integration
//
// Orchestrates UIRenderBackend (data recording) and UIPipelineManager
// (pipeline cache) to record Vulkan command buffers for all UI draws.
//
// Flow per frame:
//   1. beginFrame() — reset ring buffer, draw list, descriptor pool
//   2. caller records draws via getBackend().begin/vertex/end
//   3. recordCommands(cmd, w, h) — endFrame() + iterate draws + record
//
// Descriptor pool strategy: create with reset capability, reset each
// frame in beginFrame(). No individual vkFreeDescriptorSets needed.
// ======================================================================

// ---- Lifecycle ----

void UIRenderer::init(VulkanContext* ctx, VkRenderPass renderPass, uint32_t subpass) {
    m_ctx = ctx;

    // Initialize the immediate-mode backend (ring buffer VBO)
    m_backend.init(ctx);

    // Initialize the pipeline manager (shader modules, layouts, cache)
    m_pipeline.init(ctx, renderPass, subpass);

    // Create resources for descriptor allocation and default textures
    createDescriptorPool();
    createDefaultSampler();
    createWhiteTexture();

    // Pre-allocate the white texture descriptor for each frame slot
    for (uint32_t i = 0; i < MAX_FRAMES; i++) {
        m_currentFrame = i;
        m_whiteTextureDescriptor[i] = allocateTextureDescriptor(m_whiteTextureView, m_defaultSampler);
    }
    m_currentFrame = 0;

    fprintf(stderr, "[UIRenderer] Initialized: %u pools x %u sets, white texture ready\n",
            MAX_FRAMES, m_maxDescriptorSets);
}

void UIRenderer::shutdown() {
    if (!m_ctx || m_ctx->device == VK_NULL_HANDLE) {
        m_ctx = nullptr;
        return;
    }

    VkDevice dev = m_ctx->device;

    // Shut down subsystems (they destroy their own resources)
    m_pipeline.shutdown();
    m_backend.shutdown();

    // Destroy descriptor pools (frees all allocated sets implicitly)
    for (uint32_t i = 0; i < MAX_FRAMES; i++) {
        if (m_descriptorPool[i] != VK_NULL_HANDLE) {
            vkDestroyDescriptorPool(dev, m_descriptorPool[i], nullptr);
            m_descriptorPool[i] = VK_NULL_HANDLE;
        }
    }

    // Destroy default sampler
    if (m_defaultSampler != VK_NULL_HANDLE) {
        vkDestroySampler(dev, m_defaultSampler, nullptr);
        m_defaultSampler = VK_NULL_HANDLE;
    }

    // Destroy white texture
    if (m_whiteTextureView != VK_NULL_HANDLE) {
        vkDestroyImageView(dev, m_whiteTextureView, nullptr);
        m_whiteTextureView = VK_NULL_HANDLE;
    }
    if (m_whiteTexture != VK_NULL_HANDLE) {
        vkDestroyImage(dev, m_whiteTexture, nullptr);
        m_whiteTexture = VK_NULL_HANDLE;
    }
    if (m_whiteTextureMemory != VK_NULL_HANDLE) {
        vkFreeMemory(dev, m_whiteTextureMemory, nullptr);
        m_whiteTextureMemory = VK_NULL_HANDLE;
    }

    m_whiteTextureDescriptor[0] = VK_NULL_HANDLE; // freed implicitly by pool destroy
    m_whiteTextureDescriptor[1] = VK_NULL_HANDLE;
    m_ctx = nullptr;

    fprintf(stderr, "[UIRenderer] Shutdown complete\n");
}

// ---- Per-frame ----

void UIRenderer::beginFrame(uint32_t frameIndex) {
    m_currentFrame = frameIndex % MAX_FRAMES;

    // Clear the descriptor cache (pool reset invalidates all prior sets)
    m_descriptorCache.clear();

    // Reset only this frame slot's descriptor pool (other slot may be in-flight)
    if (m_descriptorPool[m_currentFrame] != VK_NULL_HANDLE) {
        VK_CHECK(vkResetDescriptorPool(m_ctx->device, m_descriptorPool[m_currentFrame], 0));
    }

    // Re-allocate the white texture descriptor for this slot (pool was just reset)
    m_whiteTextureDescriptor[m_currentFrame] = allocateTextureDescriptor(m_whiteTextureView, m_defaultSampler);

    // Reset the backend's ring buffer and draw list
    m_backend.beginFrame();
}

// ---- Command recording ----

void UIRenderer::recordCommands(VkCommandBuffer cmd, uint32_t vpW, uint32_t vpH) {
    // Finalize all recorded draws from the backend
    const std::vector<UIDrawCmd>& drawCmds = m_backend.endFrame();
    if (drawCmds.empty()) return;

    // Bind the shared VBO ring buffer (all draws reference offsets into this)
    VkBuffer vbo = m_backend.getVBO();
    VkDeviceSize zero = 0;
    vkCmdBindVertexBuffers(cmd, 0, 1, &vbo, &zero);

    // Set viewport once (dynamic state)
    VkViewport vp;
    memset(&vp, 0, sizeof(vp));
    vp.x = 0.0f;
    vp.y = 0.0f;
    vp.width = static_cast<float>(vpW);
    vp.height = static_cast<float>(vpH);
    vp.minDepth = 0.0f;
    vp.maxDepth = 1.0f;
    vkCmdSetViewport(cmd, 0, 1, &vp);

    // Default scissor = full viewport
    VkRect2D defaultScissor;
    memset(&defaultScissor, 0, sizeof(defaultScissor));
    defaultScissor.offset.x = 0;
    defaultScissor.offset.y = 0;
    defaultScissor.extent.width = vpW;
    defaultScissor.extent.height = vpH;
    vkCmdSetScissor(cmd, 0, 1, &defaultScissor);

    VkPipeline lastPipeline = VK_NULL_HANDLE;
    VkPipelineLayout layout = m_pipeline.getPipelineLayout();

    for (const auto& dc : drawCmds) {
        // --- Pipeline binding (skip if unchanged) ---
        VkPipeline pipeline = m_pipeline.getPipeline(dc);
        if (pipeline != lastPipeline) {
            vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, pipeline);
            lastPipeline = pipeline;
        }

        // --- Push constants: MVP matrix + hasTexture flag ---
        UIPushConstants pc;
        memcpy(pc.mvp, dc.mvp, sizeof(float) * 16);
        pc.hasTexture = (dc.textureView != VK_NULL_HANDLE) ? 1u : 0u;
        vkCmdPushConstants(cmd, layout,
                           VK_SHADER_STAGE_VERTEX_BIT | VK_SHADER_STAGE_FRAGMENT_BIT,
                           0, sizeof(UIPushConstants), &pc);

        // --- Descriptor set: texture binding ---
        VkDescriptorSet texDesc;
        if (dc.textureView != VK_NULL_HANDLE) {
            VkSampler sampler = dc.textureSampler;
            if (sampler == VK_NULL_HANDLE) {
                sampler = m_defaultSampler;
            }
            texDesc = allocateTextureDescriptor(dc.textureView, sampler);
        } else {
            texDesc = m_whiteTextureDescriptor[m_currentFrame];
        }
        vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                layout, 0, 1, &texDesc, 0, nullptr);

        // --- Scissor (dynamic state) ---
        if (dc.scissorEnabled) {
            vkCmdSetScissor(cmd, 0, 1, &dc.scissor);
        } else {
            vkCmdSetScissor(cmd, 0, 1, &defaultScissor);
        }

        // --- Line width (dynamic state, only relevant for line topologies) ---
        if (dc.topology == VK_PRIMITIVE_TOPOLOGY_LINE_LIST ||
            dc.topology == VK_PRIMITIVE_TOPOLOGY_LINE_STRIP) {
            vkCmdSetLineWidth(cmd, dc.lineWidth);
        }

        // --- Draw ---
        // vboOffset is in bytes. firstVertex = byte offset / vertex stride.
        uint32_t firstVertex = dc.vboOffset / static_cast<uint32_t>(sizeof(UIVertex));
        vkCmdDraw(cmd, dc.vertexCount, 1, firstVertex, 0);
    }
}

// ---- Texture descriptor allocation ----

VkDescriptorSet UIRenderer::allocateTextureDescriptor(VkImageView view, VkSampler sampler) {
    // Check cache first — same {view, sampler} pair reuses the same descriptor set
    uint64_t key = reinterpret_cast<uint64_t>(view) ^ (reinterpret_cast<uint64_t>(sampler) << 32);
    auto it = m_descriptorCache.find(key);
    if (it != m_descriptorCache.end()) return it->second;

    VkDescriptorSetLayout dsLayout = m_pipeline.getDescriptorSetLayout();

    VkDescriptorSetAllocateInfo allocInfo;
    memset(&allocInfo, 0, sizeof(allocInfo));
    allocInfo.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
    allocInfo.descriptorPool = m_descriptorPool[m_currentFrame];
    allocInfo.descriptorSetCount = 1;
    allocInfo.pSetLayouts = &dsLayout;

    VkDescriptorSet ds = VK_NULL_HANDLE;
    VkResult result = vkAllocateDescriptorSets(m_ctx->device, &allocInfo, &ds);
    if (result != VK_SUCCESS) {
        fprintf(stderr, "[UIRenderer] WARNING: Failed to allocate descriptor set (result=%d). "
                "Pool may be exhausted (%u max). Falling back to white texture.\n",
                (int)result, m_maxDescriptorSets);
        return m_whiteTextureDescriptor[m_currentFrame];
    }

    // Write the combined image sampler binding
    VkDescriptorImageInfo imageInfo;
    memset(&imageInfo, 0, sizeof(imageInfo));
    imageInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    imageInfo.imageView = view;
    imageInfo.sampler = sampler;

    VkWriteDescriptorSet write;
    memset(&write, 0, sizeof(write));
    write.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    write.dstSet = ds;
    write.dstBinding = 0;
    write.dstArrayElement = 0;
    write.descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    write.descriptorCount = 1;
    write.pImageInfo = &imageInfo;

    vkUpdateDescriptorSets(m_ctx->device, 1, &write, 0, nullptr);

    // Cache the result for this frame
    m_descriptorCache[key] = ds;
    return ds;
}

// ---- Private: resource creation ----

void UIRenderer::createWhiteTexture() {
    // 1x1 RGBA white pixel (255, 255, 255, 255)
    const uint8_t white[4] = { 255, 255, 255, 255 };
    m_ctx->create1x1Texture(white, VK_FORMAT_R8G8B8A8_UNORM,
                            m_whiteTexture, m_whiteTextureMemory, m_whiteTextureView);

    fprintf(stderr, "[UIRenderer] White texture created (1x1 RGBA8)\n");
}

void UIRenderer::createDefaultSampler() {
    VkSamplerCreateInfo sampCI;
    memset(&sampCI, 0, sizeof(sampCI));
    sampCI.sType = VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO;
    sampCI.magFilter = VK_FILTER_LINEAR;
    sampCI.minFilter = VK_FILTER_LINEAR;
    sampCI.mipmapMode = VK_SAMPLER_MIPMAP_MODE_LINEAR;
    sampCI.addressModeU = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
    sampCI.addressModeV = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
    sampCI.addressModeW = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
    sampCI.minLod = 0.0f;
    sampCI.maxLod = 1.0f;
    sampCI.maxAnisotropy = 1.0f;
    sampCI.anisotropyEnable = VK_FALSE;

    VK_CHECK(vkCreateSampler(m_ctx->device, &sampCI, nullptr, &m_defaultSampler));

    fprintf(stderr, "[UIRenderer] Default sampler created (linear, clamp-to-edge)\n");
}

void UIRenderer::createDescriptorPool() {
    // Double-buffered pools: one per frame-in-flight. Each is reset independently
    // so in-flight descriptors from the other frame slot stay valid.
    VkDescriptorPoolSize poolSize;
    memset(&poolSize, 0, sizeof(poolSize));
    poolSize.type = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    poolSize.descriptorCount = m_maxDescriptorSets;

    VkDescriptorPoolCreateInfo poolCI;
    memset(&poolCI, 0, sizeof(poolCI));
    poolCI.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
    poolCI.flags = VK_DESCRIPTOR_POOL_CREATE_FREE_DESCRIPTOR_SET_BIT;
    poolCI.maxSets = m_maxDescriptorSets;
    poolCI.poolSizeCount = 1;
    poolCI.pPoolSizes = &poolSize;

    for (uint32_t i = 0; i < MAX_FRAMES; i++) {
        VK_CHECK(vkCreateDescriptorPool(m_ctx->device, &poolCI, nullptr, &m_descriptorPool[i]));
    }

    fprintf(stderr, "[UIRenderer] Descriptor pools created: %u x %u max sets\n",
            MAX_FRAMES, m_maxDescriptorSets);
}
