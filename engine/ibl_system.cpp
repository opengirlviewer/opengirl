#include "pbr_brdf_sampler.h"
#include "tests/material_oracle/joint_objects.h"
#include "tests/material_oracle/joint_resource_prelude.h"
#include "tests/material_oracle/joint_inputs.h"
#ifdef JOINT_NATIVE_RECORDER
#define vkCreateRenderPass jr::objectCreateRenderPass
#define vkDestroyRenderPass jr::objectDestroyRenderPass
#define vkCreateFramebuffer jr::objectCreateFramebuffer
#define vkDestroyFramebuffer jr::objectDestroyFramebuffer
#define vkAllocateDescriptorSets jr::objectAllocateSets
#define vkDestroyDescriptorPool jr::objectDestroyPool
#define vkCreateGraphicsPipelines jr::inputCreatePipelines
#define vkDestroyPipeline jr::inputDestroyPipeline
#define vkCmdBeginRenderPass jr::resourcePreludePass
#define vkCmdEndRenderPass jr::resourcePreludeEndPass
#define vkCmdBindPipeline jr::resourcePreludePipeline
#define vkCmdBindDescriptorSets jr::resourcePreludeBind
#define vkCmdPushConstants jr::resourcePreludePush
#define vkCmdDraw jr::resourcePreludeDraw
#define vkCmdSetViewport jr::resourcePreludeViewport
#define vkCmdSetScissor jr::resourcePreludeScissor
#define vkCmdCopyBufferToImage jr::resourcePreludeCopy
#define vkMapMemory jr::resourcePreludeMap
#define vkUnmapMemory jr::resourcePreludeUnmap
#endif
#ifdef JOINT_NATIVE_RECORDER
#define vkCreateDescriptorSetLayout jr::resourceCreateSetLayout
#define vkDestroyDescriptorSetLayout jr::resourceDestroySetLayout
#define vkCreatePipelineLayout jr::resourceCreatePipelineLayout
#define vkDestroyPipelineLayout jr::resourceDestroyPipelineLayout
#define vkDestroyShaderModule jr::resourceDestroyShader
#define vkCreateSampler jr::objectCreateSampler
#define vkDestroySampler jr::objectDestroySampler
#endif
#ifdef JOINT_NATIVE_RECORDER
#define vkDestroyBuffer jr::objectDestroyBuffer
#define vkDestroyImage jr::objectDestroyImage
#define vkDestroyImageView jr::objectDestroyView
#endif
#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "ibl_system.h"

#include <cstdio>
#include <cstring>
#include <cmath>

// ======================================================================
// Cube-face view-projection matrices for cubemap rendering
// ======================================================================

static void computeCubeFaceVPs(float vpMatrices[6][16]) {
    // Standard cubemap face directions: +X, -X, +Y, -Y, +Z, -Z
    // View matrices look from origin toward each face direction
    struct FaceDef {
        float dir[3];
        float up[3];
    };
    FaceDef faces[6] = {
        {{ 1, 0, 0}, {0,-1, 0}},  // +X
        {{-1, 0, 0}, {0,-1, 0}},  // -X
        {{ 0, 1, 0}, {0, 0, 1}},  // +Y
        {{ 0,-1, 0}, {0, 0,-1}},  // -Y
        {{ 0, 0, 1}, {0,-1, 0}},  // +Z
        {{ 0, 0,-1}, {0,-1, 0}},  // -Z
    };

    // 90-degree FOV perspective projection
    float n = 0.1f, f = 10.0f;
    float proj[16] = {};
    // Vulkan clip space: Y flipped, Z in [0,1]
    proj[0]  = 1.0f;  // 1/tan(45)=1
    proj[5]  = -1.0f; // Y flip for Vulkan
    proj[10] = f / (f - n);
    proj[11] = 1.0f;
    proj[14] = -(f * n) / (f - n);

    for (int face = 0; face < 6; face++) {
        float* d = faces[face].dir;
        float* u = faces[face].up;

        // Right = cross(dir, up)
        float r[3] = {
            d[1]*u[2] - d[2]*u[1],
            d[2]*u[0] - d[0]*u[2],
            d[0]*u[1] - d[1]*u[0]
        };

        // lookAt: view = [right; up; dir] (transposed, since origin=0)
        float view[16] = {};
        view[0] = r[0]; view[4] = r[1]; view[8]  = r[2];
        view[1] = u[0]; view[5] = u[1]; view[9]  = u[2];
        view[2] = d[0]; view[6] = d[1]; view[10] = d[2];
        view[15] = 1.0f;
        // No translation (eye at origin)

        // VP = proj * view (column-major multiply)
        float* vp = vpMatrices[face];
        for (int c = 0; c < 4; c++) {
            for (int row = 0; row < 4; row++) {
                vp[c * 4 + row] = 0.0f;
                for (int k = 0; k < 4; k++) {
                    vp[c * 4 + row] += proj[k * 4 + row] * view[c * 4 + k];
                }
            }
        }
    }
}

// ======================================================================
// IBLSystem::init  (was VulkanEngine::initIBLResources)
// ======================================================================

void IBLSystem::init(VulkanContext* ctx, VkDescriptorSet* sceneDescSets, int descSetCount) {
    _ctx = ctx;
#ifdef JOINT_NATIVE_RECORDER
    jr::ResourcePreludeScope observation;
#endif

    // Create IBL samplers
    {
        VkSamplerCreateInfo sampCI = {};
        sampCI.sType = VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO;
        sampCI.magFilter = VK_FILTER_LINEAR;
        sampCI.minFilter = VK_FILTER_LINEAR;
        sampCI.addressModeU = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
        sampCI.addressModeV = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
        sampCI.addressModeW = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
        sampCI.mipmapMode = VK_SAMPLER_MIPMAP_MODE_LINEAR;
        sampCI.maxLod = 4.0f;
        VK_CHECK(vkCreateSampler(_ctx->device, &sampCI, nullptr, &_iblSampler));

        auto brdfSampCI = pbrBrdfSamplerInfo();
        VK_CHECK(vkCreateSampler(_ctx->device, &brdfSampCI, nullptr, &_brdfSampler));
    }

    // Generate IBL textures (use first descriptor set for compute work)
    generateBRDFLUT();
    generateEnvironmentCubemap(sceneDescSets[0]);

    // Update ALL per-frame scene descriptor sets with real IBL textures
    for (int s = 0; s < descSetCount; s++) {
        VkDescriptorImageInfo irradianceInfo = {};
        irradianceInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        irradianceInfo.imageView = _irradianceView;
        irradianceInfo.sampler = _iblSampler;

        VkDescriptorImageInfo prefilteredInfo = {};
        prefilteredInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        prefilteredInfo.imageView = _prefilteredView;
        prefilteredInfo.sampler = _iblSampler;

        VkDescriptorImageInfo brdfInfo = {};
        brdfInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
        brdfInfo.imageView = _brdfLUTView;
        brdfInfo.sampler = _brdfSampler;

        VkWriteDescriptorSet writes[3] = {};

        writes[0].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        writes[0].dstSet = sceneDescSets[s];
        writes[0].dstBinding = 2;
        writes[0].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        writes[0].descriptorCount = 1;
        writes[0].pImageInfo = &irradianceInfo;

        writes[1].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        writes[1].dstSet = sceneDescSets[s];
        writes[1].dstBinding = 3;
        writes[1].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        writes[1].descriptorCount = 1;
        writes[1].pImageInfo = &prefilteredInfo;

        writes[2].sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        writes[2].dstSet = sceneDescSets[s];
        writes[2].dstBinding = 4;
        writes[2].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        writes[2].descriptorCount = 1;
        writes[2].pImageInfo = &brdfInfo;

        vkUpdateDescriptorSets(_ctx->device, 3, writes, 0, nullptr);
#ifdef JOINT_NATIVE_RECORDER
        jr::objectRecordDescriptors(_ctx->device,3,writes,0,nullptr);
#endif
    }

    _iblReady = true;
    fprintf(stdout, "[M10] IBL resources initialized.\n");
}

// ======================================================================
// IBLSystem::cleanup  (was VulkanEngine::cleanupIBLResources)
// ======================================================================

void IBLSystem::cleanup() {
    auto destroyTex = [&](VkImageView& view, VkImage& img, VkDeviceMemory& mem) {
        if (view != VK_NULL_HANDLE) vkDestroyImageView(_ctx->device, view, nullptr);
        if (img != VK_NULL_HANDLE) {
            vkDestroyImage(_ctx->device, img, nullptr);
            vkFreeMemory(_ctx->device, mem, nullptr);
        }
        view = VK_NULL_HANDLE; img = VK_NULL_HANDLE; mem = VK_NULL_HANDLE;
    };

    destroyTex(_irradianceView, _irradianceMap, _irradianceMemory);
    destroyTex(_prefilteredView, _prefilteredMap, _prefilteredMemory);
    destroyTex(_brdfLUTView, _brdfLUT, _brdfLUTMemory);

    if (_iblSampler != VK_NULL_HANDLE) vkDestroySampler(_ctx->device, _iblSampler, nullptr);
    _iblSampler = VK_NULL_HANDLE;
    if (_brdfSampler != VK_NULL_HANDLE) vkDestroySampler(_ctx->device, _brdfSampler, nullptr);
    _brdfSampler = VK_NULL_HANDLE;

    _iblReady = false;
}

// ======================================================================
// IBLSystem::generateBRDFLUT  (was VulkanEngine::generateBRDFLUT)
// ======================================================================

void IBLSystem::generateBRDFLUT() {
    const uint32_t SIZE = 512;
    const VkFormat FORMAT = VK_FORMAT_R16G16_SFLOAT;

    // Create BRDF LUT image
    _ctx->createImage(SIZE, SIZE, FORMAT, VK_IMAGE_TILING_OPTIMAL,
                VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT | VK_IMAGE_USAGE_SAMPLED_BIT,
                VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT, _brdfLUT, _brdfLUTMemory);

    _brdfLUTView = _ctx->createImageView(_brdfLUT, FORMAT, VK_IMAGE_ASPECT_COLOR_BIT);

    // Temporary render pass
    VkAttachmentDescription att = {};
    att.format = FORMAT;
    att.samples = VK_SAMPLE_COUNT_1_BIT;
    att.loadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
    att.storeOp = VK_ATTACHMENT_STORE_OP_STORE;
    att.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;
    att.finalLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;

    VkAttachmentReference ref = {};
    ref.attachment = 0;
    ref.layout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;

    VkSubpassDescription subpass = {};
    subpass.pipelineBindPoint = VK_PIPELINE_BIND_POINT_GRAPHICS;
    subpass.colorAttachmentCount = 1;
    subpass.pColorAttachments = &ref;

    VkSubpassDependency dep = {};
    dep.srcSubpass = VK_SUBPASS_EXTERNAL;
    dep.dstSubpass = 0;
    dep.srcStageMask = VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT;
    dep.dstStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
    dep.srcAccessMask = 0;
    dep.dstAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;

    VkRenderPassCreateInfo rpCI = {};
    rpCI.sType = VK_STRUCTURE_TYPE_RENDER_PASS_CREATE_INFO;
    rpCI.attachmentCount = 1;
    rpCI.pAttachments = &att;
    rpCI.subpassCount = 1;
    rpCI.pSubpasses = &subpass;
    rpCI.dependencyCount = 1;
    rpCI.pDependencies = &dep;

    VkRenderPass tempRP;
    VK_CHECK(vkCreateRenderPass(_ctx->device, &rpCI, nullptr, &tempRP));

    // Empty descriptor set layout (BRDF LUT shader needs no inputs)
    VkDescriptorSetLayoutCreateInfo dslCI = {};
    dslCI.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
    VkDescriptorSetLayout tempDSL;
    VK_CHECK(vkCreateDescriptorSetLayout(_ctx->device, &dslCI, nullptr, &tempDSL));

    // Pipeline layout (no push constants, no descriptors)
    VkPipelineLayoutCreateInfo plCI = {};
    plCI.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
    VkPipelineLayout tempPL;
    VK_CHECK(vkCreatePipelineLayout(_ctx->device, &plCI, nullptr, &tempPL));

    // Pipeline
    auto vertCode = _ctx->loadShaderFile("shaders/lighting.vert.spv");
    auto fragCode = _ctx->loadShaderFile("shaders/brdf_lut.frag.spv");
    VkShaderModule vertMod = _ctx->createShaderModule(vertCode);
    VkShaderModule fragMod = _ctx->createShaderModule(fragCode);

    VkPipelineShaderStageCreateInfo stages[2] = {};
    stages[0].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    stages[0].stage = VK_SHADER_STAGE_VERTEX_BIT;
    stages[0].module = vertMod;
    stages[0].pName = "main";
    stages[1].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    stages[1].stage = VK_SHADER_STAGE_FRAGMENT_BIT;
    stages[1].module = fragMod;
    stages[1].pName = "main";

    VkPipelineVertexInputStateCreateInfo vi = {};
    vi.sType = VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO;

    VkPipelineInputAssemblyStateCreateInfo ia = {};
    ia.sType = VK_STRUCTURE_TYPE_PIPELINE_INPUT_ASSEMBLY_STATE_CREATE_INFO;
    ia.topology = VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST;

    VkViewport viewport = {};
    viewport.width = static_cast<float>(SIZE);
    viewport.height = static_cast<float>(SIZE);
    viewport.maxDepth = 1.0f;

    VkRect2D scissor = {};
    scissor.extent = {SIZE, SIZE};

    VkPipelineViewportStateCreateInfo vp = {};
    vp.sType = VK_STRUCTURE_TYPE_PIPELINE_VIEWPORT_STATE_CREATE_INFO;
    vp.viewportCount = 1;
    vp.pViewports = &viewport;
    vp.scissorCount = 1;
    vp.pScissors = &scissor;

    VkPipelineRasterizationStateCreateInfo rs = {};
    rs.sType = VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_STATE_CREATE_INFO;
    rs.polygonMode = VK_POLYGON_MODE_FILL;
    rs.cullMode = VK_CULL_MODE_NONE;
    rs.frontFace = VK_FRONT_FACE_COUNTER_CLOCKWISE;
    rs.lineWidth = 1.0f;

    VkPipelineMultisampleStateCreateInfo ms = {};
    ms.sType = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO;
    ms.rasterizationSamples = VK_SAMPLE_COUNT_1_BIT;

    VkPipelineColorBlendAttachmentState cba = {};
    cba.colorWriteMask = VK_COLOR_COMPONENT_R_BIT | VK_COLOR_COMPONENT_G_BIT;

    VkPipelineColorBlendStateCreateInfo cb = {};
    cb.sType = VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO;
    cb.attachmentCount = 1;
    cb.pAttachments = &cba;

    VkPipelineDepthStencilStateCreateInfo ds = {};
    ds.sType = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO;

    VkGraphicsPipelineCreateInfo pipeCI = {};
    pipeCI.sType = VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_CREATE_INFO;
    pipeCI.stageCount = 2;
    pipeCI.pStages = stages;
    pipeCI.pVertexInputState = &vi;
    pipeCI.pInputAssemblyState = &ia;
    pipeCI.pViewportState = &vp;
    pipeCI.pRasterizationState = &rs;
    pipeCI.pMultisampleState = &ms;
    pipeCI.pColorBlendState = &cb;
    pipeCI.pDepthStencilState = &ds;
    pipeCI.layout = tempPL;
    pipeCI.renderPass = tempRP;
    pipeCI.subpass = 0;

    VkPipeline tempPipeline;
    VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pipeCI, nullptr, &tempPipeline));

    vkDestroyShaderModule(_ctx->device, vertMod, nullptr);
    vkDestroyShaderModule(_ctx->device, fragMod, nullptr);

    // Framebuffer
    VkFramebufferCreateInfo fbCI = {};
    fbCI.sType = VK_STRUCTURE_TYPE_FRAMEBUFFER_CREATE_INFO;
    fbCI.renderPass = tempRP;
    fbCI.attachmentCount = 1;
    fbCI.pAttachments = &_brdfLUTView;
    fbCI.width = SIZE;
    fbCI.height = SIZE;
    fbCI.layers = 1;

    VkFramebuffer tempFB;
    VK_CHECK(vkCreateFramebuffer(_ctx->device, &fbCI, nullptr, &tempFB));

    // Render
    VkCommandBuffer cmd = _ctx->beginSingleTimeCommands();

    VkRenderPassBeginInfo rpBI = {};
    rpBI.sType = VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO;
    rpBI.renderPass = tempRP;
    rpBI.framebuffer = tempFB;
    rpBI.renderArea.extent = {SIZE, SIZE};
    VkClearValue clear = {};
    rpBI.clearValueCount = 1;
    rpBI.pClearValues = &clear;

    vkCmdBeginRenderPass(cmd, &rpBI, VK_SUBPASS_CONTENTS_INLINE);
    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, tempPipeline);
    vkCmdDraw(cmd, 3, 1, 0, 0);
    vkCmdEndRenderPass(cmd);

    _ctx->endSingleTimeCommands(cmd);

    // Cleanup temporaries
    vkDestroyFramebuffer(_ctx->device, tempFB, nullptr);
    vkDestroyPipeline(_ctx->device, tempPipeline, nullptr);
    vkDestroyPipelineLayout(_ctx->device, tempPL, nullptr);
    vkDestroyDescriptorSetLayout(_ctx->device, tempDSL, nullptr);
    vkDestroyRenderPass(_ctx->device, tempRP, nullptr);

    fprintf(stdout, "[M10] BRDF LUT generated (%ux%u).\n", SIZE, SIZE);
}

// ======================================================================
// IBLSystem::generateEnvironmentCubemap
//   (was VulkanEngine::generateEnvironmentCubemap)
// ======================================================================

void IBLSystem::generateEnvironmentCubemap(VkDescriptorSet /*sceneDescSet*/) {
    // Try to load HDR environment map
    // For now, create a procedural cubemap matching the hemisphere colors
    const uint32_t SIZE = 64;
    const VkFormat FORMAT = VK_FORMAT_R16G16B16A16_SFLOAT;

    // Create intermediate env cubemap
    VkImage envCubemap;
    VkDeviceMemory envMemory;
    _ctx->createCubemapImage(SIZE, 1, FORMAT,
                       VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_SAMPLED_BIT,
                       envCubemap, envMemory);

    // Generate procedural sky data CPU-side (half-float)
    // Matches the hemisphere colors from lighting.frag sky:
    //   zenith: (0.18, 0.32, 0.62)
    //   horizon: (0.55, 0.65, 0.82)
    //   ground: (0.15, 0.12, 0.1)
    const VkDeviceSize faceBytes = SIZE * SIZE * 8; // R16G16B16A16 = 8 bytes/pixel
    const VkDeviceSize totalBytes = faceBytes * 6;

    VkBuffer staging;
    VkDeviceMemory stagingMem;
    _ctx->createVkBuffer(totalBytes, VK_BUFFER_USAGE_TRANSFER_SRC_BIT,
                 VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
                 staging, stagingMem);
    void* mapped;
    VK_CHECK(vkMapMemory(_ctx->device, stagingMem, 0, totalBytes, 0, &mapped));

    // Helper to convert float to half-float
    auto toHalf = [](float f) -> uint16_t {
        // Simple float-to-half conversion
        uint32_t fi;
        memcpy(&fi, &f, 4);
        uint32_t sign = (fi >> 16) & 0x8000;
        int32_t exp = ((fi >> 23) & 0xFF) - 127;
        uint32_t mant = fi & 0x007FFFFF;

        if (exp > 15) return static_cast<uint16_t>(sign | 0x7C00); // inf
        if (exp < -14) return static_cast<uint16_t>(sign); // zero
        return static_cast<uint16_t>(sign | ((exp + 15) << 10) | (mant >> 13));
    };

    // Face directions (same as computeCubeFaceVPs)
    float faceDirs[6][3] = {
        { 1, 0, 0}, {-1, 0, 0}, { 0, 1, 0}, { 0,-1, 0}, { 0, 0, 1}, { 0, 0,-1}
    };
    float faceUps[6][3] = {
        {0,-1, 0}, {0,-1, 0}, {0, 0, 1}, {0, 0,-1}, {0,-1, 0}, {0,-1, 0}
    };

    uint16_t* pixels = static_cast<uint16_t*>(mapped);
    for (uint32_t face = 0; face < 6; face++) {
        float* dir = faceDirs[face];
        float* up = faceUps[face];
        // right = cross(dir, up)
        float right[3] = {
            dir[1]*up[2] - dir[2]*up[1],
            dir[2]*up[0] - dir[0]*up[2],
            dir[0]*up[1] - dir[1]*up[0]
        };

        for (uint32_t y = 0; y < SIZE; y++) {
            for (uint32_t x = 0; x < SIZE; x++) {
                float u = (static_cast<float>(x) + 0.5f) / static_cast<float>(SIZE) * 2.0f - 1.0f;
                float v = (static_cast<float>(y) + 0.5f) / static_cast<float>(SIZE) * 2.0f - 1.0f;

                // Direction for this texel
                float d[3] = {
                    dir[0] + right[0] * u + up[0] * v,
                    dir[1] + right[1] * u + up[1] * v,
                    dir[2] + right[2] * u + up[2] * v
                };
                float len = sqrtf(d[0]*d[0] + d[1]*d[1] + d[2]*d[2]);
                d[0] /= len; d[1] /= len; d[2] /= len;

                float elevation = d[2]; // Z-up (SL convention)

                float r, g, b;
                if (elevation >= 0.0f) {
                    float t = powf(elevation, 0.45f);
                    r = 0.55f + (0.18f - 0.55f) * t;
                    g = 0.65f + (0.32f - 0.65f) * t;
                    b = 0.82f + (0.62f - 0.82f) * t;
                } else {
                    float t = fminf(-elevation * 6.0f, 1.0f);
                    r = 0.55f + (0.15f - 0.55f) * t;
                    g = 0.65f + (0.12f - 0.65f) * t;
                    b = 0.82f + (0.1f - 0.82f) * t;
                }

                uint32_t idx = (face * SIZE * SIZE + y * SIZE + x) * 4;
                pixels[idx + 0] = toHalf(r);
                pixels[idx + 1] = toHalf(g);
                pixels[idx + 2] = toHalf(b);
                pixels[idx + 3] = toHalf(1.0f);
            }
        }
    }
#ifdef JOINT_NATIVE_RECORDER
    jr::resourcePreludeUpload(staging,stagingMem,0,totalBytes,pixels);
#endif
    vkUnmapMemory(_ctx->device, stagingMem);

    // Upload to cubemap
    VkCommandBuffer cmd = _ctx->beginSingleTimeCommands();
    VulkanContext::transitionImageLayout(cmd, envCubemap,
                          VK_IMAGE_LAYOUT_UNDEFINED, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 6, 1);

    for (uint32_t face = 0; face < 6; face++) {
        VkBufferImageCopy region = {};
        region.bufferOffset = face * faceBytes;
        region.imageSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
        region.imageSubresource.mipLevel = 0;
        region.imageSubresource.baseArrayLayer = face;
        region.imageSubresource.layerCount = 1;
        region.imageExtent = {SIZE, SIZE, 1};
        vkCmdCopyBufferToImage(cmd, staging, envCubemap,
                                VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, 1, &region);
    }

    VulkanContext::transitionImageLayout(cmd, envCubemap,
                          VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL, VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL, 6, 1);
    _ctx->endSingleTimeCommands(cmd);

    vkDestroyBuffer(_ctx->device, staging, nullptr);
    vkFreeMemory(_ctx->device, stagingMem, nullptr);

    // Create cube view for sampling during irradiance/prefilter generation
    VkImageView envCubeView = _ctx->createCubemapView(envCubemap, FORMAT, 1);

    // Create temporary descriptor pool + set for the env cubemap sampler
    VkDescriptorPoolSize poolSize = {};
    poolSize.type = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    poolSize.descriptorCount = 2; // irradiance + prefilter passes

    VkDescriptorPoolCreateInfo dpCI = {};
    dpCI.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
    dpCI.poolSizeCount = 1;
    dpCI.pPoolSizes = &poolSize;
    dpCI.maxSets = 2;

    VkDescriptorPool tempPool;
    VK_CHECK(vkCreateDescriptorPool(_ctx->device, &dpCI, nullptr, &tempPool));

    // Descriptor set layout: 1 combined image sampler (samplerCube)
    VkDescriptorSetLayoutBinding binding = {};
    binding.binding = 0;
    binding.descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    binding.descriptorCount = 1;
    binding.stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;

    VkDescriptorSetLayoutCreateInfo dslCI = {};
    dslCI.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
    dslCI.bindingCount = 1;
    dslCI.pBindings = &binding;

    VkDescriptorSetLayout tempCubeDSL;
    VK_CHECK(vkCreateDescriptorSetLayout(_ctx->device, &dslCI, nullptr, &tempCubeDSL));

    // Allocate descriptor set
    VkDescriptorSetAllocateInfo dsAI = {};
    dsAI.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
    dsAI.descriptorPool = tempPool;
    dsAI.descriptorSetCount = 1;
    dsAI.pSetLayouts = &tempCubeDSL;

    VkDescriptorSet envDescSet;
    VK_CHECK(vkAllocateDescriptorSets(_ctx->device, &dsAI, &envDescSet));

    VkDescriptorImageInfo envImgInfo = {};
    envImgInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;
    envImgInfo.imageView = envCubeView;
    envImgInfo.sampler = _iblSampler;

    VkWriteDescriptorSet write = {};
    write.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    write.dstSet = envDescSet;
    write.dstBinding = 0;
    write.descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
    write.descriptorCount = 1;
    write.pImageInfo = &envImgInfo;
    vkUpdateDescriptorSets(_ctx->device, 1, &write, 0, nullptr);
#ifdef JOINT_NATIVE_RECORDER
    jr::objectRecordDescriptors(_ctx->device,1,&write,0,nullptr);
#endif

    // Now generate irradiance and prefiltered maps using the env cubemap
    // First: render pass for cubemap face rendering (R16G16B16A16_SFLOAT)
    VkAttachmentDescription att = {};
    att.format = FORMAT;
    att.samples = VK_SAMPLE_COUNT_1_BIT;
    att.loadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
    att.storeOp = VK_ATTACHMENT_STORE_OP_STORE;
    att.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;
    att.finalLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;

    VkAttachmentReference ref = {};
    ref.attachment = 0;
    ref.layout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;

    VkSubpassDescription subpass = {};
    subpass.pipelineBindPoint = VK_PIPELINE_BIND_POINT_GRAPHICS;
    subpass.colorAttachmentCount = 1;
    subpass.pColorAttachments = &ref;

    VkRenderPassCreateInfo rpCI = {};
    rpCI.sType = VK_STRUCTURE_TYPE_RENDER_PASS_CREATE_INFO;
    rpCI.attachmentCount = 1;
    rpCI.pAttachments = &att;
    rpCI.subpassCount = 1;
    rpCI.pSubpasses = &subpass;

    VkRenderPass cubeRP;
    VK_CHECK(vkCreateRenderPass(_ctx->device, &rpCI, nullptr, &cubeRP));

    // Pipeline layout: desc set (samplerCube) + mat4 push constant
    VkPushConstantRange pcRange = {};
    pcRange.stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
    pcRange.offset = 0;
    pcRange.size = sizeof(float) * 16; // mat4

    VkPipelineLayoutCreateInfo plCI = {};
    plCI.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
    plCI.setLayoutCount = 1;
    plCI.pSetLayouts = &tempCubeDSL;
    plCI.pushConstantRangeCount = 1;
    plCI.pPushConstantRanges = &pcRange;

    VkPipelineLayout cubePL;
    VK_CHECK(vkCreatePipelineLayout(_ctx->device, &plCI, nullptr, &cubePL));

    // Compute face VP matrices
    float faceVPs[6][16];
    computeCubeFaceVPs(faceVPs);

    // ---- Generate irradiance map ----
    {
        const uint32_t IRR_SIZE = 32;
        _ctx->createCubemapImage(IRR_SIZE, 1, FORMAT,
                           VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT | VK_IMAGE_USAGE_SAMPLED_BIT,
                           _irradianceMap, _irradianceMemory);

        // Build irradiance convolution pipeline
        auto vertCode2 = _ctx->loadShaderFile("shaders/lighting.vert.spv");
        auto fragCode2 = _ctx->loadShaderFile("shaders/irradiance_convolve.frag.spv");
        VkShaderModule vertMod2 = _ctx->createShaderModule(vertCode2);
        VkShaderModule fragMod2 = _ctx->createShaderModule(fragCode2);

        VkPipelineShaderStageCreateInfo stages2[2] = {};
        stages2[0].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
        stages2[0].stage = VK_SHADER_STAGE_VERTEX_BIT;
        stages2[0].module = vertMod2;
        stages2[0].pName = "main";
        stages2[1].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
        stages2[1].stage = VK_SHADER_STAGE_FRAGMENT_BIT;
        stages2[1].module = fragMod2;
        stages2[1].pName = "main";

        VkPipelineVertexInputStateCreateInfo vi2 = {};
        vi2.sType = VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO;

        VkPipelineInputAssemblyStateCreateInfo ia2 = {};
        ia2.sType = VK_STRUCTURE_TYPE_PIPELINE_INPUT_ASSEMBLY_STATE_CREATE_INFO;
        ia2.topology = VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST;

        VkViewport vp2 = {};
        vp2.width = static_cast<float>(IRR_SIZE);
        vp2.height = static_cast<float>(IRR_SIZE);
        vp2.maxDepth = 1.0f;
        VkRect2D sc2 = {};
        sc2.extent = {IRR_SIZE, IRR_SIZE};

        VkPipelineViewportStateCreateInfo vpS2 = {};
        vpS2.sType = VK_STRUCTURE_TYPE_PIPELINE_VIEWPORT_STATE_CREATE_INFO;
        vpS2.viewportCount = 1;
        vpS2.pViewports = &vp2;
        vpS2.scissorCount = 1;
        vpS2.pScissors = &sc2;

        VkPipelineRasterizationStateCreateInfo rs2 = {};
        rs2.sType = VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_STATE_CREATE_INFO;
        rs2.polygonMode = VK_POLYGON_MODE_FILL;
        rs2.cullMode = VK_CULL_MODE_NONE;
        rs2.frontFace = VK_FRONT_FACE_COUNTER_CLOCKWISE;
        rs2.lineWidth = 1.0f;

        VkPipelineMultisampleStateCreateInfo ms2 = {};
        ms2.sType = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO;
        ms2.rasterizationSamples = VK_SAMPLE_COUNT_1_BIT;

        VkPipelineColorBlendAttachmentState cba2 = {};
        cba2.colorWriteMask = VK_COLOR_COMPONENT_R_BIT | VK_COLOR_COMPONENT_G_BIT |
                              VK_COLOR_COMPONENT_B_BIT | VK_COLOR_COMPONENT_A_BIT;

        VkPipelineColorBlendStateCreateInfo cb2 = {};
        cb2.sType = VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO;
        cb2.attachmentCount = 1;
        cb2.pAttachments = &cba2;

        VkPipelineDepthStencilStateCreateInfo ds2 = {};
        ds2.sType = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO;

        VkGraphicsPipelineCreateInfo pipeCI2 = {};
        pipeCI2.sType = VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_CREATE_INFO;
        pipeCI2.stageCount = 2;
        pipeCI2.pStages = stages2;
        pipeCI2.pVertexInputState = &vi2;
        pipeCI2.pInputAssemblyState = &ia2;
        pipeCI2.pViewportState = &vpS2;
        pipeCI2.pRasterizationState = &rs2;
        pipeCI2.pMultisampleState = &ms2;
        pipeCI2.pColorBlendState = &cb2;
        pipeCI2.pDepthStencilState = &ds2;
        pipeCI2.layout = cubePL;
        pipeCI2.renderPass = cubeRP;
        pipeCI2.subpass = 0;

        VkPipeline irrPipeline;
        VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pipeCI2, nullptr, &irrPipeline));
        vkDestroyShaderModule(_ctx->device, vertMod2, nullptr);
        vkDestroyShaderModule(_ctx->device, fragMod2, nullptr);

        // Render to each face
        VkCommandBuffer cmd2 = _ctx->beginSingleTimeCommands();
        VulkanContext::transitionImageLayout(cmd2, _irradianceMap,
                              VK_IMAGE_LAYOUT_UNDEFINED, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL, 6, 1);
        _ctx->endSingleTimeCommands(cmd2);

        for (uint32_t face = 0; face < 6; face++) {
            VkImageView faceView = _ctx->createCubemapFaceView(_irradianceMap, FORMAT, face, 0);

            VkFramebufferCreateInfo fbCI2 = {};
            fbCI2.sType = VK_STRUCTURE_TYPE_FRAMEBUFFER_CREATE_INFO;
            fbCI2.renderPass = cubeRP;
            fbCI2.attachmentCount = 1;
            fbCI2.pAttachments = &faceView;
            fbCI2.width = IRR_SIZE;
            fbCI2.height = IRR_SIZE;
            fbCI2.layers = 1;

            VkFramebuffer faceFB;
            VK_CHECK(vkCreateFramebuffer(_ctx->device, &fbCI2, nullptr, &faceFB));

            VkCommandBuffer cmd3 = _ctx->beginSingleTimeCommands();

            VkRenderPassBeginInfo rpBI2 = {};
            rpBI2.sType = VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO;
            rpBI2.renderPass = cubeRP;
            rpBI2.framebuffer = faceFB;
            rpBI2.renderArea.extent = {IRR_SIZE, IRR_SIZE};
            VkClearValue clear2 = {};
            rpBI2.clearValueCount = 1;
            rpBI2.pClearValues = &clear2;

            vkCmdBeginRenderPass(cmd3, &rpBI2, VK_SUBPASS_CONTENTS_INLINE);
            vkCmdBindPipeline(cmd3, VK_PIPELINE_BIND_POINT_GRAPHICS, irrPipeline);
            vkCmdBindDescriptorSets(cmd3, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                    cubePL, 0, 1, &envDescSet, 0, nullptr);
            vkCmdPushConstants(cmd3, cubePL, VK_SHADER_STAGE_FRAGMENT_BIT,
                               0, sizeof(float) * 16, faceVPs[face]);
            vkCmdDraw(cmd3, 3, 1, 0, 0);
            vkCmdEndRenderPass(cmd3);

            _ctx->endSingleTimeCommands(cmd3);

            vkDestroyFramebuffer(_ctx->device, faceFB, nullptr);
            vkDestroyImageView(_ctx->device, faceView, nullptr);
        }

        // Transition irradiance to shader read
        VkCommandBuffer cmd4 = _ctx->beginSingleTimeCommands();
        VulkanContext::transitionImageLayout(cmd4, _irradianceMap,
                              VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
                              VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL, 6, 1);
        _ctx->endSingleTimeCommands(cmd4);

        _irradianceView = _ctx->createCubemapView(_irradianceMap, FORMAT, 1);

        vkDestroyPipeline(_ctx->device, irrPipeline, nullptr);
        fprintf(stdout, "[M10] Irradiance map generated (%ux%u).\n", IRR_SIZE, IRR_SIZE);
    }

    // ---- Generate prefiltered environment map ----
    {
        const uint32_t PREF_SIZE = 256;
        const uint32_t MIP_LEVELS = 5;
        _ctx->createCubemapImage(PREF_SIZE, MIP_LEVELS, FORMAT,
                           VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT | VK_IMAGE_USAGE_SAMPLED_BIT,
                           _prefilteredMap, _prefilteredMemory);

        // Build prefilter pipeline with larger push constant (mat4 + float roughness + 3 padding)
        VkPushConstantRange pcRange2 = {};
        pcRange2.stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
        pcRange2.offset = 0;
        pcRange2.size = sizeof(float) * 20; // mat4(16) + roughness(1) + pad(3)

        VkPipelineLayoutCreateInfo plCI2 = {};
        plCI2.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
        plCI2.setLayoutCount = 1;
        plCI2.pSetLayouts = &tempCubeDSL;
        plCI2.pushConstantRangeCount = 1;
        plCI2.pPushConstantRanges = &pcRange2;

        VkPipelineLayout prefPL;
        VK_CHECK(vkCreatePipelineLayout(_ctx->device, &plCI2, nullptr, &prefPL));

        auto vertCode3 = _ctx->loadShaderFile("shaders/lighting.vert.spv");
        auto fragCode3 = _ctx->loadShaderFile("shaders/prefilter_env.frag.spv");
        VkShaderModule vertMod3 = _ctx->createShaderModule(vertCode3);
        VkShaderModule fragMod3 = _ctx->createShaderModule(fragCode3);

        // Use dynamic viewport/scissor for different mip sizes
        VkPipelineShaderStageCreateInfo stages3[2] = {};
        stages3[0].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
        stages3[0].stage = VK_SHADER_STAGE_VERTEX_BIT;
        stages3[0].module = vertMod3;
        stages3[0].pName = "main";
        stages3[1].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
        stages3[1].stage = VK_SHADER_STAGE_FRAGMENT_BIT;
        stages3[1].module = fragMod3;
        stages3[1].pName = "main";

        VkPipelineVertexInputStateCreateInfo vi3 = {};
        vi3.sType = VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO;

        VkPipelineInputAssemblyStateCreateInfo ia3 = {};
        ia3.sType = VK_STRUCTURE_TYPE_PIPELINE_INPUT_ASSEMBLY_STATE_CREATE_INFO;
        ia3.topology = VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST;

        VkPipelineViewportStateCreateInfo vpS3 = {};
        vpS3.sType = VK_STRUCTURE_TYPE_PIPELINE_VIEWPORT_STATE_CREATE_INFO;
        vpS3.viewportCount = 1;
        vpS3.scissorCount = 1;

        VkDynamicState dynStates[] = {VK_DYNAMIC_STATE_VIEWPORT, VK_DYNAMIC_STATE_SCISSOR};
        VkPipelineDynamicStateCreateInfo dynCI = {};
        dynCI.sType = VK_STRUCTURE_TYPE_PIPELINE_DYNAMIC_STATE_CREATE_INFO;
        dynCI.dynamicStateCount = 2;
        dynCI.pDynamicStates = dynStates;

        VkPipelineRasterizationStateCreateInfo rs3 = {};
        rs3.sType = VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_STATE_CREATE_INFO;
        rs3.polygonMode = VK_POLYGON_MODE_FILL;
        rs3.cullMode = VK_CULL_MODE_NONE;
        rs3.frontFace = VK_FRONT_FACE_COUNTER_CLOCKWISE;
        rs3.lineWidth = 1.0f;

        VkPipelineMultisampleStateCreateInfo ms3 = {};
        ms3.sType = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO;
        ms3.rasterizationSamples = VK_SAMPLE_COUNT_1_BIT;

        VkPipelineColorBlendAttachmentState cba3 = {};
        cba3.colorWriteMask = VK_COLOR_COMPONENT_R_BIT | VK_COLOR_COMPONENT_G_BIT |
                              VK_COLOR_COMPONENT_B_BIT | VK_COLOR_COMPONENT_A_BIT;

        VkPipelineColorBlendStateCreateInfo cb3 = {};
        cb3.sType = VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO;
        cb3.attachmentCount = 1;
        cb3.pAttachments = &cba3;

        VkPipelineDepthStencilStateCreateInfo ds3 = {};
        ds3.sType = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO;

        VkGraphicsPipelineCreateInfo pipeCI3 = {};
        pipeCI3.sType = VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_CREATE_INFO;
        pipeCI3.stageCount = 2;
        pipeCI3.pStages = stages3;
        pipeCI3.pVertexInputState = &vi3;
        pipeCI3.pInputAssemblyState = &ia3;
        pipeCI3.pViewportState = &vpS3;
        pipeCI3.pRasterizationState = &rs3;
        pipeCI3.pMultisampleState = &ms3;
        pipeCI3.pColorBlendState = &cb3;
        pipeCI3.pDepthStencilState = &ds3;
        pipeCI3.pDynamicState = &dynCI;
        pipeCI3.layout = prefPL;
        pipeCI3.renderPass = cubeRP;
        pipeCI3.subpass = 0;

        VkPipeline prefPipeline;
        VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pipeCI3, nullptr, &prefPipeline));
        vkDestroyShaderModule(_ctx->device, vertMod3, nullptr);
        vkDestroyShaderModule(_ctx->device, fragMod3, nullptr);

        // Transition entire prefiltered map to color attachment
        VkCommandBuffer cmdPre = _ctx->beginSingleTimeCommands();
        VulkanContext::transitionImageLayout(cmdPre, _prefilteredMap,
                              VK_IMAGE_LAYOUT_UNDEFINED, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL, 6, MIP_LEVELS);
        _ctx->endSingleTimeCommands(cmdPre);

        // Render each mip level
        for (uint32_t mip = 0; mip < MIP_LEVELS; mip++) {
            uint32_t mipSize = PREF_SIZE >> mip;
            float roughness = static_cast<float>(mip) / static_cast<float>(MIP_LEVELS - 1);

            for (uint32_t face = 0; face < 6; face++) {
                VkImageView faceView = _ctx->createCubemapFaceView(_prefilteredMap, FORMAT, face, mip);

                VkFramebufferCreateInfo fbCI3 = {};
                fbCI3.sType = VK_STRUCTURE_TYPE_FRAMEBUFFER_CREATE_INFO;
                fbCI3.renderPass = cubeRP;
                fbCI3.attachmentCount = 1;
                fbCI3.pAttachments = &faceView;
                fbCI3.width = mipSize;
                fbCI3.height = mipSize;
                fbCI3.layers = 1;

                VkFramebuffer faceFB;
                VK_CHECK(vkCreateFramebuffer(_ctx->device, &fbCI3, nullptr, &faceFB));

                VkCommandBuffer cmd5 = _ctx->beginSingleTimeCommands();

                VkRenderPassBeginInfo rpBI3 = {};
                rpBI3.sType = VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO;
                rpBI3.renderPass = cubeRP;
                rpBI3.framebuffer = faceFB;
                rpBI3.renderArea.extent = {mipSize, mipSize};
                VkClearValue clear3 = {};
                rpBI3.clearValueCount = 1;
                rpBI3.pClearValues = &clear3;

                vkCmdBeginRenderPass(cmd5, &rpBI3, VK_SUBPASS_CONTENTS_INLINE);

                VkViewport vp3 = {};
                vp3.width = static_cast<float>(mipSize);
                vp3.height = static_cast<float>(mipSize);
                vp3.maxDepth = 1.0f;
                vkCmdSetViewport(cmd5, 0, 1, &vp3);

                VkRect2D sc3 = {};
                sc3.extent = {mipSize, mipSize};
                vkCmdSetScissor(cmd5, 0, 1, &sc3);

                vkCmdBindPipeline(cmd5, VK_PIPELINE_BIND_POINT_GRAPHICS, prefPipeline);
                vkCmdBindDescriptorSets(cmd5, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                        prefPL, 0, 1, &envDescSet, 0, nullptr);

                // Push constant: mat4 faceVP + float roughness + 3 floats padding
                float pushData[20] = {};
                memcpy(pushData, faceVPs[face], sizeof(float) * 16);
                pushData[16] = roughness;
                vkCmdPushConstants(cmd5, prefPL, VK_SHADER_STAGE_FRAGMENT_BIT,
                                   0, sizeof(float) * 20, pushData);

                vkCmdDraw(cmd5, 3, 1, 0, 0);
                vkCmdEndRenderPass(cmd5);

                _ctx->endSingleTimeCommands(cmd5);

                vkDestroyFramebuffer(_ctx->device, faceFB, nullptr);
                vkDestroyImageView(_ctx->device, faceView, nullptr);
            }
        }

        // Transition to shader read
        VkCommandBuffer cmdPost = _ctx->beginSingleTimeCommands();
        VulkanContext::transitionImageLayout(cmdPost, _prefilteredMap,
                              VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,
                              VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL, 6, MIP_LEVELS);
        _ctx->endSingleTimeCommands(cmdPost);

        _prefilteredView = _ctx->createCubemapView(_prefilteredMap, FORMAT, MIP_LEVELS);

        vkDestroyPipeline(_ctx->device, prefPipeline, nullptr);
        vkDestroyPipelineLayout(_ctx->device, prefPL, nullptr);
        fprintf(stdout, "[M10] Prefiltered env map generated (%ux%u, %u mips).\n", PREF_SIZE, PREF_SIZE, MIP_LEVELS);
    }

    // Cleanup env cubemap (intermediate, no longer needed)
    vkDestroyImageView(_ctx->device, envCubeView, nullptr);
    vkDestroyImage(_ctx->device, envCubemap, nullptr);
    vkFreeMemory(_ctx->device, envMemory, nullptr);
    vkDestroyPipelineLayout(_ctx->device, cubePL, nullptr);
    vkDestroyDescriptorSetLayout(_ctx->device, tempCubeDSL, nullptr);
    vkDestroyDescriptorPool(_ctx->device, tempPool, nullptr);
    vkDestroyRenderPass(_ctx->device, cubeRP, nullptr);

    fprintf(stdout, "[M10] Environment cubemap generated (procedural %ux%u).\n", SIZE, SIZE);
}
