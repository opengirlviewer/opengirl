#include "water_high.h"
#include "water_high_waves.h"

#include <algorithm>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <string>

namespace {

constexpr float kSize[3] = {67.0f, 17.3f, 3.7f};                                     // a tile's edge (m)
constexpr float kBand[3][2] = {{4.0f, 24.0f}, {0.75f, 4.4f}, {0.11f, 0.9f}};         // its shortest and longest wave (m)
constexpr int   kCount[3] = {28, 40, 44};
constexpr float kSlope[3] = {0.045f, 0.085f, 0.085f}, kDrag[3] = {0.8f, 0.9f, 0.6f};
constexpr float kTurned[3] = {0.0f, 36.669f, 75.061f};                               // degrees, = ROT in water_high.glsl
constexpr float kPace = 0.55f, kHeight = 0.5f, kGust = 0.55f, kFoamShare = 1.0f, kFloorLight = 0.85f;
constexpr double kTwoPi = 6.283185307179586;
constexpr float kDay = 16384.0f;                                                      // the wave clock starts over here (s)
constexpr uint32_t kSeg = 192, kRings = 299;                                          // = SEG and the rings in water_high.vert
constexpr uint32_t kLongN = 128, kShortN = 256, kLightN = 256, kFoamN = 256, kSkyN = 256, kFaceStride = 1536;
constexpr VkFormat kHdr = VK_FORMAT_R16G16B16A16_SFLOAT;
static_assert(sizeof(SceneUBOData) <= kFaceStride, "a sky face's numbers must fit their slot");

void wait(VkCommandBuffer cmd, VkPipelineStageFlags from, VkAccessFlags wrote, VkPipelineStageFlags to, VkAccessFlags reads) {
    VkMemoryBarrier b = {};
    b.sType = VK_STRUCTURE_TYPE_MEMORY_BARRIER;
    b.srcAccessMask = wrote;
    b.dstAccessMask = reads;
    vkCmdPipelineBarrier(cmd, from, to, 0, 1, &b, 0, nullptr, 0, nullptr);
}

uint32_t mipsOf(uint32_t n) { uint32_t m = 1; while (n > 1) { n >>= 1; ++m; } return m; }

}  // namespace

bool WaterHigh::check(VkResult r, const char* what) {
    if (r == VK_SUCCESS) return true;
    fprintf(stdout, "[WATER] High is not possible on this graphics card (%s: %d), using Standard\n", what, static_cast<int>(r));
    return false;
}

// ---------------------------------------------------------------- memory

bool WaterHigh::makeImage(Img& i, VkFormat format, uint32_t w, uint32_t h, uint32_t mips, uint32_t layers, VkImageUsageFlags usage, bool cube) {
    i.w = w; i.h = h; i.mips = mips; i.layers = layers;
    VkImageCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO;
    ci.flags = cube ? VK_IMAGE_CREATE_CUBE_COMPATIBLE_BIT : 0;
    ci.imageType = VK_IMAGE_TYPE_2D;
    ci.format = format;
    ci.extent = {w, h, 1};
    ci.mipLevels = mips;
    ci.arrayLayers = layers;
    ci.samples = VK_SAMPLE_COUNT_1_BIT;
    ci.tiling = VK_IMAGE_TILING_OPTIMAL;
    ci.usage = usage | VK_IMAGE_USAGE_SAMPLED_BIT;
    if (!check(vkCreateImage(_ctx->device, &ci, nullptr, &i.image), "picture")) return false;
    VkMemoryRequirements need = {};
    vkGetImageMemoryRequirements(_ctx->device, i.image, &need);
    VkMemoryAllocateInfo ai = {};
    ai.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO;
    ai.allocationSize = need.size;
    ai.memoryTypeIndex = _ctx->findMemoryType(need.memoryTypeBits, VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT);
    if (!check(vkAllocateMemory(_ctx->device, &ai, nullptr, &i.memory), "video memory")) return false;
    if (!check(vkBindImageMemory(_ctx->device, i.image, i.memory, 0), "video memory")) return false;
    VkImageViewCreateInfo vi = {};
    vi.sType = VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO;
    vi.image = i.image;
    vi.viewType = cube ? VK_IMAGE_VIEW_TYPE_CUBE : layers > 1 ? VK_IMAGE_VIEW_TYPE_2D_ARRAY : VK_IMAGE_VIEW_TYPE_2D;
    vi.format = format;
    vi.subresourceRange = {VK_IMAGE_ASPECT_COLOR_BIT, 0, mips, 0, layers};
    if (!check(vkCreateImageView(_ctx->device, &vi, nullptr, &i.view), "view")) return false;
    if (usage & VK_IMAGE_USAGE_STORAGE_BIT) {
        vi.subresourceRange.levelCount = 1;
        if (!check(vkCreateImageView(_ctx->device, &vi, nullptr, &i.mip0), "view")) return false;
    }
    return true;
}

bool WaterHigh::makeBuffer(Buf& b, VkDeviceSize size, VkBufferUsageFlags usage) {
    return check(_ctx->tryCreateVkBuffer(size, usage | VK_BUFFER_USAGE_TRANSFER_DST_BIT, VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT, b.buffer, b.memory), "buffer");
}

void WaterHigh::drop(Img& i) {
    if (i.mip0) vkDestroyImageView(_ctx->device, i.mip0, nullptr);
    if (i.view) vkDestroyImageView(_ctx->device, i.view, nullptr);
    if (i.image) vkDestroyImage(_ctx->device, i.image, nullptr);
    if (i.memory) vkFreeMemory(_ctx->device, i.memory, nullptr);
    i = Img{};
}

void WaterHigh::drop(Buf& b) {
    if (b.buffer) vkDestroyBuffer(_ctx->device, b.buffer, nullptr);
    if (b.memory) vkFreeMemory(_ctx->device, b.memory, nullptr);
    b = Buf{};
}

// ---------------------------------------------------------------- layouts, sets

void WaterHigh::writeSet(uint32_t binding, VkDescriptorType type, const VkDescriptorImageInfo* image, const VkDescriptorBufferInfo* buffer) {
    VkWriteDescriptorSet w = {};
    w.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
    w.dstSet = _set;
    w.dstBinding = binding;
    w.descriptorCount = 1;
    w.descriptorType = type;
    w.pImageInfo = image;
    w.pBufferInfo = buffer;
    vkUpdateDescriptorSets(_ctx->device, 1, &w, 0, nullptr);
}

bool WaterHigh::makeLayouts(VkDescriptorSetLayout sceneLayout) {
    const VkShaderStageFlags all = VK_SHADER_STAGE_VERTEX_BIT | VK_SHADER_STAGE_FRAGMENT_BIT | VK_SHADER_STAGE_COMPUTE_BIT;
    std::vector<VkDescriptorSetLayoutBinding> b;
    for (uint32_t i : {7u, 35u}) b.push_back({i, VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, 1, VK_SHADER_STAGE_COMPUTE_BIT, nullptr});
    for (uint32_t i : {20u, 21u, 22u, 23u, 24u, 25u, 26u, 27u, 33u}) b.push_back({i, VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, 1, all, nullptr});
    b.push_back({28, VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER, 1, all, nullptr});
    for (uint32_t i : {29u, 30u, 31u, 32u, 34u, 36u}) b.push_back({i, VK_DESCRIPTOR_TYPE_STORAGE_IMAGE, 1, VK_SHADER_STAGE_COMPUTE_BIT, nullptr});
    VkDescriptorSetLayoutCreateInfo li = {};
    li.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
    li.bindingCount = static_cast<uint32_t>(b.size());
    li.pBindings = b.data();
    if (!check(vkCreateDescriptorSetLayout(_ctx->device, &li, nullptr, &_setLayout), "layout")) return false;
    // the sky's own shader reads its numbers at 0 and the pictures of the moon and the sun at 12
    const VkDescriptorSetLayoutBinding sb[2] = {
        {0, VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER_DYNAMIC, 1, VK_SHADER_STAGE_VERTEX_BIT | VK_SHADER_STAGE_FRAGMENT_BIT, nullptr},
        {12, VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, 2, VK_SHADER_STAGE_FRAGMENT_BIT, nullptr}};
    li.bindingCount = 2;
    li.pBindings = sb;
    if (!check(vkCreateDescriptorSetLayout(_ctx->device, &li, nullptr, &_skySetLayout), "layout")) return false;

    const VkDescriptorPoolSize sizes[] = {{VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, 2}, {VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, 9 + 2 * kEngineFramesInFlight},
        {VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER, 1}, {VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER_DYNAMIC, kEngineFramesInFlight}, {VK_DESCRIPTOR_TYPE_STORAGE_IMAGE, 6}};
    VkDescriptorPoolCreateInfo pi = {};
    pi.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
    pi.maxSets = 1 + kEngineFramesInFlight;
    pi.poolSizeCount = 5;
    pi.pPoolSizes = sizes;
    if (!check(vkCreateDescriptorPool(_ctx->device, &pi, nullptr, &_pool), "pool")) return false;
    VkDescriptorSetLayout ls[1 + kEngineFramesInFlight] = {_setLayout};
    std::fill(ls + 1, std::end(ls), _skySetLayout);
    VkDescriptorSet sets[1 + kEngineFramesInFlight] = {};
    VkDescriptorSetAllocateInfo ai = {};
    ai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
    ai.descriptorPool = _pool;
    ai.descriptorSetCount = 1 + kEngineFramesInFlight;
    ai.pSetLayouts = ls;
    if (!check(vkAllocateDescriptorSets(_ctx->device, &ai, sets), "sets")) return false;
    _set = sets[0];
    std::copy(sets + 1, std::end(sets), _skySet);

    const VkDescriptorSetLayout both[2] = {sceneLayout, _setLayout};
    const VkPushConstantRange push = {VK_SHADER_STAGE_COMPUTE_BIT, 0, 4};
    VkPipelineLayoutCreateInfo pl = {};
    pl.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
    pl.setLayoutCount = 2;
    pl.pSetLayouts = both;
    pl.pushConstantRangeCount = 1;
    pl.pPushConstantRanges = &push;
    if (!check(vkCreatePipelineLayout(_ctx->device, &pl, nullptr, &_layout), "layout")) return false;
    pl.setLayoutCount = 1;
    pl.pSetLayouts = &_skySetLayout;
    pl.pushConstantRangeCount = 0;
    if (!check(vkCreatePipelineLayout(_ctx->device, &pl, nullptr, &_skyLayout), "layout")) return false;

    VkSamplerCreateInfo si = {};
    si.sType = VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO;
    si.magFilter = si.minFilter = VK_FILTER_LINEAR;
    si.mipmapMode = VK_SAMPLER_MIPMAP_MODE_LINEAR;
    si.addressModeU = si.addressModeV = si.addressModeW = VK_SAMPLER_ADDRESS_MODE_REPEAT;
    si.anisotropyEnable = VK_TRUE;
    si.maxAnisotropy = 8.0f;
    si.maxLod = VK_LOD_CLAMP_NONE;
    if (!check(vkCreateSampler(_ctx->device, &si, nullptr, &_tiled), "sampler")) return false;
    si.addressModeU = si.addressModeV = si.addressModeW = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
    si.anisotropyEnable = VK_FALSE;
    si.maxAnisotropy = 1.0f;
    if (!check(vkCreateSampler(_ctx->device, &si, nullptr, &_smooth), "sampler")) return false;
    si.magFilter = si.minFilter = VK_FILTER_NEAREST;
    si.mipmapMode = VK_SAMPLER_MIPMAP_MODE_NEAREST;
    return check(vkCreateSampler(_ctx->device, &si, nullptr, &_exact), "sampler");
}

bool WaterHigh::makeSized(VkImageView depth, VkImageView hdr, uint32_t w, uint32_t h) {
    if (depth == VK_NULL_HANDLE || hdr == VK_NULL_HANDLE || w < 2 || h < 2) return check(VK_ERROR_INITIALIZATION_FAILED, "no depth picture");
    if (!makeImage(_copy, kHdr, w, h, std::min(6u, mipsOf(std::min(w, h))), 1, VK_IMAGE_USAGE_STORAGE_BIT | VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT, false)) return false;
    if (!makeImage(_stand, VK_FORMAT_R32_SFLOAT, w / 2, h / 2, 1, 1, VK_IMAGE_USAGE_STORAGE_BIT | VK_IMAGE_USAGE_TRANSFER_DST_BIT, false)) return false;
    const VkDescriptorImageInfo copy = {_smooth, _copy.view, VK_IMAGE_LAYOUT_GENERAL}, solid = {_exact, depth, VK_IMAGE_LAYOUT_GENERAL};
    const VkDescriptorImageInfo stand = {_exact, _stand.view, VK_IMAGE_LAYOUT_GENERAL}, out = {VK_NULL_HANDLE, _stand.mip0, VK_IMAGE_LAYOUT_GENERAL};
    writeSet(21, VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, &copy, nullptr);
    writeSet(22, VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, &solid, nullptr);
    writeSet(24, VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, &stand, nullptr);
    writeSet(32, VK_DESCRIPTOR_TYPE_STORAGE_IMAGE, &out, nullptr);
    const VkDescriptorImageInfo finished = {_exact, hdr, VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL}, copyOut = {VK_NULL_HANDLE, _copy.mip0, VK_IMAGE_LAYOUT_GENERAL};
    writeSet(33, VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, &finished, nullptr);
    writeSet(34, VK_DESCRIPTOR_TYPE_STORAGE_IMAGE, &copyOut, nullptr);
    _begun = false;   // new pictures: first use must set their layout
    return true;
}

// Only the order of the corners is stored; the vertex shader works out where each one stands.
bool WaterHigh::makeCorners() {
    std::vector<uint32_t> c;
    c.reserve((kRings - 1) * kSeg * 6);
    for (uint32_t r = 0; r + 1 < kRings; ++r)
        for (uint32_t s = 0; s < kSeg; ++s) {
            const uint32_t a = r * (kSeg + 1) + s, b = a + kSeg + 1;
            for (uint32_t v : {a, a + 1, b + 1, a, b + 1, b}) c.push_back(v);
        }
    _cornerCount = static_cast<uint32_t>(c.size());
    const VkDeviceSize bytes = c.size() * sizeof(uint32_t);
    if (!makeBuffer(_corners, bytes, VK_BUFFER_USAGE_INDEX_BUFFER_BIT)) return false;
    Buf up;
    if (!check(_ctx->tryCreateVkBuffer(bytes, VK_BUFFER_USAGE_TRANSFER_SRC_BIT, VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT, up.buffer, up.memory), "buffer")) { drop(up); return false; }
    void* at = nullptr;
    const bool ok = check(vkMapMemory(_ctx->device, up.memory, 0, bytes, 0, &at), "buffer");
    if (ok) {
        std::memcpy(at, c.data(), static_cast<size_t>(bytes));
        vkUnmapMemory(_ctx->device, up.memory);
        VkCommandBuffer cmd = _ctx->beginSingleTimeCommands();
        const VkBufferCopy whole = {0, 0, bytes};
        vkCmdCopyBuffer(cmd, up.buffer, _corners.buffer, 1, &whole);
        wait(cmd, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_ACCESS_TRANSFER_WRITE_BIT, VK_PIPELINE_STAGE_VERTEX_INPUT_BIT, VK_ACCESS_INDEX_READ_BIT);
        _ctx->endSingleTimeCommands(cmd);
    }
    drop(up);
    return ok;
}

// ---------------------------------------------------------------- pipelines

bool WaterHigh::makeCompute(const char* file, VkPipeline& out) {
    const auto code = _ctx->loadShaderFile(file);
    if (code.empty()) return check(VK_ERROR_INITIALIZATION_FAILED, file);
    VkComputePipelineCreateInfo ci = {};
    ci.sType = VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO;
    ci.stage.sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    ci.stage.stage = VK_SHADER_STAGE_COMPUTE_BIT;
    ci.stage.module = _ctx->createShaderModule(code);
    ci.stage.pName = "main";
    ci.layout = _layout;
    const VkResult r = vkCreateComputePipelines(_ctx->device, VK_NULL_HANDLE, 1, &ci, nullptr, &out);
    vkDestroyShaderModule(_ctx->device, ci.stage.module, nullptr);
    return check(r, file);
}

// One graphics pipeline without corners from memory: the sky's one big triangle, or the sea's rings.
static VkResult makePipe(VulkanContext* ctx, const char* vert, const char* frag, VkPipelineLayout layout, VkRenderPass pass,
                         bool depth, uint32_t fixedSize, VkPipeline& out, const VkSpecializationInfo* fragOptions = nullptr) {
    const auto vc = ctx->loadShaderFile(vert), fc = ctx->loadShaderFile(frag);
    if (vc.empty() || fc.empty()) return VK_ERROR_INITIALIZATION_FAILED;
    VkPipelineShaderStageCreateInfo st[2] = {};
    st[0].sType = st[1].sType = VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;
    st[0].stage = VK_SHADER_STAGE_VERTEX_BIT;
    st[1].stage = VK_SHADER_STAGE_FRAGMENT_BIT;
    st[0].module = ctx->createShaderModule(vc);
    st[1].module = ctx->createShaderModule(fc);
    st[0].pName = st[1].pName = "main";
    st[1].pSpecializationInfo = fragOptions;
    VkPipelineVertexInputStateCreateInfo vi = {};
    vi.sType = VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO;
    VkPipelineInputAssemblyStateCreateInfo ia = {};
    ia.sType = VK_STRUCTURE_TYPE_PIPELINE_INPUT_ASSEMBLY_STATE_CREATE_INFO;
    ia.topology = VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST;
    const VkViewport port = {0.0f, 0.0f, static_cast<float>(fixedSize), static_cast<float>(fixedSize), 0.0f, 1.0f};
    const VkRect2D cut = {{0, 0}, {fixedSize, fixedSize}};
    VkPipelineViewportStateCreateInfo vp = {};
    vp.sType = VK_STRUCTURE_TYPE_PIPELINE_VIEWPORT_STATE_CREATE_INFO;
    vp.viewportCount = vp.scissorCount = 1;
    vp.pViewports = fixedSize ? &port : nullptr;
    vp.pScissors = fixedSize ? &cut : nullptr;
    VkPipelineRasterizationStateCreateInfo rs = {};
    rs.sType = VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_STATE_CREATE_INFO;
    rs.polygonMode = VK_POLYGON_MODE_FILL;
    rs.cullMode = VK_CULL_MODE_NONE;
    rs.frontFace = VK_FRONT_FACE_CLOCKWISE;
    rs.lineWidth = 1.0f;
    VkPipelineMultisampleStateCreateInfo ms = {};
    ms.sType = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO;
    ms.rasterizationSamples = VK_SAMPLE_COUNT_1_BIT;
    VkPipelineDepthStencilStateCreateInfo ds = {};
    ds.sType = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO;
    ds.depthTestEnable = ds.depthWriteEnable = depth ? VK_TRUE : VK_FALSE;
    ds.depthCompareOp = VK_COMPARE_OP_GREATER;   // reversed depth, as every pass here
    VkPipelineColorBlendAttachmentState ba = {};
    ba.colorWriteMask = VK_COLOR_COMPONENT_R_BIT | VK_COLOR_COMPONENT_G_BIT | VK_COLOR_COMPONENT_B_BIT | VK_COLOR_COMPONENT_A_BIT;
    VkPipelineColorBlendStateCreateInfo cb = {};
    cb.sType = VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO;
    cb.attachmentCount = 1;
    cb.pAttachments = &ba;
    const VkDynamicState dyn[2] = {VK_DYNAMIC_STATE_VIEWPORT, VK_DYNAMIC_STATE_SCISSOR};
    VkPipelineDynamicStateCreateInfo dy = {};
    dy.sType = VK_STRUCTURE_TYPE_PIPELINE_DYNAMIC_STATE_CREATE_INFO;
    dy.dynamicStateCount = fixedSize ? 0u : 2u;
    dy.pDynamicStates = dyn;
    VkGraphicsPipelineCreateInfo gi = {};
    gi.sType = VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_CREATE_INFO;
    gi.stageCount = 2;
    gi.pStages = st;
    gi.pVertexInputState = &vi;
    gi.pInputAssemblyState = &ia;
    gi.pViewportState = &vp;
    gi.pRasterizationState = &rs;
    gi.pMultisampleState = &ms;
    gi.pDepthStencilState = &ds;
    gi.pColorBlendState = &cb;
    gi.pDynamicState = &dy;
    gi.layout = layout;
    gi.renderPass = pass;
    const VkResult r = vkCreateGraphicsPipelines(ctx->device, VK_NULL_HANDLE, 1, &gi, nullptr, &out);
    vkDestroyShaderModule(ctx->device, st[0].module, nullptr);
    vkDestroyShaderModule(ctx->device, st[1].module, nullptr);
    return r;
}

bool WaterHigh::makeDraw(VkRenderPass forwardPass) {
    return check(makePipe(_ctx, "shaders/water_high.vert.spv", "shaders/water_high.frag.spv", _layout, forwardPass, true, 0, _drawPipe), "water shader")
        && check(makePipe(_ctx, "shaders/water_high_under.vert.spv", "shaders/water_high_under.frag.spv", _layout, forwardPass, false, 0, _underPipe), "under-water shader");
}

bool WaterHigh::makeSky() {
    if (!makeImage(_sky, kHdr, kSkyN, kSkyN, mipsOf(kSkyN), 6, VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT | VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT, true)) return false;
    VkAttachmentDescription at = {};
    at.format = kHdr;
    at.samples = VK_SAMPLE_COUNT_1_BIT;
    at.loadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
    at.storeOp = VK_ATTACHMENT_STORE_OP_STORE;
    at.stencilLoadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
    at.stencilStoreOp = VK_ATTACHMENT_STORE_OP_DONT_CARE;
    at.initialLayout = at.finalLayout = VK_IMAGE_LAYOUT_GENERAL;
    const VkAttachmentReference ref = {0, VK_IMAGE_LAYOUT_GENERAL};
    VkSubpassDescription sub = {};
    sub.pipelineBindPoint = VK_PIPELINE_BIND_POINT_GRAPHICS;
    sub.colorAttachmentCount = 1;
    sub.pColorAttachments = &ref;
    VkRenderPassCreateInfo rp = {};
    rp.sType = VK_STRUCTURE_TYPE_RENDER_PASS_CREATE_INFO;
    rp.attachmentCount = 1;
    rp.pAttachments = &at;
    rp.subpassCount = 1;
    rp.pSubpasses = &sub;
    if (!check(vkCreateRenderPass(_ctx->device, &rp, nullptr, &_skyPass), "sky picture")) return false;
    for (uint32_t f = 0; f < 6; ++f) {
        VkImageViewCreateInfo vi = {};
        vi.sType = VK_STRUCTURE_TYPE_IMAGE_VIEW_CREATE_INFO;
        vi.image = _sky.image;
        vi.viewType = VK_IMAGE_VIEW_TYPE_2D;
        vi.format = kHdr;
        vi.subresourceRange = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 1, f, 1};
        if (!check(vkCreateImageView(_ctx->device, &vi, nullptr, &_faceView[f]), "sky picture")) return false;
        VkFramebufferCreateInfo fi = {};
        fi.sType = VK_STRUCTURE_TYPE_FRAMEBUFFER_CREATE_INFO;
        fi.renderPass = _skyPass;
        fi.attachmentCount = 1;
        fi.pAttachments = &_faceView[f];
        fi.width = fi.height = kSkyN;
        fi.layers = 1;
        if (!check(vkCreateFramebuffer(_ctx->device, &fi, nullptr, &_faceBuf[f]), "sky picture")) return false;
    }
    // PARCEL_CELESTIAL: a region's own sun and moon and its size of the moon count in the mirror too; without them it draws the same as the plain sky
    const VkBool32 own = VK_TRUE;
    const VkSpecializationMapEntry where = {0, 0, sizeof own};
    const VkSpecializationInfo options = {1, &where, sizeof own, &own};
    return check(makePipe(_ctx, "shaders/sky.vert.spv", "shaders/sky.frag.spv", _skyLayout, _skyPass, false, kSkyN, _skyPipe, &options), "sky picture");
}

// ---------------------------------------------------------------- start, resize, stop

bool WaterHigh::start(VulkanContext* ctx, VkDescriptorSetLayout sceneLayout, VkRenderPass forwardPass,
                      VkImageView depth, VkImageView hdr, uint32_t width, uint32_t height) {
    if (_on) return true;
    _ctx = ctx;
    // loadShaderFile ends the viewer if a file is missing, so look first
    for (const char* f : {"water_high.vert", "water_high.frag", "water_high_under.vert", "water_high_under.frag", "water_high_waves.comp", "water_high_light.comp", "water_high_foam.comp", "water_high_stand.comp", "water_high_copy.comp", "sky.vert", "sky.frag"})
        if (!std::ifstream(getExeDir() + "/shaders/" + f + ".spv", std::ios::binary)) return check(VK_ERROR_INITIALIZATION_FAILED, f);
#ifdef BG_DEV_TOOLS
    // [DEVTOOLS] OPENGIRL_WATER_HIGH_SKIP = the sum of the steps to leave out, so that a fault names its step. Dev flavor only.
    // 1 waves, 2 foam and run-up, 4 light on the floor, 8 mirror, 16 sky picture, 32 picture behind the water, 64 the water itself,
    // 128 the evening light under water (without it the sand below shines turquoise at sunset)
    const char* skip = std::getenv("OPENGIRL_WATER_HIGH_SKIP");
    _skip = skip ? static_cast<uint32_t>(std::strtoul(skip, nullptr, 10)) : 0u;
#endif
    const VkImageUsageFlags made = VK_IMAGE_USAGE_STORAGE_BIT | VK_IMAGE_USAGE_TRANSFER_DST_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT;
    const VkDeviceSize waveBytes = sizeof(float) * 4 * (4 + 2 * kWaves);
    bool ok = makeLayouts(sceneLayout)
        && makeImage(_long, kHdr, kLongN, kLongN, mipsOf(kLongN), 2, made, false)
        && makeImage(_short, kHdr, kShortN, kShortN, mipsOf(kShortN), 1, made, false)
        && makeImage(_light, kHdr, kLightN, kLightN, mipsOf(kLightN), 1, made, false)
        && makeBuffer(_rays, 4 * kLightN * kLightN * sizeof(uint32_t), VK_BUFFER_USAGE_STORAGE_BUFFER_BIT)
        && makeImage(_foam, VK_FORMAT_R8G8B8A8_UNORM, kFoamN, kFoamN, mipsOf(kFoamN), 1, made, false)
        && makeBuffer(_waves, waveBytes, VK_BUFFER_USAGE_STORAGE_BUFFER_BIT)
        && makeBuffer(_numbers, sizeof(Numbers), VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT)
        && makeBuffer(_faces, 6 * kFaceStride, VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT)
        && makeSky() && makeCorners()
        && makeCompute("shaders/water_high_waves.comp.spv", _wavesPipe)
        && makeCompute("shaders/water_high_light.comp.spv", _lightPipe)
        && makeCompute("shaders/water_high_foam.comp.spv", _foamPipe)
        && makeCompute("shaders/water_high_stand.comp.spv", _standPipe)
        && makeCompute("shaders/water_high_copy.comp.spv", _copyPipe)
        && makeDraw(forwardPass) && makeSized(depth, hdr, width, height);
    if (!ok) { stop(); return false; }

    const VkDescriptorImageInfo sky = {_smooth, _sky.view, VK_IMAGE_LAYOUT_GENERAL}, shortT = {_tiled, _short.view, VK_IMAGE_LAYOUT_GENERAL};
    const VkDescriptorImageInfo longT = {_tiled, _long.view, VK_IMAGE_LAYOUT_GENERAL}, foam = {_tiled, _foam.view, VK_IMAGE_LAYOUT_GENERAL};
    const VkDescriptorImageInfo longO = {VK_NULL_HANDLE, _long.mip0, VK_IMAGE_LAYOUT_GENERAL}, shortO = {VK_NULL_HANDLE, _short.mip0, VK_IMAGE_LAYOUT_GENERAL};
    const VkDescriptorImageInfo light = {_tiled, _light.view, VK_IMAGE_LAYOUT_GENERAL}, lightO = {VK_NULL_HANDLE, _light.mip0, VK_IMAGE_LAYOUT_GENERAL};
    const VkDescriptorImageInfo foamO = {VK_NULL_HANDLE, _foam.mip0, VK_IMAGE_LAYOUT_GENERAL};
    const VkDescriptorBufferInfo waves = {_waves.buffer, 0, VK_WHOLE_SIZE}, numbers = {_numbers.buffer, 0, sizeof(Numbers)}, rays = {_rays.buffer, 0, VK_WHOLE_SIZE};
    writeSet(7, VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, nullptr, &waves);
    writeSet(20, VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, &sky, nullptr);
    writeSet(23, VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, &shortT, nullptr);
    writeSet(25, VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, &light, nullptr);
    writeSet(26, VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, &longT, nullptr);
    writeSet(27, VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, &foam, nullptr);
    writeSet(28, VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER, nullptr, &numbers);
    writeSet(29, VK_DESCRIPTOR_TYPE_STORAGE_IMAGE, &longO, nullptr);
    writeSet(30, VK_DESCRIPTOR_TYPE_STORAGE_IMAGE, &shortO, nullptr);
    writeSet(31, VK_DESCRIPTOR_TYPE_STORAGE_IMAGE, &foamO, nullptr);
    writeSet(35, VK_DESCRIPTOR_TYPE_STORAGE_BUFFER, nullptr, &rays);
    writeSet(36, VK_DESCRIPTOR_TYPE_STORAGE_IMAGE, &lightO, nullptr);
    const VkDescriptorBufferInfo face = {_faces.buffer, 0, sizeof(SceneUBOData)};
    for (VkDescriptorSet s : _skySet) {   // the sun and the moon follow in prepare()
        VkWriteDescriptorSet w = {};
        w.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        w.dstSet = s;
        w.descriptorCount = 1;
        w.descriptorType = VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER_DYNAMIC;
        w.pBufferInfo = &face;
        vkUpdateDescriptorSets(_ctx->device, 1, &w, 0, nullptr);
    }
    std::fill(&_moonSun[0][0], &_moonSun[0][0] + 2 * kEngineFramesInFlight, VkImageView(VK_NULL_HANDLE));

    _fade = 1.0f;
    _time = -1.0f;
    _foamShare = 1.0f;
    _face = 0;
    _on = true;
    fprintf(stdout, "[WATER] High: on, %ux%u, %u corners, steps left out: %u\n", width, height, _cornerCount, _skip);
    return true;
}

bool WaterHigh::resize(VkImageView depth, VkImageView hdr, uint32_t width, uint32_t height) {
    if (!_on) return true;
    drop(_copy);
    drop(_stand);
    if (makeSized(depth, hdr, width, height)) return true;
    stop();
    return false;
}

void WaterHigh::stop() {
    if (!_ctx) return;
    const VkDevice d = _ctx->device;
    for (VkPipeline* p : {&_wavesPipe, &_lightPipe, &_foamPipe, &_standPipe, &_copyPipe, &_skyPipe, &_drawPipe, &_underPipe}) { if (*p) vkDestroyPipeline(d, *p, nullptr); *p = VK_NULL_HANDLE; }
    for (uint32_t f = 0; f < 6; ++f) {
        if (_faceBuf[f]) vkDestroyFramebuffer(d, _faceBuf[f], nullptr);
        if (_faceView[f]) vkDestroyImageView(d, _faceView[f], nullptr);
        _faceBuf[f] = VK_NULL_HANDLE;
        _faceView[f] = VK_NULL_HANDLE;
    }
    if (_skyPass) vkDestroyRenderPass(d, _skyPass, nullptr);
    _skyPass = VK_NULL_HANDLE;
    for (VkPipelineLayout* l : {&_layout, &_skyLayout}) { if (*l) vkDestroyPipelineLayout(d, *l, nullptr); *l = VK_NULL_HANDLE; }
    if (_pool) vkDestroyDescriptorPool(d, _pool, nullptr);
    _pool = VK_NULL_HANDLE;
    _set = VK_NULL_HANDLE;
    std::fill(std::begin(_skySet), std::end(_skySet), VkDescriptorSet(VK_NULL_HANDLE));
    for (VkDescriptorSetLayout* l : {&_setLayout, &_skySetLayout}) { if (*l) vkDestroyDescriptorSetLayout(d, *l, nullptr); *l = VK_NULL_HANDLE; }
    for (VkSampler* s : {&_tiled, &_smooth, &_exact}) { if (*s) vkDestroySampler(d, *s, nullptr); *s = VK_NULL_HANDLE; }
    for (Img* i : {&_long, &_short, &_light, &_foam, &_copy, &_stand, &_sky}) drop(*i);
    for (Buf* b : {&_waves, &_numbers, &_faces, &_corners, &_rays}) drop(*b);
    if (_on) fprintf(stdout, "[WATER] High: off\n");
    _on = _begun = false;
}

// ---------------------------------------------------------------- the sea on the CPU

// The creator gives two wave directions (their length = speed). Odd and even waves follow one each, scattered around it.
// Second Life moves its wave picture against them, in (east, north). Our x = south and z = west, so (d0, d1) means x = d1, z = d0:
// the waves, the foam and a region's own picture (water_own_waves.glsl) then all go one way.
void WaterHigh::turnSea(Sea& sea, const float dir[4]) {
    std::copy(dir, dir + 4, sea.dir);
    int at = 0;
    for (int c = 0; c < 3; ++c)
        for (int i = 0; i < kCount[c]; ++i, ++at) {
            const float* r = kSeaDice[at];
            const float* d = dir + (i % 2) * 2;
            const double f = static_cast<double>(i) / (kCount[c] - 1), la = std::log(kBand[c][1]), lb = std::log(kBand[c][0]);
            const double length = std::exp(la + (lb - la) * f + r[0]), speed = std::hypot(d[0], d[1]);
            const double a = std::atan2(d[0], d[1]) + r[1] + kTurned[c] * (kTwoPi / 360.0);
            double m = std::nearbyint(kSize[c] / length * std::cos(a)), n = std::nearbyint(kSize[c] / length * std::sin(a));
            if (m == 0.0 && n == 0.0) m = 1.0;                                       // whole waves only, so the tile repeats without a seam
            const double k = kTwoPi * std::hypot(m, n) / kSize[c], ripple = k / 370.0;
            sea.m[at] = static_cast<float>(m);
            sea.n[at] = static_cast<float>(n);
            sea.height[at] = static_cast<float>(kSlope[c] / (0.328 * k * std::sqrt(static_cast<double>(kCount[c]))));
            sea.pace[at] = std::sqrt(9.81 * k * (1.0 + ripple * ripple)) * kPace * std::min(speed / 1.35, 2.5);
        }
}

void WaterHigh::advance(const SceneUBOData& s) {
    const float t = s.waterParam2[2];
    float dt = _time < 0.0f ? 0.0f : t - _time;
    if (dt < -0.5f * kDay) dt += kDay;                                               // the wave clock started over
    dt = std::clamp(dt, 0.0f, 0.2f);
    const float* dir = s.waterParam3;
    if (_time < 0.0f) {
        turnSea(_sea, dir);
        for (int i = 0; i < kWaves; ++i) _sea.phase[i] = kSeaDice[i][2];
        _fade = 1.0f;
    } else if (_fade >= 1.0f && !std::equal(dir, dir + 4, _sea.dir)) {               // other directions: fade over, never bend waves that are under way
        _old = _sea;
        turnSea(_sea, dir);
        _fade = 0.0f;
    }
    // the way foam goes, and foam itself, change only while there is none
    float wind[2] = {1.0f, 0.0f};
    const float len = std::hypot(dir[0], dir[1]);
    if (len > 1e-3f) { wind[0] = dir[1] / len; wind[1] = dir[0] / len; }
    if (_time < 0.0f) std::copy(wind, wind + 2, _wind);
    const bool turned = std::abs(wind[0] - _wind[0]) + std::abs(wind[1] - _wind[1]) > 1e-3f;
    _foamShare = std::clamp(_foamShare + (turned || t > kDay - 2.0f ? -dt : dt) / 1.5f, 0.0f, 1.0f);
    if (turned && _foamShare <= 0.0f) std::copy(wind, wind + 2, _wind);
    _time = t;
    _fade = std::min(_fade + dt / 1.5f, 1.0f);

    const bool two = _fade < 1.0f;
    const float now = two ? std::sin(_fade * 1.5707963f) : 1.0f, before = two ? std::cos(_fade * 1.5707963f) : 0.0f;   // the sea stays as rough as it was
    _table.assign(16, 0.0f);
    int first = 0, at = 0;
    for (int c = 0; c < 3; ++c) {
        const int count = kCount[c] * (two ? 2 : 1);
        const float head[4] = {kSize[c], static_cast<float>(first), static_cast<float>(count), kDrag[c]};
        std::copy(head, head + 4, _table.begin() + c * 4);
        for (Sea* sea : {&_sea, &_old}) {
            if (sea == &_old && !two) break;
            for (int i = at; i < at + kCount[c]; ++i) {
                sea->phase[i] = std::fmod(sea->phase[i] - sea->pace[i] * dt, kTwoPi);
                const float row[4] = {sea->m[i], sea->n[i], sea->height[i] * (sea == &_sea ? now : before), static_cast<float>(sea->phase[i])};
                _table.insert(_table.end(), row, row + 4);
            }
        }
        first += count;
        at += kCount[c];
    }

    const float strength = std::max(std::abs(s.waterParam1[3]), 1e-3f);
    const float sx = std::min(std::abs(s.waterParam1[2]) / strength, 3.0f), sz = std::min(std::abs(s.waterParam1[1]) / strength, 3.0f);   // our x = north-south
    const float rough = std::min(1.0f, std::max(sx, sz));                              // a creator's still water: no height, no foam, nothing runs up the beach
    const Numbers n = {{1.0f / kSize[0], 1.0f / kSize[1], 1.0f / kSize[2], t}, {sx, sz, kHeight * rough, kGust},
                       {kFoamShare * _foamShare * rough, kFloorLight, 1.0f, _foamShare * rough}, {_wind[0], _wind[1], s.waterParam0[0], _skip & 128u ? 1.0f : 0.0f}, {}, {s.view[2], s.view[6], s.view[10], s.view[14]}};
    _n = n;
    std::copy(s.invViewProj, s.invViewProj + 16, _n.invVP);
    if (_skip & 2u) _n.misc[0] = _n.misc[3] = 0.0f;                                    // DEBUG
    if (_skip & 4u) _n.misc[1] = 0.0f;
    if (_skip & 8u) _n.misc[2] = 0.0f;
}

// The camera turned toward one side of the sky picture; the order and the turn of the six sides are Vulkan's.
void WaterHigh::skyFace(const SceneUBOData& scene, uint32_t face, SceneUBOData& o) const {
    static const float F[6][3] = {{1, 0, 0}, {-1, 0, 0}, {0, 1, 0}, {0, -1, 0}, {0, 0, 1}, {0, 0, -1}};
    static const float U[6][3] = {{0, 0, -1}, {0, 0, 1}, {1, 0, 0}, {1, 0, 0}, {1, 0, 0}, {-1, 0, 0}};
    static const float D[6][3] = {{0, -1, 0}, {0, -1, 0}, {0, 0, 1}, {0, 0, -1}, {0, -1, 0}, {0, -1, 0}};   // toward the bottom of the picture
    o = scene;
    const float* f = F[face]; const float* u = U[face]; const float* d = D[face]; const float* p = scene.cameraPos;
    const float n = 1.0f, r = 1000.0f, a = n / (r - n), b = n * r / (r - n);          // near, far; depth = (a*z + b) / -z, reversed
    std::memset(o.view, 0, sizeof o.view);
    std::memset(o.proj, 0, sizeof o.proj);
    std::memset(o.invViewProj, 0, sizeof o.invViewProj);
    // a side of a cube is stored mirrored: the camera is a true one and proj turns the picture over, so that sky.frag draws the sun and the moon the right way round
    for (int i = 0; i < 3; ++i) { o.view[i * 4] = -u[i]; o.view[i * 4 + 1] = -d[i]; o.view[i * 4 + 2] = -f[i]; }
    for (int row = 0; row < 3; ++row) o.view[12 + row] = -(o.view[row] * p[0] + o.view[4 + row] * p[1] + o.view[8 + row] * p[2]);
    o.view[15] = 1.0f;
    o.proj[0] = -1.0f; o.proj[5] = -1.0f; o.proj[10] = a; o.proj[14] = b; o.proj[11] = -1.0f;
    // back: x = cx, y = -cy, z = -cw, w = (cz + a*cw)/b, then turned and moved to the camera's place
    float* q = o.invViewProj;
    for (int i = 0; i < 3; ++i) {
        q[i] = u[i];
        q[4 + i] = d[i];
        q[8 + i] = p[i] / b;
        q[12 + i] = f[i] + p[i] * a / b;
    }
    q[11] = 1.0f / b;
    q[15] = a / b;
}

// ---------------------------------------------------------------- every frame

void WaterHigh::prepare(VkCommandBuffer cmd, const SceneUBOData& scene, uint32_t frame, const VkDescriptorImageInfo moonSun[2]) {
    if (!_on) return;
    const VkPipelineStageFlags shaders = VK_PIPELINE_STAGE_VERTEX_SHADER_BIT | VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT | VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT;
    const VkAccessFlags reads = VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_UNIFORM_READ_BIT;
    const bool first = !_begun;
    if (first) {
        std::vector<VkImageMemoryBarrier> ib;
        for (const Img* i : {&_long, &_short, &_light, &_foam, &_copy, &_stand, &_sky}) {
            VkImageMemoryBarrier b = {};
            b.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
            b.dstAccessMask = VK_ACCESS_MEMORY_READ_BIT | VK_ACCESS_MEMORY_WRITE_BIT;
            b.oldLayout = VK_IMAGE_LAYOUT_UNDEFINED;
            b.newLayout = VK_IMAGE_LAYOUT_GENERAL;
            b.srcQueueFamilyIndex = b.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
            b.image = i->image;
            b.subresourceRange = {VK_IMAGE_ASPECT_COLOR_BIT, 0, i->mips, 0, i->layers};
            ib.push_back(b);
        }
        vkCmdPipelineBarrier(cmd, VK_PIPELINE_STAGE_TOP_OF_PIPE_BIT, VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, 0, 0, nullptr, 0, nullptr, static_cast<uint32_t>(ib.size()), ib.data());
        if (_skip) {                                                                   // DEBUG: what a left-out step would have drawn stays empty
            const VkClearColorValue none = {};
            for (const Img* i : {&_long, &_short, &_light, &_foam, &_copy, &_stand, &_sky}) {
                const VkImageSubresourceRange all = {VK_IMAGE_ASPECT_COLOR_BIT, 0, i->mips, 0, i->layers};
                vkCmdClearColorImage(cmd, i->image, VK_IMAGE_LAYOUT_GENERAL, &none, 1, &all);
            }
            wait(cmd, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_ACCESS_TRANSFER_WRITE_BIT, VK_PIPELINE_STAGE_ALL_COMMANDS_BIT, VK_ACCESS_MEMORY_READ_BIT | VK_ACCESS_MEMORY_WRITE_BIT);
        }
        _begun = true;
    }

    if (moonSun[0].imageView != _moonSun[frame][0] || moonSun[1].imageView != _moonSun[frame][1]) {   // this frame's last use of the set is over
        VkWriteDescriptorSet w = {};
        w.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        w.dstSet = _skySet[frame];
        w.dstBinding = 12;
        w.descriptorCount = 2;
        w.descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        w.pImageInfo = moonSun;
        vkUpdateDescriptorSets(_ctx->device, 1, &w, 0, nullptr);
        for (int i = 0; i < 2; ++i) _moonSun[frame][i] = moonSun[i].imageView;
    }

    // this frame's numbers
    advance(scene);
    const uint32_t face0 = first ? 0u : _face, faces = _skip & 16u ? 0u : first ? 6u : 1u;   // the sky picture: one of its six sides a frame
    _face = (_face + 1) % 6;
    wait(cmd, shaders, reads | VK_ACCESS_SHADER_WRITE_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_ACCESS_TRANSFER_WRITE_BIT);
    const bool sun = scene.skyParam0[1] > 0.0f && !(_skip & 4u);                       // only the sun draws light on the floor
    if (sun) vkCmdFillBuffer(cmd, _rays.buffer, 0, VK_WHOLE_SIZE, 0u);
    vkCmdUpdateBuffer(cmd, _numbers.buffer, 0, sizeof(Numbers), &_n);
    vkCmdUpdateBuffer(cmd, _waves.buffer, 0, _table.size() * sizeof(float), _table.data());
    for (uint32_t f = face0; f < face0 + faces; ++f) {
        SceneUBOData side;
        skyFace(scene, f, side);
        vkCmdUpdateBuffer(cmd, _faces.buffer, f * kFaceStride, sizeof side, &side);
    }
    // the depth pyramid (compute) and everything above -> the shaders below
    wait(cmd, VK_PIPELINE_STAGE_TRANSFER_BIT | VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT, VK_ACCESS_TRANSFER_WRITE_BIT | VK_ACCESS_SHADER_WRITE_BIT,
         shaders | VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT, reads | VK_ACCESS_SHADER_WRITE_BIT | VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT);

    // waves, half-size depth, the picture behind the water, and once the foam
    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, _layout, 1, 1, &_set, 0, nullptr);
    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, _wavesPipe);
    for (int32_t c = 0; c < 3 && !(_skip & 1u); ++c) {
        const uint32_t n = (c < 2 ? kLongN : kShortN) / 8;
        vkCmdPushConstants(cmd, _layout, VK_SHADER_STAGE_COMPUTE_BIT, 0, 4, &c);
        vkCmdDispatch(cmd, n, n, 1);
    }
    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, _standPipe);
    if (!(_skip & 8u)) vkCmdDispatch(cmd, (_stand.w + 7) / 8, (_stand.h + 7) / 8, 1);
    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, _copyPipe);
    if (!(_skip & 32u)) vkCmdDispatch(cmd, (_copy.w + 7) / 8, (_copy.h + 7) / 8, 1);
    if (first && !(_skip & 2u)) {
        vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, _foamPipe);
        vkCmdDispatch(cmd, kFoamN / 8, kFoamN / 8, 1);
    }
    for (uint32_t f = face0; f < face0 + faces; ++f) {
        VkRenderPassBeginInfo rb = {};
        rb.sType = VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO;
        rb.renderPass = _skyPass;
        rb.framebuffer = _faceBuf[f];
        rb.renderArea.extent = {kSkyN, kSkyN};
        vkCmdBeginRenderPass(cmd, &rb, VK_SUBPASS_CONTENTS_INLINE);
        const uint32_t slot = f * kFaceStride;
        vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _skyPipe);
        vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _skyLayout, 0, 1, &_skySet[frame], 1, &slot);
        vkCmdDraw(cmd, 3, 1, 0, 0);
        vkCmdEndRenderPass(cmd);
    }
    const VkPipelineStageFlags wrote = VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT | VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT | VK_PIPELINE_STAGE_TRANSFER_BIT;
    const VkAccessFlags writes = VK_ACCESS_SHADER_WRITE_BIT | VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT | VK_ACCESS_TRANSFER_WRITE_BIT;
    wait(cmd, wrote, writes, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_ACCESS_TRANSFER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT);

    // smaller copies of all of them, level by level
    struct Down { const Img* i; uint32_t layer, layers; };
    const auto shrink = [cmd](const std::vector<Down>& down) {
        for (uint32_t m = 1; m < 9; ++m) {
            for (const Down& d : down) {
                if (m >= d.i->mips || d.layers == 0) continue;
                const auto side = [m](uint32_t n, uint32_t up) { return static_cast<int32_t>(std::max(n >> (m - up), 1u)); };
                VkImageBlit b = {};
                b.srcSubresource = {VK_IMAGE_ASPECT_COLOR_BIT, m - 1, d.layer, d.layers};
                b.dstSubresource = {VK_IMAGE_ASPECT_COLOR_BIT, m, d.layer, d.layers};
                b.srcOffsets[1] = {side(d.i->w, 1), side(d.i->h, 1), 1};
                b.dstOffsets[1] = {side(d.i->w, 0), side(d.i->h, 0), 1};
                vkCmdBlitImage(cmd, d.i->image, VK_IMAGE_LAYOUT_GENERAL, d.i->image, VK_IMAGE_LAYOUT_GENERAL, 1, &b, VK_FILTER_LINEAR);
            }
            wait(cmd, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_ACCESS_TRANSFER_WRITE_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_ACCESS_TRANSFER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT);
        }
    };
    std::vector<Down> down = {{&_long, 0, 2}, {&_short, 0, 1}, {&_copy, 0, 1}, {&_sky, face0, faces}};
    if (first) down.push_back({&_foam, 0, 1});
    shrink(down);

    // sunlight on the sea floor: its rays go through the finished waves, so it comes last
    if (sun) {
        const VkPipelineStageFlags compute = VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT;
        wait(cmd, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_ACCESS_TRANSFER_WRITE_BIT, compute, VK_ACCESS_SHADER_READ_BIT | VK_ACCESS_SHADER_WRITE_BIT);
        vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_COMPUTE, _lightPipe);
        for (int32_t part = 0; part < 2; ++part) {                                     // 0 = add the rays up, 1 = make the picture
            if (part == 1) wait(cmd, compute, VK_ACCESS_SHADER_WRITE_BIT, compute, VK_ACCESS_SHADER_READ_BIT);
            vkCmdPushConstants(cmd, _layout, VK_SHADER_STAGE_COMPUTE_BIT, 0, 4, &part);
            vkCmdDispatch(cmd, kLightN / 8, kLightN / 8, 1);
        }
        wait(cmd, compute, VK_ACCESS_SHADER_WRITE_BIT, VK_PIPELINE_STAGE_TRANSFER_BIT, VK_ACCESS_TRANSFER_READ_BIT | VK_ACCESS_TRANSFER_WRITE_BIT);
        shrink({{&_light, 0, 1}});
    }
    wait(cmd, wrote, writes, VK_PIPELINE_STAGE_VERTEX_SHADER_BIT | VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT, reads);
}

void WaterHigh::draw(VkCommandBuffer cmd, VkDescriptorSet scene) {
    if (!_on || (_skip & 64u)) return;
    const VkDescriptorSet sets[2] = {scene, _set};
    vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _layout, 0, 2, sets, 0, nullptr);
    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _underPipe);               // first everything seen through water (nothing while the eye is above it), then the surface over it
    vkCmdDraw(cmd, 3, 1, 0, 0);
    vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _drawPipe);
    vkCmdBindIndexBuffer(cmd, _corners.buffer, 0, VK_INDEX_TYPE_UINT32);
    vkCmdDrawIndexed(cmd, _cornerCount, 1, 0, 0, 0);
}
