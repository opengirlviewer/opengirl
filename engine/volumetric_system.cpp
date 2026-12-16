#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "volumetric_system.h"
#include "post_processing.h"   // PostProcessing::hdrCaptureEnabled: the DEV capture gate

#include <algorithm>
#include <chrono>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <vector>

// ======================================================================
// VolumetricSystem — volumetric light beams V1 ("unshadowed V1")
// [VOLUMETRIC V1 2026-10-03, lane L]. See volumetric_system.h for the pass shape
// and shaders/volumetric.frag for what is (and is not yet) modelled.
// ======================================================================

namespace {

// ---------------------------------------------------------------------------
// BASE: ONE global conversion constant from SL EEP haze units to a scattering
// coefficient in 1/m, the same for every region and every sky. (Re-derive or
// re-measure; do not re-tune off this comment.)
//
// The march's scattering coefficient is
//     sigma [1/m] = BASE * hazeDensity * densityMultiplier     (scene UBO skyParam4.w,
//                                                              skyParam7.w)
// so the sky's own fog sets the beams (owner, 2026-10-03: "if people have no fog, no
// cones; lots of fog, lots of cone"). Nothing is tuned per region: BASE converts units.
//
// DISCLOSURE: the value is the owner's pick at TestVenue (r2, 2026-10-03): D150, i.e.
// OPENGIRL_VOLUMETRIC_DENSITY=150. TestVenue's parcel EEP sky (read from the capture's EEP
// payload) has haze_density 4.0 and density_multiplier 0.0003, so there
//     sigma = 150 * 4.0 * 0.0003 = 0.18 /m   (below the 0.25 /m clamp).
// That one pick fixes the conversion for every sky. At the EEP defaults (0.7 x 0.00018)
// it gives 0.019 /m. In-scatter ~ sigma * exp(-sigma t) peaks at sigma = 1/t, so 0.18 /m
// favours beams ~5.6 m from the eye. V1/r2 adds the in-scatter only and never
// attenuates the scene behind the beam.
// (r1 used 300, derived from a "~1-2 % of a lit floor" estimate at the EEP defaults.)
constexpr float    kVolumetricDensityBase  = 150.0f;

// ---------------------------------------------------------------------------
// SAFETY CLAMP on the FINAL sigma (after BASE * hazeDensity * densityMultiplier, and
// after any DEV override of BASE): 0.25 /m. TestVenue's sky gives 0.18 /m, below it. What it
// stops is a caller that never set the sky: SkyParams' C++ default densityMultiplier is
// 1.0, which would give 150 * 0.7 * 1.0 = 105 /m and fog the whole frame.
constexpr float    kVolumetricMaxDensity   = 0.25f;

// [r2] per-light segment stepping: n = clamp(ceil(segment / 0.5 m), 8, MAXS) samples over
// each beam light's radius-sphere segment of the ray (the 0.5 m spacing and the minimum 8
// live in volumetric.frag). MAXS default 32; OPENGIRL_VOLUMETRIC_STEPS is its DEV override.
constexpr uint32_t kVolumetricMaxSamplesPerLight = 32;
constexpr uint32_t kVolumetricStepsMax     = 128;     // DEV override clamp
// [r2] no 64 m ray cap: the march ends at the opaque surface; the sky (and anything
// farther) ends at this far bound. The scene UBO carries only the projection matrix, no
// far-plane value, so this is a constant. It also bounds the upsample's bilateral key
// (march length in the RGBA16F alpha): 4096 is exact in half float, far below 65504.
constexpr float    kVolumetricFarM         = 4096.0f;
// [r2] BEAM-LIGHT CAP: at most this many projectors per frame (selectBeams), bounding the
// worst case now that the ray cap is gone. DEV override OPENGIRL_VOLUMETRIC_MAX_LIGHTS,
// 1..64 (the push constants carry 64 8-bit light indices).
constexpr uint32_t kVolumetricMaxBeamLights = 16;
constexpr uint32_t kVolumetricBeamSlots     = 64;
constexpr float    kVolumetricPhaseG       = 0.3f;    // Henyey-Greenstein: mild forward scatter
constexpr float    kVolumetricBilateralEps = 0.02f;   // upsample: 2 % relative length tolerance
constexpr VkFormat kVolumetricFormat       = VK_FORMAT_R16G16B16A16_SFLOAT;
constexpr VkFormat kHdrFormat              = VK_FORMAT_R16G16B16A16_SFLOAT;  // PostProcessing's HDR target

struct MarchPushConstants {
    float    densityBase;
    uint32_t maxSamples;    // per-light sample cap (MAXS)
    float    farM;          // kVolumetricFarM
    float    phaseG;
    float    maxDensity;    // kVolumetricMaxDensity: clamp on the final sigma
    uint32_t jitterFrame;   // NEGCTL only; 0 = the V1 Bayer pattern, unshifted
    uint32_t beamCount;     // beam lights selected this frame
    uint32_t pad0;
    uint32_t beamIdx[kVolumetricBeamSlots / 4];   // light-SSBO indices, 8 bits each, 4 per uint
};
static_assert(sizeof(MarchPushConstants) == 96 && sizeof(MarchPushConstants) <= 128,
              "must match VolumetricPC in volumetric.frag (and fit the 128-byte push-constant minimum)");

struct UpsamplePushConstants {
    float farM;
    float bilateralEps;
    float pad0;
    float pad1;
};
static_assert(sizeof(UpsamplePushConstants) == 16,
              "must match VolumetricUpsamplePC in volumetric_upsample.frag");

void setFullViewport(VkCommandBuffer cmd, uint32_t width, uint32_t height) {
    VkViewport viewport = {};
    viewport.width = static_cast<float>(width);
    viewport.height = static_cast<float>(height);
    viewport.maxDepth = 1.0f;
    vkCmdSetViewport(cmd, 0, 1, &viewport);

    VkRect2D scissor = {};
    scissor.extent = {width, height};
    vkCmdSetScissor(cmd, 0, 1, &scissor);
}

}  // namespace

// ======================================================================
// Configuration (environment, read once)
// ======================================================================

const VolumetricConfig& VolumetricSystem::config() {
    static const VolumetricConfig s_cfg = [] {
        VolumetricConfig c;
        // Ships default-ON (CLAUDE.md hard rule). Opt-OUT only: OPENGIRL_VOLUMETRIC=0,
        // the same exact-"0" test as OPENGIRL_FXAA. Any other value (or unset) = ON.
        const char* e = og_getenv("OPENGIRL_VOLUMETRIC");
        c.enabled = !(e && e[0] == '0' && e[1] == '\0');

        // DEV-only overrides (no user UI). A malformed value keeps the default.
        c.densityBase = kVolumetricDensityBase;
        if (const char* d = og_getenv("OPENGIRL_VOLUMETRIC_DENSITY")) {
            char* end = nullptr;
            const float v = std::strtof(d, &end);
            if (end != d && std::isfinite(v) && v >= 0.0f) c.densityBase = v;
        }
        c.steps = kVolumetricMaxSamplesPerLight;   /* [r2] per-light sample cap MAXS */
        if (const char* s = og_getenv("OPENGIRL_VOLUMETRIC_STEPS")) {
            char* end = nullptr;
            const long v = std::strtol(s, &end, 10);
            if (end != s && v >= 1) {
                c.steps = static_cast<uint32_t>(std::min<long>(v, static_cast<long>(kVolumetricStepsMax)));
            }
        }
        c.maxBeamLights = kVolumetricMaxBeamLights;   /* [r2] beam-light cap N */
        if (const char* m = og_getenv("OPENGIRL_VOLUMETRIC_MAX_LIGHTS")) {
            char* end = nullptr;
            const long v = std::strtol(m, &end, 10);
            if (end != m && v >= 1) {
                c.maxBeamLights = static_cast<uint32_t>(std::min<long>(v, static_cast<long>(kVolumetricBeamSlots)));
            }
        }

        // Gate NEGCTL, default OFF: exactly "1" arms it.
        const char* n = og_getenv("OPENGIRL_VOLUMETRIC_NEGCTL_TEMPORAL");
        c.negctlTemporal = n && n[0] == '1' && n[1] == '\0';

        if (c.enabled) {
            std::fprintf(stdout, "[VOLUMETRIC] ON (opt-out OPENGIRL_VOLUMETRIC=0) density=%g steps=%u "
                                 "maxBeamLights=%u farM=%g\n",
                         static_cast<double>(c.densityBase), c.steps, c.maxBeamLights,
                         static_cast<double>(kVolumetricFarM));
        } else {
            std::fprintf(stdout, "[VOLUMETRIC] OFF (OPENGIRL_VOLUMETRIC=0)\n");
        }
        if (c.negctlTemporal) {
            std::fprintf(stdout, "[VOLUMETRIC] NEGCTL temporal jitter ARMED (OPENGIRL_VOLUMETRIC_NEGCTL_TEMPORAL=1): "
                                 "Bayer start offset changes every frame, a frame-stability gate MUST fail%s\n",
                         c.enabled ? "" : " (inert: volumetric OFF)");
        }
        std::fflush(stdout);
        return c;
    }();
    return s_cfg;
}

// ======================================================================
// Lifetime
// ======================================================================

void VolumetricSystem::init(VulkanContext* ctx, VkDescriptorSetLayout sceneSetLayout,
                            uint32_t fullWidth, uint32_t fullHeight,
                            VkImageView hdrView, VkImageView depthView) {
    _ctx = ctx;
    _sceneSetLayout = sceneSetLayout;
    initSampler();
    initRenderPasses();
    initDescriptors();
    initPipelines();
    initResources(fullWidth, fullHeight, hdrView);
    writeDescriptors(depthView);
    _ready = true;
}

void VolumetricSystem::cleanup() {
    if (!_ctx) return;
    VkDevice device = _ctx->device;

    cleanupResources();

    if (_marchPipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(device, _marchPipeline, nullptr);
    if (_upsamplePipeline != VK_NULL_HANDLE)
        vkDestroyPipeline(device, _upsamplePipeline, nullptr);
    if (_marchLayout != VK_NULL_HANDLE)
        vkDestroyPipelineLayout(device, _marchLayout, nullptr);
    if (_upsampleLayout != VK_NULL_HANDLE)
        vkDestroyPipelineLayout(device, _upsampleLayout, nullptr);

    // Destroying the pool frees its two sets.
    if (_descriptorPool != VK_NULL_HANDLE)
        vkDestroyDescriptorPool(device, _descriptorPool, nullptr);
    if (_marchSetLayout != VK_NULL_HANDLE)
        vkDestroyDescriptorSetLayout(device, _marchSetLayout, nullptr);
    if (_upsampleSetLayout != VK_NULL_HANDLE)
        vkDestroyDescriptorSetLayout(device, _upsampleSetLayout, nullptr);

    if (_marchRenderPass != VK_NULL_HANDLE)
        vkDestroyRenderPass(device, _marchRenderPass, nullptr);
    if (_blendRenderPass != VK_NULL_HANDLE)
        vkDestroyRenderPass(device, _blendRenderPass, nullptr);

    if (_sampler != VK_NULL_HANDLE)
        vkDestroySampler(device, _sampler, nullptr);

    _marchPipeline = _upsamplePipeline = VK_NULL_HANDLE;
    _marchLayout = _upsampleLayout = VK_NULL_HANDLE;
    _descriptorPool = VK_NULL_HANDLE;
    _marchSet = _upsampleSet = VK_NULL_HANDLE;
    _marchSetLayout = _upsampleSetLayout = VK_NULL_HANDLE;
    _marchRenderPass = _blendRenderPass = VK_NULL_HANDLE;
    _sampler = VK_NULL_HANDLE;
    _sceneSetLayout = VK_NULL_HANDLE;
    _ready = false;
    _beamCount = 0;
    _beamCandidates = 0;
    _ctx = nullptr;
}

void VolumetricSystem::recreateOnResize(uint32_t fullWidth, uint32_t fullHeight,
                                        VkImageView hdrView, VkImageView depthView) {
    if (!_ctx) return;
    // PIN_ENGINE: both callers have waited for device idle, so the lifetime-allocated
    // descriptor sets are rewritten in place (no per-resize allocation).
    cleanupResources();
    initResources(fullWidth, fullHeight, hdrView);
    writeDescriptors(depthView);
}

// ======================================================================
// Resources
// ======================================================================

void VolumetricSystem::initSampler() {
    VkSamplerCreateInfo si = {};
    si.sType = VK_STRUCTURE_TYPE_SAMPLER_CREATE_INFO;
    si.magFilter = VK_FILTER_NEAREST;
    si.minFilter = VK_FILTER_NEAREST;
    si.mipmapMode = VK_SAMPLER_MIPMAP_MODE_NEAREST;
    si.addressModeU = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
    si.addressModeV = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
    si.addressModeW = VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;
    si.maxLod = 0.0f;
    VK_CHECK(vkCreateSampler(_ctx->device, &si, nullptr, &_sampler));
}

void VolumetricSystem::initResources(uint32_t fullWidth, uint32_t fullHeight, VkImageView hdrView) {
    _fullWidth  = std::max(fullWidth, 1u);
    _fullHeight = std::max(fullHeight, 1u);
    // Half-res texel j marches full-res pixel 2j, so ceil(w/2) texels cover every pixel.
    _halfWidth  = std::max((_fullWidth + 1) / 2, 1u);
    _halfHeight = std::max((_fullHeight + 1) / 2, 1u);

    // DEV capture, the HDR target's exact mechanism: TRANSFER_SRC only when OPENGIRL_HDR_CAPTURE=1
    // (read once), so captureGBuffer can copy the image out. Without it the image is created
    // exactly as before.
    _captureable = PostProcessing::hdrCaptureEnabled();
    _volWritten.store(false, std::memory_order_release);
    _ctx->createImage(_halfWidth, _halfHeight,
                      kVolumetricFormat, VK_IMAGE_TILING_OPTIMAL,
                      VK_IMAGE_USAGE_COLOR_ATTACHMENT_BIT | VK_IMAGE_USAGE_SAMPLED_BIT
                          | (_captureable ? VK_IMAGE_USAGE_TRANSFER_SRC_BIT : 0u),
                      VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT,
                      _volImage, _volMemory);
    _volView = _ctx->createImageView(_volImage, kVolumetricFormat, VK_IMAGE_ASPECT_COLOR_BIT);

    {
        VkImageView attachments[] = {_volView};
        VkFramebufferCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_FRAMEBUFFER_CREATE_INFO;
        ci.renderPass = _marchRenderPass;
        ci.attachmentCount = 1;
        ci.pAttachments = attachments;
        ci.width = _halfWidth;
        ci.height = _halfHeight;
        ci.layers = 1;
        VK_CHECK(vkCreateFramebuffer(_ctx->device, &ci, nullptr, &_marchFramebuffer));
    }
    {
        VkImageView attachments[] = {hdrView};
        VkFramebufferCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_FRAMEBUFFER_CREATE_INFO;
        ci.renderPass = _blendRenderPass;
        ci.attachmentCount = 1;
        ci.pAttachments = attachments;
        ci.width = _fullWidth;
        ci.height = _fullHeight;
        ci.layers = 1;
        VK_CHECK(vkCreateFramebuffer(_ctx->device, &ci, nullptr, &_blendFramebuffer));
    }
}

void VolumetricSystem::cleanupResources() {
    if (!_ctx) return;
    VkDevice device = _ctx->device;
    _volWritten.store(false, std::memory_order_release);   /* DEV capture: no image to read */

    if (_marchFramebuffer != VK_NULL_HANDLE) {
        vkDestroyFramebuffer(device, _marchFramebuffer, nullptr);
        _marchFramebuffer = VK_NULL_HANDLE;
    }
    if (_blendFramebuffer != VK_NULL_HANDLE) {
        vkDestroyFramebuffer(device, _blendFramebuffer, nullptr);
        _blendFramebuffer = VK_NULL_HANDLE;
    }
    if (_volView != VK_NULL_HANDLE) {
        vkDestroyImageView(device, _volView, nullptr);
        _volView = VK_NULL_HANDLE;
    }
    if (_volImage != VK_NULL_HANDLE) {
        vkDestroyImage(device, _volImage, nullptr);
        _volImage = VK_NULL_HANDLE;
    }
    if (_volMemory != VK_NULL_HANDLE) {
        vkFreeMemory(device, _volMemory, nullptr);
        _volMemory = VK_NULL_HANDLE;
    }
}

// ======================================================================
// Render passes
// ======================================================================

void VolumetricSystem::initRenderPasses() {
    // March: one RGBA16F colour attachment, CLEAR -> SHADER_READ_ONLY for the upsample.
    {
        VkAttachmentDescription att = {};
        att.format = kVolumetricFormat;
        att.samples = VK_SAMPLE_COUNT_1_BIT;
        att.loadOp = VK_ATTACHMENT_LOAD_OP_CLEAR;
        att.storeOp = VK_ATTACHMENT_STORE_OP_STORE;
        att.stencilLoadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
        att.stencilStoreOp = VK_ATTACHMENT_STORE_OP_DONT_CARE;
        att.initialLayout = VK_IMAGE_LAYOUT_UNDEFINED;
        att.finalLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;

        VkAttachmentReference colorRef = {0, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL};

        VkSubpassDescription subpass = {};
        subpass.pipelineBindPoint = VK_PIPELINE_BIND_POINT_GRAPHICS;
        subpass.colorAttachmentCount = 1;
        subpass.pColorAttachments = &colorRef;

        VkSubpassDependency deps[2] = {};
        // WAR: the previous frame's upsample sampled this image.
        deps[0].srcSubpass = VK_SUBPASS_EXTERNAL;
        deps[0].dstSubpass = 0;
        deps[0].srcStageMask = VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT;
        deps[0].dstStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
        deps[0].srcAccessMask = VK_ACCESS_SHADER_READ_BIT;
        deps[0].dstAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
        // RAW: the upsample samples neighbouring texels, so a full-image (not
        // BY_REGION) dependency, as SSAO's.
        deps[1].srcSubpass = 0;
        deps[1].dstSubpass = VK_SUBPASS_EXTERNAL;
        deps[1].srcStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
        deps[1].dstStageMask = VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT;
        deps[1].srcAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
        deps[1].dstAccessMask = VK_ACCESS_SHADER_READ_BIT;

        VkRenderPassCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_RENDER_PASS_CREATE_INFO;
        ci.attachmentCount = 1;
        ci.pAttachments = &att;
        ci.subpassCount = 1;
        ci.pSubpasses = &subpass;
        ci.dependencyCount = 2;
        ci.pDependencies = deps;
        VK_CHECK(vkCreateRenderPass(_ctx->device, &ci, nullptr, &_marchRenderPass));
    }

    // Blend: the HDR target, LOAD/STORE, COLOR_ATTACHMENT_OPTIMAL in and out (the
    // graph pass declares that layout; forward then LOADs it as before).
    {
        VkAttachmentDescription att = {};
        att.format = kHdrFormat;
        att.samples = VK_SAMPLE_COUNT_1_BIT;
        att.loadOp = VK_ATTACHMENT_LOAD_OP_LOAD;
        att.storeOp = VK_ATTACHMENT_STORE_OP_STORE;
        att.stencilLoadOp = VK_ATTACHMENT_LOAD_OP_DONT_CARE;
        att.stencilStoreOp = VK_ATTACHMENT_STORE_OP_DONT_CARE;
        att.initialLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
        att.finalLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;

        VkAttachmentReference colorRef = {0, VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL};

        VkSubpassDescription subpass = {};
        subpass.pipelineBindPoint = VK_PIPELINE_BIND_POINT_GRAPHICS;
        subpass.colorAttachmentCount = 1;
        subpass.pColorAttachments = &colorRef;

        VkSubpassDependency deps[2] = {};
        // The lighting pass's colour writes before our blend reads/writes them.
        deps[0].srcSubpass = VK_SUBPASS_EXTERNAL;
        deps[0].dstSubpass = 0;
        deps[0].srcStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
        deps[0].dstStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
        deps[0].srcAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
        deps[0].dstAccessMask = VK_ACCESS_COLOR_ATTACHMENT_READ_BIT | VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
        // Our writes before the forward pass (attachment) and later samplers.
        deps[1].srcSubpass = 0;
        deps[1].dstSubpass = VK_SUBPASS_EXTERNAL;
        deps[1].srcStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT;
        deps[1].dstStageMask = VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT | VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT;
        deps[1].srcAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
        deps[1].dstAccessMask = VK_ACCESS_COLOR_ATTACHMENT_READ_BIT | VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT
                              | VK_ACCESS_SHADER_READ_BIT;

        VkRenderPassCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_RENDER_PASS_CREATE_INFO;
        ci.attachmentCount = 1;
        ci.pAttachments = &att;
        ci.subpassCount = 1;
        ci.pSubpasses = &subpass;
        ci.dependencyCount = 2;
        ci.pDependencies = deps;
        VK_CHECK(vkCreateRenderPass(_ctx->device, &ci, nullptr, &_blendRenderPass));
    }
}

// ======================================================================
// Descriptors
// ======================================================================

void VolumetricSystem::initDescriptors() {
    // March set 1: binding 0 = full-res depth.
    {
        VkDescriptorSetLayoutBinding b = {};
        b.binding = 0;
        b.descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        b.descriptorCount = 1;
        b.stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;

        VkDescriptorSetLayoutCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
        ci.bindingCount = 1;
        ci.pBindings = &b;
        VK_CHECK(vkCreateDescriptorSetLayout(_ctx->device, &ci, nullptr, &_marchSetLayout));
    }
    // Upsample set 1: binding 0 = half-res in-scatter, binding 1 = full-res depth.
    {
        VkDescriptorSetLayoutBinding b[2] = {};
        for (uint32_t i = 0; i < 2; ++i) {
            b[i].binding = i;
            b[i].descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
            b[i].descriptorCount = 1;
            b[i].stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
        }

        VkDescriptorSetLayoutCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO;
        ci.bindingCount = 2;
        ci.pBindings = b;
        VK_CHECK(vkCreateDescriptorSetLayout(_ctx->device, &ci, nullptr, &_upsampleSetLayout));
    }

    // One set of each for the lifetime. Their views change only on resize, when the
    // device is idle, so no per-frame-slot copies are needed.
    {
        VkDescriptorPoolSize poolSize = {VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER, 3};
        VkDescriptorPoolCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO;
        ci.maxSets = 2;
        ci.poolSizeCount = 1;
        ci.pPoolSizes = &poolSize;
        VK_CHECK(vkCreateDescriptorPool(_ctx->device, &ci, nullptr, &_descriptorPool));
    }
    {
        VkDescriptorSetLayout layouts[2] = {_marchSetLayout, _upsampleSetLayout};
        VkDescriptorSet sets[2] = {};
        VkDescriptorSetAllocateInfo ai = {};
        ai.sType = VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO;
        ai.descriptorPool = _descriptorPool;
        ai.descriptorSetCount = 2;
        ai.pSetLayouts = layouts;
        VK_CHECK(vkAllocateDescriptorSets(_ctx->device, &ai, sets));
        _marchSet = sets[0];
        _upsampleSet = sets[1];
    }
}

void VolumetricSystem::writeDescriptors(VkImageView depthView) {
    VkDescriptorImageInfo depthInfo = {};
    depthInfo.sampler = _sampler;
    depthInfo.imageView = depthView;
    depthInfo.imageLayout = VK_IMAGE_LAYOUT_DEPTH_STENCIL_READ_ONLY_OPTIMAL;

    VkDescriptorImageInfo volInfo = {};
    volInfo.sampler = _sampler;
    volInfo.imageView = _volView;
    volInfo.imageLayout = VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;

    VkWriteDescriptorSet writes[3] = {};
    for (auto& w : writes) {
        w.sType = VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;
        w.descriptorType = VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
        w.descriptorCount = 1;
    }
    writes[0].dstSet = _marchSet;
    writes[0].dstBinding = 0;
    writes[0].pImageInfo = &depthInfo;
    writes[1].dstSet = _upsampleSet;
    writes[1].dstBinding = 0;
    writes[1].pImageInfo = &volInfo;
    writes[2].dstSet = _upsampleSet;
    writes[2].dstBinding = 1;
    writes[2].pImageInfo = &depthInfo;
    vkUpdateDescriptorSets(_ctx->device, 3, writes, 0, nullptr);
}

// ======================================================================
// Pipelines
// ======================================================================

void VolumetricSystem::initPipelines() {
    // Both layouts: set 0 = the engine scene set (UBO b0, light SSBO b5), set 1 = ours.
    {
        VkPushConstantRange range = {};
        range.stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
        range.offset = 0;
        range.size = sizeof(MarchPushConstants);

        VkDescriptorSetLayout layouts[2] = {_sceneSetLayout, _marchSetLayout};
        VkPipelineLayoutCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
        ci.setLayoutCount = 2;
        ci.pSetLayouts = layouts;
        ci.pushConstantRangeCount = 1;
        ci.pPushConstantRanges = &range;
        VK_CHECK(vkCreatePipelineLayout(_ctx->device, &ci, nullptr, &_marchLayout));
    }
    {
        VkPushConstantRange range = {};
        range.stageFlags = VK_SHADER_STAGE_FRAGMENT_BIT;
        range.offset = 0;
        range.size = sizeof(UpsamplePushConstants);

        VkDescriptorSetLayout layouts[2] = {_sceneSetLayout, _upsampleSetLayout};
        VkPipelineLayoutCreateInfo ci = {};
        ci.sType = VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO;
        ci.setLayoutCount = 2;
        ci.pSetLayouts = layouts;
        ci.pushConstantRangeCount = 1;
        ci.pPushConstantRanges = &range;
        VK_CHECK(vkCreatePipelineLayout(_ctx->device, &ci, nullptr, &_upsampleLayout));
    }

    _marchPipeline = createFullscreenPipeline("shaders/volumetric.frag.spv",
                                              _marchLayout, _marchRenderPass, false);
    _upsamplePipeline = createFullscreenPipeline("shaders/volumetric_upsample.frag.spv",
                                                 _upsampleLayout, _blendRenderPass, true);
}

VkPipeline VolumetricSystem::createFullscreenPipeline(const char* fragSpv, VkPipelineLayout layout,
                                                      VkRenderPass renderPass, bool additive) {
    auto vertCode = _ctx->loadShaderFile("shaders/lighting.vert.spv");  // shared fullscreen triangle
    auto fragCode = _ctx->loadShaderFile(fragSpv);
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

    VkPipelineVertexInputStateCreateInfo vertInput = {};
    vertInput.sType = VK_STRUCTURE_TYPE_PIPELINE_VERTEX_INPUT_STATE_CREATE_INFO;

    VkPipelineInputAssemblyStateCreateInfo ia = {};
    ia.sType = VK_STRUCTURE_TYPE_PIPELINE_INPUT_ASSEMBLY_STATE_CREATE_INFO;
    ia.topology = VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST;

    VkPipelineViewportStateCreateInfo vp = {};
    vp.sType = VK_STRUCTURE_TYPE_PIPELINE_VIEWPORT_STATE_CREATE_INFO;
    vp.viewportCount = 1;
    vp.scissorCount = 1;

    VkPipelineRasterizationStateCreateInfo rast = {};
    rast.sType = VK_STRUCTURE_TYPE_PIPELINE_RASTERIZATION_STATE_CREATE_INFO;
    rast.polygonMode = VK_POLYGON_MODE_FILL;
    rast.lineWidth = 1.0f;
    rast.cullMode = VK_CULL_MODE_NONE;
    rast.frontFace = VK_FRONT_FACE_CLOCKWISE;

    VkPipelineMultisampleStateCreateInfo ms = {};
    ms.sType = VK_STRUCTURE_TYPE_PIPELINE_MULTISAMPLE_STATE_CREATE_INFO;
    ms.rasterizationSamples = VK_SAMPLE_COUNT_1_BIT;

    VkPipelineDepthStencilStateCreateInfo ds = {};
    ds.sType = VK_STRUCTURE_TYPE_PIPELINE_DEPTH_STENCIL_STATE_CREATE_INFO;
    ds.depthTestEnable = VK_FALSE;
    ds.depthWriteEnable = VK_FALSE;

    VkPipelineColorBlendAttachmentState blendAtt = {};
    if (additive) {
        // HDR += in-scatter. RGB only: the HDR alpha is not ours to change.
        blendAtt.blendEnable = VK_TRUE;
        blendAtt.srcColorBlendFactor = VK_BLEND_FACTOR_ONE;
        blendAtt.dstColorBlendFactor = VK_BLEND_FACTOR_ONE;
        blendAtt.colorBlendOp = VK_BLEND_OP_ADD;
        blendAtt.srcAlphaBlendFactor = VK_BLEND_FACTOR_ZERO;
        blendAtt.dstAlphaBlendFactor = VK_BLEND_FACTOR_ONE;
        blendAtt.alphaBlendOp = VK_BLEND_OP_ADD;
        blendAtt.colorWriteMask = VK_COLOR_COMPONENT_R_BIT | VK_COLOR_COMPONENT_G_BIT
                                | VK_COLOR_COMPONENT_B_BIT;
    } else {
        blendAtt.blendEnable = VK_FALSE;
        blendAtt.colorWriteMask = VK_COLOR_COMPONENT_R_BIT | VK_COLOR_COMPONENT_G_BIT
                                | VK_COLOR_COMPONENT_B_BIT | VK_COLOR_COMPONENT_A_BIT;
    }

    VkPipelineColorBlendStateCreateInfo blend = {};
    blend.sType = VK_STRUCTURE_TYPE_PIPELINE_COLOR_BLEND_STATE_CREATE_INFO;
    blend.attachmentCount = 1;
    blend.pAttachments = &blendAtt;

    VkDynamicState dynStates[] = {VK_DYNAMIC_STATE_VIEWPORT, VK_DYNAMIC_STATE_SCISSOR};
    VkPipelineDynamicStateCreateInfo dyn = {};
    dyn.sType = VK_STRUCTURE_TYPE_PIPELINE_DYNAMIC_STATE_CREATE_INFO;
    dyn.dynamicStateCount = 2;
    dyn.pDynamicStates = dynStates;

    VkGraphicsPipelineCreateInfo pci = {};
    pci.sType = VK_STRUCTURE_TYPE_GRAPHICS_PIPELINE_CREATE_INFO;
    pci.stageCount = 2;
    pci.pStages = stages;
    pci.pVertexInputState = &vertInput;
    pci.pInputAssemblyState = &ia;
    pci.pViewportState = &vp;
    pci.pRasterizationState = &rast;
    pci.pMultisampleState = &ms;
    pci.pDepthStencilState = &ds;
    pci.pColorBlendState = &blend;
    pci.pDynamicState = &dyn;
    pci.layout = layout;
    pci.renderPass = renderPass;
    pci.subpass = 0;

    VkPipeline pipeline = VK_NULL_HANDLE;
    VK_CHECK(vkCreateGraphicsPipelines(_ctx->device, VK_NULL_HANDLE, 1, &pci, nullptr, &pipeline));

    vkDestroyShaderModule(_ctx->device, vertMod, nullptr);
    vkDestroyShaderModule(_ctx->device, fragMod, nullptr);
    return pipeline;
}

// ======================================================================
// Recording
// ======================================================================

// ======================================================================
// [r2] Beam-light cap
// ======================================================================
//
// PIN_ENGINE: POD in (the packed light array, view-projection, camera position), POD out
// (_beamIdx/_beamCount, read by record() on the same engine frame path). No Haskell, no
// lock, no Vulkan call.
void VolumetricSystem::selectBeams(const LightBufferData& lights, const float viewProj[16],
                                   const float camPos[3]) {
    _beamCount = 0;
    _beamCandidates = 0;
    if (!_ready || !viewProj || !camPos) return;
    const VolumetricConfig& cfg = config();

    // The four side planes (left, right, bottom, top) of the column-major view-projection,
    // normalised so the sphere test is in metres. Near/far are not used: the far plane may
    // be infinite under reversed-Z, and the four side planes already bound the region in
    // front of the camera. A degenerate plane rejects nothing.
    float planes[4][4];
    for (int k = 0; k < 4; ++k) {
        const int r = k >> 1;                         /* row 0 = x, row 1 = y */
        const float sgn = (k & 1) ? -1.0f : 1.0f;     /* row3 + row, row3 - row */
        float p[4];
        for (int c = 0; c < 4; ++c) p[c] = viewProj[c * 4 + 3] + sgn * viewProj[c * 4 + r];
        const float len = std::sqrt(p[0] * p[0] + p[1] * p[1] + p[2] * p[2]);
        for (int c = 0; c < 4; ++c) planes[k][c] = len > 1e-20f ? p[c] / len : 0.0f;
    }

    struct Cand { float key; float intensity; uint32_t idx; };
    thread_local std::vector<Cand> cands;
    cands.clear();
    const uint32_t n = std::min<uint32_t>(lights.lightCount, 256u);   /* 8-bit indices */
    for (uint32_t i = 0; i < n; ++i) {
        const GPULightData& L = lights.lights[i];
        if (L.positionAndType[3] < 0.5f) continue;    /* directional */
        if (!(L.params[3] > 0.0f)) continue;          /* not a projector (the engine's marker) */
        const float ax = L.spot[0], ay = L.spot[1], az = L.spot[2];
        if (L.spot[3] <= -1.5f || ax * ax + ay * ay + az * az < 1e-12f) continue;
        const float radius = L.params[0];
        const float cx = L.positionAndType[0], cy = L.positionAndType[1], cz = L.positionAndType[2];
        if (!(radius > 0.0f) || !std::isfinite(radius)
            || !std::isfinite(cx) || !std::isfinite(cy) || !std::isfinite(cz)) continue;
        bool inView = true;
        for (int k = 0; k < 4 && inView; ++k)
            inView = planes[k][0] * cx + planes[k][1] * cy + planes[k][2] * cz + planes[k][3] >= -radius;
        if (!inView) continue;
        const float dx = cx - camPos[0], dy = cy - camPos[1], dz = cz - camPos[2];
        cands.push_back({std::sqrt(dx * dx + dy * dy + dz * dz) - radius, L.colorAndIntensity[3], i});
    }
    _beamCandidates = (uint32_t)cands.size();
    /* Nearest first (distance to camera minus radius: negative = the camera is inside the
     * sphere), brighter first on a tie, then the SSBO index, so the order is total. */
    std::sort(cands.begin(), cands.end(), [](const Cand& a, const Cand& b) {
        if (a.key != b.key) return a.key < b.key;
        if (a.intensity != b.intensity) return a.intensity > b.intensity;
        return a.idx < b.idx;
    });
    const uint32_t cap = std::min<uint32_t>(cfg.maxBeamLights, kVolumetricBeamSlots);
    _beamCount = std::min<uint32_t>((uint32_t)cands.size(), cap);
    for (uint32_t j = 0; j < _beamCount; ++j) _beamIdx[j] = (uint8_t)cands[j].idx;

    /* Throttled witness, ~every 5 s: selected / cap, and how many qualified. */
    const int64_t nowNs = std::chrono::duration_cast<std::chrono::nanoseconds>(
        std::chrono::steady_clock::now().time_since_epoch()).count();
    if (nowNs >= _beamLogNextNs) {
        _beamLogNextNs = nowNs + 5000000000ll;
        std::fprintf(stdout, "[VOLUMETRIC] beams=%u/%u candidates=%u\n", _beamCount, cap, _beamCandidates);
        std::fflush(stdout);
    }
}

void VolumetricSystem::record(VkCommandBuffer cmd, VkDescriptorSet sceneDescSet) {
    if (!_ready) return;
    const VolumetricConfig& cfg = config();

    // 1) Half-res march into the RGBA16F target.
    {
        VkClearValue clear = {};   // zero in-scatter, zero length
        VkRenderPassBeginInfo rp = {};
        rp.sType = VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO;
        rp.renderPass = _marchRenderPass;
        rp.framebuffer = _marchFramebuffer;
        rp.renderArea.extent = {_halfWidth, _halfHeight};
        rp.clearValueCount = 1;
        rp.pClearValues = &clear;
        vkCmdBeginRenderPass(cmd, &rp, VK_SUBPASS_CONTENTS_INLINE);

        // NEGCTL: 16 distinct offsets of the 4x4 pattern, one per frame. OFF stays 0.
        // (Advanced on every recorded frame, beams or not, as before.)
        const uint32_t jitterFrame = cfg.negctlTemporal ? (_negctlFrame++ & 15u) : 0u;
        // [r2] No beam light in view: the render pass still clears the target (zero
        // in-scatter, so a DEV capture reads zeros, never a stale frame); no draw.
        if (_beamCount > 0) {
            vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _marchPipeline);
            setFullViewport(cmd, _halfWidth, _halfHeight);
            const VkDescriptorSet sets[2] = {sceneDescSet, _marchSet};
            vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                    _marchLayout, 0, 2, sets, 0, nullptr);

            MarchPushConstants pc = {};
            pc.densityBase = cfg.densityBase;
            pc.maxSamples = cfg.steps;
            pc.farM = kVolumetricFarM;
            pc.phaseG = kVolumetricPhaseG;
            pc.maxDensity = kVolumetricMaxDensity;
            pc.jitterFrame = jitterFrame;
            pc.beamCount = _beamCount;
            for (uint32_t j = 0; j < _beamCount; ++j)
                pc.beamIdx[j >> 2] |= (uint32_t)_beamIdx[j] << ((j & 3u) * 8u);
            vkCmdPushConstants(cmd, _marchLayout, VK_SHADER_STAGE_FRAGMENT_BIT,
                               0, sizeof(pc), &pc);

            vkCmdDraw(cmd, 3, 1, 0, 0);
        }
        vkCmdEndRenderPass(cmd);
        // DEV capture bookkeeping only (one flag, and only when the capture env is set): the
        // current image now holds a march result in its resting SHADER_READ_ONLY layout.
        if (_captureable) _volWritten.store(true, std::memory_order_release);
    }

    // [r2] Nothing to add when no beam light is in view: adding zero in-scatter would leave
    // the HDR target unchanged, so the full-res pass is skipped.
    if (_beamCount == 0) return;

    // 2) Depth-aware 2x upsample, ADDITIVE into the HDR target.
    {
        VkRenderPassBeginInfo rp = {};
        rp.sType = VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO;
        rp.renderPass = _blendRenderPass;
        rp.framebuffer = _blendFramebuffer;
        rp.renderArea.extent = {_fullWidth, _fullHeight};
        rp.clearValueCount = 0;
        rp.pClearValues = nullptr;
        vkCmdBeginRenderPass(cmd, &rp, VK_SUBPASS_CONTENTS_INLINE);

        vkCmdBindPipeline(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS, _upsamplePipeline);
        setFullViewport(cmd, _fullWidth, _fullHeight);
        const VkDescriptorSet sets[2] = {sceneDescSet, _upsampleSet};
        vkCmdBindDescriptorSets(cmd, VK_PIPELINE_BIND_POINT_GRAPHICS,
                                _upsampleLayout, 0, 2, sets, 0, nullptr);

        UpsamplePushConstants pc = {};
        pc.farM = kVolumetricFarM;
        pc.bilateralEps = kVolumetricBilateralEps;
        vkCmdPushConstants(cmd, _upsampleLayout, VK_SHADER_STAGE_FRAGMENT_BIT,
                           0, sizeof(pc), &pc);

        vkCmdDraw(cmd, 3, 1, 0, 0);
        vkCmdEndRenderPass(cmd);
    }
}
