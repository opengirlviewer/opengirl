// bc7_encoder.h — GPU BC7 (mode 6) encoder: an RGBA8 storage buffer -> BC7 block
// storage buffer compute pass. One dispatch grid per image (one invocation per
// 4x4 block). Mirrors the HiZSystem compute-pipeline pattern; uses the GPUCulling
// defensive shader-load (disables itself if the .spv is absent so a missing shader
// degrades to the RGBA fallback instead of aborting).
//
// Runtime BC7 *decode* is fixed-function GPU silicon; only this *encode* is ours.
// The encoder is color-space agnostic: it copies the raw sRGB-encoded bytes into
// BC7 blocks, so a BC7_SRGB_BLOCK destination image reproduces the prior
// R8G8B8A8_SRGB hardware sRGB->linear decode exactly.
#pragma once
#include <vulkan/vulkan.h>
#include <cstdint>

class VulkanContext;

// One MIP LEVEL of one image to encode within a batch (M1b-2: mip chain). Each
// mip is encoded directly from the texture's full-res mip-0 RGBA in the source
// (staging) buffer — the shader box-downsamples a footprint=2^level region per
// output texel. One BC7EncodeItem == one (texture, mipLevel) pair.
struct BC7EncodeItem {
    uint32_t srcOffsetTexels;   // texture's MIP-0 start in src buffer (texels == uints)
    uint32_t dstOffsetBlocks;   // this mip's block start in dst buffer (16-byte blocks)
    uint32_t mip0Width;         // full-res width  (source addressing)
    uint32_t mip0Height;        // full-res height (source addressing)
    uint32_t mipWidth;          // this mip's width  (output texels)
    uint32_t mipHeight;         // this mip's height (output texels)
    uint32_t linearData = 0;  // 0=color sRGB mip filtering, 1=numeric average
    uint32_t footprint;         // 2^mipLevel: src texels averaged per output texel, each dim
};

class BC7Encoder {
public:
    // Build the compute pipeline + descriptor sets. Returns true if ready.
    // Returns false (and leaves ready()==false) if the shader .spv is missing.
    // framesInFlight = number of per-frame descriptor sets to preallocate (one
    // encode batch per frame may be in flight at once).
    bool init(VulkanContext* ctx, uint32_t framesInFlight);
    void cleanup();
    bool ready() const { return _pipeline != VK_NULL_HANDLE; }

    // Record a batch of encode dispatches into `cmd`. Points the frame's descriptor
    // set at (srcBuffer, dstBuffer), binds the pipeline + set, and dispatches one
    // ((blocksX+7)/8 x (blocksY+7)/8) grid per item using push constants.
    //
    // The CALLER owns ALL barriers:
    //   * before: srcBuffer must be COMPUTE_SHADER-readable (e.g. HOST_WRITE/
    //     TRANSFER_WRITE -> SHADER_READ) and dstBuffer COMPUTE_SHADER-writable.
    //   * after:  the caller must barrier dstBuffer SHADER_WRITE -> TRANSFER_READ
    //     before vkCmdCopyBufferToImage'ing the blocks into the BC7 image.
    //
    // srcBuffer is treated as a tightly-packed uint[] (one RGBA8 texel per uint,
    // little-endian R|G<<8|B<<16|A<<24); dstBuffer as a uvec4[] (one 128-bit BC7
    // block per element). Both are bound whole; per-image placement is via the
    // item offsets.
    void recordEncodeBatch(VkCommandBuffer cmd, uint32_t frameIndex,
                           VkBuffer srcBuffer, VkBuffer dstBuffer,
                           const BC7EncodeItem* items, uint32_t count);

    uint32_t framesInFlight() const { return _framesInFlight; }

private:
    void createPipeline();
    void createDescriptors();

    VulkanContext*        _ctx            = nullptr;
    VkPipeline            _pipeline       = VK_NULL_HANDLE;
    VkPipelineLayout      _pipelineLayout = VK_NULL_HANDLE;
    VkDescriptorSetLayout _descSetLayout  = VK_NULL_HANDLE;
    VkDescriptorPool      _descPool       = VK_NULL_HANDLE;
    VkDescriptorSet*      _descSets       = nullptr;   // _framesInFlight sets
    uint32_t              _framesInFlight = 0;
};
