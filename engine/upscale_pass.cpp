#include "upscale_pass.h"

#include <cassert>
#include <cstdio>

void UpscalePass::init(VulkanContext* ctx, VkExtent2D renderExtent,
                       VkExtent2D presentExtent, VkFormat colorFormat) {
    _ctx = ctx;
    _colorFormat = colorFormat;

    VkFormatProperties properties = {};
    vkGetPhysicalDeviceFormatProperties(_ctx->physicalDevice, colorFormat, &properties);
    const VkFormatFeatureFlags required =
        VK_FORMAT_FEATURE_BLIT_SRC_BIT |
        VK_FORMAT_FEATURE_BLIT_DST_BIT |
        VK_FORMAT_FEATURE_SAMPLED_IMAGE_FILTER_LINEAR_BIT;
    _filter = (properties.optimalTilingFeatures & required) == required
        ? VK_FILTER_LINEAR
        : VK_FILTER_NEAREST;

    recreateOnResize(renderExtent, presentExtent);
}

void UpscalePass::cleanup() {
    _ctx = nullptr;
    _renderExtent = {0, 0};
    _presentExtent = {0, 0};
    _colorFormat = VK_FORMAT_UNDEFINED;
}

void UpscalePass::recreateOnResize(VkExtent2D renderExtent,
                                   VkExtent2D presentExtent) {
    _renderExtent = renderExtent;
    _presentExtent = presentExtent;
    fprintf(stdout,
            "UpscalePass: render=%ux%u present=%ux%u filter=%s "
            "motionVectors=absent jitter=absent\n",
            renderExtent.width, renderExtent.height,
            presentExtent.width, presentExtent.height, filterName());
}

void UpscalePass::recordBeforePresent(VkCommandBuffer cmd,
                                      const UpscaleFrameData& frame) {
    assert(_ctx != nullptr);
    assert(frame.inputImage != VK_NULL_HANDLE);
    assert(frame.outputImage != VK_NULL_HANDLE);
    assert(frame.inputImage != frame.outputImage);
    assert(frame.renderExtent.width > 0 && frame.renderExtent.height > 0);
    assert(frame.presentExtent.width > 0 && frame.presentExtent.height > 0);
    assert(!frame.motionVectorsAvailable);
    assert(!frame.jitterAvailable);

    VkImageMemoryBarrier barriers[2] = {};

    barriers[0].sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
    barriers[0].srcAccessMask = VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
    barriers[0].dstAccessMask = VK_ACCESS_TRANSFER_READ_BIT;
    barriers[0].oldLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
    barriers[0].newLayout = VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
    barriers[0].srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    barriers[0].dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    barriers[0].image = frame.inputImage;
    barriers[0].subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
    barriers[0].subresourceRange.baseMipLevel = 0;
    barriers[0].subresourceRange.levelCount = 1;
    barriers[0].subresourceRange.baseArrayLayer = 0;
    barriers[0].subresourceRange.layerCount = 1;

    barriers[1].sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
    barriers[1].srcAccessMask = 0;
    barriers[1].dstAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
    barriers[1].oldLayout = VK_IMAGE_LAYOUT_UNDEFINED;
    barriers[1].newLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
    barriers[1].srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    barriers[1].dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    barriers[1].image = frame.outputImage;
    barriers[1].subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
    barriers[1].subresourceRange.baseMipLevel = 0;
    barriers[1].subresourceRange.levelCount = 1;
    barriers[1].subresourceRange.baseArrayLayer = 0;
    barriers[1].subresourceRange.layerCount = 1;

    vkCmdPipelineBarrier(cmd,
                         VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT,
                         VK_PIPELINE_STAGE_TRANSFER_BIT,
                         0, 0, nullptr, 0, nullptr, 2, barriers);

    VkImageBlit blit = {};
    blit.srcSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
    blit.srcSubresource.mipLevel = 0;
    blit.srcSubresource.baseArrayLayer = 0;
    blit.srcSubresource.layerCount = 1;
    blit.srcOffsets[1] = {
        static_cast<int32_t>(frame.renderExtent.width),
        static_cast<int32_t>(frame.renderExtent.height), 1};
    blit.dstSubresource.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
    blit.dstSubresource.mipLevel = 0;
    blit.dstSubresource.baseArrayLayer = 0;
    blit.dstSubresource.layerCount = 1;
    blit.dstOffsets[1] = {
        static_cast<int32_t>(frame.presentExtent.width),
        static_cast<int32_t>(frame.presentExtent.height), 1};

    vkCmdBlitImage(cmd,
                   frame.inputImage, VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,
                   frame.outputImage, VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,
                   1, &blit, _filter);

    VkImageMemoryBarrier readyForUi = {};
    readyForUi.sType = VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
    readyForUi.srcAccessMask = VK_ACCESS_TRANSFER_WRITE_BIT;
    readyForUi.dstAccessMask = VK_ACCESS_COLOR_ATTACHMENT_READ_BIT |
                               VK_ACCESS_COLOR_ATTACHMENT_WRITE_BIT;
    readyForUi.oldLayout = VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
    readyForUi.newLayout = VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL;
    readyForUi.srcQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    readyForUi.dstQueueFamilyIndex = VK_QUEUE_FAMILY_IGNORED;
    readyForUi.image = frame.outputImage;
    readyForUi.subresourceRange.aspectMask = VK_IMAGE_ASPECT_COLOR_BIT;
    readyForUi.subresourceRange.baseMipLevel = 0;
    readyForUi.subresourceRange.levelCount = 1;
    readyForUi.subresourceRange.baseArrayLayer = 0;
    readyForUi.subresourceRange.layerCount = 1;

    vkCmdPipelineBarrier(cmd,
                         VK_PIPELINE_STAGE_TRANSFER_BIT,
                         VK_PIPELINE_STAGE_COLOR_ATTACHMENT_OUTPUT_BIT,
                         0, 0, nullptr, 0, nullptr, 1, &readyForUi);
}
