// Diagnostic replay: every packed buffer retains original fp32 xyz at upload.
// All other vertex attributes and skinning math are the actual production ABI.
void VulkanEngine::runSkinPos16PixelProbe(uint32_t imageIndex) {
    const uint64_t frame=_frameCount.load(std::memory_order_relaxed);
    if(!_resources.skinPosition16.probeDue(frame))return;
    _resources.skinPosition16.probed(frame);
    VK_CHECK(vkWaitForFences(_ctx.device,1,&_inFlightFences[_currentFrame],VK_TRUE,UINT64_MAX));
    // Sample only views containing >=100k pixels of packed rigged geometry.
    // This is determined before comparing images, from the real G-buffer IDs.
    const auto idExtent=_swapchain.renderExtent();const size_t idBytes=size_t(idExtent.width)*idExtent.height*4;
    VkBuffer idBuffer{};VkDeviceMemory idMemory{};void* idMap=nullptr;
    _ctx.createVkBuffer(idBytes,VK_BUFFER_USAGE_TRANSFER_DST_BIT,VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT|VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,idBuffer,idMemory);
    VK_CHECK(vkMapMemory(_ctx.device,idMemory,0,idBytes,0,&idMap));
    const auto releaseIds=[&](){vkUnmapMemory(_ctx.device,idMemory);vkDestroyBuffer(_ctx.device,idBuffer,nullptr);vkFreeMemory(_ctx.device,idMemory,nullptr);};
    const auto readIds=[&](){auto c=_ctx.beginSingleTimeCommands();VkImageMemoryBarrier b{VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER};
        b.image=_deferred.gbufMeshHashImagePrev();b.oldLayout=VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;b.newLayout=VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
        b.srcQueueFamilyIndex=b.dstQueueFamilyIndex=VK_QUEUE_FAMILY_IGNORED;b.subresourceRange={VK_IMAGE_ASPECT_COLOR_BIT,0,1,0,1};b.srcAccessMask=VK_ACCESS_SHADER_READ_BIT|VK_ACCESS_TRANSFER_WRITE_BIT;b.dstAccessMask=VK_ACCESS_TRANSFER_READ_BIT;
        vkCmdPipelineBarrier(c,VK_PIPELINE_STAGE_ALL_COMMANDS_BIT,VK_PIPELINE_STAGE_TRANSFER_BIT,0,0,nullptr,0,nullptr,1,&b);
        VkBufferImageCopy cp{};cp.imageSubresource={VK_IMAGE_ASPECT_COLOR_BIT,0,0,1};cp.imageExtent={idExtent.width,idExtent.height,1};vkCmdCopyImageToBuffer(c,b.image,VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,idBuffer,1,&cp);
        b.oldLayout=VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;b.newLayout=VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL;b.srcAccessMask=VK_ACCESS_TRANSFER_READ_BIT;b.dstAccessMask=VK_ACCESS_SHADER_READ_BIT;
        vkCmdPipelineBarrier(c,VK_PIPELINE_STAGE_TRANSFER_BIT,VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT,0,0,nullptr,0,nullptr,1,&b);
        VkMemoryBarrier host{VK_STRUCTURE_TYPE_MEMORY_BARRIER};host.srcAccessMask=VK_ACCESS_TRANSFER_WRITE_BIT;host.dstAccessMask=VK_ACCESS_HOST_READ_BIT;
        vkCmdPipelineBarrier(c,VK_PIPELINE_STAGE_TRANSFER_BIT,VK_PIPELINE_STAGE_HOST_BIT,0,1,&host,0,nullptr,0,nullptr);_ctx.endSingleTimeCommands(c);
        std::vector<uint32_t> ids(idBytes/4);std::memcpy(ids.data(),idMap,idBytes);return ids;};
    std::unordered_set<uint32_t> packedIds;const auto* hashes=static_cast<const uint32_t*>(_resources.uuidHashSSBOMapped());
    for(const auto& b:_skinnedOpaqueBatches){auto* v=_resources.getBuffer(b.vertexBuffer);if(v&&v->position16.reference[3]&&hashes[b.firstInstance])packedIds.insert(hashes[b.firstInstance]);}
    const auto census=readIds();uint64_t visible=0;for(uint32_t h:census)visible+=packedIds.count(h)!=0;
    std::printf("[POS16-VISIBILITY] f=%llu packedPixels=%llu minimum=100000 decision=%s\n",(unsigned long long)frame,(unsigned long long)visible,visible>=100000?"sample":"skip");
    if(visible<100000){releaseIds();return;}
    ++_resources.skinPosition16.pixelSamples;_resources.skinPosition16.lastPixelSample=frame;
    std::map<BufferHandle,uint32_t> meshes;
    const auto add=[&](BufferHandle h){auto* b=_resources.getBuffer(h);if(b&&b->position16.reference[3])meshes.emplace(h,b->size/80);};
    for(const auto& b:_skinnedOpaqueBatches)add(b.vertexBuffer);
    for(const auto& b:_skinnedTransparentBatches)add(b.vertexBuffer);
    for(const auto& b:_skinnedShadowBatches)add(b.vertexBuffer);
    uint64_t vertices=0;for(const auto& [h,n]:meshes)vertices+=n;
    std::printf("[POS16-COVERAGE] f=%llu packedMeshes=%zu packedVertices=%llu coverage=ALL_PACKED shadowDirty=%d\n",(unsigned long long)frame,meshes.size(),(unsigned long long)vertices,_shadowDirty);
    const auto barrierAll=[&](VkCommandBuffer c,VkAccessFlags src,VkAccessFlags dst){VkMemoryBarrier b{VK_STRUCTURE_TYPE_MEMORY_BARRIER};b.srcAccessMask=src;b.dstAccessMask=dst;
        vkCmdPipelineBarrier(c,VK_PIPELINE_STAGE_ALL_COMMANDS_BIT,VK_PIPELINE_STAGE_ALL_COMMANDS_BIT,0,1,&b,0,nullptr,0,nullptr);};
    const auto mode=[&](float value){_resources.skinPosition16.oracleMode(_currentFrame,_transformCount,value);
        auto c=_ctx.beginSingleTimeCommands();_resources.skinPosition16.record(c,_currentFrame,_transformCount);_ctx.endSingleTimeCommands(c);};
    const auto ext=_swapchain.presentExtent();const size_t pixelBytes=size_t(ext.width)*ext.height*4;
    VkBuffer pixels;VkDeviceMemory pixelMemory;void* pixelMap=nullptr;
    _ctx.createVkBuffer(pixelBytes,VK_BUFFER_USAGE_TRANSFER_DST_BIT,VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT|VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,pixels,pixelMemory);
    VK_CHECK(vkMapMemory(_ctx.device,pixelMemory,0,pixelBytes,0,&pixelMap));
    const auto imageBarrier=[&](VkCommandBuffer c,VkImageLayout old,VkImageLayout next){VkImageMemoryBarrier b{VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER};b.oldLayout=old;b.newLayout=next;
        b.srcQueueFamilyIndex=b.dstQueueFamilyIndex=VK_QUEUE_FAMILY_IGNORED;b.image=_swapchain.images()[imageIndex];b.subresourceRange={VK_IMAGE_ASPECT_COLOR_BIT,0,1,0,1};
        b.srcAccessMask=VK_ACCESS_MEMORY_WRITE_BIT|VK_ACCESS_MEMORY_READ_BIT;b.dstAccessMask=VK_ACCESS_MEMORY_READ_BIT|VK_ACCESS_MEMORY_WRITE_BIT;
        vkCmdPipelineBarrier(c,VK_PIPELINE_STAGE_ALL_COMMANDS_BIT,VK_PIPELINE_STAGE_ALL_COMMANDS_BIT,0,0,nullptr,0,nullptr,1,&b);};
    auto cmd=_ctx.beginSingleTimeCommands();imageBarrier(cmd,VK_IMAGE_LAYOUT_PRESENT_SRC_KHR,VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL);_ctx.endSingleTimeCommands(cmd);
    const auto render=[&](){auto c=_ctx.beginSingleTimeCommands();
        if(_ctx.timestampsSupported&&_timestampPools[_currentFrame])vkCmdResetQueryPool(c,_timestampPools[_currentFrame],0,TIMESTAMP_COUNT);
        // Inline callbacks avoid resetting any existing secondary command buffer.
        // This is the same frozen scene graph, including shadows through FXAA.
        const auto passes=_renderGraph.getPassesForParallelExec();
        for(uint32_t i=0;i<passes.size();++i){const auto& p=passes[i];_renderGraph.insertBarriersForPass(c,i);
            if(p.hasRenderPass){VkRenderPassBeginInfo rp{VK_STRUCTURE_TYPE_RENDER_PASS_BEGIN_INFO};rp.renderPass=p.renderPass;rp.framebuffer=p.framebuffer;rp.renderArea={{0,0},p.extent};rp.clearValueCount=uint32_t(p.clearValues.size());rp.pClearValues=p.clearValues.data();vkCmdBeginRenderPass(c,&rp,VK_SUBPASS_CONTENTS_INLINE);}
            if(p.callback)p.callback(c);if(p.hasRenderPass)vkCmdEndRenderPass(c);}
        imageBarrier(c,VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL);
        VkBufferImageCopy cp{};cp.imageSubresource={VK_IMAGE_ASPECT_COLOR_BIT,0,0,1};cp.imageExtent={ext.width,ext.height,1};
        vkCmdCopyImageToBuffer(c,_swapchain.images()[imageIndex],VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,pixels,1,&cp);
        imageBarrier(c,VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL);barrierAll(c,VK_ACCESS_TRANSFER_WRITE_BIT,VK_ACCESS_HOST_READ_BIT);_ctx.endSingleTimeCommands(c);
        std::vector<uint8_t> out(pixelBytes);std::memcpy(out.data(),pixelMap,pixelBytes);return out;};
    mode(1);const auto a=render();const auto originalIds=readIds();const auto b=render();mode(0);const auto q=render();const auto packedIdsImage=readIds();mode(1);const auto restored=render();
    mode(2);const auto neg=render();mode(1);const auto finalRestore=render();
    mode(0);const auto finalPacked=render();
    const auto compare=[&](const char* arm,const std::vector<uint8_t>& other){uint64_t diff=0;uint32_t maxDiff=0;for(size_t i=0;i<pixelBytes;i+=4){bool any=false;for(int k=0;k<4;++k){uint32_t d=std::abs(int(a[i+k])-int(other[i+k]));any|=d!=0;maxDiff=std::max(maxDiff,d);}diff+=any;}
        std::printf("[POS16-PIXEL] f=%llu arm=%s pixels=%llu differing=%llu maxAbs=%u packedMeshes=%zu packedVertices=%llu thresholdM=2\n",(unsigned long long)frame,arm,(unsigned long long)(pixelBytes/4),(unsigned long long)diff,maxDiff,meshes.size(),(unsigned long long)vertices);};
    compare("fp32_repeat",b);compare("snorm16_packed",q);compare("fp32_restore",restored);compare("NEGCTL_25mm",neg);compare("fp32_final_restore",finalRestore);
    const auto save=[&](const char* arm,const std::vector<uint8_t>& data){char name[128];std::snprintf(name,sizeof(name),"pos16_%llu_%lu_%s.bgra",(unsigned long long)frame,GetCurrentProcessId(),arm);if(FILE* f=std::fopen(name,"wb")){std::fwrite(&ext.width,4,1,f);std::fwrite(&ext.height,4,1,f);std::fwrite(data.data(),1,data.size(),f);std::fclose(f);}else std::abort();};
    save("fp32",a);save("repeat",b);save("snorm16",q);save("restore",restored);save("negctl",neg);save("final",finalRestore);save("packed_final",finalPacked);std::fflush(stdout);
    const auto saveIds=[&](const char* arm,const std::vector<uint32_t>& ids){char name[128];std::snprintf(name,sizeof(name),"pos16_%llu_%lu_%s.ids",(unsigned long long)frame,GetCurrentProcessId(),arm);FILE* f=std::fopen(name,"wb");if(!f)std::abort();std::fwrite(&idExtent.width,4,1,f);std::fwrite(&idExtent.height,4,1,f);std::fwrite(ids.data(),4,ids.size(),f);std::fclose(f);};
    saveIds("fp32",originalIds);saveIds("snorm16",packedIdsImage);releaseIds();
    cmd=_ctx.beginSingleTimeCommands();imageBarrier(cmd,VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL,VK_IMAGE_LAYOUT_PRESENT_SRC_KHR);_ctx.endSingleTimeCommands(cmd);
    vkUnmapMemory(_ctx.device,pixelMemory);vkDestroyBuffer(_ctx.device,pixels,nullptr);vkFreeMemory(_ctx.device,pixelMemory,nullptr);
}
