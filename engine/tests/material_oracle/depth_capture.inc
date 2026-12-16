// Validation-only synchronous depth observation. No shipping target defines this macro.
#ifdef MATERIAL_ORACLE_DEPTH
bool VulkanEngine::oracleCaptureDepth(const char* prefix) {
    callerMutationBarrier("oracleCaptureDepth");
    VK_CHECK(vkDeviceWaitIdle(_ctx.device));
    if ((_ctx.depthFormat != VK_FORMAT_D32_SFLOAT && _ctx.depthFormat != VK_FORMAT_D32_SFLOAT_S8_UINT)
        || (_shadow.depthFormat() != VK_FORMAT_D32_SFLOAT && _shadow.depthFormat() != VK_FORMAT_D32_SFLOAT_S8_UINT))
        return false;
    auto dump = [&](const char* suffix,VkImage image,VkFormat format,uint32_t w,uint32_t h,VkImageLayout layout) {
        const VkDeviceSize bytes=VkDeviceSize(w)*h*4;
        VkBuffer stage{};VkDeviceMemory memory{};
        _ctx.createVkBuffer(bytes,VK_BUFFER_USAGE_TRANSFER_DST_BIT,
            VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT|VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,stage,memory);
        auto cmd=_ctx.beginSingleTimeCommands();
        VkImageMemoryBarrier b{};b.sType=VK_STRUCTURE_TYPE_IMAGE_MEMORY_BARRIER;
        b.oldLayout=layout;b.newLayout=VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;
        b.srcQueueFamilyIndex=b.dstQueueFamilyIndex=VK_QUEUE_FAMILY_IGNORED;
        b.image=image;b.subresourceRange={VkImageAspectFlags(VK_IMAGE_ASPECT_DEPTH_BIT |
            (format==VK_FORMAT_D32_SFLOAT_S8_UINT ? VK_IMAGE_ASPECT_STENCIL_BIT : 0)),0,1,0,1};
        b.srcAccessMask=VK_ACCESS_MEMORY_WRITE_BIT|VK_ACCESS_MEMORY_READ_BIT;b.dstAccessMask=VK_ACCESS_TRANSFER_READ_BIT;
        vkCmdPipelineBarrier(cmd,VK_PIPELINE_STAGE_ALL_COMMANDS_BIT,VK_PIPELINE_STAGE_TRANSFER_BIT,0,0,nullptr,0,nullptr,1,&b);
        VkBufferImageCopy area{};area.imageSubresource={VK_IMAGE_ASPECT_DEPTH_BIT,0,0,1};area.imageExtent={w,h,1};
        vkCmdCopyImageToBuffer(cmd,image,VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL,stage,1,&area);
        b.oldLayout=VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL;b.newLayout=layout;
        b.srcAccessMask=VK_ACCESS_TRANSFER_READ_BIT;b.dstAccessMask=VK_ACCESS_MEMORY_READ_BIT|VK_ACCESS_MEMORY_WRITE_BIT;
        vkCmdPipelineBarrier(cmd,VK_PIPELINE_STAGE_TRANSFER_BIT,VK_PIPELINE_STAGE_ALL_COMMANDS_BIT,0,0,nullptr,0,nullptr,1,&b);
        _ctx.endSingleTimeCommands(cmd);
        void* pixels=nullptr;VK_CHECK(vkMapMemory(_ctx.device,memory,0,bytes,0,&pixels));
        const std::string path=std::string(prefix)+suffix;
        FILE* f=fopen(path.c_str(),"wb");bool ok=f && fwrite(pixels,1,size_t(bytes),f)==size_t(bytes);
        if(f)fclose(f);vkUnmapMemory(_ctx.device,memory);
        vkDestroyBuffer(_ctx.device,stage,nullptr);vkFreeMemory(_ctx.device,memory,nullptr);return ok;
    };
    const auto extent=_swapchain.renderExtent();
    bool ok=dump(".main.f32",_swapchain.depthImage(),_ctx.depthFormat,extent.width,extent.height,VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL);
    ok=dump(".shadow.f32",_shadow.shadowImage(),_shadow.depthFormat(),ShadowSystem::mapSize(),ShadowSystem::mapSize(),VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL)&&ok;
    FILE* f=fopen((std::string(prefix)+".depth.json").c_str(),"wb");if(!f)return false;
    auto matrix=[&](const float* m){fputc('[',f);for(int i=0;i<16;i++)fprintf(f,"%s%.9g",i?",":"",m[i]);fputc(']',f);};
    fprintf(f,"{\"schema\":\"oracle.depth.v1\",\"frame\":%llu,\"main_extent\":[%u,%u],\"shadow_extent\":[%u,%u],\"view\":",
        (unsigned long long)_frameCount.load(),extent.width,extent.height,ShadowSystem::mapSize(),ShadowSystem::mapSize());
    matrix(_oracleDepthCamera.viewMatrix);fputs(",\"projection\":",f);matrix(_oracleDepthCamera.projMatrix);
    fputs(",\"shadow_vp\":",f);matrix(_shadowDrawnVP.m);
    fprintf(f,",\"static_cache\":{\"active\":%s,\"dirty\":%s,\"valid\":%s,\"hit\":%s,\"forced\":%s,\"hits\":%llu,\"rebuilds\":%llu}",
        _oracleStaticActive?"true":"false",_oracleStaticDirty?"true":"false",_oracleStaticValid?"true":"false",
        _oracleStaticHit?"true":"false",_oracleStaticForced?"true":"false",
        (unsigned long long)_oracleStaticHits,(unsigned long long)_oracleStaticRebuilds);

    fputs(",\"static_committed\":[",f);
    bool comma=false;
    auto committed=[&](const std::vector<DrawCommand>& draws,const std::vector<uint32_t>& lids) {
        for(size_t i=0;i<draws.size() && i<lids.size();i++) {
            fprintf(f,"%s{\"lid\":%u,\"material\":%llu,\"layer\":%u}",comma?",":"",
                lids[i],(unsigned long long)draws[i].material,(unsigned)draws[i].renderLayer);
            comma=true;
        }
    };
    committed(_sceneGraph.committedOpaque(),_sceneGraph.committedOpaqueLids());
    committed(_sceneGraph.committedTransparent(),_sceneGraph.committedTransparentLids());
    fputc(']',f);
    fprintf(f,",\"shadow_vp_valid\":%s,\"shadow_pass_ran\":%llu,\"formats\":[%u,%u]}",
        _shadowDrawnVPValid?"true":"false",(unsigned long long)_shadowPassRan,(unsigned)_ctx.depthFormat,(unsigned)_shadow.depthFormat());
    fclose(f);return ok;
}
#endif
