#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "reflection_scene_gpu.h"
#include "reflection_capture_descriptors.h"
#include "reflection_selection.h"
#include <algorithm>
#include <map>
#include <cstdio>
#include <cstdlib>
#include "texture_atlas_material.h"
#include "reflection_atlas_key.h"
#include "reflection_lifetime_trace.h"
#include <cstring>
#include <stdexcept>
namespace rp977 {
static void checked(VkResult r){if(r!=VK_SUCCESS)throw std::runtime_error("RP977 capture input allocation");}
void SceneGPU::buffer(Buffer& b,VkDeviceSize size,VkBufferUsageFlags usage){
 ctx_->createVkBuffer(size,usage,VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT|VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,b.buffer,b.memory);
 checked(vkMapMemory(ctx_->device,b.memory,0,size,0,&b.mapped));
}
bool SceneGPU::init(VulkanContext* ctx,ResourceManager* resources,const DrawFaces& input,const SceneUBOData& scene,
 const LightBufferData& lights,VkDescriptorSet source,unsigned slot,const float center[3],float farClip,bool celestial,bool pbrCull,bool completedSky){
 if(ctx_||!ctx||!resources||!source||input.gaps||slot>=kEngineFramesInFlight)return false;
 ctx_=ctx;celestial_=celestial;
 unsigned observedFace=0,observedDraw=0;uint64_t observedMaterial=0;
 try {
  buffer(lights_,sizeof(lights),VK_BUFFER_USAGE_STORAGE_BUFFER_BIT);std::memcpy(lights_.mapped,&lights,sizeof(lights));
  // [INDOOR] UboBytes, all zero: no local probe feedback and no indoor box inside a capture.
  buffer(selection_,UboBytes,VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT);std::memset(selection_.mapped,0,UboBytes); // prohibit local probe feedback
  // Preserve readiness of the copied completed sky descriptors; no local slot enabled.
  static_cast<uint32_t*>(selection_.mapped)[7]=completedSky?1u:0u;
  const auto sizes=captureDescriptorPoolSizes(resources->sceneDescriptorBindings());
  VkDescriptorPoolCreateInfo pi{VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO};pi.maxSets=6;pi.poolSizeCount=static_cast<uint32_t>(sizes.size());pi.pPoolSizes=sizes.data();checked(vkCreateDescriptorPool(ctx_->device,&pi,nullptr,&pool_));
  VkDescriptorSetLayout layouts[6];std::fill(std::begin(layouts),std::end(layouts),resources->sceneDescSetLayout());
  VkDescriptorSetAllocateInfo ai{VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO};ai.descriptorPool=pool_;ai.descriptorSetCount=6;ai.pSetLayouts=layouts;
  checked(vkAllocateDescriptorSets(ctx_->device,&ai,sets_.data()));

  // Share only identical base/grid/cell/effective shader bytes. The snapshot
  // separately binds authored material face and cubemap face.
  std::map<AtlasCaptureKey,uint32_t> atlasKeys;
  std::vector<AtlasCaptureKey> immutableKeys;
  std::map<std::pair<uint32_t,uint32_t>,VkDescriptorSet> atlasDrawSets;
  std::vector<VkDescriptorSet> atlasSets;
  VkPhysicalDeviceProperties properties{};vkGetPhysicalDeviceProperties(ctx_->physicalDevice,&properties);
  const VkDeviceSize alignment=std::max(VkDeviceSize(16),properties.limits.minUniformBufferOffsetAlignment);
  const VkDeviceSize stride=(sizeof(MaterialUBOData)+alignment-1)/alignment*alignment;
  if(input.atlas.size()>DrawFaces::MaxAtlasDraws)throw std::runtime_error("RP1133 atlas capacity");
  for(const auto& a:input.atlas) {
   if(a.cubeFace>=6 || a.drawIndex>=input.faces[a.cubeFace].size() || !atlasCaptureScope(a.sizeX,a.sizeY,a.cell,a.addressedFace,a.materialFace) ||
      input.faces[a.cubeFace][a.drawIndex].material!=a.base)
      throw std::runtime_error("RP1133 atlas draw identity");
   auto* mat=resources->getMaterial(a.base);
   if(!mat||!mat->staticReflectionSource||!mat->descriptorSet[slot]||mat->descRewritePending[slot]
      ||!textureAtlasMaterialSupported(mat->params)||mat->params.alphaMode!=AlphaMode::Opaque
      ||resources->validateMaterialTextures(mat,slot))
    throw std::runtime_error("RP1153 unsupported/stale atlas inputs");
   MaterialParams effective=mat->params;
   applyTextureAtlasUV(effective,mat->params,int(a.cell),a.sizeX,a.sizeY);
   MaterialUBOData ubo{};ResourceManager::packMaterialUBOData(effective,ubo);
   auto key=atlasCaptureKey(a.base,a.cell,a.sizeX,a.sizeY,ubo);
   immutableKeys.push_back(key);atlasKeys.emplace(key,0);
  }
  if(!atlasKeys.empty()) {
   uint32_t index=0;for(auto& item:atlasKeys)item.second=index++;
   const uint32_t count=uint32_t(atlasKeys.size());
   buffer(atlasUbo_,stride*count,VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT);
   VkDescriptorPoolSize sizes[]={{VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER,count},{VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER,9*count}};
   VkDescriptorPoolCreateInfo pi{VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO};pi.maxSets=count;pi.poolSizeCount=2;pi.pPoolSizes=sizes;
   checked(vkCreateDescriptorPool(ctx_->device,&pi,nullptr,&atlasPool_));
   std::vector<VkDescriptorSetLayout> layouts(count,resources->materialDescSetLayout());atlasSets.resize(count);
   VkDescriptorSetAllocateInfo ai{VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO};ai.descriptorPool=atlasPool_;ai.descriptorSetCount=count;ai.pSetLayouts=layouts.data();
   checked(vkAllocateDescriptorSets(ctx_->device,&ai,atlasSets.data()));
   for(const auto& item:atlasKeys) {
    auto* mat=resources->getMaterial(item.first.base);
    const uint32_t rejected = (!mat ? 1u : (!mat->staticReflectionSource ? 2u : 0u)
      | (!mat->descriptorSet[slot] ? 4u : 0u) | (mat->descRewritePending[slot] ? 8u : 0u)
      | (!textureAtlasMaterialSupported(mat->params) ? 16u : 0u)
      | (mat->params.alphaMode!=AlphaMode::Opaque ? 32u : 0u)
      | (resources->validateMaterialTextures(mat,slot) ? 64u : 0u));
    if(rejected) {
     static unsigned details=0;const char* path=og_getenv("OA2_ANIMATED_IBL_DIAGNOSTICS");
     if(path&&*path&&details<32){++details;if(FILE* f=std::fopen(path,"ab")){
      for(const auto& a:input.atlas)if(a.base==item.first.base && a.cell==item.first.cell)
       std::fprintf(f,"RP1133 atlas-rejection sample=%u mask=%u base=%llu cell=%u slot=%u lid=%u face=%u cube=%u draw=%u pbr=%u alpha=%u\n",details,rejected,(unsigned long long)a.base,a.cell,slot,a.localID,a.materialFace,a.cubeFace,a.drawIndex,mat?unsigned(mat->params.isPBR):0,mat?unsigned(mat->params.alphaMode):999);
      std::fclose(f);
     }}
     throw std::runtime_error("RP1133 unsupported or stale atlas source");
    }
    MaterialParams params=mat->params;applyTextureAtlasUV(params,mat->params,int(item.first.cell),item.first.sizeX,item.first.sizeY);
    MaterialUBOData ubo{};ResourceManager::packMaterialUBOData(params,ubo);
    if(std::memcmp(&ubo,item.first.uniform.data(),sizeof(ubo)))throw std::runtime_error("RP1153 material changed during admission");
    std::memcpy(static_cast<char*>(atlasUbo_.mapped)+item.second*stride,&ubo,sizeof(ubo));
    VkCopyDescriptorSet copies[9]{};
    for(unsigned b=0;b<9;++b){auto& c=copies[b];c.sType=VK_STRUCTURE_TYPE_COPY_DESCRIPTOR_SET;c.srcSet=mat->descriptorSet[slot];
     c.srcBinding=b+1;c.dstSet=atlasSets[item.second];c.dstBinding=b+1;c.descriptorCount=1;}
    vkUpdateDescriptorSets(ctx_->device,0,nullptr,9,copies);
    VkDescriptorBufferInfo bi{atlasUbo_.buffer,item.second*stride,sizeof(ubo)};
    VkWriteDescriptorSet w{VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET};w.dstSet=atlasSets[item.second];w.dstBinding=0;
    w.descriptorType=VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;w.descriptorCount=1;w.pBufferInfo=&bi;
    vkUpdateDescriptorSets(ctx_->device,1,&w,0,nullptr);
   }
   unsigned ordinal=0;
   for(const auto& a:input.atlas) {
    auto set=atlasSets[atlasKeys.at(immutableKeys.at(ordinal++))];
    if(!atlasDrawSets.emplace(std::make_pair(a.cubeFace,a.drawIndex),set).second)
     throw std::runtime_error("RP1133 duplicate atlas draw");
    uint64_t uuid[2];std::memcpy(uuid,a.uuid,16);
    lifetimeTrace(52,{input.animationLife,input.animationPhase,a.cubeFace,a.drawIndex,a.localID,a.materialFace,a.cell,a.epoch,a.revision,a.base,traceBits(set)});
    lifetimeTrace(53,{input.animationPhase,a.localID,uuid[0],uuid[1]});
    lifetimeTrace(54,{input.animationLife,input.animationPhase,a.cubeFace,a.drawIndex,a.materialFace,uint64_t(int64_t(a.addressedFace)),a.sizeX,a.sizeY,a.cell,a.base});
   }
  }
  for(unsigned face=0;face<6;++face){
   const auto& commands=input.faces[face];if(commands.size()>DrawFaces::MaxDrawsPerFace)throw std::runtime_error("RP977 draw capacity");
   buffer(scene_[face],sizeof(SceneUBOData),VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT);
   buffer(models_[face],std::max(size_t(1),commands.size())*64,VK_BUFFER_USAGE_STORAGE_BUFFER_BIT);
   SceneUBOData ubo=scene;FaceCamera camera{};if(!faceCamera(face,center,.1f,farClip,camera))throw std::runtime_error("RP977 camera");
   std::memcpy(ubo.view,camera.view,64);std::memcpy(ubo.proj,camera.projection,64);std::memcpy(ubo.invViewProj,camera.inverseViewProjection,64);
   std::memcpy(ubo.cameraPos,center,12);ubo.cameraPos[3]=1;std::memcpy(scene_[face].mapped,&ubo,sizeof(ubo));
   auto& out=draws_[face];out.reserve(commands.size());
   for(unsigned i=0;i<commands.size();++i){const auto& command=commands[i];observedFace=face;observedDraw=i;observedMaterial=command.material;
    auto* vb=resources->getBuffer(command.vertexBuffer);auto* ib=resources->getBuffer(command.indexBuffer);auto* mat=resources->getMaterial(command.material);
    const uint64_t indexBytes=command.index32?4:2;
    if(!vb||!ib||!vb->buffer||!ib->buffer||!mat||!mat->descriptorSet[slot]||mat->descRewritePending[slot]||!command.indexCount||command.firstVertex>0x7fffffffu
       ||(uint64_t(command.firstIndex)+command.indexCount)*indexBytes>ib->size)
       throw std::runtime_error("RP977 stale geometry/material range");
    if(resources->validateMaterialTextures(mat,slot))throw std::runtime_error("RP977 stale material texture");
    std::memcpy(static_cast<char*>(models_[face].mapped)+i*64,command.modelMatrix,64);
    float distance=0;for(unsigned axis=0;axis<3;++axis){float d=command.worldCenter[axis]-center[axis];distance+=d*d;}
    out.push_back({vb->buffer,ib->buffer,vb->isAtlasSuballoc?vb->atlasOffset:0,ib->isAtlasSuballoc?ib->atlasOffset:0,

     atlasDrawSets.count({face,i})?atlasDrawSets.at({face,i}):mat->descriptorSet[slot],command.firstIndex,command.indexCount,i,static_cast<int32_t>(command.firstVertex),command.index32!=0,command.renderLayer==1,
     materialUsesPbrBackfaceCull(mat->params,pbrCull),distance});
   }
   // Stable opaque pass then distance-ordered transparent material faces.
   // The instance indices continue to name the unsorted immutable model array.
   std::stable_sort(out.begin(),out.end(),[](const Draw& a,const Draw& b){if(a.blend!=b.blend)return !a.blend;return a.blend?a.distance>b.distance:false;});
   VkDescriptorBufferInfo infos[]={{scene_[face].buffer,0,sizeof(SceneUBOData)},{lights_.buffer,0,sizeof(lights)},
    {models_[face].buffer,0,std::max(size_t(1),commands.size())*64},{selection_.buffer,0,UboBytes}};
   writeCaptureDescriptors(ctx_->device,source,sets_[face],infos);
  }
  return true;
 }catch(const std::exception& error){
  static unsigned samples=0;const char* path=og_getenv("OA2_ANIMATED_IBL_DIAGNOSTICS");
  if(path&&*path&&samples<32){++samples;if(FILE* f=std::fopen(path,"ab")){
   std::fprintf(f,"RP1133 init-failure sample=%u face=%u draw=%u material=%llu error=%s\n",samples,observedFace,observedDraw,(unsigned long long)observedMaterial,error.what());std::fclose(f);
  }}
  cleanup();return false;
 }catch(...){cleanup();return false;}
}
void SceneGPU::record(VkCommandBuffer cmd,unsigned face,DeferredRenderer& renderer,SkySystem& sky){
 if(!ctx_||face>=6)throw std::runtime_error("RP977 capture input absent");
 sky.record(cmd,sets_[face],{Cube::RadianceSize,Cube::RadianceSize},celestial_);
 vkCmdBindDescriptorSets(cmd,VK_PIPELINE_BIND_POINT_GRAPHICS,renderer.pipelineLayout(),0,1,&sets_[face],0,nullptr);
 for(const auto& draw:draws_[face]){
  vkCmdBindPipeline(cmd,VK_PIPELINE_BIND_POINT_GRAPHICS,renderer.reflectionPipeline(draw.blend,draw.cull));
  vkCmdBindVertexBuffers(cmd,0,1,&draw.vb,&draw.vertexOffset);
  vkCmdBindIndexBuffer(cmd,draw.ib,draw.indexOffset,draw.index32?VK_INDEX_TYPE_UINT32:VK_INDEX_TYPE_UINT16);
  vkCmdBindDescriptorSets(cmd,VK_PIPELINE_BIND_POINT_GRAPHICS,renderer.pipelineLayout(),1,1,&draw.material,0,nullptr);
  vkCmdDrawIndexed(cmd,draw.indexCount,1,draw.firstIndex,draw.baseVertex,draw.firstInstance);
 }
}
void SceneGPU::cleanup(){
 if(!ctx_)return;auto device=ctx_->device;
 if(pool_)vkDestroyDescriptorPool(device,pool_,nullptr);
 if(atlasPool_)vkDestroyDescriptorPool(device,atlasPool_,nullptr);atlasPool_=VK_NULL_HANDLE;
 auto release=[&](Buffer& b){if(b.mapped)vkUnmapMemory(device,b.memory);if(b.buffer)vkDestroyBuffer(device,b.buffer,nullptr);if(b.memory)vkFreeMemory(device,b.memory,nullptr);b={};};
 for(auto& b:scene_)release(b);for(auto& b:models_)release(b);release(lights_);release(selection_);release(atlasUbo_);
 for(auto& d:draws_)d.clear();sets_={};pool_=VK_NULL_HANDLE;ctx_=nullptr;
}
}
