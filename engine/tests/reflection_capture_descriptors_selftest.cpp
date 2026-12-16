#include "../reflection_capture_descriptors.h"
#include <cstdio>
#include <cstdlib>
#include <cstdint>
#include <cstring>

static unsigned calls=0,errors=0,negative=0,textureArraySize=32;
static VkDescriptorSet expectedSource,expectedTarget;
static VkDescriptorBufferInfo expectedBuffers[4];
static void require(bool ok){if(!ok)++errors;}
// Independent scene-layout contract: GPU-A16-18 are single storage buffers;
// PBR19 is a uniform buffer and20-21 are16-element sampled-image arrays.
// Far-shadow sampler29 belongs to the complete allocated layout too.
static VkDescriptorType type(unsigned binding){
 if(binding==0||binding==19)return VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;
 if((binding>=5&&binding<=11)||binding==13||binding==14||(binding>=16&&binding<=18)||(binding>=24&&binding<=28))return VK_DESCRIPTOR_TYPE_STORAGE_BUFFER;
 return VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;
}
static unsigned capacity(unsigned binding){return binding==12?2:(binding==15?textureArraySize:(binding==20||binding==21?16:1));}
static void validatePool(const std::vector<VkDescriptorPoolSize>& pool){
 for(auto t:{VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER,VK_DESCRIPTOR_TYPE_STORAGE_BUFFER,VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER}){
  unsigned need=0,available=0;
  for(unsigned b=0;b<30;++b)if(b!=22&&b!=23&&type(b)==t)need+=6*capacity(b);
  for(const auto& p:pool)if(p.type==t)available+=p.descriptorCount;
  require(available>=need);
 }
}
extern "C" VKAPI_ATTR void VKAPI_CALL vkUpdateDescriptorSets(VkDevice,uint32_t n,
 const VkWriteDescriptorSet* writes,uint32_t nc,const VkCopyDescriptorSet* copies){
 ++calls;require(n==4&&nc==7);
 for(unsigned i=0;i<n;++i){
  const auto& w=writes[i];unsigned b=w.dstBinding;
  if(negative==1&&b==19)b=16;
  require(b<22&&w.dstSet==expectedTarget&&w.dstArrayElement==0&&w.descriptorCount==1);
  require(w.descriptorType==type(b));require(b<16||b>18);
  require(w.pBufferInfo->buffer==expectedBuffers[i].buffer&&w.pBufferInfo->offset==expectedBuffers[i].offset&&w.pBufferInfo->range==expectedBuffers[i].range);
 }
 for(unsigned i=0;i<nc;++i){
  const auto& c=copies[i];unsigned b=c.srcBinding;
  if(negative==2&&b>=20)b-=3;
  require(c.srcSet==expectedSource&&c.dstSet==expectedTarget&&c.srcBinding==c.dstBinding);
  require(c.srcArrayElement==0&&c.dstArrayElement==0&&b<22);
  require(type(b)==VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER&&c.descriptorCount==capacity(b));
  require(b<16||b>18);
 }
}
int main(int argc,char** argv){
 VkDescriptorSetLayoutBinding layout[SCENE_LAYOUT_BINDING_COUNT]{};
 for(unsigned i=0;i<22;++i)layout[i].binding=999;
 appendSkinPositionBindings(layout);
 require(SCENE_LAYOUT_BINDING_COUNT==27);
 for(unsigned i=0;i<22;++i)require(layout[i].binding==999);
 for(unsigned i=0;i<5;++i){const auto& b=layout[22+i];require(b.binding==24+i&&b.descriptorType==VK_DESCRIPTOR_TYPE_STORAGE_BUFFER&&b.descriptorCount==1&&b.stageFlags==VK_SHADER_STAGE_VERTEX_BIT);}
 for(unsigned face=0;face<6;++face){
  expectedSource=(VkDescriptorSet)(uintptr_t)10;expectedTarget=(VkDescriptorSet)(uintptr_t)(20+face);
  for(unsigned i=0;i<4;++i)expectedBuffers[i]={(VkBuffer)(uintptr_t)(100+face*4+i),i*64,512+i*64};
  rp977::writeCaptureDescriptors(VK_NULL_HANDLE,expectedSource,expectedTarget,expectedBuffers);
 }
 if(errors||calls!=6)return 1;
 std::vector<VkDescriptorSetLayoutBinding> scene;
 std::vector<VkDescriptorPoolSize> pool;
 for(unsigned n:{32u,4096u}){
  textureArraySize=n;scene.clear();
  for(unsigned b=0;b<30;++b)if(b!=22&&b!=23)scene.push_back({b,type(b),capacity(b),VK_SHADER_STAGE_FRAGMENT_BIT,nullptr});
  pool=rp977::captureDescriptorPoolSizes(scene);
  if(argc==2&&std::strcmp(argv[1],"--old-sampler-budget")==0)
   for(auto& p:pool)if(p.type==VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER)p.descriptorCount=6*(38+n);
  validatePool(pool);
  if(errors){std::fprintf(stderr,"FAIL capture pool missing sampler29: array=%u old=%u need=%u\n",n,6*(38+n),6*(39+n));return 2;}
 }
 unsigned samplerNeed=0;for(const auto& p:pool)if(p.type==VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER)samplerNeed=p.descriptorCount;
 require(samplerNeed==24810);
 auto future=scene;future.push_back({30,VK_DESCRIPTOR_TYPE_STORAGE_IMAGE,3,VK_SHADER_STAGE_FRAGMENT_BIT,nullptr});
 const auto grown=rp977::captureDescriptorPoolSizes(future);unsigned futureNeed=0;
 for(const auto& p:grown)if(p.type==VK_DESCRIPTOR_TYPE_STORAGE_IMAGE)futureNeed=p.descriptorCount;
 require(futureNeed==18);
 bool overflow=false;future.back().descriptorCount=std::numeric_limits<uint32_t>::max();
 try{rp977::captureDescriptorPoolSizes(future);}catch(const std::overflow_error&){overflow=true;}
 require(overflow);if(errors)return 2;
 unsigned poolNeg=0;auto oldSampler=pool;
 for(auto& p:oldSampler)if(p.type==VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER)p.descriptorCount=24804;
 errors=0;validatePool(oldSampler);if(errors)++poolNeg;errors=0;
 unsigned detected=0;
 for(negative=1;negative<=2;++negative){errors=0;rp977::writeCaptureDescriptors(VK_NULL_HANDLE,expectedSource,expectedTarget,expectedBuffers);if(errors)++detected;}
 errors=0;auto oldPool=pool;for(auto& p:oldPool)if(p.type==VK_DESCRIPTOR_TYPE_STORAGE_BUFFER)p.descriptorCount=54;validatePool(oldPool);if(errors)++detected;
 errors=0;for(auto& p:oldPool)if(p.type==VK_DESCRIPTOR_TYPE_STORAGE_BUFFER)p.descriptorCount=72;validatePool(oldPool);if(errors)++detected;
 if(detected!=4||poolNeg!=1)return 3;
 std::printf("capture descriptor writer: six faces, physical24-28 and sampler29 PASS; array32/4096 and futurebinding/overflow PASS; old selection/copy/storage/sampler NEGCTL5/5 fired; samplers24810 storage102\n");
}
