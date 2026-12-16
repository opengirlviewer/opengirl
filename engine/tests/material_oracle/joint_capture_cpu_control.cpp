/* CPU model of Vulkan API calls. Never links Vulkan or initializes a renderer.
 * Validates recorder arguments/state/export; cannot validate Vulkan scheduling,
 * rendered pixels, real fence lifetime or GPU fault sensitivity. */
#include "joint_recorder_vulkan.h"
#include "joint_capture_contract.h"
#include <cstdio>
#include <cstdlib>
#include <vector>
#include <string>
#include <cstddef>
// Unrelated input-consumer observers are model sinks in this capture-only closure.
namespace jr { void inputSceneBind(VkCommandBuffer,VkPipelineLayout,VkDescriptorSet){} void inputPipeline(uint64_t){} }
static unsigned checks=0,copies=0,submits=0;
struct BarrierCall { VkPipelineStageFlags src,dst; VkImageMemoryBarrier b; };
static std::vector<BarrierCall> barriers;
static std::vector<VkBufferImageCopy> copyRegions;
static void require(bool ok,const char* label){++checks;if(!ok){fprintf(stderr,"FAIL %s\n",label);std::exit(1);}}
template<class T> static T handle(uint64_t v){return (T)v;}
struct Memory {void* data;uint64_t bytes;};
struct Buffer {Memory* memory=nullptr;uint64_t bytes=0;};
static uint32_t colorValue=0x11223344,depthValue=0x3f000000,shadowValue=0x3e800000;
extern "C" {
VKAPI_ATTR void VKAPI_CALL vkGetPhysicalDeviceMemoryProperties(VkPhysicalDevice,VkPhysicalDeviceMemoryProperties* p){
 *p={};p->memoryTypeCount=1;p->memoryTypes[0].propertyFlags=VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT|VK_MEMORY_PROPERTY_HOST_COHERENT_BIT;
}
VKAPI_ATTR VkResult VKAPI_CALL vkCreateBuffer(VkDevice,const VkBufferCreateInfo* i,const VkAllocationCallbacks*,VkBuffer* b){
 auto v=new Buffer;v->bytes=i->size;*b=(VkBuffer)v;return VK_SUCCESS;
}
VKAPI_ATTR void VKAPI_CALL vkGetBufferMemoryRequirements(VkDevice,VkBuffer b,VkMemoryRequirements* r){*r={};r->size=((Buffer*)b)->bytes;r->alignment=256;r->memoryTypeBits=1;}
VKAPI_ATTR VkResult VKAPI_CALL vkAllocateMemory(VkDevice,const VkMemoryAllocateInfo* i,const VkAllocationCallbacks*,VkDeviceMemory* m){
 auto p=new Memory{std::malloc(size_t(i->allocationSize)),i->allocationSize};if(!p->data)return VK_ERROR_OUT_OF_HOST_MEMORY;*m=(VkDeviceMemory)p;return VK_SUCCESS;
}
VKAPI_ATTR VkResult VKAPI_CALL vkBindBufferMemory(VkDevice,VkBuffer b,VkDeviceMemory m,VkDeviceSize offset){require(offset==0,"model binding offset");((Buffer*)b)->memory=(Memory*)m;return VK_SUCCESS;}
VKAPI_ATTR VkResult VKAPI_CALL vkMapMemory(VkDevice,VkDeviceMemory m,VkDeviceSize offset,VkDeviceSize bytes,VkMemoryMapFlags,void** out){
 auto p=(Memory*)m;require(offset<=p->bytes && bytes<=p->bytes-offset,"model map range");*out=(char*)p->data+offset;return VK_SUCCESS;
}
VKAPI_ATTR void VKAPI_CALL vkUnmapMemory(VkDevice,VkDeviceMemory){}
VKAPI_ATTR void VKAPI_CALL vkDestroyBuffer(VkDevice,VkBuffer b,const VkAllocationCallbacks*){delete (Buffer*)b;}
VKAPI_ATTR void VKAPI_CALL vkFreeMemory(VkDevice,VkDeviceMemory m,const VkAllocationCallbacks*){auto p=(Memory*)m;std::free(p->data);delete p;}
VKAPI_ATTR void VKAPI_CALL vkCmdPipelineBarrier(VkCommandBuffer,VkPipelineStageFlags src,VkPipelineStageFlags dst,VkDependencyFlags,uint32_t,const VkMemoryBarrier*,uint32_t,const VkBufferMemoryBarrier*,uint32_t n,const VkImageMemoryBarrier* bs){
 for(uint32_t i=0;i<n;i++)barriers.push_back({src,dst,bs[i]});
}
VKAPI_ATTR void VKAPI_CALL vkCmdCopyImageToBuffer(VkCommandBuffer,VkImage image,VkImageLayout layout,VkBuffer b,uint32_t count,const VkBufferImageCopy* regions){
 require(layout==VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL && count==1,"actual model copy signature");
 auto p=(Buffer*)b;const auto& r=regions[0];copyRegions.push_back(r);
 require(r.bufferRowLength==0 && r.bufferImageHeight==0 && r.bufferOffset%4==0,"tight four-byte plane packing");
 require(r.imageSubresource.aspectMask==(jr::bits(image)<200?VK_IMAGE_ASPECT_COLOR_BIT:VK_IMAGE_ASPECT_DEPTH_BIT),"copy has one aspect, never stencil");uint64_t bytes=uint64_t(r.imageExtent.width)*r.imageExtent.height*4;
 require(r.bufferOffset<=p->bytes && bytes<=p->bytes-r.bufferOffset,"copy range");
 uint32_t value=jr::bits(image)<200?colorValue:(jr::bits(image)==200?depthValue:shadowValue);
 auto out=(uint32_t*)((char*)p->memory->data+r.bufferOffset);for(uint64_t i=0;i<bytes/4;i++)out[i]=value;copies++;
}
VKAPI_ATTR VkResult VKAPI_CALL vkBeginCommandBuffer(VkCommandBuffer,const VkCommandBufferBeginInfo*){return VK_SUCCESS;}
VKAPI_ATTR VkResult VKAPI_CALL vkEndCommandBuffer(VkCommandBuffer){return VK_SUCCESS;}
VKAPI_ATTR void VKAPI_CALL vkCmdExecuteCommands(VkCommandBuffer,uint32_t,const VkCommandBuffer*){}
VKAPI_ATTR void VKAPI_CALL vkCmdBindDescriptorSets(VkCommandBuffer,VkPipelineBindPoint,VkPipelineLayout,uint32_t,uint32_t,const VkDescriptorSet*,uint32_t,const uint32_t*){}
VKAPI_ATTR void VKAPI_CALL vkCmdBindPipeline(VkCommandBuffer,VkPipelineBindPoint,VkPipeline){}
VKAPI_ATTR void VKAPI_CALL vkCmdBindVertexBuffers(VkCommandBuffer,uint32_t,uint32_t,const VkBuffer*,const VkDeviceSize*){}
VKAPI_ATTR void VKAPI_CALL vkCmdBindIndexBuffer(VkCommandBuffer,VkBuffer,VkDeviceSize,VkIndexType){}
VKAPI_ATTR void VKAPI_CALL vkCmdDrawIndexed(VkCommandBuffer,uint32_t,uint32_t,uint32_t,int32_t,uint32_t){}
VKAPI_ATTR void VKAPI_CALL vkCmdDrawIndexedIndirect(VkCommandBuffer,VkBuffer,VkDeviceSize,uint32_t,uint32_t){}
VKAPI_ATTR VkResult VKAPI_CALL vkQueueSubmit(VkQueue,uint32_t,const VkSubmitInfo*,VkFence){submits++;return VK_SUCCESS;}
VKAPI_ATTR VkResult VKAPI_CALL vkQueuePresentKHR(VkQueue,const VkPresentInfoKHR*){return VK_SUCCESS;}
}
static void dump(const std::string& path,const void* data,size_t bytes){auto f=fopen(path.c_str(),"wb");require(f!=nullptr,"open CPU evidence");require(fwrite(data,1,bytes,f)==bytes,"write CPU evidence");fclose(f);}
int main(int argc,char** argv){
 require(argc==2,"fresh output path");
 auto device=handle<VkDevice>(1);require(jr::prepareCapture(device,handle<VkPhysicalDevice>(2))==JR_OK,"bounded staging prepare");
 JRConfig config{};config.version=1;config.bytes=128;config.recordBytes=384;config.producerCount=32;config.capacity=JR_CAPACITY;config.framesInFlight=2;config.jobDepth=2;
 require(JointRecorder_Start(&config,sizeof(config))==JR_OK,"start");
 require(JointRecorder_ArmCapture(10,1)==JR_OK,"arm before publication");
 JointRecorder_Context(10,0);jr::publish(88,0,88);jr::enterJob(88,0);
 require(JointRecorder_ArmCapture(10,3)==JR_UNAVAILABLE,"late iteration arm rejects");
 require(JointRecorder_RequestCapture(88,3)==JR_UNAVAILABLE,"no retroactive job request");
 auto cmd=handle<VkCommandBuffer>(1000),secondary=handle<VkCommandBuffer>(1001);
 VkCommandBufferBeginInfo begin{};begin.sType=VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO;
 jr::vkBegin(cmd,&begin);jr::vkBegin(secondary,&begin);
 jr::setOutputWriter(jr::bits(secondary),jr::generation(jr::bits(secondary)));
 jr::vkEnd(secondary);jr::execute(jr::bits(cmd),jr::bits(secondary),true);
 float view[16]{},projection[16]{},shadow[16]{};
 for(unsigned i=0;i<16;i++){view[i]=float(i+1);projection[i]=float(i+101);shadow[i]=float(i+201);}
 VkDescriptorImageInfo image{handle<VkSampler>(700),handle<VkImageView>(701),VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL};
 VkDescriptorBufferInfo buffer{handle<VkBuffer>(702),32,368};
 VkWriteDescriptorSet writes[2]{};
 for(auto& w:writes){w.sType=VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;w.dstSet=handle<VkDescriptorSet>(703);w.descriptorCount=1;}
 writes[0].descriptorType=VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER;writes[0].pBufferInfo=&buffer;
 writes[1].descriptorType=VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;writes[1].dstBinding=6;writes[1].pImageInfo=&image;
 uint8_t ubo[368];for(unsigned i=0;i<368;i++)ubo[i]=uint8_t(i*13);uint64_t textures[10]{};textures[6]=704;
 require(jr::writes(device,2,writes,705,0,ubo,368,textures,1)!=0,"locked branch argument snapshot");
 image.imageView=handle<VkImageView>(706);
 require(jr::writes(device,2,writes,705,1,ubo,368,textures,2)!=0,"unlocked branch argument snapshot");
 VkDescriptorSet set=handle<VkDescriptorSet>(703);jr::vkBind(cmd,VK_PIPELINE_BIND_POINT_GRAPHICS,handle<VkPipelineLayout>(707),1,1,&set,0,nullptr);
 jr::vkPipeline(cmd,VK_PIPELINE_BIND_POINT_GRAPHICS,handle<VkPipeline>(708));
 VkBuffer vertex=handle<VkBuffer>(709);VkDeviceSize vertexOffset=24;
 jr::vkVertex(cmd,0,1,&vertex,&vertexOffset);jr::vkIndex(cmd,handle<VkBuffer>(710),12,VK_INDEX_TYPE_UINT16);
 uint8_t geometry[416];for(unsigned i=0;i<416;i++)geometry[i]=uint8_t(i*17+3);
 jr::bufferBytes(711,0,geometry,sizeof(geometry));
 jr::vkDraw(cmd,6,1,2,-3,4);
 jr::captureRecord(cmd,device,handle<VkImage>(100),VK_FORMAT_R8G8B8A8_UNORM,{2,2},handle<VkImage>(200),VK_FORMAT_D32_SFLOAT_S8_UINT,{2,2},
  handle<VkImage>(300),VK_FORMAT_D32_SFLOAT,{2,2},view,projection,shadow,0,1);
 jr::vkEnd(cmd);
 VkSubmitInfo submit{};submit.sType=VK_STRUCTURE_TYPE_SUBMIT_INFO;submit.commandBufferCount=1;submit.pCommandBuffers=&cmd;
 auto queue=handle<VkQueue>(4);auto fence=handle<VkFence>(5);
 require(jr::submit(queue,1,&submit,fence,1,0,0)==VK_SUCCESS,"unsplit actual CPU model submit");
 jr::fenceWait(0,jr::bits(fence),VK_SUCCESS);
 auto firstSubmit=jr::priorSubmit(0);
 require(JointRecorder_ArmCapture(11,2)==JR_OK,"second arm");
 JointRecorder_Context(11,0);jr::publish(89,1,89);jr::enterJob(89,1);
 auto cmd2=handle<VkCommandBuffer>(1002);jr::vkBegin(cmd2,&begin);
 colorValue=0x55667788;depthValue=0x3f400000;float laterShadow[16];for(auto& x:laterShadow)x=999;
 jr::captureRecord(cmd2,device,handle<VkImage>(101),VK_FORMAT_R8G8B8A8_UNORM,{2,2},handle<VkImage>(200),VK_FORMAT_D32_SFLOAT_S8_UINT,{2,2},
  handle<VkImage>(300),VK_FORMAT_D32_SFLOAT,{2,2},view,projection,laterShadow,1,1);
 jr::vkEnd(cmd2);submit.pCommandBuffers=&cmd2;
 auto fence2=handle<VkFence>(6);
 require(jr::submit(queue,1,&submit,fence2,2,1,1)==VK_SUCCESS,"split CPU model submit");
 jr::fenceWait(1,jr::bits(fence2),VK_SUCCESS);
 require(JointRecorder_Stop()==JR_OK,"stop capture streams");
 JRHeader header{};require(JointRecorder_Header(&header,sizeof(header))==JR_OK && !header.overflow,"complete header");
 JRCapture m{};uint64_t required=0;uint32_t pixels[12]{};
 require(JointRecorder_Capture(1,&m,sizeof(m),pixels,sizeof(pixels),&required)==JR_OK && required==48,"first retained bytes");
 require(m.depthFormat==VK_FORMAT_D32_SFLOAT_S8_UINT && m.depthBytes==16 && m.totalBytes==48,"combined scene depth packs D32 bytes");
 require(m.job==88 && m.submit==firstSubmit && m.shadowSubmit==firstSubmit && m.completed==1,"first actual owner");
 require(pixels[0]==0x11223344 && pixels[4]==0x3f000000 && pixels[8]==0x3e800000,"retained first output survives next write");
 require(!memcmp(m.shadowVP,shadow,64),"first shadow matrix");
 dump(std::string(argv[1])+"/capture1.bin",&m,sizeof(m));dump(std::string(argv[1])+"/capture1.raw",pixels,sizeof(pixels));
 memset(&m,0xCC,sizeof(m));auto guard=m;required=777;
 require(JointRecorder_Capture(2,&m,sizeof(m),pixels,47,&required)==JR_CAPACITY_ERROR && required==48 && !memcmp(&m,&guard,sizeof(m)),"short capture rejects before output");
 require(JointRecorder_Capture(2,&m,sizeof(m),pixels,sizeof(pixels),&required)==JR_OK,"second capture");
 require(m.job==89 && m.submit!=firstSubmit && m.shadowSubmit==firstSubmit && !memcmp(m.shadowVP,shadow,64),"retained shadow owner matrix");
 require(pixels[0]==0x55667788 && pixels[4]==0x3f400000,"second own pixels");
 dump(std::string(argv[1])+"/capture2.bin",&m,sizeof(m));dump(std::string(argv[1])+"/capture2.raw",pixels,sizeof(pixels));
 required=777;require(JointRecorder_Capture(3,&m,sizeof(m),pixels,sizeof(pixels),&required)==JR_UNAVAILABLE && required==777,"late missing stays unavailable");
 std::vector<JRRecord> records(size_t(header.stored[0]));uint64_t total=0;
 require(JointRecorder_Read(0,0,records.data(),records.size(),&total)==JR_OK,"capture records export");
 unsigned observedWrites=0,observedWaits=0;
 for(auto& r:records)if(r.kind==JR_SLOT_WAIT){observedWaits++;require(r.data[1]==0 && r.data[2]!=0 && r.fenceEpoch==1 && r.data[3]==0,"completed fence ownership record");}
 require(observedWaits==2,"both actual wait records retained");
 for(auto& r:records)if(r.kind==JR_DESC_WRITE){
  observedWrites++;if(r.data[4]==6)require(r.data[8]==(r.data[1]==1?701:706) && r.data[9]==700 && r.data[15]==704,"dereferenced final image arguments");
  else require(r.data[11]==702 && r.data[12]==32 && r.data[13]==368,"dereferenced final buffer arguments");
 }
 unsigned pipelineCount=0,vertexCount=0,indexCount=0,bufferChunks=0;uint8_t reconstructed[416]{};
 for(auto& r:records){
  if(r.kind==JR_PIPELINE){pipelineCount++;require(r.data[0]==0 && r.data[1]==708,"pipeline argument");}
  if(r.kind==JR_VERTEX_BIND){vertexCount++;require(r.data[3]==709 && r.data[4]==24,"vertex argument");}
  if(r.kind==JR_INDEX_BIND){indexCount++;require(r.data[0]==710 && r.data[1]==12 && r.data[2]==0,"index argument");}
  if(r.kind==JR_BUFFER_BYTES){bufferChunks++;require(r.data[0]==711 && r.data[2]==416 && r.data[4]+r.data[5]<=416,"geometry extent");
   memcpy(reconstructed+r.data[4],&r.data[6],size_t(r.data[5]));}
 }
 require(pipelineCount==1 && vertexCount==1 && indexCount==1 && bufferChunks==2 && !memcmp(geometry,reconstructed,416),"final argument and upload byte records");
 require(barriers.size()==12 && copyRegions.size()==6,"two captures retain every barrier and copy");
 for(size_t i=0;i<barriers.size();i+=2){
  const auto& a=barriers[i];const auto& b=barriers[i+1];
  auto image=jr::bits(a.b.image);
  auto aspect=image<200?VK_IMAGE_ASPECT_COLOR_BIT:(image==200?(VK_IMAGE_ASPECT_DEPTH_BIT|VK_IMAGE_ASPECT_STENCIL_BIT):VK_IMAGE_ASPECT_DEPTH_BIT);
  auto layout=image<200?VK_IMAGE_LAYOUT_COLOR_ATTACHMENT_OPTIMAL:(image==200?VK_IMAGE_LAYOUT_DEPTH_STENCIL_ATTACHMENT_OPTIMAL:VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL);
  require(a.b.subresourceRange.aspectMask==aspect && b.b.subresourceRange.aspectMask==aspect,"paired complete barrier aspects");
  require(a.b.oldLayout==layout && a.b.newLayout==VK_IMAGE_LAYOUT_TRANSFER_SRC_OPTIMAL && b.b.oldLayout==a.b.newLayout && b.b.newLayout==layout,"exact layout restoration");
  require(a.src==VK_PIPELINE_STAGE_ALL_COMMANDS_BIT && a.dst==VK_PIPELINE_STAGE_TRANSFER_BIT && b.src==VK_PIPELINE_STAGE_TRANSFER_BIT && b.dst==VK_PIPELINE_STAGE_ALL_COMMANDS_BIT,"copy synchronization stages");
  require(a.b.srcAccessMask==(VK_ACCESS_MEMORY_WRITE_BIT|VK_ACCESS_MEMORY_READ_BIT) && a.b.dstAccessMask==VK_ACCESS_TRANSFER_READ_BIT &&
   b.b.srcAccessMask==VK_ACCESS_TRANSFER_READ_BIT && b.b.dstAccessMask==(VK_ACCESS_MEMORY_WRITE_BIT|VK_ACCESS_MEMORY_READ_BIT),"copy synchronization accesses");
  require(a.b.srcQueueFamilyIndex==VK_QUEUE_FAMILY_IGNORED && a.b.dstQueueFamilyIndex==VK_QUEUE_FAMILY_IGNORED,"no queue ownership change");
 }
 // Synthetic fault sensitivity of the independent barrier oracle.
 auto badBarrier=barriers[2].b;badBarrier.subresourceRange.aspectMask=VK_IMAGE_ASPECT_DEPTH_BIT;
 require(badBarrier.subresourceRange.aspectMask!=(VK_IMAGE_ASPECT_DEPTH_BIT|VK_IMAGE_ASPECT_STENCIL_BIT),"depth-only barrier fault rejected");
 require(observedWrites==4 && copies==6 && submits==2,"fixed CPU model counts");
 dump(std::string(argv[1])+"/header.bin",&header,sizeof(header));dump(std::string(argv[1])+"/records0.bin",records.data(),records.size()*sizeof(JRRecord));
 jr::shutdownCapture(device);
 // Fresh prepared pools keep image-registry identity independent across cases.
 for(unsigned which=0;which<6;which++){
  require(jr::prepareCapture(device,handle<VkPhysicalDevice>(2))==JR_OK,"prepare focused format/bounds case");
  require(JointRecorder_Start(&config,sizeof(config))==JR_OK,"start focused case");
  require(JointRecorder_ArmCapture(20,10)==JR_OK,"arm focused case");
  JointRecorder_Context(20,0);jr::publish(90,0,90);jr::enterJob(90,0);
  jr::vkBegin(cmd,&begin);jr::setOutputWriter(jr::bits(cmd),jr::generation(jr::bits(cmd)));
  auto df=VK_FORMAT_D32_SFLOAT;auto sf=VK_FORMAT_D32_SFLOAT;auto cf=VK_FORMAT_R8G8B8A8_UNORM;
  VkExtent2D ce{2,2},de{2,2},se{2,2};uint64_t expected=0;
  if(which==1){df=VK_FORMAT_D24_UNORM_S8_UINT;sf=VK_FORMAT_D16_UNORM;cf=VK_FORMAT_R16_SFLOAT;de={3,2};expected=8|16|32|64;}
  if(which==2){ce={0,2};de={0,2};se={0,2};expected=128|256|512;}
  if(which==3){ce={0xffffffffu,0xffffffffu};de=ce;expected=1024|2048;}
  if(which==4){se={4096,4096};expected=2048;}
  if(which==5){de={3,2};expected=32;}
  auto oldCopies=copies;auto oldBarriers=barriers.size();
  jr::captureRecord(cmd,device,handle<VkImage>(100),cf,ce,handle<VkImage>(200),df,de,handle<VkImage>(300),sf,se,view,projection,shadow,0,1);
  jr::vkEnd(cmd);submit.pCommandBuffers=&cmd;
  if(which==0){require(jr::submit(queue,1,&submit,fence,1,0,0)==VK_SUCCESS,"D32 baseline submit");jr::fenceWait(0,jr::bits(fence),VK_SUCCESS);}
  require(JointRecorder_Stop()==JR_OK,"stop focused case");
  JRHeader h{};require(JointRecorder_Header(&h,sizeof(h))==JR_OK && !h.overflow,"focused header");
  std::vector<JRRecord> rs(size_t(h.stored[0]));uint64_t n=0;
  require(JointRecorder_Read(0,0,rs.data(),rs.size(),&n)==JR_OK,"focused export");
  unsigned rejected=0;
  for(auto& r:rs)if(r.kind==JR_GAP && r.data[0]==21){
   rejected++;require(r.data[1]==10 && r.data[2]==1 && r.data[3]==expected,"all simultaneous reject bits exact");
   require(r.data[4]==uint64_t(cf) && r.data[5]==uint64_t(df) && r.data[6]==uint64_t(sf),"actual format scalars");
   require(r.data[7]==ce.width && r.data[8]==ce.height && r.data[9]==de.width && r.data[10]==de.height && r.data[11]==se.width && r.data[12]==se.height,"actual extent scalars");
   require(r.command==jr::bits(cmd) && r.commandGeneration && r.job==90 && r.iteration==20,"rejection command/job identity");
   require(r.data[16]==33554432 && r.data[27]==VK_IMAGE_ASPECT_DEPTH_BIT && r.data[28]==0 && r.data[31]==0,"fixed bounded rejection schema");
   if(which==3)require(r.data[13]==UINT64_MAX && r.data[14]==UINT64_MAX,"arithmetic sentinel");
  }
  required=777;memset(&m,0xA5,sizeof(m));auto unchanged=m;
  if(expected){
   require(rejected==1 && copies==oldCopies && barriers.size()==oldBarriers,"rejection emits no copy or barrier");
   require(JointRecorder_Capture(10,&m,sizeof(m),pixels,sizeof(pixels),&required)==JR_UNAVAILABLE && required==777 && !memcmp(&m,&unchanged,sizeof(m)),"rejected output untouched");
  }else{
   require(rejected==0 && copies==oldCopies+3,"D32 baseline retained");
   require(barriers[oldBarriers+2].b.subresourceRange.aspectMask==VK_IMAGE_ASPECT_DEPTH_BIT,"D32 has depth-only barrier");
   require(JointRecorder_Capture(10,&m,sizeof(m),pixels,sizeof(pixels),&required)==JR_OK && required==48 && m.depthBytes==16,"D32 baseline output");
  }
  dump(std::string(argv[1])+"/case"+std::to_string(which)+".records",rs.data(),rs.size()*sizeof(JRRecord));
  jr::shutdownCapture(device);
 }
 printf("PASS CPU-model Vulkan arguments/capture admission/retention checks=%u records=%llu\n",checks,(unsigned long long)total);
 return 0;
}
