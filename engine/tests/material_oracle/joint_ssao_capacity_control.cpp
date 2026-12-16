// Capacity proposal using actual helpers; fake Vulkan/model parents, not a connected run.
#define main historical_observer_main
#include "joint_resource_observation_control.cpp"
#undef main
extern "C" VKAPI_ATTR void VKAPI_CALL vkCmdDispatch(VkCommandBuffer,uint32_t,uint32_t,uint32_t){}
void proposedPrelude(){
 using namespace jr;
 ResourcePreludeScope scope(1); // capacity model; proposed new named scope5 is not implemented
 resourcePreludeMemoryType(0,VK_MEMORY_PROPERTY_DEVICE_LOCAL_BIT); // noise image
 resourcePreludeMemoryType(1,VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT|VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
 auto b=h<VkBuffer>(7001);auto m=h<VkDeviceMemory>(7002);
 resourcePreludeMemory(b,m,64,1,0);void* mapped=nullptr;
 auto start=calls;check(resourcePreludeMap({},m,0,64,0,&mapped)==VK_SUCCESS && calls==start+1,"map forwards once");
 for(unsigned i=0;i<64;i++)static_cast<unsigned char*>(mapped)[i]=static_cast<unsigned char>(i^0xa5);
 resourcePreludeUpload(b,m,0,64,mapped);resourcePreludeUnmap({},m);
 for(unsigned i=0;i<3;i++){
  auto cmd=h<VkCommandBuffer>(8000+i);VkCommandBufferBeginInfo bi{};bi.flags=1;resourcePreludeBegin(cmd,&bi,VK_SUCCESS);
  if(i==1){VkBufferImageCopy copy{};copy.imageSubresource={VK_IMAGE_ASPECT_COLOR_BIT,0,0,1};copy.imageExtent={4,4,1};
   auto before=calls;resourcePreludeCopy(cmd,b,h<VkImage>(9000),VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL,1,&copy);check(calls==before+1,"copy forwards once");
  }else{VkImageMemoryBarrier barrier{};barrier.image=h<VkImage>(9000);barrier.subresourceRange={VK_IMAGE_ASPECT_COLOR_BIT,0,1,0,1};barrier.oldLayout=i?VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL:VK_IMAGE_LAYOUT_UNDEFINED;barrier.newLayout=i?VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL:VK_IMAGE_LAYOUT_TRANSFER_DST_OPTIMAL;
   barrier.srcQueueFamilyIndex=barrier.dstQueueFamilyIndex=VK_QUEUE_FAMILY_IGNORED;
   resourcePreludeBarrier(cmd,VK_PIPELINE_STAGE_TRANSFER_BIT,VK_PIPELINE_STAGE_FRAGMENT_SHADER_BIT,0,0,nullptr,0,nullptr,1,&barrier);}
  resourcePreludeEnd(cmd,VK_SUCCESS);VkSubmitInfo si{};si.commandBufferCount=1;si.pCommandBuffers=&cmd;
  resourcePreludeSubmit(h<VkQueue>(71),1,&si,{},VK_SUCCESS);resourcePreludeIdle(h<VkQueue>(71),VK_SUCCESS);
 }
 VkSubpassDependency dep{};VkRenderPassCreateInfo ci{};ci.dependencyCount=1;ci.pDependencies=&dep;
 resourcePreludeRenderPass(h<VkRenderPass>(71),&ci);resourcePreludeRenderPass(h<VkRenderPass>(72),&ci);
}
int main(int argc,char**argv){
 using namespace jr;check(argc==2,"fresh output");
 check(RESOURCE_PRELUDE_CAPACITY==640 && RESOURCE_OBJECT_CAPACITY==1024,"unchanged capacities");
 check(resourcePreludeBytes()==251944 && objectStorageBytes()==249712,"unchanged storage");
 fresh();proposedPrelude();check(total==27 && commandTotal==3 && !failures,"proposed noise plus pass dependencies exactly27 records");
 unsigned counts[26]{};for(unsigned i=0;i<total;i++)counts[entries[i].r.data[2]]++;
 check(counts[3]==3 && counts[4]==3 && counts[5]==3 && counts[6]==3 && counts[9]==2 && counts[10]==1,"three actual command/copy/barrier/submit/completion groups");
 check(counts[8]==1 && counts[20]==1 && counts[21]==1 && counts[23]==2 && counts[24]==2,"upload map/unmap and both dependency tables retained");
 fresh();for(unsigned i=0;i<619;i++){auto r=row(19);put(r);}auto saved=entries[618].r;
 proposedPrelude();check(total==646 && (failures.load()&(1ull<<25)),"retained619 plus27 exceeds640 explicitly");
 check(!memcmp(&saved,&entries[618].r,sizeof(saved)) && entries[639].ready,"no recycling or overwrite of baseline");
 FILE*f=fopen(argv[1],"wb");check(f!=nullptr,"fresh raw file");for(unsigned i=0;i<640;i++)fwrite(&entries[i].r,sizeof(JRRecord),1,f);fclose(f);
 // Model parent identities, actual allocation/write wrappers and immutable table.
 fresh();uint64_t w[16]{};w[0]=111;w[1]=~0ull;add(13,w,true);w[1]=0;w[0]=222;add(3,w,true);w[0]=333;add(10,w,true);
 for(unsigned i=3;i<694;i++){uint64_t filler[16]{10000+i};add(1,filler,true);}
 VkDescriptorSetLayout layout=h<VkDescriptorSetLayout>(111);VkDescriptorSet sets[2]{};
 VkDescriptorSetAllocateInfo ai{};ai.descriptorPool=h<VkDescriptorPool>(444);ai.descriptorSetCount=1;ai.pSetLayouts=&layout;
 objectAllocateSets({},&ai,&sets[0]);objectAllocateSets({},&ai,&sets[1]);
 check(!failures && accepted[8]==2,"valid model layout header and both actual allocations");
 unsigned acceptedBefore=unsigned(accepted[5].load()),failedFrame=0;
 for(unsigned frame=1;frame<=87;frame++){
  VkDescriptorImageInfo image{h<VkSampler>(333),h<VkImageView>(222),VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL};
  VkWriteDescriptorSet wr[3]{};for(unsigned i=0;i<3;i++){wr[i].dstSet=sets[0];wr[i].dstBinding=i;wr[i].descriptorCount=1;wr[i].descriptorType=VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER;wr[i].pImageInfo=&image;}
  objectDescriptors({},3,wr,0,nullptr);
  for(unsigned i=0;i<2;i++){wr[i].dstSet=sets[1];wr[i].dstBinding=i;}
  objectDescriptors({},2,wr,0,nullptr);
  if(failures.load()){failedFrame=frame;break;}
 }
 check(failedFrame==66 && accepted[5]-acceptedBefore==328 && (failures.load()&2),"actual equal descriptor writes exhaust remaining328 slots at frame66");
 check(accepted[8]==2 && attempts[5]==330,"both allocations plus actual five writes per frame");
 printf("PASS SSAO capacity proposal %u; no runtime/content acceptance\n",checks);
}
