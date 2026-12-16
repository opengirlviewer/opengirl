#include "../reflection_selector_specialization.h"
#include <array>
#include <vector>
#include <fstream>
#include <stdexcept>
#include <cstdio>
#include <cstring>
#define VKCHECK(x) do { auto rc=(x); if(rc!=VK_SUCCESS)throw std::runtime_error(#x); } while(0)
#include "pbr_brdf_texture_fixture.h"
struct Slot {float sphere[4];uint32_t flags[4];};
static_assert(sizeof(Slot)==32);
struct Buffer {VkBuffer buffer;VkDeviceMemory memory;void* mapped;};
int main(int argc,char** argv) {try {
 if(argc!=2&&argc!=3)throw std::runtime_error("oracle SPV path required");
 const bool clearcoat=argc==3&&std::strcmp(argv[2],"clearcoat")==0;
 const bool brdf=argc==3&&std::strcmp(argv[2],"brdf")==0;
 if(rp977::fullLocalSelectorRequired(nullptr,nullptr)!=0 || rp977::fullLocalSelectorRequired("0",nullptr)!=0 ||
    rp977::fullLocalSelectorRequired("1",nullptr)!=1 || rp977::fullLocalSelectorRequired(nullptr,"0")!=1 ||
    rp977::fullLocalSelectorRequired("1","1")!=1)throw std::runtime_error("startup policy");
 VkApplicationInfo app{VK_STRUCTURE_TYPE_APPLICATION_INFO};app.apiVersion=VK_API_VERSION_1_2;
 VkInstanceCreateInfo ic{VK_STRUCTURE_TYPE_INSTANCE_CREATE_INFO};ic.pApplicationInfo=&app;VkInstance instance;VKCHECK(vkCreateInstance(&ic,nullptr,&instance));
 uint32_t count=0;VKCHECK(vkEnumeratePhysicalDevices(instance,&count,nullptr));std::vector<VkPhysicalDevice> physical(count);VKCHECK(vkEnumeratePhysicalDevices(instance,&count,physical.data()));
 VkPhysicalDevice gpu=VK_NULL_HANDLE;for(auto p:physical){VkPhysicalDeviceProperties props;vkGetPhysicalDeviceProperties(p,&props);if(props.vendorID==0x10de){gpu=p;std::printf("device=%s\n",props.deviceName);break;}}
 if(!gpu)throw std::runtime_error("NVIDIA device required");
 vkGetPhysicalDeviceQueueFamilyProperties(gpu,&count,nullptr);std::vector<VkQueueFamilyProperties> families(count);vkGetPhysicalDeviceQueueFamilyProperties(gpu,&count,families.data());
 uint32_t family=0;while(family<count && !(families[family].queueFlags&VK_QUEUE_COMPUTE_BIT))++family;if(family==count)throw std::runtime_error("compute queue");
 float priority=1;VkDeviceQueueCreateInfo qi{VK_STRUCTURE_TYPE_DEVICE_QUEUE_CREATE_INFO};qi.queueFamilyIndex=family;qi.queueCount=1;qi.pQueuePriorities=&priority;
 VkDeviceCreateInfo dc{VK_STRUCTURE_TYPE_DEVICE_CREATE_INFO};dc.queueCreateInfoCount=1;dc.pQueueCreateInfos=&qi;VkDevice device;VKCHECK(vkCreateDevice(gpu,&dc,nullptr,&device));VkQueue queue;vkGetDeviceQueue(device,family,0,&queue);
 VkPhysicalDeviceMemoryProperties memories;vkGetPhysicalDeviceMemoryProperties(gpu,&memories);
 auto makeBuffer=[&](VkDeviceSize size,VkBufferUsageFlags usage){Buffer b{};VkBufferCreateInfo bi{VK_STRUCTURE_TYPE_BUFFER_CREATE_INFO};bi.size=size;bi.usage=usage;VKCHECK(vkCreateBuffer(device,&bi,nullptr,&b.buffer));VkMemoryRequirements req;vkGetBufferMemoryRequirements(device,b.buffer,&req);uint32_t type=0;for(;type<memories.memoryTypeCount;++type)if((req.memoryTypeBits&(1u<<type)) && (memories.memoryTypes[type].propertyFlags&(VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT|VK_MEMORY_PROPERTY_HOST_COHERENT_BIT))==(VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT|VK_MEMORY_PROPERTY_HOST_COHERENT_BIT))break;if(type==memories.memoryTypeCount)throw std::runtime_error("host memory");VkMemoryAllocateInfo ai{VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO};ai.allocationSize=req.size;ai.memoryTypeIndex=type;VKCHECK(vkAllocateMemory(device,&ai,nullptr,&b.memory));VKCHECK(vkBindBufferMemory(device,b.buffer,b.memory,0));VKCHECK(vkMapMemory(device,b.memory,0,VK_WHOLE_SIZE,0,&b.mapped));return b;};
 constexpr uint32_t N=9801;Buffer input=makeBuffer(16*sizeof(Slot),VK_BUFFER_USAGE_UNIFORM_BUFFER_BIT),output=makeBuffer(N*2*sizeof(int32_t),VK_BUFFER_USAGE_STORAGE_BUFFER_BIT);
 VkDescriptorSetLayoutBinding bindings[3]={{0,VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER,1,VK_SHADER_STAGE_COMPUTE_BIT,nullptr},{1,VK_DESCRIPTOR_TYPE_STORAGE_BUFFER,1,VK_SHADER_STAGE_COMPUTE_BIT,nullptr},{2,VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER,1,VK_SHADER_STAGE_COMPUTE_BIT,nullptr}};
 VkDescriptorSetLayoutCreateInfo li{VK_STRUCTURE_TYPE_DESCRIPTOR_SET_LAYOUT_CREATE_INFO};li.bindingCount=3;li.pBindings=bindings;VkDescriptorSetLayout layout;VKCHECK(vkCreateDescriptorSetLayout(device,&li,nullptr,&layout));
 VkPipelineLayoutCreateInfo pi{VK_STRUCTURE_TYPE_PIPELINE_LAYOUT_CREATE_INFO};pi.setLayoutCount=1;pi.pSetLayouts=&layout;VkPipelineLayout pipelineLayout;VKCHECK(vkCreatePipelineLayout(device,&pi,nullptr,&pipelineLayout));
 VkDescriptorPoolSize sizes[3]={{VK_DESCRIPTOR_TYPE_UNIFORM_BUFFER,1},{VK_DESCRIPTOR_TYPE_STORAGE_BUFFER,1},{VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER,1}};VkDescriptorPoolCreateInfo dpi{VK_STRUCTURE_TYPE_DESCRIPTOR_POOL_CREATE_INFO};dpi.maxSets=1;dpi.poolSizeCount=3;dpi.pPoolSizes=sizes;VkDescriptorPool pool;VKCHECK(vkCreateDescriptorPool(device,&dpi,nullptr,&pool));
 VkDescriptorSetAllocateInfo dai{VK_STRUCTURE_TYPE_DESCRIPTOR_SET_ALLOCATE_INFO};dai.descriptorPool=pool;dai.descriptorSetCount=1;dai.pSetLayouts=&layout;VkDescriptorSet set;VKCHECK(vkAllocateDescriptorSets(device,&dai,&set));
 VkDescriptorBufferInfo buffers[2]={{input.buffer,0,16*sizeof(Slot)},{output.buffer,0,N*2*sizeof(int32_t)}};VkWriteDescriptorSet writes[2]{};for(int i=0;i<2;++i){writes[i].sType=VK_STRUCTURE_TYPE_WRITE_DESCRIPTOR_SET;writes[i].dstSet=set;writes[i].dstBinding=i;writes[i].descriptorCount=1;writes[i].descriptorType=bindings[i].descriptorType;writes[i].pBufferInfo=&buffers[i];}vkUpdateDescriptorSets(device,2,writes,0,nullptr);
 std::ifstream file(argv[1],std::ios::binary|std::ios::ate);if(!file)throw std::runtime_error("SPV open");size_t bytes=size_t(file.tellg());if(bytes%4)throw std::runtime_error("SPV size");std::vector<uint32_t> code(bytes/4);file.seekg(0);file.read(reinterpret_cast<char*>(code.data()),bytes);
 VkShaderModuleCreateInfo mi{VK_STRUCTURE_TYPE_SHADER_MODULE_CREATE_INFO};mi.codeSize=bytes;mi.pCode=code.data();VkShaderModule module;VKCHECK(vkCreateShaderModule(device,&mi,nullptr,&module));
 VkPipeline pipelines[2];for(uint32_t mode=0;mode<2;++mode){VkSpecializationMapEntry entry{clearcoat?32u:31u,0,4};VkSpecializationInfo spec{1,&entry,4,&mode};VkComputePipelineCreateInfo ci{VK_STRUCTURE_TYPE_COMPUTE_PIPELINE_CREATE_INFO};ci.stage.sType=VK_STRUCTURE_TYPE_PIPELINE_SHADER_STAGE_CREATE_INFO;ci.stage.stage=VK_SHADER_STAGE_COMPUTE_BIT;ci.stage.module=module;ci.stage.pName="main";ci.stage.pSpecializationInfo=&spec;ci.layout=pipelineLayout;VKCHECK(vkCreateComputePipelines(device,VK_NULL_HANDLE,1,&ci,nullptr,&pipelines[mode]));}
 VkCommandPoolCreateInfo cp{VK_STRUCTURE_TYPE_COMMAND_POOL_CREATE_INFO};cp.queueFamilyIndex=family;cp.flags=VK_COMMAND_POOL_CREATE_RESET_COMMAND_BUFFER_BIT;VkCommandPool commands;VKCHECK(vkCreateCommandPool(device,&cp,nullptr,&commands));VkCommandBufferAllocateInfo ca{VK_STRUCTURE_TYPE_COMMAND_BUFFER_ALLOCATE_INFO};ca.commandPool=commands;ca.level=VK_COMMAND_BUFFER_LEVEL_PRIMARY;ca.commandBufferCount=1;VkCommandBuffer command;VKCHECK(vkAllocateCommandBuffers(device,&ca,&command));
 auto brdfTexture=makeBrdfTextureFixture(device,gpu,command,queue,set);
 uint64_t checks=0,negative=0;
 for(int scenario=0;scenario<9;++scenario){std::array<Slot,16> slots{};uint32_t mode=clearcoat?(scenario==8?1u:uint32_t(scenario%2)):(scenario==0||scenario==8?0u:1u);
  auto sphere=[&](int i,float x,float y,float z,float r,uint32_t flags=1){slots[i]={{x,y,z,r},{0,0,flags,0}};};
  if(scenario==2)sphere(0,0,0,0,4);
  if(scenario==3)sphere(15,4,2,-1,6);
  if(scenario==4){sphere(2,-2,0,0,8);sphere(7,2,0,0,8);}
  if(scenario==5){sphere(0,0,0,0,100,0);sphere(4,0,0,0,0);sphere(9,0,0,0,-5);}
  if(scenario==6)for(int i=0;i<16;++i)sphere(i,float(i*2-15),float(i%3-1),0,float(i%4+1));
  if(scenario==7)sphere(11,0,0,0,5);
  if(scenario==8)sphere(0,0,0,0,100); // NEGCTL breaks the default-OFF invariant.
  if(clearcoat||brdf)slots[0].flags[0]=uint32_t(scenario);
  std::memcpy(input.mapped,slots.data(),sizeof(slots));std::memset(output.mapped,0x7f,N*8);
  VKCHECK(vkResetCommandBuffer(command,0));VkCommandBufferBeginInfo begin{VK_STRUCTURE_TYPE_COMMAND_BUFFER_BEGIN_INFO};VKCHECK(vkBeginCommandBuffer(command,&begin));vkCmdBindPipeline(command,VK_PIPELINE_BIND_POINT_COMPUTE,pipelines[mode]);vkCmdBindDescriptorSets(command,VK_PIPELINE_BIND_POINT_COMPUTE,pipelineLayout,0,1,&set,0,nullptr);vkCmdDispatch(command,(N+63)/64,1,1);
  VkMemoryBarrier barrier{VK_STRUCTURE_TYPE_MEMORY_BARRIER};barrier.srcAccessMask=VK_ACCESS_SHADER_WRITE_BIT;barrier.dstAccessMask=VK_ACCESS_HOST_READ_BIT;vkCmdPipelineBarrier(command,VK_PIPELINE_STAGE_COMPUTE_SHADER_BIT,VK_PIPELINE_STAGE_HOST_BIT,0,1,&barrier,0,nullptr,0,nullptr);VKCHECK(vkEndCommandBuffer(command));VkSubmitInfo submit{VK_STRUCTURE_TYPE_SUBMIT_INFO};submit.commandBufferCount=1;submit.pCommandBuffers=&command;VKCHECK(vkQueueSubmit(queue,1,&submit,VK_NULL_HANDLE));VKCHECK(vkQueueWaitIdle(queue));
  auto values=static_cast<int32_t*>(output.mapped);
  for(uint32_t i=0;i<N;++i){if(clearcoat||brdf){if(values[2*i+1]!=0)throw std::runtime_error("clearcoat reference status");if(scenario==8)negative+=values[2*i]!=0;else{if(values[2*i]!=0)throw std::runtime_error("clearcoat exact channel mismatch");checks+=brdf?2:12;}continue;}int selected=-1,hits=0;int x=int(i%33)-16,y=int((i/33)%33)-16,z=int(i/1089)-4;for(int j=0;j<16;++j){const auto& s=slots[j];float dx=x-s.sphere[0],dy=y-s.sphere[1],dz=z-s.sphere[2],r=s.sphere[3];if(s.flags[2]==1 && r>0 && dx*dx+dy*dy+dz*dz<r*r){++hits;selected=j;}}if(hits!=1)selected=-1;if(values[2*i+1]!=selected)throw std::runtime_error("GPU reference/CPU mismatch");if(scenario==8){negative+=values[2*i]!=selected;}else {if(values[2*i]!=selected)throw std::runtime_error("specialized selector mismatch");checks+=2;}}
 }
 if(negative!=N)throw std::runtime_error("NEGCTL failed to fire");
 std::printf("PASS exact GPU oracle checks=%llu NEGCTL=%llu/%u (selector invariant or clearcoat factor violation)\n",static_cast<unsigned long long>(checks),static_cast<unsigned long long>(negative),N);
 vkDestroyCommandPool(device,commands,nullptr);for(auto p:pipelines)vkDestroyPipeline(device,p,nullptr);vkDestroyShaderModule(device,module,nullptr);vkDestroyDescriptorPool(device,pool,nullptr);vkDestroyPipelineLayout(device,pipelineLayout,nullptr);vkDestroyDescriptorSetLayout(device,layout,nullptr);for(auto b:{input,output}){vkUnmapMemory(device,b.memory);vkDestroyBuffer(device,b.buffer,nullptr);vkFreeMemory(device,b.memory,nullptr);}brdfTexture.destroy();vkDestroyDevice(device,nullptr);vkDestroyInstance(instance,nullptr);return 0;
 }catch(const std::exception& e){std::fprintf(stderr,"FAIL %s\n",e.what());return 1;}}
