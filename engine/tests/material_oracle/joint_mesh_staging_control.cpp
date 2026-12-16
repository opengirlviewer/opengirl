// Actual registry/copy/barrier helpers, fake Vulkan; no provider or GPU execution.
#define main retained_queued_control_main
#include "joint_queued_content_control.cpp"
#undef main
#include "joint_transform.h"
extern "C" VKAPI_ATTR void VKAPI_CALL vkCmdDispatch(VkCommandBuffer,uint32_t,uint32_t,uint32_t){++calls;}
int main(int argc,char** argv){
 using namespace jr;check(argc==2,"fresh output path");reset();
 VkBufferCreateInfo ci{};ci.size=(1ull<<33);ci.usage=VK_BUFFER_USAGE_TRANSFER_SRC_BIT|VK_BUFFER_USAGE_TRANSFER_DST_BIT|VK_BUFFER_USAGE_VERTEX_BUFFER_BIT|VK_BUFFER_USAGE_INDEX_BUFFER_BIT;
 VkBuffer src{},dst{};objectCreateBuffer({},&ci,nullptr,&src);objectCreateBuffer({},&ci,nullptr,&dst);
 check(used==0,"pre-start definitions retained without stream writes");
 VkBufferCopy copies[2]={{16,(1ull<<32)+32,72},{88,(1ull<<32)+104,52}};
 auto n=calls;objectBufferCopy(h<VkCommandBuffer>(99),src,dst,2,copies);
 check(calls==n+1 && used==0,"disabled observer forwards copy once");
 on=true;epoch=1;context.valid=JR_V_JOB|JR_V_SLOT;context.job=0;context.slot=1;
 n=calls;objectBufferCopy(h<VkCommandBuffer>(99),src,dst,2,copies);
 check(calls==n+1 && used==2,"actual two-region copy forwards once and records both");
 for(unsigned i=0;i<2;i++){
  const auto& r=rows[i];check(r.data[0]==2 && r.data[1]==18,"mesh copy namespace");
  check(r.command==99 && r.commandGeneration==900 && r.job==0 && r.slot==1,"actual command generation zero-job owner");
  check(r.data[2]==bits(src)&&r.data[3]==bits(dst)&&r.data[4]==copies[i].srcOffset&&r.data[5]==copies[i].dstOffset&&r.data[6]==copies[i].size,"full 64-bit copy arguments");
 }
 VkMemoryBarrier b{};b.srcAccessMask=VK_ACCESS_TRANSFER_WRITE_BIT;b.dstAccessMask=VK_ACCESS_VERTEX_ATTRIBUTE_READ_BIT|VK_ACCESS_INDEX_READ_BIT;
 vkCmdPipelineBarrier(h<VkCommandBuffer>(99),VK_PIPELINE_STAGE_TRANSFER_BIT,VK_PIPELINE_STAGE_VERTEX_INPUT_BIT,0,1,&b,0,nullptr,0,nullptr);
 transformBarrier(h<VkCommandBuffer>(99),VK_PIPELINE_STAGE_TRANSFER_BIT,VK_PIPELINE_STAGE_VERTEX_INPUT_BIT,b);
 check(rows[used-1].data[1]==4 && rows[used-1].data[2]==4096 && rows[used-1].data[3]==4 && rows[used-1].data[4]==4096 && rows[used-1].data[5]==6,"actual barrier fields");
 auto first=rows[0].eventOrdinal;objectBufferCopy(h<VkCommandBuffer>(99),src,dst,2,copies);check(rows[used-2].eventOrdinal>first,"equal repeated copy retains distinct identity");
 auto gen=id(find(1,bits(src)));objectDestroyBuffer({},src,nullptr);check(!find(1,bits(src))->live.load(),"actual destruction retires source");
 handle=bits(src)-1;objectCreateBuffer({},&ci,nullptr,&src);check(id(find(1,bits(src)))!=gen,"reused raw handle has new generation");
 transformBarrier(h<VkCommandBuffer>(98),4096,4,b);check(rows[used-1].kind==JR_GAP,"unknown command explicitly gaps");
 FILE* f=fopen(argv[1],"wb");check(f!=nullptr,"open fresh raw records");auto count=used;check(fwrite(rows,sizeof(JRRecord),count,f)==count,"complete raw records");fclose(f);
 printf("PASS mesh helper %u checks; fake Vulkan only\n",checks);return 0;
}
