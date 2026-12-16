#include "j7_surface.h"
#include "joint_recorder_internal.h"
#include <atomic>
#include <cstring>
#include <windows.h>
namespace {
struct Stored {
 std::atomic<unsigned> state{0};
 uint64_t pipeline=0,layout=0,rp=0,thread=0,qpc=0,module[2]{},size[2]{},fields[16]{},blend[6][8]{};
 unsigned char code[2][65536]{};
};
Stored slots[2];
static_assert(sizeof(slots)<=264192,"fixed surface pre-Start registry bound");
uint64_t fb(float f){uint32_t b;memcpy(&b,&f,4);return b;}
}
namespace jr {
void j7SurfaceCreated(unsigned route,VkPipeline pipe,const VkGraphicsPipelineCreateInfo& ci,VkShaderModule v,const void* vb,size_t vs,VkShaderModule f,const void* fs,size_t fn){
 if(route<1||route>2)return;
 auto& s=slots[route-1];unsigned zero=0;
 if(!s.state.compare_exchange_strong(zero,1)){s.state.store(3,std::memory_order_release);return;}
 bool ok=pipe&&ci.layout&&ci.renderPass&&v&&f&&vb&&fs&&vs>=20&&fn>=20&&vs<=65536&&fn<=65536&&vs%4==0&&fn%4==0;
 ok=ok&&!ci.pNext&&ci.stageCount==2&&ci.pStages&&ci.pRasterizationState&&ci.pDepthStencilState&&ci.pMultisampleState&&ci.pColorBlendState;
 if(ok)for(unsigned i=0;i<2;i++){auto& a=ci.pStages[i];ok=ok&&!a.pNext&&!a.pSpecializationInfo&&a.pName&&strcmp(a.pName,"main")==0&&a.stage==(i?16:1)&&a.module==(i?f:v);}
 if(ok){
  auto& rs=*ci.pRasterizationState;auto& ds=*ci.pDepthStencilState;auto& ms=*ci.pMultisampleState;auto& bs=*ci.pColorBlendState;
  ok=!rs.pNext&&!ds.pNext&&!ms.pNext&&!bs.pNext&&bs.pAttachments&&bs.attachmentCount>0&&bs.attachmentCount<=6&&!bs.logicOpEnable;
  ok=ok&&rs.cullMode==0&&!rs.rasterizerDiscardEnable&&!ds.stencilTestEnable&&!ds.depthBoundsTestEnable&&!ms.sampleShadingEnable&&!ms.alphaToCoverageEnable&&!ms.alphaToOneEnable&&!ms.pSampleMask;
  if(ok){
   auto* d=s.fields;d[0]=rs.frontFace;d[1]=rs.cullMode;d[2]=ds.depthTestEnable;d[3]=ds.depthWriteEnable;d[4]=ds.depthCompareOp;d[5]=ms.rasterizationSamples;d[6]=ci.subpass;d[7]=bs.attachmentCount;
   d[8]=rs.depthBiasEnable;d[9]=fb(rs.depthBiasConstantFactor);d[10]=fb(rs.depthBiasSlopeFactor);d[11]=fb(rs.depthBiasClamp);d[12]=rs.polygonMode;d[13]=ci.flags;
   for(unsigned j=0;j<bs.attachmentCount;j++){auto& a=bs.pAttachments[j];uint64_t w[8]={a.blendEnable,a.srcColorBlendFactor,a.dstColorBlendFactor,a.colorBlendOp,a.srcAlphaBlendFactor,a.dstAlphaBlendFactor,a.alphaBlendOp,a.colorWriteMask};memcpy(s.blend[j],w,sizeof(w));}
  }
 }
 if(!ok){s.state.store(3,std::memory_order_release);return;}
 s.pipeline=bits(pipe);s.layout=bits(ci.layout);s.rp=bits(ci.renderPass);s.module[0]=bits(v);s.module[1]=bits(f);s.size[0]=vs;s.size[1]=fn;
 memcpy(s.code[0],vb,vs);memcpy(s.code[1],fs,fn);s.thread=GetCurrentThreadId();LARGE_INTEGER q{};QueryPerformanceCounter(&q);s.qpc=q.QuadPart;
 // A duplicate/contended registration may have invalidated this slot while writing.
 unsigned writing=1;s.state.compare_exchange_strong(writing,2,std::memory_order_release);
}
bool j7ExportSurface(){
 if(!enabled())return false;
 for(auto& s:slots)if(s.state.load(std::memory_order_acquire)!=2){gap(95,1);return false;}
 for(unsigned route=1;route<=2;route++){
  auto& s=slots[route-1];
  // Freeze successful immutable registry while copying. Contention is unavailable.
  unsigned ready=2;if(!s.state.compare_exchange_strong(ready,4)){gap(95,2,route);return false;}
  auto r=record(JR_EXTERNAL);r.data[0]=75;r.data[1]=1;r.data[2]=1;r.data[3]=route;
  r.data[4]=s.pipeline;r.data[5]=s.layout;r.data[6]=s.rp;r.data[7]=s.thread;r.data[8]=s.qpc;memcpy(&r.data[9],s.fields,sizeof(s.fields));
  auto id=emit(r);bool ok=id!=0;
  for(unsigned a=0;ok&&a<s.fields[7];a++){auto b=record(JR_EXTERNAL);b.data[0]=75;b.data[1]=1;b.data[2]=3;b.data[3]=id;b.data[4]=s.pipeline;b.data[5]=a;memcpy(&b.data[6],s.blend[a],64);ok=emit(b)!=0;}
  for(unsigned stage=0;ok&&stage<2;stage++)for(size_t off=0;ok&&off<s.size[stage];off+=176){
   auto c=record(JR_EXTERNAL);c.data[0]=75;c.data[1]=1;c.data[2]=2;c.data[3]=id;c.data[4]=s.pipeline;c.data[5]=s.module[stage];c.data[6]=stage?16:1;
   c.data[7]=s.size[stage];c.data[8]=off;c.data[9]=s.size[stage]-off<176?s.size[stage]-off:176;memcpy(&c.data[10],s.code[stage]+off,c.data[9]);ok=emit(c)!=0;
  }
  unsigned reading=4;if(!s.state.compare_exchange_strong(reading,2)){gap(95,3,route);return false;}
  if(!ok)return false;
 }
 return true;
}
}
