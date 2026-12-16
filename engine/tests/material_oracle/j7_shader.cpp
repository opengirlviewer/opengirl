#include "j7_shader.h"
#include "joint_recorder_internal.h"
#include <atomic>
#include <cstring>
#include <windows.h>
namespace {
struct Stored {
 std::atomic<uint64_t> state{0};
 uint64_t pipeline=0,layout=0,renderpass=0,modules[2]{},size[2]{},origin=0,thread=0;
 uint64_t fields[16]{};
 unsigned char code[2][32768]{};
};
Stored stored;
struct Sampler {std::atomic<uint64_t> state{0};uint64_t words[24]{};};
Sampler samplers[2];
static_assert(sizeof(stored)+sizeof(samplers)<=66560,"J7 bounded pre-Start shader storage");
uint64_t fb(float v){uint32_t x;memcpy(&x,&v,4);return x;}
}
namespace jr {
void j7ShadowCreated(VkPipeline pipeline,const VkGraphicsPipelineCreateInfo& ci,
 VkShaderModule v,const void* vb,size_t vs,VkShaderModule f,const void* fb_,size_t fs){
 uint64_t zero=0;
 if(!stored.state.compare_exchange_strong(zero,1)){stored.state.store(3);return;}
 bool ok=pipeline && v && f && vb && fb_ && vs>=20 && fs>=20 && vs<=32768 && fs<=32768 && vs%4==0 && fs%4==0;
 ok=ok && ci.stageCount==2 && ci.pStages && !ci.pNext && ci.pRasterizationState && ci.pDepthStencilState && ci.pMultisampleState;
 if(ok){
  auto& a=ci.pStages[0];auto& b=ci.pStages[1];
  ok=!a.pNext&&!b.pNext&&!a.pSpecializationInfo&&!b.pSpecializationInfo &&
   a.stage==VK_SHADER_STAGE_VERTEX_BIT && b.stage==VK_SHADER_STAGE_FRAGMENT_BIT &&
   a.module==v && b.module==f && a.pName && b.pName && strcmp(a.pName,"main")==0 && strcmp(b.pName,"main")==0;
 }
 if(!ok){stored.state.store(3,std::memory_order_release);return;}
 LARGE_INTEGER qpc{};QueryPerformanceCounter(&qpc);stored.origin=uint64_t(qpc.QuadPart);stored.thread=GetCurrentThreadId();
 stored.pipeline=bits(pipeline);stored.layout=bits(ci.layout);stored.renderpass=bits(ci.renderPass);
 stored.modules[0]=bits(v);stored.modules[1]=bits(f);stored.size[0]=vs;stored.size[1]=fs;
 memcpy(stored.code[0],vb,vs);memcpy(stored.code[1],fb_,fs);
 auto& rs=*ci.pRasterizationState;auto& ds=*ci.pDepthStencilState;auto& ms=*ci.pMultisampleState;
 auto* d=stored.fields;d[0]=rs.frontFace;d[1]=rs.cullMode;d[2]=rs.depthBiasEnable;
 d[3]=fb(rs.depthBiasConstantFactor);d[4]=fb(rs.depthBiasSlopeFactor);d[5]=fb(rs.depthBiasClamp);
 d[6]=ds.depthTestEnable;d[7]=ds.depthWriteEnable;d[8]=ds.depthCompareOp;d[9]=ms.rasterizationSamples;
 d[10]=ci.subpass;d[11]=rs.rasterizerDiscardEnable;
 if(rs.pNext||ds.pNext||ms.pNext){stored.state.store(3,std::memory_order_release);return;}
 stored.state.store(2,std::memory_order_release);
}
void j7SamplerCreated(uint32_t code,VkSampler sampler,const VkSamplerCreateInfo& ci){
 if(code!=0 && code!=107)return;
 auto& s=samplers[code==0?0:1];uint64_t zero=0;
 if(!s.state.compare_exchange_strong(zero,1)){s.state.store(3);return;}
 if(!sampler || ci.pNext){s.state.store(3);return;}
 auto* d=s.words;d[0]=code;d[1]=bits(sampler);d[2]=ci.magFilter;d[3]=ci.minFilter;d[4]=ci.mipmapMode;
 d[5]=ci.addressModeU;d[6]=ci.addressModeV;d[7]=ci.addressModeW;d[8]=ci.anisotropyEnable;
 d[9]=fb(ci.maxAnisotropy);d[10]=fb(ci.minLod);d[11]=fb(ci.maxLod);d[12]=ci.compareEnable;
 d[13]=ci.compareOp;d[14]=ci.unnormalizedCoordinates;d[15]=fb(ci.mipLodBias);d[16]=ci.borderColor;
 LARGE_INTEGER qpc{};QueryPerformanceCounter(&qpc);d[17]=uint64_t(qpc.QuadPart);d[18]=GetCurrentThreadId();
 s.state.store(2,std::memory_order_release);
}
bool j7ExportShader(){
 if(!enabled() || stored.state.load(std::memory_order_acquire)!=2){if(enabled())gap(90,1);return false;}
 for(auto& s:samplers){if(s.state.load(std::memory_order_acquire)!=2){gap(90,2);return false;}
 auto r=record(JR_EXTERNAL);r.data[0]=71;r.data[1]=1;r.data[2]=3;memcpy(&r.data[3],s.words,sizeof(s.words));if(!emit(r))return false;}
 auto r=record(JR_EXTERNAL);r.data[0]=71;r.data[1]=1;r.data[2]=1;
 r.data[3]=stored.pipeline;r.data[4]=stored.layout;r.data[5]=stored.renderpass;
 r.data[6]=stored.origin;r.data[7]=stored.thread;memcpy(&r.data[8],stored.fields,sizeof(stored.fields));
 auto id=emit(r);if(!id)return false;
 for(unsigned s=0;s<2;s++)for(size_t off=0;off<stored.size[s];off+=176){
  auto c=record(JR_EXTERNAL);c.data[0]=71;c.data[1]=1;c.data[2]=2;c.data[3]=id;
  c.data[4]=stored.pipeline;c.data[5]=stored.modules[s];c.data[6]=s==0?1:16;
  c.data[7]=stored.size[s];c.data[8]=off;c.data[9]=stored.size[s]-off<176?stored.size[s]-off:176;
  memcpy(&c.data[10],stored.code[s]+off,c.data[9]);if(!emit(c))return false;
 }
 return true;
}
}
