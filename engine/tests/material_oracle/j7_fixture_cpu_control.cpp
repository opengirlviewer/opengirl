// Real J7 fixture/shader helper, fake renderer/record sink. Never loads a provider.
#include "../../opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "j7_fixture.h"
#include "j7_shader.h"
#include "joint_recorder_internal.h"
#include "../../renderer_api.h"
#include <windows.h>
#include <vector>
#include <array>
#include <string>
#include <fstream>
#include <iterator>
#include <cstdio>
#include <cstdlib>
#include <cstring>
static std::vector<JRRecord> events;
static std::vector<MaterialParams> materials;
static std::vector<std::vector<unsigned char>> buffers;
static uint64_t handles=100;
static unsigned checks=0,removed=0,draws=0;
static bool active=true,published=false;
static void check(bool v,const char* text){checks++;if(!v){fprintf(stderr,"FAIL %s\n",text);exit(3);}}
namespace jr {
thread_local Context context{};
bool enabled(){return active;}
uint64_t fenceEpoch(uint64_t){return 0;}
JRRecord record(uint64_t kind){JRRecord r{};r.kind=kind;r.valid=context.valid;r.iteration=context.iteration;r.job=context.job;return r;}
uint64_t emit(JRRecord r){check(events.size()<4096,"sink bound");r.eventOrdinal=events.size()+1;r.producer=0;r.threadId=GetCurrentThreadId();LARGE_INTEGER q{};QueryPerformanceCounter(&q);r.clockTicks=q.QuadPart;events.push_back(r);return r.eventOrdinal;}
void gap(uint64_t a,uint64_t b,uint64_t c){auto r=record(JR_GAP);r.data[0]=a;r.data[1]=b;r.data[2]=c;emit(r);}
}
bool Renderer_QueueTextureUpload(const uint8_t u[16],const uint8_t* data,uint32_t w,uint32_t h,uint32_t c,int32_t discard,float dist,bool visible,bool downgrade){
 check(w==1&&h==1&&c==4&&discard==0&&dist==900&&visible&&!downgrade,"actual queue scalar args");
 check(u[0]==0x91&&u[7]==0x98&&u[15]==data[3]&&data[0]==255&&data[1]==255&&data[2]==255,"actual queue UUID/payload");
 if(og_getenv("J7_MOCK_EARLY_PUBLISH")){auto r=jr::record(JR_TEXTURE);r.valid|=JR_V_UUID;r.data[0]=5;r.data[1]=1000+u[15];memcpy(&r.data[3],u,16);jr::emit(r);}
 return true;
}
TextureHandle Renderer_LookupTexture(const uint8_t u[16]){return published?1000+u[15]:0;}
BufferHandle Renderer_CreateBuffer(BufferType,uint32_t size,const void* data){buffers.emplace_back((const unsigned char*)data,(const unsigned char*)data+size);return ++handles;}
MaterialHandle Renderer_CreateMaterial(const MaterialParams& p){materials.push_back(p);return ++handles;}
bool Renderer_SceneAddMultiWithHash(uint32_t id,const DrawCommand* d,uint32_t count,uint32_t hash){
 check(count==1 && hash==id && (id==310001||id==310002),"actual scene identity");
 check(d->index32&&d->indexCount==6&&d->firstIndex==0&&d->firstVertex==0,"actual scene range");
 for(int i=0;i<16;i++)check(d->modelMatrix[i]==((i%5==0)?1.f:0.f),"actual identity transform");
 draws++;return true;
}
void Renderer_SceneRemove(uint32_t id){check(id==310001,"actual removal identity");removed++;}
static std::vector<char> read(const char* p){std::ifstream f(p,std::ios::binary);return std::vector<char>((std::istreambuf_iterator<char>(f)),{});}
int main(int argc,char**argv){
 check(argc==5,"args case vertex fragment output");unsigned id=unsigned(strtoul(argv[1],nullptr,10));check(id<32,"case");
 auto v=read(argv[2]),f=read(argv[3]);check(v.size()>=20 && f.size()>=20,"actual bound SPIRV input");
 VkPipelineShaderStageCreateInfo stages[2]{};stages[0].stage=VK_SHADER_STAGE_VERTEX_BIT;stages[1].stage=VK_SHADER_STAGE_FRAGMENT_BIT;
 stages[0].module=(VkShaderModule)11;stages[1].module=(VkShaderModule)12;stages[0].pName=stages[1].pName="main";
 VkPipelineRasterizationStateCreateInfo rs{};rs.frontFace=VK_FRONT_FACE_CLOCKWISE;rs.depthBiasEnable=1;rs.depthBiasConstantFactor=-1.25f;rs.depthBiasSlopeFactor=-1.5f;
 VkPipelineDepthStencilStateCreateInfo ds{};ds.depthTestEnable=ds.depthWriteEnable=1;ds.depthCompareOp=VK_COMPARE_OP_GREATER;
 VkPipelineMultisampleStateCreateInfo ms{};ms.rasterizationSamples=VK_SAMPLE_COUNT_1_BIT;
 VkGraphicsPipelineCreateInfo ci{};ci.stageCount=2;ci.pStages=stages;ci.pRasterizationState=&rs;ci.pDepthStencilState=&ds;ci.pMultisampleState=&ms;ci.layout=(VkPipelineLayout)22;ci.renderPass=(VkRenderPass)23;
 jr::j7ShadowCreated((VkPipeline)10,ci,stages[0].module,v.data(),v.size(),stages[1].module,f.data(),f.size());
 VkSamplerCreateInfo sc{};sc.addressModeU=sc.addressModeV=VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE;sc.maxAnisotropy=1;
 jr::j7SamplerCreated(107,(VkSampler)107,sc);sc.magFilter=sc.minFilter=VK_FILTER_LINEAR;sc.mipmapMode=VK_SAMPLER_MIPMAP_MODE_LINEAR;sc.addressModeU=sc.addressModeV=VK_SAMPLER_ADDRESS_MODE_REPEAT;
 jr::j7SamplerCreated(0,(VkSampler)108,sc);
 jr::context.valid=JR_V_ITERATION;jr::context.iteration=0;
 check(J7Fixture_Prepare(id)==-2,"prepare before queue");check(J7Fixture_Apply(1)==-2,"apply before setup");
 check(J7Fixture_Queue()==0,"queue normal");check(J7Fixture_Queue()==-2,"duplicate queue");
 check(J7Fixture_Prepare(32)==-1,"case bound");check(J7Fixture_Prepare(id)==-5,"not yet resident");
 check(buffers.empty()&&materials.empty(),"no premature native allocations");
 published=true;
 if(!og_getenv("J7_MOCK_EARLY_PUBLISH"))for(unsigned a: {64u,128u,192u,224u,255u}){
  auto r=jr::record(JR_TEXTURE);r.valid|=JR_V_UUID;r.data[0]=5;r.data[1]=1000+a;
  unsigned char u[16]={0x91,0x92,0x93,0x94,0x95,0x96,0x97,0x98,0,0,0,0,0,0,0,(unsigned char)a};memcpy(&r.data[3],u,16);jr::emit(r);
 }
 check(J7Fixture_Prepare(id)==0,"prepare normal");check(J7Fixture_Prepare(id)==-2,"no repeated allocation");
 check(buffers.size()==4&&materials.size()==2,"bounded resources");
 check(buffers[0].size()==208&&buffers[1].size()==24&&buffers[2].size()==208&&buffers[3].size()==24,"actual mesh ABI bytes");
 for(unsigned b:{0u,2u})for(unsigned i=0;i<4;i++){
  PBRVertex p;memcpy(&p,buffers[b].data()+52*i,52);
  check(p.normal[0]==0&&p.normal[1]==0&&p.normal[2]==1,"normal");
  check(p.color[0]==255&&p.color[1]==255&&p.color[2]==255&&p.color[3]==255,"vertex alpha");
 }
 auto& p=materials[0];check(p.samplerCodes[0]==(id<28?107:0),"sampler code");
 check(p.isPBR==(id<28),"coverage");check(p.fullbright==((id>=13&&id<=25)||id==27||id==28||id==29),"unlit");
 check(J7Fixture_Apply(2)==-1,"include bounds");check(J7Fixture_Apply(1)==0,"on");check(J7Fixture_Apply(0)==0,"off");check(draws==3&&removed==1,"actual scene calls");
 active=false;check(J7Fixture_Apply(1)==-2,"stopped recorder");
 std::string root=argv[4];JRHeader h{};h.version=1;h.bytes=640;h.recordBytes=384;h.producerCount=32;h.capacity=JR_CAPACITY;h.state=2;h.eventCount=events.size();h.recordStorageBytes=JR_RECORD_STORAGE_BYTES;h.captureStorageBytes=JR_CAPTURE_STORAGE_BYTES;h.captureSlots=8;h.captureSlotBytes=JR_CAPTURE_SLOT_BYTES;LARGE_INTEGER hz{};QueryPerformanceFrequency(&hz);h.clockFrequency=hz.QuadPart;h.runId=100+id;h.stored[0]=events.size();
 std::ofstream(root+"/header.bin",std::ios::binary).write((char*)&h,sizeof(h));
 std::ofstream(root+"/records0.bin",std::ios::binary).write((char*)events.data(),events.size()*sizeof(JRRecord));
 for(unsigned i=0;i<4;i++)std::ofstream(root+"/buffer"+std::to_string(i)+".bin",std::ios::binary).write((char*)buffers[i].data(),buffers[i].size());
 printf("{\"case\":%u,\"checks\":%u,\"rows\":%llu,\"scope\":\"real J7 helpers, mock renderer and sink; no GPU\"}\n",id,checks,(unsigned long long)events.size());
}
