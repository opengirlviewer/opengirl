#include "j7_fixture.h"
#include "j7_shader.h"
#include "j7_surface.h"
#include "joint_recorder_internal.h"
#include "../../renderer_api.h"
#include <atomic>
#include <cstring>
namespace {
std::atomic_flag busy=ATOMIC_FLAG_INIT;
struct Guard { bool held=!busy.test_and_set(std::memory_order_acquire); ~Guard(){if(held)busy.clear(std::memory_order_release);} };
bool surface=false;TextureHandle zeroTexture=0;
uint32_t state=0,selectedCase=0;uint64_t action=0;
BufferHandle cvb=0,cib=0,rvb=0,rib=0;MaterialHandle caster=0,receiver=0;
constexpr uint32_t CASTER=310001,RECEIVER=310002;
constexpr uint8_t alphaBytes[]={64,128,192,224,255};
struct Row {float alpha,cutoff;uint8_t tex,mode,pbr,unlit;};
constexpr Row rows[]={
 {.125f,.25f,4,2,1,0},{.25f,.25f,4,2,1,0},{.375f,.25f,4,2,1,0},
 {.625f,.75f,4,2,1,0},{.75f,.75f,4,2,1,0},{.875f,.75f,4,2,1,0},
 {0,1.25f,4,2,1,0},{1,1.25f,4,2,1,0},{0,0,4,2,1,0},
 {.5f,.25f,0,2,1,0},{.5f,.25f,2,2,1,0},{1,.75f,1,2,1,0},{1,.75f,3,2,1,0},
 {.125f,.25f,4,2,1,1},{.25f,.25f,4,2,1,1},{.375f,.25f,4,2,1,1},
 {.625f,.75f,4,2,1,1},{.75f,.75f,4,2,1,1},{.875f,.75f,4,2,1,1},
 {0,1.25f,4,2,1,1},{1,1.25f,4,2,1,1},{0,0,4,2,1,1},
 {.5f,.25f,0,2,1,1},{.5f,.25f,2,2,1,1},{1,.75f,1,2,1,1},{1,.75f,3,2,1,1},
 {0,.5f,4,0,1,0},{0,.5f,4,0,1,1},
 {.25f,.05f,4,2,0,1},{.75f,.05f,4,2,0,1},
 {.25f,.5f,4,1,0,0},{.5f,.5f,4,1,0,0},
 {0,.5f,4,0,1,1},{0,0,4,2,1,1},
 {.25f,.5f,4,0,1,0},{.25f,.25f,4,2,1,0},
 {.002f,.5f,4,1,1,1},{.0039f,.5f,4,1,1,1},{.5f,.5f,4,1,1,1},
 {.002f,.5f,4,1,0,0},{1,.5f,4,0,1,0},{1,.25f,4,2,1,0},{1,.5f,4,0,1,1},{1,0,4,2,1,1}
};
uint32_t floatBits(float v){uint32_t b;memcpy(&b,&v,4);return b;}
void uuid(unsigned i,uint8_t* u){
 const uint8_t bytes[]={0x91,0x92,0x93,0x94,0x95,0x96,0x97,0x98,0,0,0,0,0,0,0,0};
 memcpy(u,bytes,16);u[15]=alphaBytes[i];
}
JRRecord event(uint64_t sub){auto r=jr::record(JR_EXTERNAL);r.data[0]=70;r.data[1]=1;r.data[2]=sub;return r;}
MaterialParams params(const Row& r,TextureHandle t){
 MaterialParams p{};p.baseColor[0]=p.baseColor[1]=p.baseColor[2]=1;p.baseColor[3]=r.alpha;
 p.metallic=0;p.roughness=.5f;p.alphaCutoff=r.cutoff;p.alphaMode=static_cast<AlphaMode>(r.mode);
 p.isPBR=r.pbr;p.fullbright=r.unlit;p.doubleSided=true;p.albedoTexture=t;
 if(r.pbr)p.samplerCodes[0]=107;
 if(!r.pbr && r.unlit)p.emissiveFactor[0]=p.emissiveFactor[1]=p.emissiveFactor[2]=1;
 return p;
}
void vertices(PBRVertex* v,float x,float z,float hx,float hy){
 const float xy[4][2]={{x-hx,-hy},{x+hx,-hy},{x+hx,hy},{x-hx,hy}};
 const float uv[4][2]={{0,1},{1,1},{1,0},{0,0}};
 for(int i=0;i<4;i++){v[i]={};v[i].pos[0]=xy[i][0];v[i].pos[1]=xy[i][1];v[i].pos[2]=z;
 v[i].normal[2]=1;memcpy(v[i].texCoord,uv[i],8);v[i].tangent[0]=v[i].tangent[3]=1;
 memset(v[i].color,255,4);}
}
DrawCommand draw(BufferHandle vb,BufferHandle ib,MaterialHandle m,bool isCaster){
 DrawCommand d{};d.vertexBuffer=vb;d.indexBuffer=ib;d.material=m;d.indexCount=6;d.index32=true;
 d.modelMatrix[0]=d.modelMatrix[5]=d.modelMatrix[10]=d.modelMatrix[15]=1;
 d.worldCenter[0]=isCaster?0:-3;d.worldCenter[2]=isCaster?70:66;d.worldRadius=isCaster?2:9;
 d.renderLayer=(isCaster && (rows[selectedCase].mode==1 || selectedCase>=32))?RenderLayer::Transparent:RenderLayer::Opaque;
 return d;
}
}
static int32_t queue(bool extended){
 Guard g;if(!g.held)return -4;if(state!=0 || !jr::enabled())return -2;state=1;
 surface=extended;
 if(!jr::j7ExportShader() || (surface&&!jr::j7ExportSurface())){state=4;return -5;}
 for(unsigned i=0;i<5;i++){
 uint8_t u[16],rgba[4]={255,255,255,alphaBytes[i]};uuid(i,u);
 auto enter=event(5);enter.data[3]=i;memcpy(&enter.data[5],rgba,4);enter.data[6]=enter.data[7]=1;memcpy(&enter.data[8],u,16);
 uint64_t call=jr::emit(enter);
 bool ok=Renderer_QueueTextureUpload(u,rgba,1,1,4,0,900,true,false);
 auto r=event(1);r.data[17]=call;r.data[3]=i;r.data[4]=ok?1:0;memcpy(&r.data[5],rgba,4);
 r.data[6]=r.data[7]=1;memcpy(&r.data[8],u,16);jr::emit(r);
 if(!ok){state=4;return -5;}
 }
 if(surface){
  uint8_t u[16];uuid(4,u);u[15]=0;uint8_t rgba[4]={0,255,255,255};
  auto e=event(5);e.data[3]=5;memcpy(&e.data[5],rgba,4);e.data[6]=e.data[7]=1;memcpy(&e.data[8],u,16);auto origin=jr::emit(e);
  bool ok=Renderer_QueueTextureUpload(u,rgba,1,1,4,0,900,true,false);
  auto r=event(1);r.data[17]=origin;r.data[3]=5;r.data[4]=ok?1:0;memcpy(&r.data[5],rgba,4);r.data[6]=r.data[7]=1;memcpy(&r.data[8],u,16);jr::emit(r);
  if(!ok){state=4;return -5;}
 }
 return 0;
}
int32_t J7Fixture_Queue(){return queue(false);}
int32_t J7Fixture_QueueSurface(){return queue(true);}
int32_t J7Fixture_Prepare(uint32_t id){
 Guard g;if(!g.held)return -4;if(id>=44 || (id>=32&&!surface))return -1;if(state!=1 || !jr::enabled())return -2;
 TextureHandle textures[5]{};
 for(unsigned i=0;i<5;i++){uint8_t u[16];uuid(i,u);textures[i]=Renderer_LookupTexture(u);if(!textures[i])return -5;}
 if(surface){uint8_t u[16];uuid(4,u);u[15]=0;zeroTexture=Renderer_LookupTexture(u);if(!zeroTexture)return -5;}
 state=4;selectedCase=id;PBRVertex a[4],b[4];vertices(a,0,70,1,1);vertices(b,-3,66,8,4);
 static_assert(sizeof(PBRVertex)==52,"J7 actual vertex ABI");
 const uint32_t indices[6]={0,1,2,0,2,3};
 cvb=Renderer_CreateBuffer(BufferType::Vertex,sizeof(a),a);cib=Renderer_CreateBuffer(BufferType::Index,sizeof(indices),indices);
 rvb=Renderer_CreateBuffer(BufferType::Vertex,sizeof(b),b);rib=Renderer_CreateBuffer(BufferType::Index,sizeof(indices),indices);
 Row white{1,.5f,4,0,1,0};
 auto cp=params(rows[id],textures[rows[id].tex]);
 if(id==34||id==35||id==40||id==41){cp.transmission=true;cp.transmissionFactor=1;cp.hasTransmissionTexture=true;cp.transmissionTexture=zeroTexture;cp.samplerCodes[8]=107;}
 caster=Renderer_CreateMaterial(cp);
 receiver=Renderer_CreateMaterial(params(white,textures[4]));
 auto r=event(2);r.data[3]=id;r.data[4]=caster;r.data[5]=receiver;r.data[6]=cvb;r.data[7]=cib;r.data[8]=rvb;r.data[9]=rib;
 r.data[10]=textures[rows[id].tex];r.data[11]=textures[4];r.data[12]=rows[id].mode;
 r.data[13]=floatBits(rows[id].alpha);r.data[14]=floatBits(rows[id].cutoff);
 r.data[15]=rows[id].pbr;r.data[16]=rows[id].unlit;auto prep=jr::emit(r);
 if(surface){auto x=event(6);x.data[3]=prep;x.data[4]=id;x.data[5]=zeroTexture;x.data[6]=id>=32;x.data[7]=cp.transmission;x.data[8]=floatBits(cp.transmissionFactor);x.data[9]=cp.hasTransmissionTexture;x.data[10]=cp.transmissionTexture;jr::emit(x);}
 if(!cvb||!cib||!rvb||!rib||!caster||!receiver)return -5;
 state=2;return 0;
}
int32_t J7Fixture_Apply(uint32_t includeCaster){
 Guard g;if(!g.held)return -4;if(includeCaster>1)return -1;if(state!=2 || !jr::enabled())return -2;
 auto begin=event(3);begin.data[3]=++action;begin.data[4]=includeCaster;begin.data[5]=selectedCase;
 begin.data[6]=caster;begin.data[7]=receiver;uint64_t origin=jr::emit(begin);
 auto a=draw(cvb,cib,caster,true),b=draw(rvb,rib,receiver,false);
 bool ok=Renderer_SceneAddMultiWithHash(RECEIVER,&b,1,RECEIVER);
 if(includeCaster)ok=Renderer_SceneAddMultiWithHash(CASTER,&a,1,CASTER)&&ok;
 else Renderer_SceneRemove(CASTER);
 auto done=event(4);done.data[3]=origin;done.data[4]=action;done.data[5]=includeCaster;done.data[6]=ok?1:0;
 done.data[7]=CASTER;done.data[8]=RECEIVER;jr::emit(done);
 if(!ok){state=4;return -5;}return 0;
}
