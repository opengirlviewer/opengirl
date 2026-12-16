// Actual Owner::start and real ResourceManager handle pools; GPU boundaries are
// replaced by counting stubs. This is CPU allocation-call evidence, not rendering.
#include "../reflection_owner.h"
#include "../reflection_atlas_preflight.h"
#include <cassert>
#include <cstdio>
using namespace rp977;
struct AtlasGrowTest {
 static auto& materials(ResourceManager& r){return r._materialPool;}
 static auto& textures(ResourceManager& r){return r._texturePool;}
};
template<class Tag,typename Tag::type M>struct Access {friend typename Tag::type member(Tag){return M;}};
struct StartTag {
 using type=bool(Owner::*)(VulkanContext&,ResourceManager&,DeferredRenderer&,const SceneUBOData&,const LightBufferData&,VkDescriptorSet,unsigned,const DrawFaces&,const float*,float,bool,bool,const Ticket*,uint64_t);
 friend type member(StartTag);
};
template struct Access<StartTag,&Owner::start>;
static unsigned cubes=0,scenes=0;
bool Cube::init(VulkanContext*,VkRenderPass){++cubes;return true;}
void Cube::cleanup(){}
bool SceneGPU::init(VulkanContext*,ResourceManager*,const DrawFaces&,const SceneUBOData&,const LightBufferData&,VkDescriptorSet,unsigned,const float*,float,bool,bool,bool){++scenes;return false;}
void SceneGPU::cleanup(){}
namespace rp977 {
std::mutex registryMutex;
State registry;
void retainResidentCoverage(const DrawFaces&,uint64_t){}
bool Cube::recordFilterStep(VkCommandBuffer){assert(false);return false;}
void Cube::recordFaces(VkCommandBuffer,const std::function<void(VkCommandBuffer,unsigned)>&){assert(false);}
void SceneGPU::record(VkCommandBuffer,unsigned,DeferredRenderer&,SkySystem&){assert(false);}
}
int main(){
 ResourceManager r;VulkanContext ctx;DeferredRenderer renderer;SceneUBOData scene{};LightBufferData lights{};
 auto& pool=AtlasGrowTest::materials(r);auto& textures=AtlasGrowTest::textures(r);
 auto h=pool.allocate();auto* m=pool.get(h);m->params.isPBR=true;m->staticReflectionSource=true;
 for(auto& d:m->descriptorSet)d=reinterpret_cast<VkDescriptorSet>(1);
 auto original=*m;
 DrawFaces input;input.faces[0].resize(1);input.faces[0][0].material=h;
 AtlasDraw a{};a.base=h;a.sizeX=2;a.sizeY=3;a.addressedFace=0;a.materialFace=0;input.atlas.push_back(a);
 unsigned tests=0;
 auto check=[&](const char* name,bool eligible,unsigned slot=0){
  cubes=scenes=0;Owner owner;const float origin[3]={};
  (owner.*member(StartTag{}))(ctx,r,renderer,scene,lights,reinterpret_cast<VkDescriptorSet>(1),slot,input,origin,512,false,false,nullptr,0);
  assert(cubes==unsigned(eligible)&&scenes==unsigned(eligible));++tests;
  printf("%s cube=%u scene=%u\n",name,cubes,scenes);
 };
 check("supported authored identity",true);
 m->params.uvTransformIsKHR[3]=true;m->params.uvTransform[3].scale[0]=-.63f;
 check("unsupported negative UV",false);
 input.atlas.insert(input.atlas.begin(),a);auto good=pool.allocate();*pool.get(good)=original;
 input.faces[0].push_back(input.faces[0][0]);input.faces[0][1].material=good;
 input.atlas[0].drawIndex=1;input.atlas[0].base=good;
 check("unsupported last mixed",false);
 input.atlas={a};m=pool.get(h);*m=original;check("restored",true);
 a.cell=6;input.atlas={a};check("cell",false);a.cell=0;
 a.sizeX=3;input.atlas={a};check("grid",false);a.sizeX=2;
 a.materialFace=1;input.atlas={a};check("addressed face",false);a.materialFace=0;
 a.cubeFace=6;input.atlas={a};check("cube face",false);a.cubeFace=0;
 a.drawIndex=99;input.atlas={a};check("draw range",false);a.drawIndex=0;
 input.atlas.assign(DrawFaces::MaxAtlasDraws+1,a);check("capacity",false);input.atlas={a};
 input.faces[0][0].material=good;check("material identity",false);input.faces[0][0].material=h;
 m=pool.get(h);m->staticReflectionSource=false;check("source removed",false);*m=original;
 m->params.isPBR=false;check("legacy",false);*m=original;
 m->params.alphaMode=AlphaMode::Blend;check("alpha",false);*m=original;
 m->descRewritePending[0]=true;check("pending current slot",false);check("independent slot",true,1);*m=original;
 m->descriptorSet[0]=VK_NULL_HANDLE;check("missing descriptor",false);*m=original;
 auto texture=textures.allocate();m->params.emissiveTexture=texture;check("live texture",true);
 textures.free(texture);check("stale texture",false);
 auto replacement=textures.allocate();m->params.emissiveTexture=replacement;check("replaced texture",true);
 pool.free(h);check("stale material",false);
 auto fresh=pool.allocate();*pool.get(fresh)=original;input.atlas[0].base=fresh;input.faces[0][0].material=fresh;check("replaced material",true);
 input.atlas.clear();check("no atlas",true);input.faces[0].clear();check("empty sky",true);
 printf("PASS %u real-entry controls; counting stubs stop before Vulkan\n",tests);
}

