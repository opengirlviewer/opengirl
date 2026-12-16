// Validation-only descendant of638304e4 saturation_fixture.cpp.
// Historical fixture bytes/results are preserved in the source handoff.
#include "scene_object_manager.h"
#include "draw_builder.h"
#include <cstring>
#include <cstdint>
#include <limits>

static uint32_t serial=0;
static void uuid(uint8_t* p,uint64_t n){memset(p,0,16);memcpy(p,&n,8);p[15]=77;}
static void publish(const uint8_t* key,int revision,const uint8_t* texture=nullptr,
                    uint32_t slot=0,bool duplicate=false) {
 uint8_t textures[10][16]{},samplers[10]{};
 float factors[21]={1,1,1,1,0.1f,0.5f,1,1,0,0,0,0,0,1,0,0,
                    std::numeric_limits<float>::infinity(),1,1,1,1.5f};
 float xf[50]{};
 for(unsigned i=0;i<10;++i){xf[i*5+3]=1;xf[i*5+4]=1;}
 factors[4]=(revision&1)?0.2f:0.1f;
 uint8_t coat=0,transmission=0,volume=0;
 if(texture) {
  memcpy(textures[slot],texture,16);
  // Preserve the production packed MR/occlusion coherence contract.
  if(slot==3)memcpy(textures[2],texture,16);
  if(duplicate)memcpy(textures[slot==4?0:4],texture,16);
  if(slot>=5&&slot<=7){coat=1;factors[11]=0.5f;factors[12]=0.25f;}
  if(slot>=8){transmission=1;factors[14]=0.5f;}
  if(slot==9){volume=1;factors[15]=1;}
 }
 scene_set_gltf_material_v2(key,textures[0],textures[1],textures[2],textures[3],
  textures[4],textures[5],textures[6],textures[7],textures[8],textures[9],
  factors,xf,samplers,0,0,0.5f,0,0,coat,transmission,volume);
}
static void object(uint32_t lid,const uint8_t* key,bool texture=false){
 CSceneObject o{};o.localId=lid;o.pcode=9;o.rotW=1;o.scaleX=o.scaleY=o.scaleZ=1;
 uuid(o.fullId,1000000000ull+lid);
 if(texture){o.texIdCount=1;memcpy(o.textureIDs[0],key,16);}
 else{o.renderMaterialCount=1;memcpy(o.renderMaterialUUIDs[0],key,16);}
 scene_insert(&o);
}
static void discardPending(){
 uint32_t ignored[10000],total;
 // One delivery consumes all bounded pending keys, including a saturation latch.
 engine_nr_ready_fan_owners(ignored,10000,&total);
}
// Modes0..10 retain the historical workloads, migrated explicitly to v2.
// New11=4097 material keys;12=4097 texture keys;13=4097 owners;
// 14=4097 reverse expansion;15=4096 reverse expansion;16=4096 texture keys.
// slot controls the retained reference used for reverse expansion; valid0..9.
extern "C" __declspec(dllexport) uint32_t joint_saturation_setup(uint32_t mode,uint32_t slot){
 if(mode>16||slot>9)return 0;
 discardPending();scene_clear();++serial;
 uint64_t base=uint64_t(serial)<<32;
 uint8_t a[16],b[16],control[16];uuid(a,base+1);uuid(b,base+2);uuid(control,base+999999);
 const bool textureKeys=mode==4||mode==5||mode==12||mode==16;
 uint32_t affected=(mode==2||mode==8)?6000:(mode==7?4096:(mode==13?4097:1));
 bool refersB=mode==1||mode==3||mode==4||mode==5||mode==9||mode==10
              ||mode==11||mode==12||mode==14||mode==15||mode==16;
 for(uint32_t i=0;i<affected;i++)object(100000+i,refersB?b:a,textureKeys);
 object(100000+affected,control);
 if(mode==9||mode==14||mode==15){
  const unsigned extra=mode==9?6000:(mode==14?4096:4095);
  for(unsigned i=0;i<extra;i++){uint8_t k[16];uuid(k,base+100+i);publish(k,0,a,slot);}
  publish(b,0,a,slot);
  discardPending();
  engine_nr_push_ready_uuid(a);
 } else if(mode==10||mode==11||mode==16){
  const unsigned extra=mode==11?4096:4095;
  for(unsigned i=0;i<extra;i++){
   uint8_t k[16];uuid(k,base+100+i);
   if(mode==16)engine_nr_push_ready_uuid(k);else publish(k,0);
  }
  if(mode==16)engine_nr_push_ready_uuid(b);else publish(b,0);
 } else if(mode==1||mode==4||mode==12){
  const unsigned extra=mode==12?4096:6000;
  for(unsigned i=0;i<extra;i++){
   uint8_t k[16];uuid(k,base+100+i);
   if(textureKeys)engine_nr_push_ready_uuid(k);else publish(k,0);
  }
  if(textureKeys)engine_nr_push_ready_uuid(b);else publish(b,0);
 } else if(mode==3||mode==5||mode==8){
  for(int i=0;i<10000;i++){if(mode==5)engine_nr_push_ready_uuid(a);else publish(a,i);}
  if(mode!=8){if(mode==5)engine_nr_push_ready_uuid(b);else publish(b,0);}
 } else publish(a,0);
 return affected+1;
}
extern "C" __declspec(dllexport) uint32_t joint_saturation_drain(uint32_t* out,uint32_t cap,uint32_t* total){
 return engine_nr_ready_fan_owners(out,cap,total);
}

// New J5 exact-owner transitions. UUIDs deliberately have eight leading zero bytes.
static uint8_t materialA[16],materialB[16],textureX[16],textureY[16];
static uint32_t bindingSlot=0;
static void zeroPrefixUuid(uint8_t* p,uint64_t n){memset(p,0,16);memcpy(p+8,&n,8);}
extern "C" __declspec(dllexport) uint32_t joint_binding_setup(uint32_t slot){
 if(slot>9)return 0;
 discardPending();scene_clear();bindingSlot=slot;++serial;
 const uint64_t base=uint64_t(serial)<<32;
 uint8_t control[16];
 zeroPrefixUuid(materialA,base+1);zeroPrefixUuid(materialB,base+2);
 zeroPrefixUuid(textureX,base+3);zeroPrefixUuid(textureY,base+4);zeroPrefixUuid(control,base+5);
 object(100000,materialA);object(100001,materialB);object(100002,control);
 publish(materialA,0,textureX,slot,true);publish(materialB,0,textureX,slot);
 discardPending();
 return 3;
}
extern "C" __declspec(dllexport) void joint_binding_step(uint32_t phase){
 switch(phase){
 case 0:engine_nr_push_ready_uuid(textureX);break;
 case 1:publish(materialA,1,textureY,bindingSlot,true);break;
 case 2:engine_nr_push_ready_uuid(textureX);break;
 case 3:engine_nr_push_ready_uuid(textureY);break;
 case 4:publish(materialA,1,textureY,bindingSlot,true);break;
 case 5:scene_remove_gltf_material(materialA);break;
 case 6:engine_nr_push_ready_uuid(textureY);break;
 case 7:engine_nr_push_ready_uuid(textureX);break;
 case 8:scene_remove_gltf_material(materialA);break;
 case 9:publish(materialA,1,textureY,bindingSlot,true);break;
 case 10:engine_nr_push_ready_uuid(textureY);break;
 case 11:scene_remove_gltf_material(materialB);break;
 case 12:engine_nr_push_ready_uuid(textureX);break;
 }
}
