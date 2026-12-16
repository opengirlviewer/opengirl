#include "../../scene_object_manager.h"
static uint8_t schedulerTexture[16]={0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,31};
extern "C" __declspec(dllexport) void scheduler_fixture_bootstrap(float x,float y,float z,float fx,float fy,float fz) {
 callerMutationBarrier();
 CSceneObject obj{};obj.localId=300001;obj.fullId[13]=4;obj.fullId[14]=147;obj.fullId[15]=225;
 obj.pcode=9;obj.rotW=1;obj.scaleX=obj.scaleY=obj.scaleZ=2;
 obj.posX=x+6*fx;obj.posY=y+6*fy;obj.posZ=z+6*fz;
 obj.volume.pathCurve=16;obj.volume.profileCurve=1;obj.volume.pathScaleX=obj.volume.pathScaleY=100;
 obj.faceCount=obj.texIdCount=obj.renderMaterialCount=6;
 for(int i=0;i<6;i++) {
  obj.textureIDs[i][15]=1;obj.faceData[i].teID[15]=1;
  obj.faceData[i].colorR=obj.faceData[i].colorG=obj.faceData[i].colorB=obj.faceData[i].colorA=1;
  obj.faceData[i].scaleS=obj.faceData[i].scaleT=1;
  obj.renderMaterialFaces[i]=i;obj.renderMaterialUUIDs[i][14]=11;obj.renderMaterialUUIDs[i][15]=184;
 }
 scene_insert(&obj);
}
extern "C" __declspec(dllexport) void scheduler_fixture_texture(int action) {
 callerMutationBarrier();
 if(action==1) {Renderer_DestroyTextureByUUID(schedulerTexture);return;}
 uint8_t whiteID[16]{};whiteID[15]=1;
 std::vector<uint8_t> rgba(16*16*4,255);
 if(action==0)Renderer_QueueTextureUpload(whiteID,rgba.data(),16,16,4,0,1,true,false);
 for(size_t i=3;i<rgba.size();i+=4)rgba[i]=64;
 Renderer_QueueTextureUpload(schedulerTexture,rgba.data(),16,16,4,0,1,true,false);
}
extern "C" __declspec(dllexport) int scheduler_fixture_capture(const char* prefix) {
 if(!gEngine)return 0;
 bool ok=gEngine->oracleCaptureDepth(prefix);
 CSceneObject obj{};bool exists=scene_get_object(300001,&obj)!=0;
 FILE* f=fopen((std::string(prefix)+".fixture.json").c_str(),"wb");if(!f)return 0;
 fprintf(f,"{\"root\":300001,\"exists\":%s,\"position_sl\":[%.9g,%.9g,%.9g],\"texture_handle\":%llu}",exists?"true":"false",obj.posX,obj.posY,obj.posZ,(unsigned long long)Renderer_LookupTexture(schedulerTexture));
 fclose(f);return ok?1:0;
}
