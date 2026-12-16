#include "../reflection_atlas_key.h"
#include "../texture_atlas_material.h"
#include "../reflection_probe_state.h"
#include <cassert>
#include <map>
#include <cstdio>
using namespace rp977;
int main(){
 struct Row {uint8_t uuid[16]{};uint32_t localId=44;uint64_t revision=1;int32_t face=0;uint32_t sizeX=2,sizeY=3,frameIndex=2;} row;
 row.uuid[0]=7;
 auto life=[](const Row& r,uint64_t epoch=1){uint64_t h=1469598103934665603ull;atlasLife(h,epoch,r);return h;};
 auto originalRow=row;const auto l=life(row);
 row.frameIndex=5;assert(life(row)==l); // phase coalesces, not lifetime reset
 row.sizeX=4;row.sizeY=2;assert(life(row)!=l);row=originalRow;
 row.face=-1;assert(life(row)!=l);row=originalRow;
 row.revision++;assert(life(row)!=l);row=originalRow;
 row.uuid[0]++;assert(life(row)!=l);row=originalRow;
 row.localId++;assert(life(row)!=l);row=originalRow;
 assert(life(row,2)!=l);
 MaterialUBOData bytes{};bytes.uvOffsetX[0]=.17f;
 std::map<AtlasCaptureKey,int> keys;
 keys[atlasCaptureKey(7,2,4,4,bytes)]=1;
 keys[atlasCaptureKey(7,2,2,3,bytes)]=2;
 keys[atlasCaptureKey(7,2,4,2,bytes)]=3;assert(keys.size()==3);
 keys[atlasCaptureKey(7,2,2,3,bytes)]=4;assert(keys.size()==3);
 bytes.uvOffsetX[0]=.29f;keys[atlasCaptureKey(7,2,2,3,bytes)]=5;assert(keys.size()==4);
 keys[atlasCaptureKey(8,2,2,3,bytes)]=6;assert(keys.size()==5);
 assert(atlasCaptureScope(2,3,5,0,0));assert(!atlasCaptureScope(2,3,5,0,1));
 assert(atlasCaptureScope(2,3,5,-1,1));assert(!atlasCaptureScope(2,3,6,-1,0));
 assert(!atlasCaptureScope(3,3,2,-1,0));assert(!atlasCaptureScope(2,3,2,-2,0));
 MaterialParams base{};base.isPBR=true;base.uvTransformIsKHR[3]=true;
 base.uvTransform[3].offset[0]=.17f;base.uvTransform[3].offset[1]=.29f;
 base.uvTransform[3].scale[0]=.63f;base.uvTransform[3].scale[1]=1.21f;base.uvTransform[3].rotation=.47f;
 assert(textureAtlasMaterialSupported(base));
 auto original=base,a=base,b=base;applyTextureAtlasUV(a,base,2,2,3);applyTextureAtlasUV(b,base,2,4,2);
 assert(a.uvTransform[3].scale[0]!=b.uvTransform[3].scale[0]);
 assert(base.uvTransform[3].offset[0]==original.uvTransform[3].offset[0]);
 // Unaddressed shared-material face keeps base; no private atlas descriptor.
 auto other=base;if(atlasCaptureScope(2,3,2,0,1))applyTextureAtlasUV(other,base,2,2,3);
 assert(other.uvTransform[3].offset[0]==original.uvTransform[3].offset[0]);
 auto restored=a;applyTextureAtlasUV(restored,base,-1,2,3);
 assert(restored.uvTransform[3].offset[0]==base.uvTransform[3].offset[0]);
 MaterialParams identity{};identity.isPBR=true;auto old=identity;applyTextureAtlasUV(old,identity,5);
 assert(old.uvTransform[0].scale[0]==.25f&&old.uvTransform[0].offset[0]==-.125f);
 base.uvTransform[3].scale[0]=-1;assert(!textureAtlasMaterialSupported(base));
 puts("PASS grid/effective-UV/base replacement dedup, addressed/shared/all faces, unsupported grids, authored composition, clear and old4x4 identity");
}
