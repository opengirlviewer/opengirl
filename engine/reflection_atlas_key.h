#pragma once
#include "vk_context.h"
#include "texture_atlas_scope.h"
#include <array>
#include <cstring>
#include <tuple>
namespace rp977 {
// Descriptor sharing is legal only for the same base images and exact effective
// shader bytes. Addressed face is an admission/lifetime property, not permission
// to animate another face which happens to share this material handle.
struct AtlasCaptureKey {
 uint64_t base=0;uint32_t cell=0,sizeX=0,sizeY=0;
 std::array<unsigned char,sizeof(MaterialUBOData)> uniform{};
 bool operator<(const AtlasCaptureKey& b)const {
  return std::tie(base,cell,sizeX,sizeY,uniform)<std::tie(b.base,b.cell,b.sizeX,b.sizeY,b.uniform);
 }
};
inline AtlasCaptureKey atlasCaptureKey(uint64_t base,uint32_t cell,uint32_t x,uint32_t y,const MaterialUBOData& ubo){
 AtlasCaptureKey key;key.base=base;key.cell=cell;key.sizeX=x;key.sizeY=y;
 std::memcpy(key.uniform.data(),&ubo,sizeof(ubo));return key;
}
inline void atlasHash(uint64_t& h,const void* data,size_t n){
 const auto* b=static_cast<const uint8_t*>(data);while(n--){h^=*b++;h*=1099511628211ull;}
}
template<class Row> inline void atlasLife(uint64_t& h,uint64_t epoch,const Row& row){
 atlasHash(h,&epoch,sizeof(epoch));atlasHash(h,row.uuid,16);
 atlasHash(h,&row.localId,sizeof(row.localId));atlasHash(h,&row.revision,sizeof(row.revision));
 atlasHash(h,&row.face,sizeof(row.face));atlasHash(h,&row.sizeX,sizeof(row.sizeX));atlasHash(h,&row.sizeY,sizeof(row.sizeY));
}
inline bool atlasCaptureScope(uint32_t x,uint32_t y,uint32_t cell,int32_t addressed,uint32_t materialFace){
 return textureAtlasGridSupported(x,y)&&cell<x*y&&textureAtlasFaceSupported(addressed)&&textureAtlasIncludesFace(addressed,materialFace);
}
}
