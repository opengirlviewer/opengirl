#pragma once
#include "renderer_types.h"
#include "texture_atlas_scope.h"
#include <cmath>

inline bool textureAtlasIdentityUV(const TextureTransform& t) {
 return t.offset[0]==0 && t.offset[1]==0 && t.scale[0]==1 && t.scale[1]==1 && t.rotation==0;
}
// Measured SL PBR atlas convention in the ReflectedV centered basis supplied
// by draw_builder. Raw authored rotation is retained; atlas cell translation
// uses its opposite rotation. This is NOT a general glTF matrix-product rule.
inline bool textureAtlasComposeUV(const TextureTransform& original,bool khr,
 int cell,uint32_t nx,uint32_t ny,TextureTransform& result) {
 result=original;
 if(!textureAtlasGridSupported(nx,ny) || cell<0 || unsigned(cell)>=nx*ny)return false;
 if(textureAtlasIdentityUV(original)) {
  // Preserve the established identity path, including its exact float math.
  result.scale[0]=1.0f/nx;result.scale[1]=1.0f/ny;
  result.offset[0]=((cell%nx)+0.5f)/nx-0.5f;
  result.offset[1]=((cell/nx)+0.5f)/ny-0.5f;
  return true;
 }
 if(!khr || !std::isfinite(original.rotation))return false;
 for(int j=0;j<2;++j)
  if(!std::isfinite(original.offset[j]) || !std::isfinite(original.scale[j]) || original.scale[j]<=0)return false;
 const double sx=original.scale[0],sy=original.scale[1];
 const double cr=std::cos(double(original.rotation)),sr=std::sin(double(original.rotation));
 const double bx=(1.0-1.0/nx)*0.5,by=(1.0-1.0/ny)*0.5;
 const double x=double(cell%nx)/nx,y=double(ny-1-cell/nx)/ny;
 result.scale[0]=float(sx/nx);result.scale[1]=float(sy/ny);
 result.offset[0]=float(original.offset[0]+cr*sx*(x-bx)-sr*sy*(y+by));
 result.offset[1]=float(original.offset[1]-sr*sx*(x+bx)+cr*sy*(by-y));
 for(int j=0;j<2;++j)
  if(!std::isfinite(result.offset[j]) || !std::isfinite(result.scale[j]) || result.scale[j]<=0)return false;
 return true;
}
inline bool textureAtlasMaterialSupported(const MaterialParams& p) {
 if(!p.isPBR || p.clearcoat || p.transmission || p.volume)return false;
 // Admission covers every later phase, including finite-input overflow or
 // scale underflow, so an admitted copy cannot become invalid at a wrap.
 for(int i=0;i<4;++i) {
  const auto& t=p.uvTransform[i];
  if(textureAtlasIdentityUV(t))continue;
  const unsigned grids[3][2]={{4,4},{2,3},{4,2}};
  for(const auto& grid: grids)
   for(unsigned cell=0;cell<grid[0]*grid[1];++cell) {
    TextureTransform test;
    if(!textureAtlasComposeUV(t,p.uvTransformIsKHR[i],int(cell),grid[0],grid[1],test))return false;
   }
 }
 return true;
}
inline void applyTextureAtlasUV(MaterialParams& target,const MaterialParams& original,int cell,uint32_t sizeX=4,uint32_t sizeY=4) {
 for(int i=0;i<4;++i) {
  target.uvTransform[i]=original.uvTransform[i];
  target.uvTransformIsKHR[i]=original.uvTransformIsKHR[i];
  if(cell>=0) {
   TextureTransform composed;
   if(textureAtlasComposeUV(original.uvTransform[i],original.uvTransformIsKHR[i],cell,sizeX,sizeY,composed))
    target.uvTransform[i]=composed;
  }
 }
}
