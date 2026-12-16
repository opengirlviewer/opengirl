#pragma once
#include <cmath>
#include <cstring>
// Conservative initial static-linkset admission, not attachment support.
inline bool staticLinkPbrFields(const CSceneObject& child,const CSceneObject& parent) {
 auto valid=[](const CSceneObject& x) {
  unsigned id=0;for(auto b:x.fullId)id|=b;
  const float v[]={x.posX,x.posY,x.posZ,x.rotX,x.rotY,x.rotZ,x.rotW,
   x.scaleX,x.scaleY,x.scaleZ,x.velX,x.velY,x.velZ,x.angVelX,x.angVelY,x.angVelZ};
  for(float a:v)if(!std::isfinite(a))return false;
  float norm=x.rotX*x.rotX+x.rotY*x.rotY+x.rotZ*x.rotZ+x.rotW*x.rotW;
  return id && x.localId && x.pcode==9 && x.state==0 && norm>0.99f && norm<1.01f &&
   x.scaleX>0 && x.scaleY>0 && x.scaleZ>0 &&
   x.velX==0 && x.velY==0 && x.velZ==0 && x.angVelX==0 && x.angVelY==0 && x.angVelZ==0;
 };
 return valid(child) && valid(parent) && child.parentId==parent.localId &&
  child.localId!=parent.localId && parent.parentId==0 &&
  std::memcmp(child.fullId,parent.fullId,16)!=0;
}
inline bool staticLinkPbrSameChild(const CSceneObject& a,const CSceneObject& b) {
 return a.localId==b.localId && a.parentId==b.parentId && a.pcode==b.pcode &&
  a.state==b.state && std::memcmp(a.fullId,b.fullId,16)==0 &&
  a.posX==b.posX && a.posY==b.posY && a.posZ==b.posZ &&
  a.rotX==b.rotX && a.rotY==b.rotY && a.rotZ==b.rotZ && a.rotW==b.rotW &&
  a.scaleX==b.scaleX && a.scaleY==b.scaleY && a.scaleZ==b.scaleZ &&
  a.velX==b.velX && a.velY==b.velY && a.velZ==b.velZ &&
  a.angVelX==b.angVelX && a.angVelY==b.angVelY && a.angVelZ==b.angVelZ;
}
