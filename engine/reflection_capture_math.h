#pragma once
#include <array>
#include <cmath>
#include <cstring>
namespace rp977 {
struct FaceCamera { float view[16]{},projection[16]{},viewProjection[16]{},inverseViewProjection[16]{}; };
inline void multiply(const float* a,const float* b,float* out){
 for(unsigned c=0;c<4;++c)for(unsigned r=0;r<4;++r){float v=0;for(unsigned k=0;k<4;++k)v+=a[k*4+r]*b[c*4+k];out[c*4+r]=v;}
}
/* Vulkan cube lookup basis: sc/tc/ma, +X,-X,+Y,-Y,+Z,-Z.
 * Positive-height viewport. No main-camera Y flip: image rows must match tc.
 * Raster pipelines therefore use COUNTER_CLOCKWISE frontFace, unlike the
 * main-view Y-flipped projection's CLOCKWISE. */
inline bool faceCamera(unsigned face,const float center[3],float nearPlane,float farPlane,FaceCamera& out){
 static const float forward[6][3]={{1,0,0},{-1,0,0},{0,1,0},{0,-1,0},{0,0,1},{0,0,-1}};
 static const float right[6][3]={{0,0,-1},{0,0,1},{1,0,0},{1,0,0},{1,0,0},{-1,0,0}};
 static const float down[6][3]={{0,-1,0},{0,-1,0},{0,0,1},{0,0,-1},{0,-1,0},{0,-1,0}};
 if(face>=6||!std::isfinite(nearPlane)||!std::isfinite(farPlane)||nearPlane<=0||farPlane<=nearPlane)return false;
 for(unsigned i=0;i<3;++i)if(!std::isfinite(center[i]))return false;
 out={};float invView[16]{},invProj[16]{};
 for(unsigned i=0;i<3;++i){
  out.view[i*4]=right[face][i];out.view[i*4+1]=down[face][i];out.view[i*4+2]=-forward[face][i];
  out.view[12]-=right[face][i]*center[i];out.view[13]-=down[face][i]*center[i];out.view[14]+=forward[face][i]*center[i];
  invView[i]=right[face][i];invView[4+i]=down[face][i];invView[8+i]=-forward[face][i];invView[12+i]=center[i];
 }
 out.view[15]=invView[15]=1;
 // Right-handed reversed-Z, finite far, Vulkan depth [0,1].
 float a=nearPlane/(farPlane-nearPlane),b=farPlane*nearPlane/(farPlane-nearPlane);
 out.projection[0]=out.projection[5]=1;out.projection[10]=a;out.projection[11]=-1;out.projection[14]=b;
 invProj[0]=invProj[5]=1;invProj[11]=1/b;invProj[14]=-1;invProj[15]=a/b;
 multiply(out.projection,out.view,out.viewProjection);multiply(invView,invProj,out.inverseViewProjection);return true;
}
inline bool insideSphere(const float p[3],const float center[3],float radius){
 if(!std::isfinite(radius)||radius<=0)return false;
 double d=0;for(unsigned i=0;i<3;++i){if(!std::isfinite(p[i])||!std::isfinite(center[i]))return false;double v=double(p[i])-center[i];d+=v*v;}
 return d<double(radius)*radius;
}
/* Supported spherical parallax: nearest positive exit intersection.
 * Outside-volume and zero/nonfinite rays are unavailable; caller uses sky. */
inline bool sphereDirection(const float p[3],const float center[3],float radius,const float ray[3],float out[3]){
 if(!insideSphere(p,center,radius))return false;
 double n=0;for(unsigned i=0;i<3;++i){if(!std::isfinite(ray[i]))return false;n+=double(ray[i])*ray[i];}
 if(n==0)return false;n=std::sqrt(n);
 double b=0,c=-double(radius)*radius,d[3],q[3];
 for(unsigned i=0;i<3;++i){d[i]=ray[i]/n;q[i]=double(p[i])-center[i];b+=q[i]*d[i];c+=q[i]*q[i];}
 double discriminant=b*b-c;if(discriminant<0)return false;
 double t=-b+std::sqrt(discriminant);if(t<=0)return false;
 for(unsigned i=0;i<3;++i)out[i]=float((q[i]+t*d[i])/radius);return true;
}
}
