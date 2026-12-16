#include "../reflection_bindings.h"
// RP977 complete static volumes. Unique per-receiver admission; overlap falls
// back to active sky. Irradiance has one mip; explicit LOD avoids derivatives
// inside receiver-dependent volume branches. Capture UBO disables every slot, preventing feedback.
struct ReflectionSlot { vec4 centerRadius;uvec4 generationFlags; };
// [INDOOR] GAP row e: authored box probes as indoor volumes (reflection_selection.h IndoorBytes).
// [INDOOR-FILL] fill.rgb = the box's F2 one-bounce fill (0 = none); axis.w carries E1's eps (both packed by Haskell).
struct IndoorBox { vec4 center;vec4 axis[3];vec4 fill; };
layout(set=0,binding=RP977_SELECTION_BINDING) uniform ReflectionProbeSelection { ReflectionSlot slots[16];
 uvec4 indoorCount;vec4 indoorK;IndoorBox indoorBoxes[16]; } reflectionProbe;
layout(set=0,binding=RP977_IRRADIANCE_BINDING) uniform samplerCube localIrradianceMap[16];
layout(set=0,binding=RP977_PREFILTER_BINDING) uniform samplerCube localPrefilteredMap[16];
#include "reflection_selector.glsl"
// Private frame metadata, written with completed sky descriptors. Never inspect radiance.
bool diffuseIrradianceAvailable(vec3 position) {
 return reflectionProbeIndex(position)>=0 || reflectionProbe.slots[0].generationFlags.w==1u;
}
vec3 reflectionProbeDirection(int index,vec3 position,vec3 ray) {
 vec3 q=position-reflectionProbe.slots[index].centerRadius.xyz;vec3 d=normalize(ray);
 float b=dot(q,d),r=reflectionProbe.slots[index].centerRadius.w;
 float t=-b+sqrt(max(b*b-dot(q,q)+r*r,0.0));return normalize(q+t*d);
}
vec3 sampledIrradiance(vec3 position,vec3 normal) {
 switch(reflectionProbeIndex(position)) {
 case 0:return textureLod(localIrradianceMap[0],normal,0.0).rgb;
 case 1:return textureLod(localIrradianceMap[1],normal,0.0).rgb;
 case 2:return textureLod(localIrradianceMap[2],normal,0.0).rgb;
 case 3:return textureLod(localIrradianceMap[3],normal,0.0).rgb;
 case 4:return textureLod(localIrradianceMap[4],normal,0.0).rgb;
 case 5:return textureLod(localIrradianceMap[5],normal,0.0).rgb;
 case 6:return textureLod(localIrradianceMap[6],normal,0.0).rgb;
 case 7:return textureLod(localIrradianceMap[7],normal,0.0).rgb;
 case 8:return textureLod(localIrradianceMap[8],normal,0.0).rgb;
 case 9:return textureLod(localIrradianceMap[9],normal,0.0).rgb;
 case 10:return textureLod(localIrradianceMap[10],normal,0.0).rgb;
 case 11:return textureLod(localIrradianceMap[11],normal,0.0).rgb;
 case 12:return textureLod(localIrradianceMap[12],normal,0.0).rgb;
 case 13:return textureLod(localIrradianceMap[13],normal,0.0).rgb;
 case 14:return textureLod(localIrradianceMap[14],normal,0.0).rgb;
 case 15:return textureLod(localIrradianceMap[15],normal,0.0).rgb;
 default:return textureLod(irradianceMap,normal,0.0).rgb;
 }
}
vec3 sampledPrefiltered(vec3 position,vec3 ray,float lod) {
 int index=reflectionProbeIndex(position);if(index<0)return textureLod(prefilteredMap,ray,lod).rgb;
 vec3 direction=reflectionProbeDirection(index,position,ray);
 switch(index){
 case 0:return textureLod(localPrefilteredMap[0],direction,lod).rgb;
 case 1:return textureLod(localPrefilteredMap[1],direction,lod).rgb;
 case 2:return textureLod(localPrefilteredMap[2],direction,lod).rgb;
 case 3:return textureLod(localPrefilteredMap[3],direction,lod).rgb;
 case 4:return textureLod(localPrefilteredMap[4],direction,lod).rgb;
 case 5:return textureLod(localPrefilteredMap[5],direction,lod).rgb;
 case 6:return textureLod(localPrefilteredMap[6],direction,lod).rgb;
 case 7:return textureLod(localPrefilteredMap[7],direction,lod).rgb;
 case 8:return textureLod(localPrefilteredMap[8],direction,lod).rgb;
 case 9:return textureLod(localPrefilteredMap[9],direction,lod).rgb;
 case 10:return textureLod(localPrefilteredMap[10],direction,lod).rgb;
 case 11:return textureLod(localPrefilteredMap[11],direction,lod).rgb;
 case 12:return textureLod(localPrefilteredMap[12],direction,lod).rgb;
 case 13:return textureLod(localPrefilteredMap[13],direction,lod).rgb;
 case 14:return textureLod(localPrefilteredMap[14],direction,lod).rgb;
 case 15:return textureLod(localPrefilteredMap[15],direction,lod).rgb;
 default:return textureLod(prefilteredMap,ray,lod).rgb;
 }
}
// [INDOOR] index of the first indoor box holding position (oriented: |dot(p-c,axis)| <= half on all 3 axes;
// half includes E1's eps). -1 outside every box (n=0 included).
int indoorBoxIndex(vec3 position) {
 uint n=min(reflectionProbe.indoorCount.x,16u);
 for(uint i=0u;i<n;++i){vec3 d=position-reflectionProbe.indoorBoxes[i].center.xyz;bool inside=true;
  for(int j=0;j<3;++j){vec4 a=reflectionProbe.indoorBoxes[i].axis[j];if(abs(dot(d,a.xyz))>a.w)inside=false;}
  if(inside)return int(i);}
 return -1;
}
bool indoorVolume(vec3 position) { return indoorBoxIndex(position)>=0; }
