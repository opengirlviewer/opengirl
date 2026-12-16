// Default preserves the unspecialized original shader. Production specializes
// false only when application startup cannot publish any local probes.
layout(constant_id=31) const bool rp977FullLocalSelector = true;
int reflectionProbeIndexFullScan(vec3 position) {
 int selected=-1;
 for(int i=0;i<16;++i){vec3 q=position-reflectionProbe.slots[i].centerRadius.xyz;float r=reflectionProbe.slots[i].centerRadius.w;
  if(reflectionProbe.slots[i].generationFlags.z==1u&&r>0.0&&dot(q,q)<r*r){if(selected>=0)return -1;selected=i;}}
 return selected;
}
int reflectionProbeIndex(vec3 position) {
 if(!rp977FullLocalSelector)return -1;
 return reflectionProbeIndexFullScan(position);
}
