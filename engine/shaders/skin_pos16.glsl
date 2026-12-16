#ifdef OPENGIRL_SKIN_POS16
layout(constant_id=3) const uint POS16_ORACLE=0u;
struct PositionRecord { vec4 midpoint; vec4 radius; uvec4 reference; };
layout(std430,set=0,binding=24) readonly buffer PositionBounds { PositionRecord records[]; } positionBounds;
layout(std430,set=0,binding=25) readonly buffer Original0 { float values[]; } original0;
layout(std430,set=0,binding=26) readonly buffer Original1 { float values[]; } original1;
layout(std430,set=0,binding=27) readonly buffer Original2 { float values[]; } original2;
layout(std430,set=0,binding=28) readonly buffer Original3 { float values[]; } original3;
float originalValue(uint c,uint i){
    if(c==0u)return original0.values[i];if(c==1u)return original1.values[i];
    if(c==2u)return original2.values[i];return original3.values[i];
}
vec3 skinPosition(vec3 normalizedPosition){
    PositionRecord r=positionBounds.records[gl_InstanceIndex];
    if(POS16_ORACLE!=0u && r.radius.w!=0.0){
        uint vertex=uint(gl_VertexIndex);
#ifndef OPENGIRL_POS16_FORWARD
        vertex-=r.reference.z;
#endif
        uint i=r.reference.y+vertex*3u;uint c=r.reference.x;
        vec3 p=vec3(originalValue(c,i),originalValue(c,i+1u),originalValue(c,i+2u));
        if(r.radius.w==2.0)p.x+=0.025;return p;
    }
    precise vec3 scaled=normalizedPosition*r.radius.xyz;
    return scaled+r.midpoint.xyz;
}
#else
vec3 skinPosition(vec3 p){return p;}
#endif
