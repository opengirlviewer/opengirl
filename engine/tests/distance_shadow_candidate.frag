#version 450

// Standalone ABI/reader feasibility fixture. Production lighting.frag and
// forward.frag remain unchanged until the producer/caster contract is resolved.
// SceneUBO prefix matches engine/vk_context.h; CSM tail begins at byte 544.
layout(std140, set=0, binding=0) uniform SceneUBO {
    mat4 view;
    mat4 proj;
    vec4 cameraPos;
    vec4 lightDir;
    vec4 lightColor;
    mat4 lightSpaceVP;
    mat4 invViewProj;
    vec4 skyParam[10];
    vec4 waterParam[5];
    mat4 cascadeVP[4];
    vec4 cascadeSplits;
    vec4 shadowAtlasSize;
} scene;
layout(set=0,binding=1) uniform sampler2D nearMap;
layout(set=0,binding=29) uniform sampler2D farMap;
layout(location=0) in vec3 worldPosition;
layout(location=0) out vec4 color;

float pcfsample(sampler2D map, vec4 clip, int radius, float spread) {
    vec3 p = clip.xyz / clip.w;
    if (p.z<0.0 || p.z>1.0) return 0.0;
    vec2 uv = p.xy*0.5+0.5;
    vec2 texel = 1.0 / vec2(textureSize(map,0));
    float shadow=0.0;
    for(int x=-radius;x<=radius;++x)
      for(int y=-radius;y<=radius;++y)
        shadow += p.z+0.0001 <
            texture(map, clamp(uv+vec2(x,y)*texel*spread,0.0,1.0)).r
            ? 1.0 : 0.0;
    float width=float(2*radius+1);
    return shadow/(width*width);
}
float edgeDist(vec4 clip) {
    vec3 p=clip.xyz/clip.w;
    if(p.z<0.0 || p.z>1.0) return -1.0;
    vec2 uv=p.xy*0.5+0.5;
    return min(min(uv.x,uv.y),min(1.0-uv.x,1.0-uv.y));
}
float shadowAt(vec3 pos) {
    vec4 n=scene.lightSpaceVP*vec4(pos,1.0);
    vec4 f=scene.cascadeVP[0]*vec4(pos,1.0);
    float farValue=pcfsample(farMap,f,2,1.7)*smoothstep(0.0,0.08,edgeDist(f));
    float nearValue=pcfsample(nearMap,n,2,1.7);
    return mix(farValue,nearValue,smoothstep(0.04,0.12,edgeDist(n)));
}
void main() { color=vec4(shadowAt(worldPosition)); }
