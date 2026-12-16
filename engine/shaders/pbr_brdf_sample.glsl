// The production BRDF sampler clamps LOD to0 on a one-mip image, with identical
// linear min/mag filters. Explicit LOD keeps this safe inside varying branches.
vec2 pbrClearcoatBrdf(vec2 uv) {return textureLod(brdfLUT,uv,0.0).rg;}
