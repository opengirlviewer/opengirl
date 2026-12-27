#version 450

// P5c: Terrain G-buffer fragment shader with 4-layer height-based splatting (cite: INT-ENV-001)
// Same Set 1 layout as material descriptor (UBO + 4 samplers)
// UBO reinterprets fields: albedoFactor.xyz = terrainParams (startHeight, heightRange, detailScale)
// [SL-GROUND] emissiveFactor.z = 1: the four pictures lie where Second Life shows them (engine/sl_ground_mix.h computes
// each vertex; the putting together below follows terrainF.glsl of the Second Life viewer, Copyright (C) 2007, Linden
// Research, Inc., LGPL 2.1, commit 6ecec638). emissiveFactor.xy = where the pictures start.

layout(set = 1, binding = 0) uniform MaterialUBO {
    vec4 albedoFactor;    // x=startHeight, y=heightRange, z=detailScale, w=unused
    vec4 params;          // x=metallic, y=roughness
    vec4 emissiveFactor;  // [SL-GROUND] xy = picture offset, z = 1: Second Life mix
    vec4 uvXform0;        // unused for terrain
    vec4 uvXform1;
    vec4 uvXform2;
    vec4 uvXform3;
    vec4 uvOffsetX;
    vec4 uvOffsetY;
    vec4 pbrScalars;      // phase-2 layout tail (unused by terrain)
    vec4 clearcoatFactors;
    vec4 clearcoatTextureFlags;
    vec4 clearcoatUvXform0;
    vec4 clearcoatUvXform1;
    vec4 clearcoatUvXform2;
    vec4 clearcoatUvOffsetX;
    vec4 clearcoatUvOffsetY;
} material;

layout(set = 1, binding = 1) uniform sampler2D layer0Tex;  // e.g. sand/dirt
layout(set = 1, binding = 2) uniform sampler2D layer1Tex;  // e.g. grass
layout(set = 1, binding = 3) uniform sampler2D layer2Tex;  // e.g. rock
layout(set = 1, binding = 4) uniform sampler2D layer3Tex;  // e.g. snow

layout(location = 0) in vec3 fragWorldPos;
layout(location = 1) in vec3 fragNormal;
layout(location = 2) in vec2 fragTexCoord;
layout(location = 3) in vec3 fragTangent;
layout(location = 4) in vec3 fragBitangent;
layout(location = 5) in vec4 fragVertexColor;  // S28: consumed to match gbuffer.vert output

// MRT outputs (same as gbuffer.frag)
layout(location = 0) out vec4 outAlbedoMetallic;
layout(location = 1) out vec4 outNormalRoughness;
layout(location = 2) out vec4 outPosition;
layout(location = 3) out vec4 outEmissive;
layout(location = 4) out vec4 outClearcoat;

// Hash-based noise for organic splatting transitions
float hash(vec2 p) {
    vec3 p3 = fract(vec3(p.xyx) * 0.1031);
    p3 += dot(p3, p3.yzx + 33.33);
    return fract((p3.x + p3.y) * p3.z);
}

float noise2D(vec2 p) {
    vec2 i = floor(p);
    vec2 f = fract(p);
    f = f * f * (3.0 - 2.0 * f);  // smoothstep

    float a = hash(i);
    float b = hash(i + vec2(1.0, 0.0));
    float c = hash(i + vec2(0.0, 1.0));
    float d = hash(i + vec2(1.0, 1.0));

    return mix(mix(a, b, f.x), mix(c, d, f.x), f.y);
}

// [SL-GROUND] Share of the lower one of two neighbouring pictures, u = place on the scale counted from the lower one.
// edge.x = where both have half, edge.y / edge.z = how far the soft edge reaches down / up.
float lowerShare(float u, vec3 edge) {
    float d = u - edge.x;
    float x = clamp(d < 0.0 ? d / edge.y : d / edge.z, -1.0, 1.0);
    return 0.5 - 0.5 * (x * (1.5 - 0.5 * x * x));
}

// The Second Life viewer mixes the pictures' stored (sRGB) numbers, before they become light.
vec3 toStored(vec3 c) {
    return mix(12.92 * c, 1.055 * pow(max(c, vec3(0.0)), vec3(1.0 / 2.4)) - 0.055, step(vec3(0.0031308), c));
}
vec3 toLight(vec3 s) {
    return mix(s / 12.92, pow((s + 0.055) / 1.055, vec3(2.4)), step(vec3(0.04045), s));
}

vec3 secondLifeGround() {
    float t = fragTexCoord.x;            // 0 = all of the first picture .. 3 = all of the last
    vec3 edge = fragVertexColor.rgb;
    float lowPair = lowerShare(t - 1.0, edge);
    float low = lowerShare(t, edge), high = lowerShare(t - 2.0, edge);
    // engine X = -north, Z = -east; our pictures have row 0 at the top
    vec2 uv = vec2(-fragWorldPos.z, fragWorldPos.x) * material.albedoFactor.z + material.emissiveFactor.xy;
    vec3 c0 = toStored(texture(layer0Tex, uv).rgb);
    vec3 c1 = toStored(texture(layer1Tex, uv).rgb);
    vec3 c2 = toStored(texture(layer2Tex, uv).rgb);
    vec3 c3 = toStored(texture(layer3Tex, uv).rgb);
    return toLight(mix(mix(c3, c2, high), mix(c1, c0, low), lowPair));
}

// The old way (OPENGIRL_SL_GROUND=0, or before a region's settings are known).
vec3 heightGround() {
    float startHeight = material.albedoFactor.x;
    float heightRange = material.albedoFactor.y;
    float detailScale = material.albedoFactor.z;

    // Height-based composition with noise
    float height = fragWorldPos.y;
    float noiseVal = noise2D(fragWorldPos.xz * 0.1) * 0.2;  // subtle noise offset

    // Normalized position in height range: 0.0 to 3.0 (maps across 4 layers)
    float t = clamp((height + noiseVal - startHeight) * 3.0 / heightRange, 0.0, 3.0);

    // Triangular kernel weights for smooth transitions
    float w0 = max(1.0 - abs(t - 0.0), 0.0);
    float w1 = max(1.0 - abs(t - 1.0), 0.0);
    float w2 = max(1.0 - abs(t - 2.0), 0.0);
    float w3 = max(1.0 - abs(t - 3.0), 0.0);

    // Normalize weights
    float wSum = w0 + w1 + w2 + w3;
    if (wSum > 0.001) {
        w0 /= wSum; w1 /= wSum; w2 /= wSum; w3 /= wSum;
    }

    // Slope-aware override: SL textures steep faces with the rock (layer2) detail.
    // Engine is Y-up, so geometric up-component = normalize(fragNormal).y.
    // slope = 0 on flat ground, -> 1 on vertical cliffs.
    float upComp = clamp(normalize(fragNormal).y, 0.0, 1.0);
    float slope = 1.0 - upComp;
    // smoothstep keeps flat ground (slope below ~0.5) UNCHANGED; only steep faces shift.
    // Threshold band 0.5 -> 0.8 (~60deg to ~78deg) ramps the rock override in.
    float rockMix = smoothstep(0.5, 0.8, slope);
    // Blend the elevation weights toward an all-rock (layer2) splat on steep faces.
    w0 = mix(w0, 0.0, rockMix);
    w1 = mix(w1, 0.0, rockMix);
    w2 = mix(w2, 1.0, rockMix);
    w3 = mix(w3, 0.0, rockMix);

    // Sample layer textures at world-space UV (tiled by detailScale)
    vec2 terrainUV = fragWorldPos.xz * detailScale;

    // S54: sRGB→linear decode now handled by hardware (VK_FORMAT_R8G8B8A8_SRGB)
    vec3 c0 = texture(layer0Tex, terrainUV).rgb;
    vec3 c1 = texture(layer1Tex, terrainUV).rgb;
    vec3 c2 = texture(layer2Tex, terrainUV).rgb;
    vec3 c3 = texture(layer3Tex, terrainUV).rgb;

    return c0 * w0 + c1 * w1 + c2 * w2 + c3 * w3;
}

void main() {
    vec3 albedo = material.emissiveFactor.z > 0.5 ? secondLifeGround() : heightGround();

    // Normal (already computed in vertex shader via finite differences)
    vec3 N = normalize(fragNormal);
    if (N.y < 0.0) N = -N;

    float metallic = material.params.x;
    float roughness = max(material.params.y, 0.04);

    outAlbedoMetallic  = vec4(albedo, metallic);
    outNormalRoughness = vec4(N, roughness);
    outPosition        = vec4(fragWorldPos, 1.0);  // occlusion = 1.0 (no AO)
    outEmissive        = vec4(0.0, 0.0, 0.0, 0.0); // no emissive, not fullbright (P10E)
    outClearcoat       = vec4(0.0);
}
