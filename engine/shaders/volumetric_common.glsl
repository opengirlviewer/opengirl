// volumetric_common.glsl — shared by volumetric.frag (half-res march) and
// volumetric_upsample.frag (depth-aware 2x upsample). [VOLUMETRIC V1 2026-10-03, lane L]
//
// Both passes bind the engine's scene descriptor set as set 0 (the same set the
// lighting pass binds), so this block is the PREFIX of the SceneUBO lighting.frag
// declares, through skyParam7. std140 offsets depend only on the members before
// them, so the trailing members (skyParam8.., water, cascades) can be left out;
// what is declared must stay byte-identical to SceneUBOData (vk_context.h).

#ifndef VOLUMETRIC_COMMON_GLSL
#define VOLUMETRIC_COMMON_GLSL

layout(set = 0, binding = 0) uniform SceneUBO {
    mat4 view;
    mat4 proj;
    vec4 cameraPos;
    vec4 lightDir;
    vec4 lightColor;
    mat4 lightSpaceVP;
    mat4 invViewProj;
    vec4 skyParam0;  // sunDir.xyz, sunScale
    vec4 skyParam1;  // moonDir.xyz, moonBrightness
    vec4 skyParam2;  // sunlightColor.rgb, gamma
    vec4 skyParam3;  // ambientColor.rgb, maxY
    vec4 skyParam4;  // blueDensity.rgb, hazeDensity
    vec4 skyParam5;  // blueHorizon.rgb, hazeHorizon
    vec4 skyParam6;  // cloudColor.rgb, cloudShadow
    vec4 skyParam7;  // glow.xyz, densityMultiplier
} scene;

const float VOL_PI = 3.14159265359;

// Reversed-Z: depth 0 is the far plane, i.e. no opaque surface (sky). Same
// threshold ssao.frag uses for its sky test.
const float VOL_SKY_DEPTH = 0.0001;

// The camera ray through the CENTRE of full-res pixel 'pix'. It ends at the opaque
// surface that pixel's depth records, or at farM (the far bound) when the pixel is sky or that
// surface is farther than farM. Returns the unit direction; the (bounded) length is
// written to rayLen. The sky branch takes the direction the lighting pass's sky
// takes (invViewProj at clip z = 1, the reversed-Z near plane).
vec3 volCameraRay(ivec2 pix, ivec2 fullSize, float depth, float farM, out float rayLen) {
    vec2 ndc = ((vec2(pix) + 0.5) / vec2(fullSize)) * 2.0 - 1.0;
    vec3 cam = scene.cameraPos.xyz;
    if (depth < VOL_SKY_DEPTH) {
        vec4 nearClip = scene.invViewProj * vec4(ndc, 1.0, 1.0);
        rayLen = farM;
        return normalize(nearClip.xyz / nearClip.w - cam);
    }
    vec4 surfClip = scene.invViewProj * vec4(ndc, depth, 1.0);
    vec3 toSurf = surfClip.xyz / surfClip.w - cam;
    float len = length(toSurf);
    rayLen = min(len, farM);
    return toSurf / max(len, 1e-4);
}

#endif
