#version 450

// Fullscreen triangle vertex shader for sky rendering.
// Generates a triangle that covers the entire screen without a vertex buffer.
// Outputs view-space ray direction for atmospheric scattering in the fragment shader.

layout(set = 0, binding = 0) uniform SceneUBO {
    mat4 view;
    mat4 proj;
    vec4 cameraPos;
    vec4 lightDir;
    vec4 lightColor;
    mat4 lightSpaceVP;
    mat4 invViewProj;

    // EEP Sky parameters
    vec4 skyParam0;  // sunDir.xyz, sunScale
    vec4 skyParam1;  // moonDir.xyz, moonBrightness
    vec4 skyParam2;  // sunlightColor.rgb, gamma
    vec4 skyParam3;  // ambientColor.rgb, maxY
    vec4 skyParam4;  // blueDensity.rgb, hazeDensity
    vec4 skyParam5;  // blueHorizon.rgb, hazeHorizon
    vec4 skyParam6;  // cloudColor.rgb, cloudShadow
    vec4 skyParam7;  // glow.xyz, densityMultiplier
    vec4 skyParam8;  // distanceMultiplier, starBrightness, cloudScale, cloudTime
    vec4 skyParam9;  // cloudDensity, shadowAmbient, customSunReady, customMoonReady
} scene;

layout(location = 0) out vec3 outWorldDir;

void main() {
    // Generate fullscreen triangle vertices:
    //   id=0 -> (-1, -1)   id=1 -> (3, -1)   id=2 -> (-1, 3)
    vec2 pos = vec2((gl_VertexIndex << 1) & 2, gl_VertexIndex & 2);
    vec2 ndc = pos * 2.0 - 1.0;

    // Reversed-Z: depth 0.0 = far plane (sky is behind everything)
    gl_Position = vec4(ndc, 0.0, 1.0);

    // Reconstruct world-space ray direction from inverse view-projection.
    // CRITICAL (fable 2026-07-05): do NOT normalize here. The rasterizer
    // linearly interpolates this varying across a fullscreen triangle whose
    // virtual corners sit at NDC +-3 (rays ~75deg off-axis); normalize-then-
    // lerp bends the interpolated ray field nonlinearly across the screen
    // (sun disc drawn ~25deg from its true direction mid-screen, tilted
    // azimuth loci, cloud mega-parallax — the "sphere that isn't a sphere").
    // The un-normalized far-plane offset IS affine in screen space, so
    // interpolation is exact; sky.frag normalizes per-pixel.
    vec4 clipPos = vec4(ndc, 0.0, 1.0);
    vec4 worldPos = scene.invViewProj * clipPos;
    outWorldDir = worldPos.xyz / worldPos.w - scene.cameraPos.xyz;
}
