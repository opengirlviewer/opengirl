#version 450

// HBAO+ — Horizon-Based Ambient Occlusion (quarter-resolution)
//
// Reads depth and normal from G-buffer, computes AO per pixel using
// horizon-based sampling with random rotation from a 4x4 noise texture.
// Output: single-channel R8_UNORM (1 = no occlusion, 0 = fully occluded).

layout(location = 0) out float outAO;

// Input textures
layout(set = 0, binding = 0) uniform sampler2D depthTex;   // full-res depth (D32_SFLOAT)
layout(set = 0, binding = 1) uniform sampler2D normalTex;  // full-res normals (RGB16F)
layout(set = 0, binding = 2) uniform sampler2D noiseTex;   // 4x4 random rotation

// Push constants
layout(push_constant) uniform PushConstants {
    float radius;
    float intensity;
    float bias;
    uint  sampleCount;
    float invWidth;
    float invHeight;
    float nearPlane;
    float farPlane;
} pc;

// Fullscreen triangle UV (from lighting.vert — shared fullscreen triangle vertex shader)
layout(location = 0) in vec2 fragTexCoord;

// Linearize reversed-Z depth (0=far, 1=near) to view-space Z
float linearizeDepth(float d) {
    // Reversed-Z: near=1.0, far=0.0
    // For reversed-Z with infinite far: z_linear = near / d
    // With finite far: z_linear = near * far / (far - d * (far - near))
    float n = pc.nearPlane;
    float f = pc.farPlane;
    return n * f / (f - d * (f - n));
}

// HBAO+ sample directions (8 directions, evenly spaced)
const vec2 sampleDirs[16] = vec2[](
    vec2(1.0, 0.0),
    vec2(0.7071, 0.7071),
    vec2(0.0, 1.0),
    vec2(-0.7071, 0.7071),
    vec2(-1.0, 0.0),
    vec2(-0.7071, -0.7071),
    vec2(0.0, -1.0),
    vec2(0.7071, -0.7071),
    // Second ring (rotated 22.5 degrees from first)
    vec2(0.9239, 0.3827),
    vec2(0.3827, 0.9239),
    vec2(-0.3827, 0.9239),
    vec2(-0.9239, 0.3827),
    vec2(-0.9239, -0.3827),
    vec2(-0.3827, -0.9239),
    vec2(0.3827, -0.9239),
    vec2(0.9239, -0.3827)
);

void main() {
    vec2 texelSize = vec2(pc.invWidth, pc.invHeight);

    // Sample depth at this pixel
    float depth = texture(depthTex, fragTexCoord).r;

    // Skip sky pixels (depth == 0 in reversed-Z means far plane / sky)
    if (depth < 0.0001) {
        outAO = 1.0;
        return;
    }

    float linearZ = linearizeDepth(depth);

    // Sample view-space normal
    vec3 normal = texture(normalTex, fragTexCoord).rgb;
    // Normals stored as-is in G-buffer (world space), normalize
    normal = normalize(normal);

    // Get random rotation from noise texture (tiled 4x4 across screen)
    vec2 noiseUV = fragTexCoord / (4.0 * texelSize);
    vec2 noise = texture(noiseTex, noiseUV).rg * 2.0 - 1.0;

    // Rotation matrix from noise
    mat2 rotMat = mat2(noise.x, -noise.y, noise.y, noise.x);

    // Compute AO
    float ao = 0.0;
    float radiusPixels = pc.radius / (linearZ * texelSize.x);
    radiusPixels = clamp(radiusPixels, 2.0, 128.0);

    uint numSamples = pc.sampleCount;

    for (uint i = 0; i < numSamples; i++) {
        // Rotate sample direction
        vec2 dir = rotMat * sampleDirs[i];

        // March along direction at multiple steps
        float stepSize = radiusPixels / 4.0;

        float maxHorizonAngle = -1.0;

        for (int step = 1; step <= 4; step++) {
            vec2 offset = dir * (float(step) * stepSize) * texelSize;
            vec2 sampleUV = fragTexCoord + offset;

            // Clamp to valid range
            sampleUV = clamp(sampleUV, vec2(0.001), vec2(0.999));

            float sampleDepth = texture(depthTex, sampleUV).r;
            if (sampleDepth < 0.0001) continue;  // skip sky

            float sampleZ = linearizeDepth(sampleDepth);

            // Vector from current pixel to sample (in pseudo view-space)
            vec3 diff;
            diff.xy = offset / texelSize;  // pixel-space offset
            diff.z = sampleZ - linearZ;

            float dist = length(diff);
            if (dist < 0.001) continue;

            // Horizon angle
            float horizonAngle = diff.z / dist;

            // Apply bias to prevent self-occlusion
            horizonAngle -= pc.bias;

            // Track maximum horizon angle
            maxHorizonAngle = max(maxHorizonAngle, horizonAngle);
        }

        // Compare horizon to normal direction
        float normalAngle = dot(normal, vec3(dir, 0.0));

        // AO contribution: how much the horizon occludes above the surface
        float occlusion = clamp(maxHorizonAngle - normalAngle, 0.0, 1.0);

        // Distance falloff
        ao += occlusion;
    }

    ao /= float(numSamples);
    ao *= pc.intensity;
    ao = clamp(1.0 - ao, 0.0, 1.0);

    outAO = ao;
}
