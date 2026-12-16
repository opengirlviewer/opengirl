#version 450

// Bilateral blur for SSAO — preserves depth discontinuities
//
// 5x5 Gaussian blur weighted by depth similarity.
// Prevents AO from bleeding across depth edges (halo artifacts).
// Single-pass separable approximation for performance.

layout(location = 0) out float outAO;

layout(set = 0, binding = 0) uniform sampler2D aoTex;     // raw AO from SSAO pass
layout(set = 0, binding = 1) uniform sampler2D depthTex;  // depth for bilateral weighting

layout(push_constant) uniform PushConstants {
    float invWidth;
    float invHeight;
    float depthThreshold;
    float pad;
} pc;

layout(location = 0) in vec2 fragTexCoord;

void main() {
    vec2 texelSize = vec2(pc.invWidth, pc.invHeight);

    float centerAO = texture(aoTex, fragTexCoord).r;
    float centerDepth = texture(depthTex, fragTexCoord).r;

    // Skip sky pixels
    if (centerDepth < 0.0001) {
        outAO = 1.0;
        return;
    }

    // 5x5 Gaussian kernel weights (sigma ~= 1.5)
    const float weights[5] = float[](
        0.0625,  // exp(-4 / 2*1.5^2)
        0.25,    // exp(-1 / 2*1.5^2)
        0.375,   // center
        0.25,
        0.0625
    );

    float totalAO = 0.0;
    float totalWeight = 0.0;

    // Horizontal + vertical combined in one pass (cross pattern + diagonals)
    for (int y = -2; y <= 2; y++) {
        for (int x = -2; x <= 2; x++) {
            vec2 offset = vec2(float(x), float(y)) * texelSize;
            vec2 sampleUV = fragTexCoord + offset;

            float sampleAO = texture(aoTex, sampleUV).r;
            float sampleDepth = texture(depthTex, sampleUV).r;

            // Spatial weight (separable Gaussian)
            float spatialWeight = weights[x + 2] * weights[y + 2];

            // Bilateral weight (depth similarity)
            float depthDiff = abs(centerDepth - sampleDepth);
            float bilateralWeight = exp(-depthDiff * depthDiff / (pc.depthThreshold * pc.depthThreshold));

            float w = spatialWeight * bilateralWeight;
            totalAO += sampleAO * w;
            totalWeight += w;
        }
    }

    outAO = (totalWeight > 0.001) ? (totalAO / totalWeight) : centerAO;
}
