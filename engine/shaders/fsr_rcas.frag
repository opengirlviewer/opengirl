#version 450

// FSR 1.0 RCAS — Robust Contrast-Adaptive Sharpening
//
// Based on AMD FidelityFX FSR 1.0 RCAS algorithm.
// Operates at display resolution, enhancing edges while preserving smooth areas.
// Uses a 5-tap cross pattern (center + NSEW) for edge-aware sharpening.

layout(set = 0, binding = 0) uniform sampler2D inputColor;

layout(push_constant) uniform PushConstants {
    float sharpness;     // 0 = max sharp, 1 = no sharpening
    float texelSizeX;    // 1.0 / width
    float texelSizeY;    // 1.0 / height
    float pad;
} pc;

layout(location = 0) in vec2 fragUV;
layout(location = 0) out vec4 outColor;

void main() {
    vec2 uv = fragUV;

    // Sample 5-tap cross pattern (center + north/south/east/west)
    vec3 center = texture(inputColor, uv).rgb;
    vec3 north  = texture(inputColor, uv + vec2(0.0, -pc.texelSizeY)).rgb;
    vec3 south  = texture(inputColor, uv + vec2(0.0,  pc.texelSizeY)).rgb;
    vec3 east   = texture(inputColor, uv + vec2( pc.texelSizeX, 0.0)).rgb;
    vec3 west   = texture(inputColor, uv + vec2(-pc.texelSizeX, 0.0)).rgb;

    // Compute luma (perceptual brightness) for edge detection
    // Using BT.709 coefficients
    float lumaC = dot(center, vec3(0.2126, 0.7152, 0.0722));
    float lumaN = dot(north,  vec3(0.2126, 0.7152, 0.0722));
    float lumaS = dot(south,  vec3(0.2126, 0.7152, 0.0722));
    float lumaE = dot(east,   vec3(0.2126, 0.7152, 0.0722));
    float lumaW = dot(west,   vec3(0.2126, 0.7152, 0.0722));

    // Find min and max luma in the cross neighborhood
    float lumaMin = min(lumaC, min(min(lumaN, lumaS), min(lumaE, lumaW)));
    float lumaMax = max(lumaC, max(max(lumaN, lumaS), max(lumaE, lumaW)));

    // RCAS weight calculation:
    // Higher contrast = less sharpening (prevents ringing on edges)
    // Lower contrast = more sharpening (enhances subtle details)
    float lumaRange = lumaMax - lumaMin;

    // Avoid division by zero; also soft-clamp the sharpening amount
    // to avoid artifacts in very low contrast areas
    float rcasWeight = lumaRange / (lumaMax + 0.25);

    // Apply user sharpness control: 0 = maximum sharpening, 1 = no sharpening
    // The sharpness parameter modulates the reciprocal weight
    float sharpAmount = mix(1.0, 0.0, pc.sharpness);

    // Compute the adaptive sharpening weight
    // Negative weights on neighbors = sharpening (high-pass filter)
    float w = -rcasWeight * sharpAmount;

    // Clamp weight to prevent excessive sharpening artifacts
    // FSR RCAS uses a conservative range to avoid ringing
    w = max(w, -0.25);

    // Apply sharpening: center + w * (center - avg_neighbors)
    // Equivalent to: (1 + 4w) * center - w * (N + S + E + W), normalized
    float totalWeight = 1.0 + 4.0 * (-w);
    vec3 sharpened = (center + w * (north + south + east + west)) / totalWeight;

    // Clamp to prevent negative values from ringing
    sharpened = max(sharpened, vec3(0.0));

    outColor = vec4(sharpened, 1.0);
}
