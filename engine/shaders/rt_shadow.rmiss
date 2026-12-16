#version 460
#extension GL_EXT_ray_tracing : require

// RT Shadow Miss Shader
// Called when shadow ray does NOT hit any geometry -> pixel is LIT

layout(location = 0) rayPayloadInEXT float hitValue;

void main() {
    hitValue = 1.0;  // Lit (no occlusion)
}
