#version 460
#extension GL_EXT_ray_tracing : require

// RT Shadow Closest Hit Shader
// Called when shadow ray HITS geometry -> pixel is SHADOWED

layout(location = 0) rayPayloadInEXT float hitValue;

void main() {
    hitValue = 0.0;  // Shadowed (occluder found)
}
