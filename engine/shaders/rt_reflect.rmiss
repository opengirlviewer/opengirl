#version 460
#extension GL_EXT_ray_tracing : require

// RT Reflection Miss Shader
// Called when reflection ray misses all geometry — returns sky color

layout(location = 0) rayPayloadInEXT vec4 hitColor;

void main() {
    // Return a simple sky gradient for missed reflections
    vec3 dir = normalize(gl_WorldRayDirectionEXT);
    float t = 0.5 * (dir.y + 1.0);
    vec3 skyColor = mix(vec3(0.5, 0.6, 0.7), vec3(0.3, 0.5, 0.9), t);
    hitColor = vec4(skyColor, 1.0);
}
