#version 460
#extension GL_EXT_ray_tracing : require

// RT Reflection Closest Hit Shader
// Returns a shaded color at the hit point for reflections.
// Simple lambertian diffuse + base color for reflected geometry.

layout(location = 0) rayPayloadInEXT vec4 hitColor;

void main() {
    // For single-bounce reflections, return a basic shaded color
    // based on the surface's interpolated attributes.
    // In a production implementation, we would sample the hit surface's
    // albedo texture and apply lighting. For now, use a neutral color
    // modulated by the hit distance for depth cue.
    float t = gl_HitTEXT;
    float distFade = exp(-t * 0.01);  // exponential distance falloff

    // Simple normal-based shading
    vec3 hitNormal = normalize(gl_ObjectToWorldEXT * vec4(0.0, 1.0, 0.0, 0.0)).xyz;
    float ndotl = max(dot(hitNormal, normalize(vec3(0.5, 1.0, 0.3))), 0.2);

    vec3 color = vec3(0.6, 0.6, 0.65) * ndotl * distFade;
    hitColor = vec4(color, 1.0);
}
