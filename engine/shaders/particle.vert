#version 450

// ======================================================================
// particle.vert — Billboard vertex shader for particles
//
// Generates camera-facing quads from point data stored in SSBO.
// Each particle produces 6 vertices (2 triangles). gl_VertexIndex / 6
// gives the particle index, gl_VertexIndex % 6 gives the corner.
// ======================================================================

// Particle data (must match GPUParticle struct)
struct Particle {
    vec3 position;
    float age;
    vec3 velocity;
    float lifetime;
    vec4 startColor;
    vec4 endColor;
    float startSize;
    float endSize;
    uint generation;
    uint wireMarker;
};

layout(std430, set = 1, binding = 0) readonly buffer ParticleBuffer {
    Particle particles[];
};

layout(push_constant) uniform PushConstants {
    mat4 view;
    mat4 proj;
    vec4 cameraRight;
    vec4 cameraUp;
};

layout(location = 0) out vec4 fragColor;
layout(location = 1) out vec2 fragUV;
layout(location = 2) out float fragAlpha;
layout(location = 3) flat out uint wireSprite;

// Quad corner offsets (two triangles forming a quad)
// Triangle 1: 0,1,2   Triangle 2: 2,3,0
const vec2 quadOffsets[6] = vec2[6](
    vec2(-0.5, -0.5),  // 0: bottom-left
    vec2( 0.5, -0.5),  // 1: bottom-right
    vec2( 0.5,  0.5),  // 2: top-right
    vec2( 0.5,  0.5),  // 2: top-right
    vec2(-0.5,  0.5),  // 3: top-left
    vec2(-0.5, -0.5)   // 0: bottom-left
);

const vec2 quadUVs[6] = vec2[6](
    vec2(0.0, 1.0),
    vec2(1.0, 1.0),
    vec2(1.0, 0.0),
    vec2(1.0, 0.0),
    vec2(0.0, 0.0),
    vec2(0.0, 1.0)
);

void main() {
    wireSprite = 0u;
    uint particleIdx = gl_VertexIndex / 6;
    uint cornerIdx = gl_VertexIndex % 6;

    if (particleIdx >= particles.length()) {
        gl_Position = vec4(0.0, 0.0, 0.0, 1.0);
        fragColor = vec4(0.0);
        fragUV = vec2(0.0);
        fragAlpha = 0.0;
        return;
    }

    Particle p = particles[particleIdx];
    wireSprite = p.wireMarker;

    // Dead particle — degenerate triangle
    if (p.age >= p.lifetime || p.lifetime <= 0.0) {
        gl_Position = vec4(0.0, 0.0, 0.0, 1.0);
        fragColor = vec4(0.0);
        fragUV = vec2(0.0);
        fragAlpha = 0.0;
        return;
    }

    // Interpolation factor (0 at birth, 1 at death)
    float t = clamp(p.age / p.lifetime, 0.0, 1.0);

    // Color and size interpolation
    vec4 color = mix(p.startColor, p.endColor, t);
    float size = mix(p.startSize, p.endSize, t);

    // Fade out near end of life (soft kill in last 20%)
    float fadeAlpha = 1.0 - smoothstep(0.8, 1.0, t);
    if(p.wireMarker != 1u) color.a *= fadeAlpha;

    // Billboard expansion using camera right/up vectors
    vec2 dimensions = p.wireMarker == 1u ? vec2(p.startSize,p.endSize) : vec2(size);
    vec2 offset = quadOffsets[cornerIdx] * dimensions;
    vec3 worldPos = p.position
                  + cameraRight.xyz * offset.x
                  + cameraUp.xyz * offset.y;

    gl_Position = proj * view * vec4(worldPos, 1.0);

    fragColor = color;
    fragUV = quadUVs[cornerIdx];
    fragAlpha = color.a;
}
