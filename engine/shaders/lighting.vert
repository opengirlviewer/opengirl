#version 450

layout(location = 0) out vec2 fragTexCoord;

void main() {
    // Fullscreen triangle from vertex index (no VBO needed)
    // Produces a triangle that covers the entire screen when clipped
    vec2 pos = vec2((gl_VertexIndex << 1) & 2, gl_VertexIndex & 2);
    fragTexCoord = pos;
    gl_Position = vec4(pos * 2.0 - 1.0, 0.0, 1.0);
}
