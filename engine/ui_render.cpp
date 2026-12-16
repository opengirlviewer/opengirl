#include "tests/material_oracle/joint_objects.h"
#ifdef JOINT_NATIVE_RECORDER
#define vkDestroyBuffer jr::objectDestroyBuffer
#endif
#include "vram_ledger.h"   // [VRAM-LEDGER] device-memory attribution (see header)
#include "ui_render.h"

#include <cstdio>
#include <cmath>
#include <cassert>
#include <algorithm>

// ======================================================================
// UIRenderBackend — Immediate-mode emulation layer for Vulkan UI rendering
//
// This provides the data recording infrastructure:
//   - Ring buffer VBO (16MB, persistently mapped, reset per frame)
//   - begin/vertex/end immediate-mode API
//   - Quad-to-triangle conversion
//   - CPU-side matrix stacks
//   - Draw command recording with state snapshots
//
// Pipeline creation and actual GPU command recording are deferred to
// the render pass owner, which calls endFrame() to get the draw list.
// ======================================================================

// ---- Lifecycle ----

void UIRenderBackend::init(VulkanContext* ctx) {
    m_ctx = ctx;
    m_vboSize = DEFAULT_VBO_SIZE;
    m_vboOffset = 0;

    // Create a host-visible, host-coherent buffer for the ring VBO.
    // VK_BUFFER_USAGE_VERTEX_BUFFER_BIT allows binding as a vertex buffer.
    m_ctx->createVkBuffer(
        m_vboSize,
        VK_BUFFER_USAGE_VERTEX_BUFFER_BIT,
        VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT,
        m_vboRing,
        m_vboMemory
    );

    // Persistently map the buffer — stays mapped for the lifetime.
    VK_CHECK(vkMapMemory(m_ctx->device, m_vboMemory, 0, m_vboSize, 0, &m_vboMapped));

    // Initialize matrix stacks to identity
    loadIdentity();
    memcpy(m_projection, Mat4::identity().m, sizeof(float) * 16);

    // Initialize scissor to zero
    memset(&m_scissor, 0, sizeof(m_scissor));

    // Initialize current vertex to white, origin, no UV
    memset(&m_currentVertex, 0, sizeof(m_currentVertex));
    m_currentVertex.color[0] = 1.0f;
    m_currentVertex.color[1] = 1.0f;
    m_currentVertex.color[2] = 1.0f;
    m_currentVertex.color[3] = 1.0f;

    // Reserve reasonable starting capacity
    m_vertices.reserve(4096);
    m_drawCmds.reserve(256);
    m_modelViewStack.reserve(16);

    fprintf(stderr, "[UIRender] Initialized: VBO ring %u bytes (%.1f MB)\n",
            m_vboSize, m_vboSize / (1024.0f * 1024.0f));
}

void UIRenderBackend::shutdown() {
    if (m_ctx && m_ctx->device != VK_NULL_HANDLE) {
        if (m_vboMapped) {
            vkUnmapMemory(m_ctx->device, m_vboMemory);
            m_vboMapped = nullptr;
        }
        if (m_vboRing != VK_NULL_HANDLE) {
            vkDestroyBuffer(m_ctx->device, m_vboRing, nullptr);
            m_vboRing = VK_NULL_HANDLE;
        }
        if (m_vboMemory != VK_NULL_HANDLE) {
            vkFreeMemory(m_ctx->device, m_vboMemory, nullptr);
            m_vboMemory = VK_NULL_HANDLE;
        }
    }
    m_ctx = nullptr;
    m_drawCmds.clear();
    m_vertices.clear();
    m_modelViewStack.clear();

    fprintf(stderr, "[UIRender] Shutdown complete\n");
}

void UIRenderBackend::beginFrame() {
    // Reset ring buffer to the beginning — all previous frame data is stale
    m_vboOffset = 0;

    // Clear recorded draw commands
    m_drawCmds.clear();

    // Reset current vertex to white (GL default)
    memset(&m_currentVertex, 0, sizeof(m_currentVertex));
    m_currentVertex.color[0] = 1.0f;
    m_currentVertex.color[1] = 1.0f;
    m_currentVertex.color[2] = 1.0f;
    m_currentVertex.color[3] = 1.0f;

    // Reset immediate-mode state
    m_inBeginEnd = false;
    m_currentMode = -1;
}

const std::vector<UIDrawCmd>& UIRenderBackend::endFrame() {
    // If somehow still in begin/end, force-close it
    if (m_inBeginEnd) {
        fprintf(stderr, "[UIRender] WARNING: endFrame() called while in begin/end block, forcing end()\n");
        end();
    }
    return m_drawCmds;
}

// ---- Immediate-mode emulation ----

void UIRenderBackend::begin(int mode) {
    if (m_inBeginEnd) {
        fprintf(stderr, "[UIRender] WARNING: begin() called while already in begin/end block\n");
        end(); // force close previous
    }

    m_currentMode = mode;
    m_vertices.clear();
    m_inBeginEnd = true;
}

void UIRenderBackend::vertex2f(float x, float y) {
    vertex3f(x, y, 0.0f);
}

void UIRenderBackend::vertex3f(float x, float y, float z) {
    if (!m_inBeginEnd) {
        fprintf(stderr, "[UIRender] WARNING: vertex3f() called outside begin/end\n");
        return;
    }

    // Set position on the current vertex
    m_currentVertex.pos[0] = x;
    m_currentVertex.pos[1] = y;
    m_currentVertex.pos[2] = z;

    // Emit vertex (position finalizes the vertex, as in OpenGL)
    m_vertices.push_back(m_currentVertex);

    // Note: color and texCoord are sticky — they persist until changed.
    // Position is consumed by pushing the vertex. This matches GL behavior.
}

void UIRenderBackend::texCoord2f(float u, float v) {
    m_currentVertex.uv[0] = u;
    m_currentVertex.uv[1] = v;
}

void UIRenderBackend::color4f(float r, float g, float b, float a) {
    m_currentVertex.color[0] = r;
    m_currentVertex.color[1] = g;
    m_currentVertex.color[2] = b;
    m_currentVertex.color[3] = a;
}

void UIRenderBackend::color4ub(uint8_t r, uint8_t g, uint8_t b, uint8_t a) {
    m_currentVertex.color[0] = r / 255.0f;
    m_currentVertex.color[1] = g / 255.0f;
    m_currentVertex.color[2] = b / 255.0f;
    m_currentVertex.color[3] = a / 255.0f;
}

void UIRenderBackend::end() {
    if (!m_inBeginEnd) {
        fprintf(stderr, "[UIRender] WARNING: end() called outside begin/end\n");
        return;
    }

    m_inBeginEnd = false;

    if (m_vertices.empty()) {
        return; // Nothing to draw
    }

    // Convert primitive types that Vulkan doesn't support natively
    VkPrimitiveTopology topology = VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST;

    switch (m_currentMode) {
        case UIMode::POINTS:
            topology = VK_PRIMITIVE_TOPOLOGY_POINT_LIST;
            break;

        case UIMode::LINES:
            topology = VK_PRIMITIVE_TOPOLOGY_LINE_LIST;
            if (m_vertices.size() < 2) return;
            break;

        case UIMode::LINE_STRIP:
            // Expand to line list for simplicity (avoids requiring
            // VK_PRIMITIVE_TOPOLOGY_LINE_STRIP with primitive restart)
            expandLineStrip();
            topology = VK_PRIMITIVE_TOPOLOGY_LINE_LIST;
            if (m_vertices.size() < 2) return;
            break;

        case UIMode::TRIANGLES:
            topology = VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST;
            if (m_vertices.size() < 3) return;
            break;

        case UIMode::TRIANGLE_STRIP:
            // Expand to triangle list
            expandTriangleStrip();
            topology = VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST;
            if (m_vertices.size() < 3) return;
            break;

        case UIMode::TRIANGLE_FAN:
            // Expand to triangle list
            expandTriangleFan();
            topology = VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST;
            if (m_vertices.size() < 3) return;
            break;

        case UIMode::QUADS:
            // GL_QUADS doesn't exist in Vulkan. Convert each quad
            // (4 verts: v0,v1,v2,v3) to 2 triangles (v0,v1,v2 + v0,v2,v3).
            expandQuads();
            topology = VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST;
            if (m_vertices.size() < 3) return;
            break;

        default:
            fprintf(stderr, "[UIRender] WARNING: Unknown mode %d in end()\n", m_currentMode);
            return;
    }

    // Copy vertices into ring buffer
    uint32_t vertexCount = static_cast<uint32_t>(m_vertices.size());
    uint32_t offset = appendToRingBuffer(m_vertices.data(), vertexCount);
    if (offset == UINT32_MAX) {
        fprintf(stderr, "[UIRender] WARNING: Ring buffer full, dropping draw (%u vertices)\n", vertexCount);
        return;
    }

    // Record draw command with current state snapshot
    UIDrawCmd cmd;
    cmd.vboOffset = offset;
    cmd.vertexCount = vertexCount;
    cmd.topology = topology;
    cmd.scissorEnabled = m_scissorEnabled;
    cmd.scissor = m_scissor;
    cmd.blendEnabled = m_blendEnabled;
    cmd.srcBlend = m_srcBlend;
    cmd.dstBlend = m_dstBlend;
    cmd.depthTest = m_depthTest;
    cmd.cullFace = m_cullFace;
    cmd.lineWidth = m_lineWidth;
    cmd.textureView = m_textureView;
    cmd.textureSampler = m_textureSampler;

    // Compute and store MVP at this moment
    computeMVP(cmd.mvp);

    m_drawCmds.push_back(cmd);
}

// ---- Render state ----

void UIRenderBackend::setScissor(int x, int y, int w, int h) {
    m_scissorEnabled = true;
    m_scissor.offset.x = x;
    m_scissor.offset.y = y;
    m_scissor.extent.width = static_cast<uint32_t>(w);
    m_scissor.extent.height = static_cast<uint32_t>(h);
}

void UIRenderBackend::clearScissor() {
    m_scissorEnabled = false;
}

void UIRenderBackend::setBlendFunc(int src, int dst) {
    m_srcBlend = translateBlendFactor(src);
    m_dstBlend = translateBlendFactor(dst);
}

void UIRenderBackend::enableBlend(bool enable) {
    m_blendEnabled = enable;
}

void UIRenderBackend::enableDepthTest(bool enable) {
    m_depthTest = enable;
}

void UIRenderBackend::enableCullFace(bool enable) {
    m_cullFace = enable;
}

void UIRenderBackend::setLineWidth(float width) {
    m_lineWidth = width;
}

// ---- Texture binding ----

void UIRenderBackend::bindTexture(uint32_t unit, VkImageView view, VkSampler sampler) {
    // Currently only unit 0 is supported (matches LLRender's typical usage)
    if (unit == 0) {
        m_textureView = view;
        m_textureSampler = sampler;
    }
}

void UIRenderBackend::unbindTexture(uint32_t unit) {
    if (unit == 0) {
        m_textureView = VK_NULL_HANDLE;
        m_textureSampler = VK_NULL_HANDLE;
    }
}

// ---- Matrix stack ----

void UIRenderBackend::pushMatrix() {
    // Push current modelview onto stack
    Mat4 current;
    memcpy(current.m, m_modelView, sizeof(float) * 16);
    m_modelViewStack.push_back(current);
}

void UIRenderBackend::popMatrix() {
    if (m_modelViewStack.empty()) {
        fprintf(stderr, "[UIRender] WARNING: popMatrix() with empty stack\n");
        return;
    }
    memcpy(m_modelView, m_modelViewStack.back().m, sizeof(float) * 16);
    m_modelViewStack.pop_back();
}

void UIRenderBackend::loadIdentity() {
    Mat4 id = Mat4::identity();
    memcpy(m_modelView, id.m, sizeof(float) * 16);
}

void UIRenderBackend::translatef(float x, float y, float z) {
    // Build translation matrix and post-multiply: modelView = modelView * T
    float t[16];
    Mat4 id = Mat4::identity();
    memcpy(t, id.m, sizeof(float) * 16);
    t[12] = x;
    t[13] = y;
    t[14] = z;

    float result[16];
    mat4Multiply(result, m_modelView, t);
    memcpy(m_modelView, result, sizeof(float) * 16);
}

void UIRenderBackend::rotatef(float angleDeg, float x, float y, float z) {
    // Axis-angle rotation matrix (column-major)
    float rad = angleDeg * (3.14159265358979323846f / 180.0f);
    float c = cosf(rad);
    float s = sinf(rad);

    // Normalize axis
    float len = sqrtf(x * x + y * y + z * z);
    if (len < 1e-8f) return;
    float inv = 1.0f / len;
    x *= inv;
    y *= inv;
    z *= inv;

    float nc = 1.0f - c;

    float rot[16];
    rot[0]  = x * x * nc + c;
    rot[1]  = y * x * nc + z * s;
    rot[2]  = z * x * nc - y * s;
    rot[3]  = 0.0f;

    rot[4]  = x * y * nc - z * s;
    rot[5]  = y * y * nc + c;
    rot[6]  = z * y * nc + x * s;
    rot[7]  = 0.0f;

    rot[8]  = x * z * nc + y * s;
    rot[9]  = y * z * nc - x * s;
    rot[10] = z * z * nc + c;
    rot[11] = 0.0f;

    rot[12] = 0.0f;
    rot[13] = 0.0f;
    rot[14] = 0.0f;
    rot[15] = 1.0f;

    float result[16];
    mat4Multiply(result, m_modelView, rot);
    memcpy(m_modelView, result, sizeof(float) * 16);
}

void UIRenderBackend::scalef(float x, float y, float z) {
    float sc[16];
    memset(sc, 0, sizeof(sc));
    sc[0]  = x;
    sc[5]  = y;
    sc[10] = z;
    sc[15] = 1.0f;

    float result[16];
    mat4Multiply(result, m_modelView, sc);
    memcpy(m_modelView, result, sizeof(float) * 16);
}

void UIRenderBackend::multMatrix(const float* m) {
    if (!m) return;
    float result[16];
    mat4Multiply(result, m_modelView, m);
    memcpy(m_modelView, result, sizeof(float) * 16);
}

void UIRenderBackend::loadMatrix(const float* m) {
    if (!m) return;
    memcpy(m_modelView, m, sizeof(float) * 16);
}

void UIRenderBackend::setProjection(const float* m) {
    if (!m) return;
    memcpy(m_projection, m, sizeof(float) * 16);
}

void UIRenderBackend::setModelView(const float* m) {
    loadMatrix(m);
}

// ---- Private helpers ----

VkBlendFactor UIRenderBackend::translateBlendFactor(int glFactor) {
    switch (glFactor) {
        case UIBlend::ZERO:                return VK_BLEND_FACTOR_ZERO;
        case UIBlend::ONE:                 return VK_BLEND_FACTOR_ONE;
        case UIBlend::SRC_COLOR:           return VK_BLEND_FACTOR_SRC_COLOR;
        case UIBlend::ONE_MINUS_SRC_COLOR: return VK_BLEND_FACTOR_ONE_MINUS_SRC_COLOR;
        case UIBlend::SRC_ALPHA:           return VK_BLEND_FACTOR_SRC_ALPHA;
        case UIBlend::ONE_MINUS_SRC_ALPHA: return VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA;
        case UIBlend::DST_ALPHA:           return VK_BLEND_FACTOR_DST_ALPHA;
        case UIBlend::ONE_MINUS_DST_ALPHA: return VK_BLEND_FACTOR_ONE_MINUS_DST_ALPHA;
        case UIBlend::DST_COLOR:           return VK_BLEND_FACTOR_DST_COLOR;
        case UIBlend::ONE_MINUS_DST_COLOR: return VK_BLEND_FACTOR_ONE_MINUS_DST_COLOR;
        default:
            fprintf(stderr, "[UIRender] WARNING: Unknown blend factor 0x%x, using ONE\n", glFactor);
            return VK_BLEND_FACTOR_ONE;
    }
}

VkPrimitiveTopology UIRenderBackend::translateTopology(int mode) {
    switch (mode) {
        case UIMode::POINTS:         return VK_PRIMITIVE_TOPOLOGY_POINT_LIST;
        case UIMode::LINES:          return VK_PRIMITIVE_TOPOLOGY_LINE_LIST;
        case UIMode::LINE_STRIP:     return VK_PRIMITIVE_TOPOLOGY_LINE_STRIP;
        case UIMode::TRIANGLES:      return VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST;
        case UIMode::TRIANGLE_STRIP: return VK_PRIMITIVE_TOPOLOGY_TRIANGLE_STRIP;
        case UIMode::TRIANGLE_FAN:   return VK_PRIMITIVE_TOPOLOGY_TRIANGLE_FAN;
        case UIMode::QUADS:          return VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST; // expanded
        default:                     return VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST;
    }
}

void UIRenderBackend::mat4Multiply(float* out, const float* a, const float* b) {
    // Column-major 4x4 multiply: out = a * b
    // a[col*4+row], layout matches GLSL/Vulkan convention
    float tmp[16];
    for (int col = 0; col < 4; col++) {
        for (int row = 0; row < 4; row++) {
            float sum = 0.0f;
            for (int k = 0; k < 4; k++) {
                sum += a[k * 4 + row] * b[col * 4 + k];
            }
            tmp[col * 4 + row] = sum;
        }
    }
    memcpy(out, tmp, sizeof(float) * 16);
}

uint32_t UIRenderBackend::appendToRingBuffer(const UIVertex* vertices, uint32_t count) {
    uint32_t byteSize = count * static_cast<uint32_t>(sizeof(UIVertex));

    // Align to 4 bytes (UIVertex is 36 bytes, already 4-byte aligned)
    uint32_t alignedOffset = (m_vboOffset + 3) & ~3u;

    if (alignedOffset + byteSize > m_vboSize) {
        return UINT32_MAX; // Ring buffer full
    }

    uint8_t* dst = static_cast<uint8_t*>(m_vboMapped) + alignedOffset;
    memcpy(dst, vertices, byteSize);

    m_vboOffset = alignedOffset + byteSize;
    return alignedOffset;
}

void UIRenderBackend::expandQuads() {
    // Every 4 input vertices (v0,v1,v2,v3) become 6 output vertices:
    //   Triangle 1: v0, v1, v2
    //   Triangle 2: v0, v2, v3
    size_t quadCount = m_vertices.size() / 4;
    if (quadCount == 0) {
        m_vertices.clear();
        return;
    }

    std::vector<UIVertex> expanded;
    expanded.reserve(quadCount * 6);

    for (size_t i = 0; i < quadCount; i++) {
        size_t base = i * 4;
        const UIVertex& v0 = m_vertices[base + 0];
        const UIVertex& v1 = m_vertices[base + 1];
        const UIVertex& v2 = m_vertices[base + 2];
        const UIVertex& v3 = m_vertices[base + 3];

        // Triangle 1
        expanded.push_back(v0);
        expanded.push_back(v1);
        expanded.push_back(v2);

        // Triangle 2
        expanded.push_back(v0);
        expanded.push_back(v2);
        expanded.push_back(v3);
    }

    m_vertices = std::move(expanded);
}

void UIRenderBackend::expandTriangleStrip() {
    // Triangle strip: vertices i, i+1, i+2 form a triangle.
    // Winding alternates: even triangles (0,1,2), odd triangles (2,1,3) etc.
    if (m_vertices.size() < 3) return;

    std::vector<UIVertex> expanded;
    expanded.reserve((m_vertices.size() - 2) * 3);

    for (size_t i = 0; i + 2 < m_vertices.size(); i++) {
        if (i % 2 == 0) {
            expanded.push_back(m_vertices[i]);
            expanded.push_back(m_vertices[i + 1]);
            expanded.push_back(m_vertices[i + 2]);
        } else {
            // Swap winding for odd triangles to maintain consistent face direction
            expanded.push_back(m_vertices[i + 1]);
            expanded.push_back(m_vertices[i]);
            expanded.push_back(m_vertices[i + 2]);
        }
    }

    m_vertices = std::move(expanded);
}

void UIRenderBackend::expandTriangleFan() {
    // Triangle fan: vertex 0 is the hub. Triangles: (0, i, i+1) for i=1..n-2
    if (m_vertices.size() < 3) return;

    std::vector<UIVertex> expanded;
    expanded.reserve((m_vertices.size() - 2) * 3);

    const UIVertex& hub = m_vertices[0];
    for (size_t i = 1; i + 1 < m_vertices.size(); i++) {
        expanded.push_back(hub);
        expanded.push_back(m_vertices[i]);
        expanded.push_back(m_vertices[i + 1]);
    }

    m_vertices = std::move(expanded);
}

void UIRenderBackend::expandLineStrip() {
    // Line strip: vertices i, i+1 form a line segment.
    if (m_vertices.size() < 2) return;

    std::vector<UIVertex> expanded;
    expanded.reserve((m_vertices.size() - 1) * 2);

    for (size_t i = 0; i + 1 < m_vertices.size(); i++) {
        expanded.push_back(m_vertices[i]);
        expanded.push_back(m_vertices[i + 1]);
    }

    m_vertices = std::move(expanded);
}

void UIRenderBackend::computeMVP(float* outMVP) const {
    // MVP = projection * modelview (column-major)
    mat4Multiply(outMVP, m_projection, m_modelView);
}
