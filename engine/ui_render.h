#pragma once

// ======================================================================
// UIRenderBackend -- Phase 11 Immediate-Mode Emulation Layer
//
// Provides a Vulkan-backed immediate-mode rendering API that mirrors
// OpenGL's begin/vertex/end pattern used by LLRender (gGL).
//
// Architecture:
//   - Ring buffer VBO: 16MB persistently mapped, reset each frame
//   - Quad emulation: GL_QUADS -> 2 triangles per quad
//   - CPU-side matrix stacks (modelview + projection)
//   - Draw commands recorded during begin/end, replayed at endFrame()
//   - No pipeline/shader creation here -- that requires render pass info
//
// Thread safety: Main thread only. No mutex needed.
// ======================================================================

#include "vk_context.h"
#include "math_types.h"

#include <vector>
#include <cstdint>
#include <cstring>

// GL primitive mode constants (matching OpenGL values)
namespace UIMode {
    constexpr int POINTS         = 0;
    constexpr int LINES          = 1;
    constexpr int LINE_STRIP     = 3;
    constexpr int TRIANGLES      = 4;
    constexpr int TRIANGLE_STRIP = 5;
    constexpr int TRIANGLE_FAN   = 6;
    constexpr int QUADS          = 7;
}

// GL blend factor constants (matching OpenGL values)
namespace UIBlend {
    constexpr int ZERO                = 0;
    constexpr int ONE                 = 1;
    constexpr int SRC_COLOR           = 0x0300;
    constexpr int ONE_MINUS_SRC_COLOR = 0x0301;
    constexpr int SRC_ALPHA           = 0x0302;
    constexpr int ONE_MINUS_SRC_ALPHA = 0x0303;
    constexpr int DST_ALPHA           = 0x0304;
    constexpr int ONE_MINUS_DST_ALPHA = 0x0305;
    constexpr int DST_COLOR           = 0x0306;
    constexpr int ONE_MINUS_DST_COLOR = 0x0307;
}

// Per-vertex data: position(3f) + color(4f) + uv(2f) = 36 bytes
struct UIVertex {
    float pos[3];
    float color[4];
    float uv[2];
};

// Recorded draw command (state snapshot at time of end())
struct UIDrawCmd {
    uint32_t            vboOffset;      // byte offset into ring buffer
    uint32_t            vertexCount;
    VkPrimitiveTopology topology;

    // State at draw time
    bool                scissorEnabled;
    VkRect2D            scissor;
    bool                blendEnabled;
    VkBlendFactor       srcBlend;
    VkBlendFactor       dstBlend;
    bool                depthTest;
    bool                cullFace;
    float               lineWidth;

    // Texture binding (VK_NULL_HANDLE = untextured)
    VkImageView         textureView;
    VkSampler           textureSampler;

    // Combined model-view-projection matrix (column-major)
    float               mvp[16];
};

class UIRenderBackend {
public:
    UIRenderBackend() = default;
    ~UIRenderBackend() = default;

    // --- Lifecycle ---

    // Create VBO ring buffer. ctx must remain valid for the backend's lifetime.
    void init(VulkanContext* ctx);

    // Destroy VBO ring buffer and release Vulkan resources.
    void shutdown();

    // Reset per-frame allocations. Call at the start of each frame.
    void beginFrame();

    // Finalize all recorded draws. Returns the draw command list.
    // The caller (render pass owner) reads these to record Vulkan commands.
    const std::vector<UIDrawCmd>& endFrame();

    // --- Immediate-mode emulation ---

    // Begin a new primitive batch. mode is one of UIMode:: constants.
    void begin(int mode);

    // Set per-vertex attributes (sticky: last value used for subsequent vertices)
    void vertex2f(float x, float y);
    void vertex3f(float x, float y, float z);
    void texCoord2f(float u, float v);
    void color4f(float r, float g, float b, float a);
    void color4ub(uint8_t r, uint8_t g, uint8_t b, uint8_t a);

    // Finalize current batch, record draw command.
    void end();

    // --- Render state ---

    void setScissor(int x, int y, int w, int h);
    void clearScissor();
    void setBlendFunc(int src, int dst);
    void enableBlend(bool enable);
    void enableDepthTest(bool enable);
    void enableCullFace(bool enable);
    void setLineWidth(float width);

    // --- Texture binding ---

    // Bind a texture+sampler to unit 0. Pass VK_NULL_HANDLE to unbind.
    void bindTexture(uint32_t unit, VkImageView view, VkSampler sampler);
    void unbindTexture(uint32_t unit);

    // --- Matrix stack ---

    void pushMatrix();
    void popMatrix();
    void loadIdentity();
    void translatef(float x, float y, float z);
    void rotatef(float angle, float x, float y, float z);
    void scalef(float x, float y, float z);
    void multMatrix(const float* m);      // column-major 4x4
    void loadMatrix(const float* m);      // replace top of modelview stack
    void setProjection(const float* m);   // replace projection matrix
    void setModelView(const float* m);    // alias for loadMatrix

    // --- Queries ---

    // Get the VBO ring buffer (for binding during command buffer recording)
    VkBuffer getVBO() const { return m_vboRing; }

    // Current ring buffer usage (bytes)
    uint32_t getVBOUsage() const { return m_vboOffset; }

    // Total ring buffer capacity (bytes)
    uint32_t getVBOCapacity() const { return m_vboSize; }

    // Number of draw commands recorded this frame
    uint32_t getDrawCount() const { return static_cast<uint32_t>(m_drawCmds.size()); }

    // True if between begin() and end()
    bool isInBeginEnd() const { return m_inBeginEnd; }

private:
    // --- Ring buffer VBO ---
    VulkanContext*  m_ctx           = nullptr;
    VkBuffer        m_vboRing      = VK_NULL_HANDLE;
    VkDeviceMemory  m_vboMemory    = VK_NULL_HANDLE;
    void*           m_vboMapped    = nullptr;
    uint32_t        m_vboOffset    = 0;
    uint32_t        m_vboSize      = 0;

    static constexpr uint32_t DEFAULT_VBO_SIZE = 16 * 1024 * 1024; // 16 MB

    // --- Immediate-mode state ---
    int             m_currentMode  = -1;
    UIVertex        m_currentVertex;        // accumulates per-vertex attributes
    std::vector<UIVertex> m_vertices;       // current primitive batch
    bool            m_inBeginEnd   = false;

    // --- Recorded draw commands ---
    std::vector<UIDrawCmd> m_drawCmds;

    // --- Current render state ---
    bool            m_scissorEnabled = false;
    VkRect2D        m_scissor;
    bool            m_blendEnabled   = true;
    VkBlendFactor   m_srcBlend       = VK_BLEND_FACTOR_SRC_ALPHA;
    VkBlendFactor   m_dstBlend       = VK_BLEND_FACTOR_ONE_MINUS_SRC_ALPHA;
    bool            m_depthTest      = false;
    bool            m_cullFace       = false;
    float           m_lineWidth      = 1.0f;

    // Texture bindings (only unit 0 used currently)
    VkImageView     m_textureView    = VK_NULL_HANDLE;
    VkSampler       m_textureSampler = VK_NULL_HANDLE;

    // --- Matrix stacks ---
    // Modelview stack (top is m_modelView)
    float m_modelView[16];
    float m_projection[16];
    std::vector<Mat4> m_modelViewStack;

    // --- Helpers ---

    // Convert GL blend factor constant to VkBlendFactor
    static VkBlendFactor translateBlendFactor(int glFactor);

    // Convert GL primitive mode to VkPrimitiveTopology
    static VkPrimitiveTopology translateTopology(int mode);

    // Multiply two column-major 4x4 matrices: out = a * b
    static void mat4Multiply(float* out, const float* a, const float* b);

    // Copy vertices into the ring buffer, return byte offset.
    // Returns UINT32_MAX if ring buffer is full.
    uint32_t appendToRingBuffer(const UIVertex* vertices, uint32_t count);

    // Expand quads (4 verts -> 6 verts as 2 triangles)
    void expandQuads();

    // Expand triangle strip to triangle list
    void expandTriangleStrip();

    // Expand triangle fan to triangle list
    void expandTriangleFan();

    // Expand line strip to line list
    void expandLineStrip();

    // Compute the current MVP matrix (projection * modelview)
    void computeMVP(float* outMVP) const;
};
