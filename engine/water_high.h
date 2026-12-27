#pragma once

// The High water (Settings > Water quality). All it needs lives here and exists only while High is chosen: three tiles of
// moving sea, a foam picture, a copy of the finished picture behind the water, a half-size depth picture for the mirror and
// a small live picture of the sky. Standard water (water.vert, water.frag) uses none of it.
//
// Shaders: water_high.vert / .frag draw the sea, water_high_under.vert / .frag what an eye under water sees; water_high_waves / _light / _foam / _stand / _copy.comp and sky.vert / .frag feed it.
// Every image stays in VK_IMAGE_LAYOUT_GENERAL from its first use on.

#include "vk_context.h"
#include "renderer_types.h"   // kEngineFramesInFlight

#include <cstdint>
#include <vector>

class WaterHigh {
public:
    bool on() const { return _on; }

    // start, resize and stop need an idle GPU. False = this graphics card can't give what High needs: one line in the log,
    // nothing left behind, the caller stays on Standard. depth = full-size R32F copy of the depth (depth pyramid, mip 0, GENERAL),
    // hdr = the picture everything is drawn into.
    bool start(VulkanContext* ctx, VkDescriptorSetLayout sceneLayout, VkRenderPass forwardPass,
               VkImageView depth, VkImageView hdr, uint32_t width, uint32_t height);
    bool resize(VkImageView depth, VkImageView hdr, uint32_t width, uint32_t height);
    void stop();

    // Once a frame, outside a render pass, after the depth pyramid and after the sky was drawn into hdr (SHADER_READ_ONLY_OPTIMAL).
    // frame = which of the frames in flight this is; moonSun = the pictures of the moon and the sun the scene's own sky draws (binding 12).
    void prepare(VkCommandBuffer cmd, const SceneUBOData& scene, uint32_t frame, const VkDescriptorImageInfo moonSun[2]);
    // Inside the forward pass, viewport and scissor set.
    void draw(VkCommandBuffer cmd, VkDescriptorSet scene);

private:
    static constexpr int kWaves = 112;
    struct Img {
        VkImage image = VK_NULL_HANDLE;
        VkDeviceMemory memory = VK_NULL_HANDLE;
        VkImageView view = VK_NULL_HANDLE;   // all mips
        VkImageView mip0 = VK_NULL_HANDLE;   // for writing
        uint32_t w = 0, h = 0, mips = 0, layers = 0;
    };
    struct Buf {
        VkBuffer buffer = VK_NULL_HANDLE;
        VkDeviceMemory memory = VK_NULL_HANDLE;
    };
    struct Numbers { float tile[4], amp[4], misc[4], wind[4], invVP[16], viewZ[4]; };   // = NewWater in water_high.glsl
    struct Sea {                                                                         // the waves for one pair of directions
        float dir[4] = {};
        float m[kWaves] = {}, n[kWaves] = {}, height[kWaves] = {};
        double pace[kWaves] = {}, phase[kWaves] = {};
    };

    bool check(VkResult r, const char* what);
    bool makeImage(Img& i, VkFormat format, uint32_t w, uint32_t h, uint32_t mips, uint32_t layers, VkImageUsageFlags usage, bool cube);
    bool makeBuffer(Buf& b, VkDeviceSize size, VkBufferUsageFlags usage);
    bool makeLayouts(VkDescriptorSetLayout sceneLayout);
    bool makeSized(VkImageView depth, VkImageView hdr, uint32_t w, uint32_t h);   // what depends on the window's size
    bool makeCorners();
    bool makeSky();
    bool makeCompute(const char* file, VkPipeline& out);
    bool makeDraw(VkRenderPass forwardPass);
    void drop(Img& i);
    void drop(Buf& b);
    void writeSet(uint32_t binding, VkDescriptorType type, const VkDescriptorImageInfo* image, const VkDescriptorBufferInfo* buffer);
    static void turnSea(Sea& sea, const float dir[4]);
    void advance(const SceneUBOData& scene);
    void skyFace(const SceneUBOData& scene, uint32_t face, SceneUBOData& out) const;

    VulkanContext* _ctx = nullptr;
    bool _on = false, _begun = false;
    uint32_t _face = 0;
    uint32_t _skip = 0;             // the steps left out (dev flavor only), see start()

    Img _long, _short, _light, _foam, _copy, _stand, _sky;
    VkImageView _faceView[6] = {};
    VkFramebuffer _faceBuf[6] = {};
    Buf _waves, _numbers, _faces, _corners, _rays;
    uint32_t _cornerCount = 0;

    VkSampler _tiled = VK_NULL_HANDLE, _smooth = VK_NULL_HANDLE, _exact = VK_NULL_HANDLE;
    VkDescriptorSetLayout _setLayout = VK_NULL_HANDLE, _skySetLayout = VK_NULL_HANDLE;
    VkDescriptorPool _pool = VK_NULL_HANDLE;
    VkDescriptorSet _set = VK_NULL_HANDLE, _skySet[kEngineFramesInFlight] = {};
    VkImageView _moonSun[kEngineFramesInFlight][2] = {};   // what each _skySet holds
    VkPipelineLayout _layout = VK_NULL_HANDLE, _skyLayout = VK_NULL_HANDLE;
    VkRenderPass _skyPass = VK_NULL_HANDLE;
    VkPipeline _wavesPipe = VK_NULL_HANDLE, _lightPipe = VK_NULL_HANDLE, _foamPipe = VK_NULL_HANDLE, _standPipe = VK_NULL_HANDLE, _copyPipe = VK_NULL_HANDLE;
    VkPipeline _skyPipe = VK_NULL_HANDLE, _drawPipe = VK_NULL_HANDLE, _underPipe = VK_NULL_HANDLE;

    // the sea on the CPU
    Sea _sea, _old;                 // _old fades out after the creator's wave directions changed
    float _fade = 1.0f;             // 0 = the old sea, 1 = the new one
    float _time = -1.0f;            // wave time of the last frame, -1 = none yet
    float _foamShare = 1.0f;        // 0 while foam changes its wind or the wave clock starts over
    float _wind[2] = {1.0f, 0.0f};
    Numbers _n = {};
    std::vector<float> _table;
};
