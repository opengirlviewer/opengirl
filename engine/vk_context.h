#pragma once

#ifndef NOMINMAX
#define NOMINMAX
#endif
#ifndef VK_USE_PLATFORM_WIN32_KHR
#define VK_USE_PLATFORM_WIN32_KHR
#endif
#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "start_fail.h"    // [START-WORDS] words when the graphics cannot start
#include <vulkan/vulkan.h>

#include <vector>
#include <cstdint>
#include <string>
#include <atomic>
#include <mutex>
#include <cstdlib>   // BACKCULL: std::getenv for the skinned cull-mode resolve

// ======================================================================
// BACKCULL (2026-07-31) — backface culling on the two SKINNED raster pipelines
//
// Every pipeline in this engine shipped `VK_CULL_MODE_NONE`, so closed avatar
// meshes rasterised BOTH faces into the 5-MRT G-buffer and again into the shadow
// map. Per `_GPU_FRAME_MAP_2026-07-31.md` §2, skinned geometry drawn twice is
// 2.27 us/draw = 56 % of the crowd-facing GPU; the fragment share of gbufSkinned
// is ~65 % of 14.17 ms.
//
// This lever is SKINNED-ONLY and that restriction is load-bearing:
//
//   * The skinned G-buffer + skinned shadow pipelines have a SINGLE geometry
//     provenance — every draw in them is a decoded SL rigged-mesh asset
//     (`_skinnedOpaqueBatches`; `_skinnedShadowBatches` is derived from it at
//     vk_engine.cpp:3777/3788). One authoring convention, so one `frontFace` is
//     correct for all of it.
//   * The STATIC G-buffer pipeline mixes engine-generated prim geometry with
//     decoded SL mesh assets in one pipeline. That is what the S59 note at
//     deferred_renderer.cpp:385 ("backface culling kills floors/walls") actually
//     recorded, and it stays NONE.
//
// ---- On `frontFace`: what is settled, and the one bit that is not ----
//
// SETTLED (relative). `mat4Perspective` carries the Vulkan Y-flip (`math_types.h:128`,
// `m[5] = -f`) while the shadow pass projects through `mat4Ortho`, which does NOT flip
// (`math_types.h:141`, `m[5] = +2/(top-bottom)`); every viewport has positive height
// (vk_engine.cpp:5760/5879), so nothing cancels it, and `slToEngine` — (x,y,z)→(−y,z,−x),
// draw_builder.cpp:248 — is det +1, a rotation. A Y-flip reverses projected triangle
// orientation, so for identical source geometry the G-buffer and the shadow map MUST
// declare OPPOSITE winding. They already do (skinned gbuffer CCW, skinned shadow CW), so
// whatever the absolute answer is, these two are consistent with each other and one
// switch flips both correctly together. That is why the arms below are global.
//
// NOT SETTLED (absolute): whether decoded SL rigged-mesh assets are CCW-outward or
// CW-outward in source. Two solid lines of evidence CONFLICT, and I could not resolve it
// without launching, which I am not doing:
//
//   * For CURRENT-IS-CORRECT: `frontFace` is NOT dead state today. `gbuffer.frag:94` does
//     `if (!gl_FrontFacing) N = -N;` (`:99` for the bitangent), so an inverted `frontFace`
//     would negate the shading normal on every visible avatar surface — sunlit faces
//     would read dark, a photo-negative look across every avatar. That has never been
//     reported, and avatars are eyes-gated constantly.
//   * For CURRENT-IS-INVERTED: the engine's own prim geometry is verifiably CCW-outward
//     (PrimGeom.hs:45-66 TE5 tri 20/21/22 → cross(e1,e2) = (0,0,1) = the declared normal),
//     which under the Y-flip makes CLOCKWISE the correct value — and the STATIC G-buffer
//     pipeline (deferred_renderer.cpp:386) indeed says CLOCKWISE. The skinned pipelines
//     say the opposite while sharing the same gbuffer.frag and the same projection.
//     The skinned CCW traces to docs/BAKED-TEXTURE-DEBUG.md:51 "Phase 11: Front-Face
//     Winding Fix (NO EFFECT) — changed to CCW for skinned pipelines. Zero visual change."
//     That experiment could not have shown anything: cullMode was NONE, so it was a no-op.
//
// The DEFAULT arm therefore keeps master's `frontFace` values untouched — the arm whose
// winding is corroborated by the live gl_FrontFacing shading observable. If that bit is
// wrong the failure is instant and unmistakable (avatars render inside-out / hollow, see
// below), and =2 is the other hypothesis one env var away.
//
// Values:
//   unset / 1 = cull BACK, master frontFace  — DEFAULT ON
//   0         = full opt-out, CULL_NONE everywhere, frontFace untouched (exact master)
//   2         = cull FRONT, i.e. exactly equivalent to flipping frontFace on BOTH skinned
//               pipelines and culling back. The competing winding hypothesis, and the
//               eyes-gate discriminator: if avatars are inside-out at the default and
//               correct at =2, the winding bit is flipped — not the content two-sided.
//
// Read exactly once per process (function-local static).
// ======================================================================
inline VkCullModeFlags opengirlSkinnedCullMode() {
    static const VkCullModeFlags mode = []() -> VkCullModeFlags {
        const char* e = og_getenv("OPENGIRL_BACKFACE_CULL");
        if (e && e[0] == '0') return VK_CULL_MODE_NONE;        // opt-out
        if (e && e[0] == '2') return VK_CULL_MODE_FRONT_BIT;   // inverted diagnostic arm
        return VK_CULL_MODE_BACK_BIT;                          // DEFAULT ON
    }();
    return mode;
}

inline const char* opengirlSkinnedCullModeName() {
    switch (opengirlSkinnedCullMode()) {
        case VK_CULL_MODE_NONE:      return "NONE (opt-out, OPENGIRL_BACKFACE_CULL=0)";
        case VK_CULL_MODE_FRONT_BIT: return "FRONT (inverted diagnostic arm, OPENGIRL_BACKFACE_CULL=2)";
        default:                     return "BACK (default)";
    }
}

// ======================================================================
// VulkanContext — Shared Vulkan state and helper methods
//
// Holds core Vulkan primitives needed by every subsystem.
// Created by VulkanEngine::init(), passed by pointer to modules.
// ======================================================================

#define VK_CHECK(x)                                                              \
    do {                                                                          \
        VkResult err = (x);                                                      \
        if (err != VK_SUCCESS) {                                                 \
            fprintf(stderr, "Vulkan error %d at %s:%d\n", (int)err, __FILE__, __LINE__); \
            startfail::beforeAbort((int)err);                                     \
            abort();                                                              \
        }                                                                         \
    } while (0)

// GPU-side UBO layouts (must match shader uniforms exactly)
struct SceneUBOData {
    float view[16];
    float proj[16];
    float cameraPos[4];
    float lightDir[4];
    float lightColor[4];
    float lightSpaceVP[16];
    float invViewProj[16];

    // P7a: EEP Sky parameters (10 vec4 = 160 bytes) (cite: INT-ENV-001)
    float skyParam0[4];  // sunDir.xyz, sunScale
    float skyParam1[4];  // moonDir.xyz, moonBrightness
    float skyParam2[4];  // sunlightColor.rgb, gamma
    float skyParam3[4];  // ambientColor.rgb, maxY
    float skyParam4[4];  // blueDensity.rgb, hazeDensity
    float skyParam5[4];  // blueHorizon.rgb, hazeHorizon
    float skyParam6[4];  // cloudColor.rgb, cloudShadow
    float skyParam7[4];  // glow.x, moonScale, glow.z, densityMultiplier
    float skyParam8[4];  // distanceMultiplier, starBrightness, cloudScale, cloudTime
    float skyParam9[4];  // cloudDensity, shadowAmbient, customSunReady, customMoonReady

    // P7d: Water parameters (5 vec4 = 80 bytes) — water-arc Phase 1 extension
    float waterParam0[4]; // waterHeight, fogColor.rgb
    float waterParam1[4]; // fogDensity, normalScale.xyz
    float waterParam2[4]; // fresnelScale, fresnelOffset, phaseTime, blurMultiplier
    float waterParam3[4]; // waveDir1.xy, waveDir2.xy
    float waterParam4[4]; // scaleAbove, scaleBelow, underwaterFogMod, _pad

    // CSM cascade data (appended at END to preserve all existing field offsets)
    float cascadeVP[4][16];   // 4 cascade view-projection matrices
    // [ATM-HOIST] frame-uniform atmosphere terms (lighting.frag / forward.frag, spec constant 34):
    // rgb = sun transmittance exp(-max(tau(chi) - tau(noon), 0)), a = dusk ambient luminance.
    // Filled by atmHoistFill (vk_engine.cpp) for the main and HUD UBOs; captures copy the main UBO.
    // This slot was cascadeSplits, which nothing wrote or read; size and offsets are unchanged.
    float frameAtm[4];
    float shadowAtlasSize[4]; // x=atlasSize, y=cascadeSize, z=cascadeCount, w=[DECIM-PROBE] lighting split mode (0 = production)
};

struct MaterialUBOData {
    float albedoFactor[4];     // rgb = base color, a = alpha
    float params[4];           // x = metallic, y = roughness, z = alphaCutoff, w = alphaMode (0/1/2)
    float emissiveFactor[4];   // rgb = emissive, a = unused
    // Four row-major 2x2 UV matrices followed by per-channel translation.
    float uvXform0[4];         // baseColor: m00, m01, m10, m11
    float uvXform1[4];         // normal: m00, m01, m10, m11
    float uvXform2[4];         // metallic-roughness: m00, m01, m10, m11
    float uvXform3[4];         // emissive: m00, m01, m10, m11
    float uvOffsetX[4];        // offsetX for each channel [0-3]
    float uvOffsetY[4];        // offsetY for each channel [0-3]
    // x=normalScale, y=occlusionStrength, z=hasNormalTexture, w=hasOcclusionTexture
    float pbrScalars[4];
    // KHR_materials_clearcoat: x=factor, y=roughness, z=normalScale,
    // w=enabled. Texture flags use xyz for factor/roughness/normal.
    float clearcoatFactors[4];
    float clearcoatTextureFlags[4]; // w = PBR coverage identity, byte 188; independent of fullbright
    float clearcoatUvXform0[4];
    float clearcoatUvXform1[4];
    float clearcoatUvXform2[4];
    float clearcoatUvOffsetX[4];
    float clearcoatUvOffsetY[4];
    // KHR_materials_transmission/volume. Distance 0 encodes +infinity.
    // x=transmissionFactor, y=thicknessFactor, z=attenuationDistance, w=IOR.
    float transmissionFactors[4];
    // rgb=attenuationColor, a=volume enabled.
    float attenuationColor[4];
    // x/y=transmission/thickness texture present, z=transmission enabled.
    // [3] (byte 316) is TAKEN: the legacy face sign s ([LEGACY-FACE-SIGN], NOT transmission), written only by
    // ResourceManager::packMaterialGpuRecord from InternalMaterial::legacyFaceSign; forward.frag reads it as
    // the transparent legacy back-face test. A future transmission writer must use another slot.
    float transmissionTextureFlags[4];
    float transmissionUvXform[4];
    float thicknessUvXform[4];
    // xy=transmission offset, zw=thickness offset.
    float transmissionUvOffsets[4];
};

// P3: GPU-side light data (std430 layout, 4 x vec4 = 64 bytes per light)
// Mirrored by struct GPULight in lighting.frag / forward.frag / water.frag.
struct GPULightData {
    float positionAndType[4];    // xyz = position (point) or direction (directional), w = type (0=dir, 1=point)
    float colorAndIntensity[4];  // rgb = color, a = intensity
    float params[4];             // x = radius, y = authored falloff, z = projector ambiance,
                                 // w = projector cone edge scale 50/(1-cos(FOV/2)); 0 = omni
    float spot[4];               // [LLAW] xyz = projector axis (engine space), w = cos(FOV/2); w <= -1.5 = omni
};

// P3: Light buffer header + array (uploaded to SSBO each frame)
struct LightBufferData {
    uint32_t lightCount;
    // [LLAW] _pad[0] = local-light law (0 = legacy, 1 = provisional radius-faithful);
    //        _pad[1..2] reserved (the incident diagnostic is spec constant 33).
    uint32_t _pad[3];
    GPULightData lights[256];  // MAX_LIGHTS
};

// P4: Transform SSBO (model matrices indexed by gl_InstanceIndex)
//
// ─── SIZING, MEASURED 2026-07-31 (was 1048576) ──────────────────────────────────────
// The previous value came from the Session-23 buffer-doubling DIAGNOSTIC — a 4× bump
// (262144 → 1048576) made to test a JOINT-overflow hypothesis. Transforms were bumped
// alongside as collateral; nothing ever showed they needed it. The diagnostic outlived its
// experiment by five weeks. MAX_TRANSFORMS sizes SIX buffers (models 64MB, commands 20MB,
// and four 4MB index/hash arrays = 100MB per copy), each created via createStagedSSBO =
// device buffer PLUS host-visible staging, × FRAMES_IN_FLIGHT ⇒ the 4× was costing ~350MB
// (~175MB of it host-visible). Unlike jointSSBOAllocSize() this is NOT adaptive: it is
// allocated at full size unconditionally.
//
// HIGH-WATER, from `[JointSkip] ... transformsUsed=%u/%u` — the LIVING instrument; read it
// rather than trusting this comment:
//     churn1     (dense club + 4 TPs)   14,578   <- worst case, TP-storm arm
//     pp_on1     (parked club)           9,408
//     matfreeDUR (4h churn)              3,375
//     inc2cSOAK  (22GB death arm)        1,968
//     transformSkips = 0 in every arm — the overflow guard has never fired.
// 131072 is ~9× the worst observed, and ~7× the 100-avatar endgame target (scaling
// churn1's ~80av peak to 100av lands ~18-19k). Overflow remains loudly witnessed:
// vk_engine.cpp totalDraws guard + printf, transformSkips in [JointSkip], and the ImGui
// "Transform SSBO OVERFLOW" line. Do NOT re-bump this off a comment — re-measure.
constexpr uint32_t MAX_TRANSFORMS = 131072;
struct TransformBufferData {
    float models[MAX_TRANSFORMS][16]; // mat4 per transform (64 MB at 4×)
};

// P4b: Indirect command buffer (VkDrawIndexedIndirectCommand = 20 bytes each)
struct IndirectBufferData {
    VkDrawIndexedIndirectCommand commands[MAX_TRANSFORMS]; // 1048576 × 20 = 20 MB
};

// P5b: Joint palette SSBO (skinning matrices indexed by joint weight indices)
// Session-23 buffer-doubling diagnostic: 4× (262144 → 1048576); observed 262,032 / 262,144 = 99.96% at-cap
//
// ⚠ THAT AT-CAP READING IS A NAMED OPEN ITEM (2026-07-31) — annotated, NOT deleted, because
// the measurement travels with the number. `[JointSkip] jointsUsed` peaks at 14,947 across
// four arms (churn1 dense-club+TP-storm), which is ~17× BELOW the 262k that justified this
// bump. Prior (BoxName, owns this): the at-cap reading predates the 2026-07-03 GPU_SKIN_SPLIT
// flip, after which jointSSBOAllocSize() allocates 131072*64B = 8MB rather than this struct.
// ⇒ NOBODY RE-BUMPS ANYTHING OFF THIS COMMENT UNTIL IT REPRODUCES. Unlike MAX_TRANSFORMS the
// allocation here IS adaptive, so the constant is not currently costing the 64MB it implies.
constexpr uint32_t MAX_JOINT_MATRICES = 1048576;
struct JointBufferData {
    float joints[MAX_JOINT_MATRICES][16]; // mat4 per joint (64 MB at 4×)
};

// Joint offset SSBO (maps transform index → joint palette offset for skinned draws)
struct JointOffsetBufferData {
    uint32_t offsets[MAX_TRANSFORMS]; // uint per draw (4 MB at 4×)
};

// v2 Phase 2A.2: Per-draw mesh-UUID-hash SSBO (one uint32 per gl_InstanceIndex).
// Mirrors JointOffsetBufferData layout — indexed by transform-index. Lets the
// vertex shader emit a per-pixel UUID-hash to MRT slot 4, which the outline
// post-pass reads for hover-edge detection. 4 MB at MAX_TRANSFORMS=1048576.
struct UuidHashBufferData {
    uint32_t hashes[MAX_TRANSFORMS];
};

// [SKMERGE-XMAT] Per-draw material-table index SSBO (set 0 binding 13, one uint32
// per gl_InstanceIndex — the exact uuidHash channel clone) + the material-record
// table it indexes (set 0 binding 14). A record is the 368-byte MaterialUBOData
// plus a texSlots quad indexing the set-0 binding-15 texture-view array
// (x=albedo y=normal z=MR w=emissive) — 176 bytes, byte-matching the std430
// MaterialRec in gbuffer_xmat_{nu,dyn}.frag. Reads are ALWAYS in-allocation
// (fixed-capacity table, CPU-side clamp at index write), so a stale index can
// mis-color a draw but can never fault the device.
struct MatIndexBufferData {
    uint32_t indices[MAX_TRANSFORMS];  // 4 MB
};
constexpr uint32_t XMAT_TABLE_CAP = 32768;        // distinct skinned materials per frame
// 1024 SATURATED at club density (BoxName parity leg 2026-07-12: texN 1021/1024,
// slotOvfMats≈425 ⇒ most groups fell to the legacy lane and the merge win partially
// evaporated at the arc's target venue). 4096 covers TestVenue-class with headroom; the
// xmat resolve gates on maxPerStageDescriptorSampledImages ≥ this + slack (auto-OFF
// on devices that can't — desktop AMD/NV limits are orders of magnitude above).
constexpr uint32_t XMAT_TEX_ARRAY_SIZE = 4096;    // distinct texture views per frame
// Reserved texArr slots (written at init, never reassigned):
constexpr uint32_t XMAT_SLOT_DEFAULT_WHITE  = 0;  // albedo/emissive fallback
constexpr uint32_t XMAT_SLOT_DEFAULT_NORMAL = 1;  // normal fallback
constexpr uint32_t XMAT_SLOT_DEFAULT_MR     = 2;  // metallic-roughness fallback
constexpr uint32_t XMAT_SLOT_DEFAULT_DATA_NORMAL = 3;
constexpr uint32_t XMAT_SLOT_FIRST_DYNAMIC  = 4;
struct MaterialTableRec {
    MaterialUBOData ubo;
    uint32_t texSlots[4];
};
static_assert(sizeof(MaterialTableRec) == 384, "MaterialTableRec must byte-match the shader MaterialRec (std430)");
struct MatTableBufferData {
    MaterialTableRec recs[XMAT_TABLE_CAP];        // 5.5 MB
};

// OPENGIRL_GPU_SKIN_SPLIT — Binding 10: per-mesh invBind palette SSBO. Same pool
// as the joint palette (one mat4 per dedup'd mesh, scattered identically). 64 MB.
struct InvBindBufferData {
    float invBinds[MAX_JOINT_MATRICES][16];
};

// OPENGIRL_GPU_SKIN_SPLIT — Binding 11: per-draw invBind-palette offset SSBO.
// Mirrors JointOffsetBufferData. 0xFFFFFFFF = "legacy, skip invBind multiply".
struct InvBindOffsetBufferData {
    uint32_t offsets[MAX_TRANSFORMS];
};

struct VulkanContext {
    VkInstance instance = VK_NULL_HANDLE;
    VkDebugUtilsMessengerEXT debugMessenger = VK_NULL_HANDLE;
    VkSurfaceKHR surface = VK_NULL_HANDLE;
    VkPhysicalDevice physicalDevice = VK_NULL_HANDLE;
    VkDevice device = VK_NULL_HANDLE;
    VkQueue graphicsQueue = VK_NULL_HANDLE;
    uint32_t graphicsQueueFamily = 0;
    // [lane M GI2 10-10] the ladder builder's PRIVATE queue (ladder_gpu.h): only the builder-GPU lane's submit thread
    // submits to it, the renderer never does, so its submits need no queueMx. VK_NULL_HANDLE = none (the builder runs its
    // CPU path). LOCK ORDER (10-11): ladder_gpu::device_wait_idle takes its g_queueMx, then queueMx; never call it (or any
    // builder service) inside a withQueue body.
    VkQueue builderQueue = VK_NULL_HANDLE;
    uint32_t builderQueueFamily = UINT32_MAX;
    VkCommandPool commandPool = VK_NULL_HANDLE;
    std::mutex queueMx;
    bool sparseAtlasSupported = false; // features enabled + graphics queue can bind sparse

    template <typename Fn>
    auto withQueue(Fn&& fn) -> decltype(fn()) {
        std::lock_guard<std::mutex> lock(queueMx);
        return fn();
    }

    // TP device-lost arc (2026-06-10): set (never aborts) when a helper-path
    // submit/wait returns VK_ERROR_DEVICE_LOST. VulkanEngine polls this each
    // frame and routes it into the bounded device-lost recovery policy instead
    // of the old VK_CHECK abort(). Atomic: decode/worker threads may hit it.
    std::atomic<bool> deviceLostSeen{false};
    VkFormat depthFormat = VK_FORMAT_D32_SFLOAT_S8_UINT;  // stencil-capable for mesh clipping

    // P8a-1: GPU timestamp support
    float timestampPeriod = 0.0f;  // nanoseconds per timestamp tick (0 = not supported)
    bool  timestampsSupported = false;

    // CHUNKASYNC (2026-08-19, R73/TXSPLIT rung 2b): VkPhysicalDeviceVulkan12Features
    // ::timelineSemaphore was SUPPORT-QUERIED and ENABLED at device creation. Set only
    // when OPENGIRL_CHUNK_ASYNC is on AND the device advertises it — the async chunk
    // upload path auto-falls-back to the synchronous per-chunk fence wait otherwise.
    // Read by ResourceManager::initChunkTimeline().
    bool timelineSemaphoreEnabled = false;

    // UI gamma fix (2026-07-03): VK_KHR_swapchain_mutable_format available and
    // enabled. Lets the ImGui overlay render through a UNORM view of the sRGB
    // swapchain image so its sRGB-authored colors aren't sRGB-encoded a second
    // time by the hardware (the "washed out / no true blacks" UI bug).
    bool swapchainMutableFormat = false;

    // Helper methods
    //
    // [VRAM-LEDGER] (2026-08-04) — the four allocating helpers below carry two
    // trailing default arguments, `_vlFile` / `_vlLine`, defaulted to
    // __builtin_FILE() / __builtin_LINE(). Default arguments are evaluated at
    // the CALL site, so each caller automatically hands down its own source
    // location (the same mechanism as std::source_location, available in C++17
    // on this toolchain). Without them the ledger's macro interposition would
    // bill the 1536MB vertex atlas, every render target and every SSBO to the
    // four lines of vk_context.cpp that call vkAllocateMemory, which is exactly
    // the attribution the residual audit needs and cannot get otherwise.
    //
    // NEVER PASS THESE EXPLICITLY. They are not parameters in any meaningful
    // sense; they are a compiler-filled provenance tag. Adding a real parameter
    // after them would be a silent trap, so any future argument goes BEFORE.
    // They are inert when the ledger is compiled out — nothing reads them.
    uint32_t findMemoryType(uint32_t typeFilter, VkMemoryPropertyFlags properties);
    void createVkBuffer(VkDeviceSize size, VkBufferUsageFlags usage,
                        VkMemoryPropertyFlags properties,
                        VkBuffer& buffer, VkDeviceMemory& memory,
                        const char* _vlFile = __builtin_FILE(),
                        int _vlLine = __builtin_LINE());
    // BoxName-hardening BUG-1: OOM-graceful variant of createVkBuffer. Returns the
    // VkResult instead of abort()ing. On VK_ERROR_OUT_OF_DEVICE_MEMORY /
    // VK_ERROR_OUT_OF_HOST_MEMORY it fully cleans up any partial VkBuffer/VkDeviceMemory,
    // sets both out-params to VK_NULL_HANDLE, and returns the error so the caller can
    // skip-and-retry. On ANY OTHER non-success result it keeps the abort() contract
    // (genuine engine bugs must still crash loudly). Used only by the audited per-frame
    // mesh/staging buffer upload sites; the ~50 one-time-init callers keep createVkBuffer.
    VkResult tryCreateVkBuffer(VkDeviceSize size, VkBufferUsageFlags usage,
                               VkMemoryPropertyFlags properties,
                               VkBuffer& buffer, VkDeviceMemory& memory,
                               const char* _vlFile = __builtin_FILE(),
                               int _vlLine = __builtin_LINE());
    void createImage(uint32_t width, uint32_t height, VkFormat format,
                     VkImageTiling tiling, VkImageUsageFlags usage,
                     VkMemoryPropertyFlags properties,
                     VkImage& image, VkDeviceMemory& memory,
                     const char* _vlFile = __builtin_FILE(),
                     int _vlLine = __builtin_LINE());
    VkImageView createImageView(VkImage image, VkFormat format, VkImageAspectFlags aspect);
    VkImageView createImageView(VkImage image, VkFormat format, VkImageAspectFlags aspect, uint32_t mipLevels);
    VkShaderModule createShaderModule(const std::vector<uint32_t>& code);
    std::vector<uint32_t> loadShaderFile(const char* filename);
    // [OQWIT 2026-12-15] site/line default to the CALLER's file:line (no caller edits): the one-shot's
    // GPU-side BEGIN mark carries them, so a loss names which one-shot was on the GPU (gpu_forensics.h).
    VkCommandBuffer beginSingleTimeCommands(const char* site = __builtin_FILE(), int line = __builtin_LINE());
    // [ATLAS-STAGE-LEDGER W1 2026-09-06] optional out-params report the vkQueueSubmit vs
    // vkQueueWaitIdle split to callers that price it; nullptr (the default, every existing
    // caller) => zero measurement cost.
    void endSingleTimeCommands(VkCommandBuffer cmdBuf, double* outSubmitMs = nullptr, double* outWaitMs = nullptr);
    // [OQWIT] a caller that begins with beginSingleTimeCommands but ends + submits the buffer itself
    // (createTextureBatch) calls these: END mark right before its vkEndCommandBuffer, the host stamp
    // after its vkQueueSubmit succeeded. Returns/takes the lane seq (0 = not marked).
    uint32_t oneShotWitnessEnd(VkCommandBuffer cmdBuf);
    void oneShotWitnessSubmitted(uint32_t seq);
    void transitionImageLayout(VkImage image, VkFormat format,
                               VkImageLayout oldLayout, VkImageLayout newLayout);
    static void transitionImageLayout(VkCommandBuffer cmd, VkImage image,
                                      VkImageLayout oldLayout, VkImageLayout newLayout,
                                      uint32_t layerCount, uint32_t levelCount);
    void copyBufferToImage(VkBuffer buffer, VkImage image,
                           uint32_t width, uint32_t height);
    void create1x1Texture(const uint8_t rgba[4], VkFormat format,
                          VkImage& image, VkDeviceMemory& memory, VkImageView& view);
    void createCubemapImage(uint32_t size, uint32_t mipLevels, VkFormat format,
                            VkImageUsageFlags usage, VkImage& image, VkDeviceMemory& memory,
                            const char* _vlFile = __builtin_FILE(),
                            int _vlLine = __builtin_LINE());
    VkImageView createCubemapView(VkImage image, VkFormat format, uint32_t mipLevels);
    VkImageView createCubemapFaceView(VkImage image, VkFormat format, uint32_t face, uint32_t mipLevel);
};

// Free functions
std::string getExeDir();   // UTF-8: open files under it with bgWidePath (user_paths.h)
bool isLayerAvailable(const char* layerName);
uint32_t getValidationErrorCount();
void resetValidationErrorCount();

VKAPI_ATTR VkBool32 VKAPI_CALL vulkanDebugCallback(
    VkDebugUtilsMessageSeverityFlagBitsEXT severity,
    VkDebugUtilsMessageTypeFlagsEXT type,
    const VkDebugUtilsMessengerCallbackDataEXT* data,
    void* userData);
