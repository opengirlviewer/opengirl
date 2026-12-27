/* renderer_c_api.h — Pure C interface to the Vulkan engine.
 *
 * Thin wrapper over renderer_api.h for Haskell foreign import ccall.
 * All C++ references replaced with pointers, no default params,
 * no C++ types. Structs are redeclared as C-compatible POD.
 *
 * Build: compile renderer_c_api.cpp into sl-engine-dll (SHARED target).
 */
#ifndef RENDERER_C_API_H
#define RENDERER_C_API_H

#ifdef __cplusplus
#include <cstdint>
using std::uint8_t;
using std::uint16_t;
using std::uint32_t;
using std::uint64_t;
using std::int32_t;
#else
#include <stdint.h>
#endif

#ifdef __cplusplus
extern "C" {
#endif

#ifdef _WIN32
#  ifdef RENDERER_DLL_EXPORT
#    define RENDERER_API __declspec(dllexport)
#  else
#    define RENDERER_API __declspec(dllimport)
#  endif
#else
#  define RENDERER_API __attribute__((visibility("default")))
#endif

/* ---- Handle types (opaque uint64_t) ---- */
typedef uint64_t BufferHandle_C;
typedef uint64_t TextureHandle_C;
typedef uint64_t MaterialHandle_C;

/* ---- Enums ---- */
typedef uint32_t RenderLayer_C;   /* 0 = Opaque, 1 = Transparent */
typedef uint32_t AlphaMode_C;     /* 0 = Opaque, 1 = Blend, 2 = Mask */
typedef uint32_t BufferType_C;    /* 0 = Vertex, 1 = Index, 2 = skinned vertex (see below) */
/* VQUANT (2026-09-22): renderer_create_buffer(RENDERER_BUFFER_SKINNED_VERTEX, size, data) takes
 * decoded 84-byte SkinnedPBRVertex records (size = count*84) and uploads them through the skinned
 * path (engine/skin_vertex_gpu.h), exactly like Renderer_CreateSkinnedBuffer. Every rigged VB the
 * Haskell side creates MUST use it; type 0 would store records the skinned pipelines cannot read. */
#define RENDERER_BUFFER_SKINNED_VERTEX 2u

/* ---- Structs (C-compatible POD, matching C++ layout exactly) ---- */

typedef struct {
    float pos[3];
    float normal[3];
    float texCoord[2];
    float tangent[4];
    uint8_t color[4];
} PBRVertex_C;

typedef struct {
    float offset[2];
    float scale[2];
    float rotation;
} TextureTransform_C;

typedef struct {
    float baseColor[4];
    float metallic;
    float roughness;
    float emissiveFactor[3];
    /* 4 bytes padding here to align TextureHandle (uint64_t) */
    TextureHandle_C albedoTexture;
    TextureHandle_C normalTexture;
    TextureHandle_C metallicRoughnessTexture;
    TextureHandle_C emissiveTexture;
    AlphaMode_C alphaMode;
    float alphaCutoff;
    uint8_t doubleSided;  /* bool */
    uint8_t fullbright;
    uint8_t isPBR;
    uint8_t legacyAuthored; /* 0=none, 1+authored alpha mode; occupies prior padding */
    TextureTransform_C uvTransform[4];
    /* PBR phase-2; appended so all pre-existing C/Haskell offsets stay fixed. */
    float normalScale;
    float occlusionStrength;
    uint8_t hasOcclusionTexture;
    uint8_t uvTransformIsKHR[4];
    uint8_t samplerCodes[4];
    uint8_t legacySpecularPresent;  /* RICH S1b: authored UUID presence, not opacity */
    uint8_t legacyNormalPresent;
    uint8_t legacySpecularContract; /* 1 = tagged non-PBR spec/gloss/environment */
    TextureHandle_C clearcoatTexture;
    TextureHandle_C clearcoatRoughnessTexture;
    TextureHandle_C clearcoatNormalTexture;
    float clearcoatFactor;
    float clearcoatRoughness;
    float clearcoatNormalScale;
    uint8_t hasClearcoatTexture;
    uint8_t hasClearcoatRoughnessTexture;
    uint8_t hasClearcoatNormalTexture;
    uint8_t clearcoat;
    TextureTransform_C clearcoatUvTransform[3];
    uint8_t clearcoatUvTransformIsKHR[3];
    uint8_t clearcoatSamplerCodes[3];
    uint8_t _padClearcoat[6];
    TextureHandle_C transmissionTexture;
    TextureHandle_C thicknessTexture;
    float transmissionFactor;
    float thicknessFactor;
    float attenuationDistance;
    float attenuationColor[3];
    float ior;
    uint8_t hasTransmissionTexture;
    uint8_t hasThicknessTexture;
    uint8_t transmission;
    uint8_t volume;
    TextureTransform_C transmissionUvTransform;
    TextureTransform_C thicknessUvTransform;
    uint8_t transmissionUvTransformIsKHR;
    uint8_t thicknessUvTransformIsKHR;
    uint8_t transmissionSamplerCode;
    uint8_t thicknessSamplerCode;
} MaterialParams_C;

typedef struct {
    float viewMatrix[16];
    float projMatrix[16];
    float position[3];
} CameraParams_C;

typedef struct {
    BufferHandle_C  vertexBuffer;
    BufferHandle_C  indexBuffer;
    uint32_t        firstVertex;
    uint32_t        vertexCount;
    uint32_t        firstIndex;
    uint32_t        indexCount;
    MaterialHandle_C material;
    float           modelMatrix[16];
    float           worldCenter[3];
    float           worldRadius;
    RenderLayer_C   renderLayer;
    uint8_t         index32;  /* bool */
    uint8_t         _pad0[3];
} DrawCommand_C;

typedef struct {
    void*    windowHandle;
    uint32_t width;
    uint32_t height;
    uint8_t  useExternalSurface;  /* bool */
    uint8_t  _pad0[7];           /* padding to align vkSurfaceKHR */
    void*    vkSurfaceKHR;
} RendererConfig_C;

typedef struct {
    float sunDirection[3];
    float sunColor[3];
    float ambientIntensity;
} EnvironmentParams_C;

typedef struct {
    uint32_t type;       /* 0 = Directional, 1 = Point */
    float direction[3];
    float position[3];
    float color[3];
    float intensity;
    float radius;
    float falloff;       /* [LLAW] authored LIGHT falloff */
    float ambiance;      /* [LLAW] projector ambiance */
    float coneCos;       /* [LLAW] projector cos(FOV/2); <= -1.5 = omni */
    float axis[3];       /* [LLAW] projector emission direction (engine space) */
} LightData_C;

typedef struct {
    float sunDirection[3];
    float moonDirection[3];
    float sunlightColor[3];
    float ambientColor[3];
    float blueDensity[3];
    float blueHorizon[3];
    float hazeDensity;
    float hazeHorizon;
    float cloudColor[3];
    float cloudShadow;
    float cloudScale;
    float sunScale;
    float gamma;
    float glow[3];
    float maxY;
    float densityMultiplier;
    float distanceMultiplier;
    float moonBrightness;
    float starBrightness;
    float cloudDensity;  /* bug-fsi-cloudy-sky 2026-05-17: procedural cloud coverage (0..1). Parsed from cloud_pos_density1.b. */
    float moonScale;
    uint8_t sunTextureId[16];
    uint8_t moonTextureId[16];
} SkyParams_C;

typedef struct {
    /* water-arc Phase 1: 19 used floats + 1 pad + a texture id = 96 bytes (matches
     * Haskell Storable WaterParams + WaterParams in renderer_types.h +
     * SceneUBOData::waterParam0..4 vec4 slots). */
    float waterHeight;
    float fogColor[3];
    float fogDensity;
    float normalScale[3];    /* was scalar; FSI EEP supplies (0, 4.3, 4.4) */
    float fresnelScale;
    float fresnelOffset;
    float phaseTime;
    float blurMultiplier;
    float waveDir1[2];
    float waveDir2[2];
    float scaleAbove;
    float scaleBelow;
    float underwaterFogMod;
    float _pad;
    uint8_t waveTextureId[16];
} WaterParams_C;

/* ---- Mesh Cache (variant B off-heap, session-22) ---- */
/* Opaque handles (pointer-based, unlike BufferHandle_C integer). */
typedef struct MeshBuffersC_S* MeshBuffersHandle_C;
typedef struct SkinInfoC_S*    SkinInfoHandle_C;

/* Submesh index range within a VB/IB pair: (startIndex, indexCount). */
typedef struct {
    int32_t start_index;
    int32_t index_count;
} MeshBuffersRange_C;

/* POD input struct for passing a lower-LOD's buffers into mesh_buffers_create.
 * present=0 → LOD absent (all other fields ignored). submesh_ranges memory is
 * caller-owned; mesh_buffers_create copies it internally. */
typedef struct {
    uint8_t present;
    uint8_t _pad[3];
    BufferHandle_C vertex_buffer;
    BufferHandle_C index_buffer;
    uint32_t index_count;
    uint32_t submesh_count;
    const MeshBuffersRange_C* submesh_ranges;
} LODBuffersC_C;

/* ---- Lifecycle ---- */
RENDERER_API void renderer_init(const RendererConfig_C* config);
RENDERER_API void renderer_shutdown(void);

/* AV parallel-track diagnostic (2026-07-05): register the Haskell off-heap crash
 * breadcrumb pointers (crash phase / occlusion section / palette section, all
 * `long long`-sized off-heap Ints) plus the committed GHC RTS heap extent bounds,
 * and install a first-hook Vectored Exception Handler that, on the FIRST access
 * violation (0xC0000005), dumps those breadcrumbs + the faulting address + access
 * type + a coarse address classification to STDERR, then ALWAYS returns
 * EXCEPTION_CONTINUE_SEARCH so GHC's own RTS VEH still prints "Access violation in
 * generated code" and the process dies normally. Handler is async-safe (no malloc,
 * no CRT stdio, no Haskell re-entry) and one-shot. Safe to call before
 * renderer_init (only needs windows.h). The caller supplies the coarse committed
 * RTS-megablock extent; 0/0 disables only the GHC-heap class and is rejected by
 * OpenGirl's startup bridge. */
RENDERER_API void renderer_register_crash_crumbs(const long long* phasePtr,
                                                 const long long* occlPtr,
                                                 const long long* palPtr,
                                                 unsigned long long ghcHeapLo,
                                                 unsigned long long ghcHeapHi);
/* Quiet runtime refresh. Bounds only widen, so decommit never removes coverage
 * for an address that was previously part of the RTS heap extent. */
RENDERER_API void renderer_update_crash_heap_bounds(unsigned long long ghcHeapLo,
                                                    unsigned long long ghcHeapHi);

/* v2 Phase 2A.3: set hover-mesh hash for composite outline pass. enable=0 disables. */
RENDERER_API void renderer_set_hover_hash(uint32_t hash, uint32_t enable);
/* 2026-09-13: whole-avatar hover outline. Feed the avatar's own mesh hash plus every
 * mesh it owns; the composite pass then glows the union's outer silhouette only.
 * Call AFTER renderer_set_hover_hash, which clears the set. The array must be
 * ASCENDING and UNIQUE (the outline pass binary-searches it). Max 1024 entries. */
RENDERER_API void renderer_set_hover_hash_set(const uint32_t* hashes, uint32_t count);

/* v2 Phase 2A.4: verification-harness API. Atomic-counter read/reset + visible-mesh
   enumeration + cumulative engine frame counter. */
RENDERER_API void     renderer_reset_hover_pixel_count(void);
RENDERER_API uint32_t renderer_get_hover_pixel_count(void);
RENDERER_API void     renderer_get_visible_mesh_hashes(uint32_t* outHashes,
                                                       float* outScreenAreas,
                                                       uint32_t* outCount,
                                                       uint32_t maxCount);
RENDERER_API uint64_t renderer_get_engine_frame_count(void);
RENDERER_API uint32_t renderer_sample_mesh_hash_at(int32_t x, int32_t y);

/* BLINK-CATCHER: publish the HASKELL render-loop frame counter (the `f=N` printed by every
 * witness line, the perf-CSV `frame` column, and replay_bench.ps1's scrape) to the engine.
 * The blink ring stamps its images and manifest with THIS number, not the engine's, so the
 * frames a dump names can be replayed to directly. Call once per frame; cheap (one relaxed
 * store). Harmless when the recorder is disabled. */
RENDERER_API void     renderer_blink_frame(uint64_t haskell_frame);

/* M2 (geometry-oracle): full G-buffer position + mesh-hash readback.
 * See Renderer_ReadbackGBufferPositionHash in renderer_api.h for semantics.
 * M2-B stub returns 0 with *out_width = *out_height = 0. */
RENDERER_API int32_t renderer_readback_gbuffer_position_hash(float* pos_out,
                                                              uint32_t* hash_out,
                                                              int32_t* out_width,
                                                              int32_t* out_height);

/* TP reset: destroy all dynamic GPU resources. Safe between frames.
   Calls vkDeviceWaitIdle, resets all pools, clears texture/VB caches. */
RENDERER_API void renderer_reset_all_resources(void);

/* ---- Buffer management ---- */
RENDERER_API BufferHandle_C renderer_create_buffer(BufferType_C type, uint32_t size, const void* data);
RENDERER_API void renderer_destroy_buffer(BufferHandle_C handle);
/* Phase B trigger signal: monotonic count of atlas-suballocator full events
 * (vertex + index combined). Haskell mesh-cache polls each frame; on increase,
 * runs LRU eviction over CEReady entries to release oldest. */
RENDERER_API uint64_t renderer_get_atlas_full_count(void);

/* Session-30 V1 atlas-eviction telemetry: per-atlas live-byte usage + largest
 * contiguous free region + (2026-06-16 fix #3) per-atlas small/med-zone-starved
 * flag (1=starved). Read once per render frame from Haskell preemptive eviction
 * trigger. Out-params: caller-owned storage. nullable pointers OK. */
RENDERER_API void renderer_get_atlas_usage_stats(
    uint32_t* out_v_used, uint32_t* out_v_cap,
    uint32_t* out_i_used, uint32_t* out_i_cap,
    uint32_t* out_v_max_free, uint32_t* out_i_max_free,
    uint32_t* out_v_small_starved, uint32_t* out_i_small_starved);

/* Host-tier eviction (2026-06-12): aggregate HOST atlas used/capacity bytes —
 * the warm-drop ("Trigger B") pressure signal. */
RENDERER_API void renderer_get_host_atlas_usage(uint32_t* out_used, uint32_t* out_cap);
/* [TPFIX B] (lane B 2026-09-30) cumulative host-atlas allocations refused for room (the "[host_atlas] FULL" lines,
 * vertex + index). A new symbol: an older DLL fails to resolve it at load, which is the intended failure. */
RENDERER_API uint64_t renderer_get_host_atlas_full_count(void);

/* T12FREEZE ARM A′ (2026-08-18): materialize the 2048+512 MB HOST_VISIBLE host
 * atlases NOW, at the login-complete boundary, instead of lazily under the
 * first tier demote (which lands on the render thread mid-flight and freezes
 * it — p50 209 ms, max 2,913 ms, 69/69 demoting legs).
 * No-op unless OPENGIRL_HOST_ATLAS_PREWARM=login; idempotent.
 * PIN_RENDER — creates + maps Vulkan buffers. Call from the render thread. */
RENDERER_API void renderer_prewarm_host_atlas(void);

/* Leak-fix (2026-06-25) Step 3: residual bump-pool live bytes/blocks + the
 * cumulative host-atlas spill volume. The eyes-free proof the createBuffer spill
 * routes to the bounded host atlas (host_spill_bytes climbs, live_blocks ≈ 0)
 * rather than growing the unbounded bump pool. Out-params caller-owned. */
RENDERER_API void renderer_get_mem_pool_stats(uint64_t* out_live_bytes,
                                              uint32_t* out_live_blocks,
                                              uint64_t* out_host_spill_bytes);

/* ---- Texture management ---- */
RENDERER_API TextureHandle_C renderer_create_texture(uint32_t width, uint32_t height, const void* rgbaPixels);
RENDERER_API TextureHandle_C renderer_create_texture_ui(uint32_t width, uint32_t height, const void* rgbaPixels);
RENDERER_API void renderer_destroy_texture(TextureHandle_C handle);
RENDERER_API TextureHandle_C renderer_create_texture_ex(uint32_t width, uint32_t height,
                                                         const void* pixels, uint32_t components,
                                                         uint8_t flipY);
/* Make a texture a UI picture: the id UI_DRAW_IMAGE draws it by (0 if it is no texture).
   Call once per texture, cache the result. After renderer_destroy_texture the id draws nothing. */
RENDERER_API uint64_t renderer_texture_to_imgui_id(TextureHandle_C handle);

/* ---- Material management ---- */
RENDERER_API MaterialHandle_C renderer_create_material(const MaterialParams_C* params);
/* [LEGACY-FACE-SIGN] the draw builder's mint for a single-sided legacy prim face: the same create plus the face's
   sign s (+1 / -1; anything else = 0 = renderer_create_material). Not in MaterialParams_C, so its ABI is unchanged. */
RENDERER_API MaterialHandle_C renderer_create_material_face_sign(const MaterialParams_C* params, float legacyFaceSign);
RENDERER_API void renderer_destroy_material(MaterialHandle_C handle);

/* ---- Frame submission ---- */
RENDERER_API void renderer_prepare_frame(void);
RENDERER_API void renderer_begin_frame(void);
RENDERER_API void renderer_clear_draws(void);
RENDERER_API void renderer_end_frame(void);
RENDERER_API void renderer_record_scene(void);
RENDERER_API void renderer_submit_and_present(void);

/* ---- Draw submission ---- */
RENDERER_API void renderer_submit_draws(const DrawCommand_C* commands, uint32_t count);
RENDERER_API void renderer_submit_skinned_draws(const void* commands, uint32_t count);
/* v2 Phase 2A Pivot B (2026-05-13): parallel hash array variants. `hashes` must be a uint32_t[count]
   indexed identically to `commands`. Use 0 for "no hash / no hover" entries. */
RENDERER_API void renderer_submit_draws_with_hashes(const DrawCommand_C* commands, const uint32_t* hashes, uint32_t count);
RENDERER_API void renderer_submit_skinned_draws_with_hashes(const void* commands, const uint32_t* hashes, uint32_t count);
RENDERER_API void renderer_submit_terrain_draws(const DrawCommand_C* commands, uint32_t count);
RENDERER_API void renderer_submit_water_draws(const DrawCommand_C* commands, uint32_t count);
RENDERER_API void renderer_submit_hud_draws(const DrawCommand_C* commands, uint32_t count);

/* ---- Terrain (P5c heightmap + LOD) ----
   Haskell viewer drives the engine's TerrainSystem through these.
   gridsPerEdge for SL regions = TERRAIN_GRIDS_PER_EDGE (257).
   auto_submit = updateLOD(camPos) + push TerrainSystem draws into the terrain list. */
RENDERER_API void renderer_terrain_load_heightmap(const float* data, uint32_t gridsPerEdge);
RENDERER_API void renderer_terrain_set_textures(TextureHandle_C layer0, TextureHandle_C layer1,
                                                 TextureHandle_C layer2, TextureHandle_C layer3);
RENDERER_API void renderer_terrain_set_params(float startHeight, float heightRange, float detailScale);
RENDERER_API void renderer_terrain_set_origin(float x, float y, float z);
/* [SL-GROUND] The region's ground settings, so that its four ground pictures lie where Second Life shows them.
   s.. / r.. = TerrainStartHeight / TerrainHeightRange 00, 01, 10, 11 of the RegionHandshake; globalX / globalY = the
   region's place in metres (region handle, high / low half). Any thread; computes about 66000 points on the caller's. */
RENDERER_API void renderer_terrain_set_ground_mix(float s00, float s01, float s10, float s11,
                                                  float r00, float r01, float r10, float r11,
                                                  uint32_t globalX, uint32_t globalY);
RENDERER_API void renderer_terrain_auto_submit(const float cameraPos[3]);

/* ---- Camera ---- */
RENDERER_API void renderer_set_camera(const CameraParams_C* camera);
RENDERER_API void renderer_set_camera_matrices(const float view[16], const float proj[16], const float pos[3]);
RENDERER_API void renderer_get_camera(float outView[16], float outProj[16], float outPos[3]);
/* Terrain distance cull (yeuph 2026-06-18): Haskell pushes the live gsDrawDistance each frame;
   the engine distance-culls terrain patches beyond this radius (angle-independent — never blinks). */
RENDERER_API void renderer_set_terrain_draw_distance(float meters);

/* SHADOW-QUALITY SLIDER (2026-08-04): shadow map edge in texels.
 * Accepts 1024|2048|4096|8192 (8192 clamped down if unsupported). Applies live. */
RENDERER_API void     renderer_set_shadow_quality(uint32_t sizeTexels);
/* WATER QUALITY: 1 = Standard, 2 = High. Applies live; get = what is really drawn (High falls back to Standard on a card that can't). */
RENDERER_API void     renderer_set_water_quality(uint32_t quality);
RENDERER_API uint32_t renderer_get_water_quality(void);
RENDERER_API void     renderer_set_shadows_off(int32_t off);   /* [SHADOWS-OFF] nonzero = no casters drawn */
RENDERER_API uint32_t renderer_get_shadow_quality(void);

/* ADVANCED GRAPHICS > SHADOWS (2026-09-14, owner ruling): live shadow CASTER distance
 * in metres, avatar and object halves separately. Both ship at 24 m and are seeded
 * together from OPENGIRL_SHADOW_DIST_M, so (24, 24) is the pre-panel behaviour. */
RENDERER_API void     renderer_set_shadow_caster_distance(float avatarMeters, float objectMeters);
/* [M8 lane M 10-02] Prefs > Advanced Graphics > Mesh detail. mode: -2 AUTO (= FAITHFUL on every card, Envy ruling
 * 10-02: LOSSY / AGGRESSIVE come only from atlas pressure, distant bands first, or the user's pick), -1 OFF,
 * 0 FAITHFUL, 1 LOSSY, 2 AGGRESSIVE. Returns the tier now in force (-1..2). Render thread. */
RENDERER_API int32_t  renderer_set_mesh_detail(int32_t mode);

/* MESH DECIMATOR (R7.1 generated-LOD) live toggle (2026-09-17): 1 = on, 0 = off.
 * Flips the runtime override; OPENGIRL_GENLOD=0 still opts the decimator out. */
RENDERER_API void renderer_set_genlod_enabled(uint8_t enabled);

/* MESH DECIMATOR QUALITY (R7.1 generated-LOD) live preset (2026-09-18): sets the theta BASE,
 * the sub-pixel angle threshold BEFORE the render-height scaling. Higher = more aggressive
 * decimation (fewer triangles, faster). Applies live; no restart. This is the same knob
 * OPENGIRL_GENLOD_THETA seeds, and when that env is set it PINS the base, so this call is
 * ignored and a bench leg keeps its own threshold. Non-positive values are ignored. */
RENDERER_API void renderer_set_genlod_theta(float v);
/* R7.1 band-ladder runtime setters (2026-09-18). theta2 is a live visual control (tier 2 armed); the two
 * fraction setters are NOT live -- band bytes are welded at mesh-create time and nothing re-welds them yet.
 * Every setter is a no-op while its env gate is set. */
RENDERER_API void renderer_set_genlod_band_frac(float v);
RENDERER_API void renderer_set_genlod_band2_frac(float v);
RENDERER_API void renderer_set_genlod_theta2(float v);
/* [QEM TIERS 2026-09-22] decimator tier: 0 OFF, 1 FAITHFUL (default), 2 LOSSY, 3 AGGRESSIVE (see mesh_decimate.h).
 * Ignored while OPENGIRL_DECIMATOR_TIER pins it. Applies to bands built after the call; OFF is live. */
RENDERER_API void     renderer_set_decimator_tier(uint32_t tier);
RENDERER_API uint32_t renderer_get_decimator_tier(void);

/* M80: 0=Native, 1440=aspect-derived 1440p, 1080=aspect-derived 1080p. */
RENDERER_API void renderer_set_render_resolution(uint32_t targetHeight);
/* HWND owner/render thread. Returns 1 on success; 0 leaves the preference unsaved. */
RENDERER_API uint8_t renderer_set_windowed(uint8_t windowed);
RENDERER_API uint8_t renderer_is_windowed(void);

/* ---- HUD camera (orthographic, for screen-space HUD attachments) ---- */
RENDERER_API void renderer_set_hud_camera(const float view[16], const float proj[16], const float pos[3]);
RENDERER_API void renderer_skip_hud_rebuild(void);
RENDERER_API void renderer_invalidate_hud_cache(void);
RENDERER_API void renderer_skip_scene_rebuild(void);
RENDERER_API void renderer_skip_imgui_rebuild(void);

/* ---- GPU-driven Phase 1: Surgical transform SSBO updates ---- */

/* Write a single model matrix directly to the transform SSBO at the given slot.
   transformIndex must be a valid slot from the draw-to-transform map. */
RENDERER_API void renderer_update_transform(uint32_t transformIndex, const float modelMatrix[16]);

/* Batch version: update N transforms in one call.
   indices[i] = SSBO slot, matrices = N×16 floats (column-major mat4). */
RENDERER_API void renderer_update_transforms_batch(
    const uint32_t* transformIndices, const float* modelMatrices, uint32_t count);

/* Copy the draw-to-transform map (opaque draws only).
   Maps original submission index → SSBO slot (UINT32_MAX = dropped by budget).
   Returns number of entries written. */
RENDERER_API uint32_t renderer_get_draw_transform_map(uint32_t* outIndices, uint32_t maxCount);

/* ---- Environment ---- */
RENDERER_API void renderer_set_environment(const EnvironmentParams_C* env);
RENDERER_API void renderer_set_sky_params(const SkyParams_C* sky);
RENDERER_API void renderer_set_water_params(const WaterParams_C* water);
RENDERER_API void renderer_set_lights(const LightData_C* lights, uint32_t count);
/* [INDOOR] GAP row e: authored box probes as indoor volumes (Viewer/IndoorVolumes.hs, on change only).
 * boxes = count x 16 floats: centre.xyz,0 then 3 x (unit engine axis.xyz, half extent). count > 16 is
 * clamped; any non-finite value drops the list (count 0 = today's lighting). */
RENDERER_API void renderer_set_indoor_boxes(uint32_t count, const float* boxes, float kSky, float kHemi);

/* ---- Window ---- */
RENDERER_API void renderer_notify_resize(uint32_t width, uint32_t height);

/* ---- Texture pipeline ---- */
/* distSq: camera-relative squared distance hint for upload-ordering priority
 *         (lower = uploaded sooner; pass +inf when unknown / cold-load).
 * inFrustum: session-37 axis-2 diagnostic — 1 if owning object intersects
 *         the camera frustum at the time queueUpload is called, 0 otherwise.
 *         Engine accumulates per-frame queued + completed counters split by
 *         this flag; the texUploads* fields on FrameStats_C expose the rates. */
RENDERER_API uint8_t  renderer_queue_texture_upload(const uint8_t uuid[16], const uint8_t* data,
                                                     uint32_t width, uint32_t height,
                                                     uint32_t components, int32_t discardLevel,
                                                     float distSq, uint8_t inFrustum, uint8_t allow_downgrade);
RENDERER_API TextureHandle_C renderer_lookup_texture(const uint8_t uuid[16]);
RENDERER_API void renderer_credit_texture_lookup(uint8_t resident,
                                                  uint32_t additional_count);
RENDERER_API uint64_t renderer_texture_lookup_frame_number(void);
/* FOLIAGE-ALPHA: LL analyzeAlpha verdict — 1 = soft-alpha texture (faces alpha-BLEND
 * in the forward pass), 0 = near-1-bit/opaque/unknown. */
RENDERER_API uint8_t renderer_texture_is_soft_alpha(const uint8_t uuid[16]);
/* FOLIAGE-ALPHA: drain verdict-flip UUIDs (16 bytes each into out, up to maxCount). */
RENDERER_API uint32_t renderer_drain_soft_alpha_flips(uint8_t* out, uint32_t maxCount);
/* [AMCENSUS] alpha-content profile for the auto-alpha-mask eligibility census (war-table
 * GPU lever 2). 0 = no analysis published for this texture (the honest UNKNOWN bucket);
 * otherwise 0x1000000 | (hasAlphaChan << 16) | (alphaZeroPct << 8) | alphaExtremesPct.
 * alphaExtremesPct = percent of raw texels with alpha <=0.02 or >=0.98 (binariness);
 * alphaZeroPct = percent with alpha <=0.02 alone (is the channel cutting anything?). */
RENDERER_API uint32_t renderer_texture_alpha_profile(const uint8_t uuid[16]);
/* [ALPHACULL] RUNG D2 (2026-09-15): the EXACT whole-plane maximum texel alpha, used to
 * drop a rigged face whose texture can never pass its own material's alpha-mask cutoff
 * from BOTH the skinned G-buffer and the skinned shadow pass. 0 = UNKNOWN, which means
 * DRAW THE FACE (never decoded / reduced level only / cached BC7 blocks / decode failed);
 * otherwise 0x100 | maxAlpha, so a published max of 0 stays distinguishable from silence. */
RENDERER_API uint32_t renderer_texture_alpha_max(const uint8_t uuid[16]);
/* [OPAQUEPROOF] 1 = the texture is PROVEN to sample alpha 1 everywhere (no alpha channel, or
 * an exact full-resolution plane with min 255); 2 = CENSUS ONLY, a downscaled level read all
 * 255 (not a proof); 0 = neither. Only 1 may change a route (keep the authored blend). */
RENDERER_API uint32_t renderer_texture_opaque_proof(const uint8_t uuid[16]);
/* FOLIAGE-REPEAT: max |TE repeat| recorded for a texture at emit (0 = unknown).
 * Haskell texture-discard targeting divides distSq by clamp(repeat,1,32)^2 so an
 * N-times-tiled texture decodes ~N-times sharper (LL virtual-size parity). */
RENDERER_API float renderer_texture_max_repeat(const uint8_t uuid[16]);
/* FOLIAGE-REPEAT: bulk snapshot (uuid16+float32 = 20B records, returns TOTAL) for the
 * render-thread refit/sharpen pass — one lock per pass, not per-uuid. */
RENDERER_API uint32_t renderer_snapshot_max_repeats(uint8_t* out_buf, uint32_t max_out);
// EVICTION-TEST (yeuph 2026-06-27): hard-pin a resident texture so it can't be evicted.
RENDERER_API void renderer_pin_texture(TextureHandle_C handle);
/* [HUDPIN] Replace the HUD texture pin group with these count*16-byte UUIDs (call only when the
 * set changes). Applied on the render thread at the next processQueue; pins survive the TP clear
 * and LRU eviction, and UUIDs that leave the set are unpinned. */
RENDERER_API void renderer_set_hud_pinned_textures(const uint8_t* uuids, uint32_t count);
RENDERER_API uint32_t renderer_process_texture_queue(uint32_t maxCount);
RENDERER_API uint32_t renderer_consume_drawgate_visible_uploads(void);
RENDERER_API void     renderer_texture_clear_all(void);

/* ---- Engine-side J2C decode ----
 * renderer_queue_texture_upload_j2c() hands RAW classic-J2C codestream bytes to
 * the engine: it decodes to RGBA8 on the CPU (OpenJPEG, j2c_decode.h) and feeds
 * the same queueUpload→BC7 pipeline as renderer_queue_texture_upload, returning
 * the decoded dimensions via outWidth/outHeight. discardLevel, distSq,
 * inFrustum carry the same meaning as renderer_queue_texture_upload.
 *
 * NVJ-DELETE (2026-10-28): the nvJPEG2000 GPU lane (cudart + nvjpeg2k DLLs) is
 * deleted. renderer_nvjpeg2k_available() and renderer_last_decode_path() remain
 * as constant-0 stubs so the Haskell caller links and runs unchanged; remove
 * them together with the Haskell-side cleanup ticket. */

/* ---- renderer_queue_texture_upload_j2c return contract ----
 *
 * RETURN IS A QUAD-STATE (2026-07-26). It used to be 1/0, where 0 meant BOTH
 * "the codestream would not decode" and "the engine declined to queue it" --
 * two outcomes the caller must answer differently. That was survivable only
 * because the Haskell caller re-decoded on the CPU and re-classified there; the
 * moment that fallback is retired, the conflation becomes the WHITE-BODIES bug
 * (TextureCache.hs: a rejection "recorded SUCCESS regardless, poisoning
 * residency bookkeeping -> white bodies").
 *
 *   RENDERER_TEXUP_DECODE_FAILED = 0  the codestream did not decode, or the
 *                                     pixels were unusable. MARK IT FAILED.
 *                                     outWidth/outHeight are NOT written.
 *   RENDERER_TEXUP_OK            = 1  decoded and queued. Full success.
 *   RENDERER_TEXUP_BACKPRESSURE  = 2  decoded fine; engine's pending-upload
 *                                     backlog is saturated, or a re-fit
 *                                     cooldown has not expired. RETRY LATER.
 *                                     Do NOT mark failed.
 *   RENDERER_TEXUP_SKIPPED_RES   = 3  decoded fine; the GPU already holds this
 *                                     texture at >= this resolution (or the
 *                                     re-fit was not strictly smaller). This is
 *                                     a NORMAL outcome, not an error. Treat as
 *                                     success for residency purposes: do NOT
 *                                     retry and do NOT mark failed.
 *                                     Also the answer, with size 0 x 0, once
 *                                     the viewer is closing: nothing is decoded
 *                                     any more (j2c::stopped()).
 *                                     (texture_manager.cpp carries a "~77%"
 *                                     figure for this class -- UNVERIFIED; an
 *                                     BoxName counter measured it at ZERO over 5250
 *                                     decodes, 2026-07-26. The contract does not
 *                                     depend on the rate.)
 *
 * WHY 1 STILL MEANS OK, AND WHY THAT IS NOT NEGOTIABLE: there is exactly one
 * consumer of this value (TextureCache.hs `if rc == 1`), and a DLL/exe version
 * skew produces NO link error -- it fails silently at runtime. Every code a
 * stale caller can misread must therefore degrade toward RETRY, never toward
 * FALSE SUCCESS. With this encoding a stale caller reads 2 and 3 as "not 1",
 * falls back to its CPU decode, and behaves exactly as it does today. An
 * encoding that remapped success (e.g. 2=ok) would make a stale caller read a
 * rejection AS success -- reintroducing, silently, the very bug the quad-state
 * exists to prevent. */
#define RENDERER_TEXUP_DECODE_FAILED  0
#define RENDERER_TEXUP_OK             1
#define RENDERER_TEXUP_BACKPRESSURE   2
#define RENDERER_TEXUP_SKIPPED_RES    3

/* NVJ-DELETE stub: always 0 (no GPU decode lane). */
RENDERER_API uint8_t  renderer_nvjpeg2k_available(void);

/* NVJ-DELETE stub: always 0 (= the last decode ran on the CPU, which is now the
 * only lane). Was: which lane decoded the caller's LAST
 * renderer_queue_texture_upload_j2c on THIS thread, 1 = nvJPEG2000/GPU. */
RENDERER_API uint8_t  renderer_last_decode_path(void);

/* NVJ-DELETE r2 (2026-10-28): VkPhysicalDeviceProperties::vendorID of the
 * selected device (0x10DE = NVIDIA); 0 before renderer_init has selected one.
 * Keys the Haskell re-fit vendor gate, which used to ride on
 * renderer_nvjpeg2k_available(). Call after renderer_init. */
RENDERER_API uint32_t renderer_gpu_vendor_id(void);

RENDERER_API uint8_t  renderer_queue_texture_upload_j2c(const uint8_t uuid[16],
                                                        const uint8_t* j2c, uint32_t j2cLen,
                                                        int32_t discardLevel, float distSq,
                                                        uint8_t inFrustum,
                                                        uint32_t* outWidth, uint32_t* outHeight,
                                                        uint8_t allow_downgrade);

/* ---- Engine-side CPU J2C decode (OpenJPEG), ASYNC pool ----
 * See engine/j2c_decode.h for the full rationale. Short version: until now the
 * only CPU J2C decoder lived in Haskell behind `safe` FFI, so on any machine
 * without an NVIDIA GPU 100% of texture decodes ran on the Haskell runtime.
 * These entry points move the decode onto an engine-owned pool of
 * below-normal-priority threads, sized to use idle cores without competing with
 * the render thread.
 *
 * renderer_j2c_submit() COPIES the codestream into engine memory and returns
 * IMMEDIATELY. The caller neither blocks nor holds a capability.
 *   returns 1 = accepted, 0 = REJECTED (byte budget / queue full).
 *
 * ⚠ A REJECTION IS NOT A DECODE FAILURE. Rejection is backpressure — retry
 * later and do NOT mark the texture failed. Marking a rejected texture as
 * resolved is the documented WHITE-BODIES bookkeeping bug. Decode failures
 * arrive separately, via renderer_j2c_drain_failures().
 *
 * ⛔ renderer_j2c_drain_failures() is SUPERSEDED (Inc-2b) and ALWAYS RETURNS 0.
 * It reported decode FAILURES only, which is not enough: the caller's
 * bookkeeping branches FOUR ways (see the RENDERER_TEXUP_* block above), and a
 * failures-only channel says nothing about rc=1 or rc=3 — so a texture that
 * decoded FINE would be believed resident and never recorded, which is the
 * white-bodies class by another route. The symbol is retained only so that
 * removing an export cannot force an import-lib regeneration; it warns once and
 * names its replacement. USE renderer_j2c_drain_completions().
 *
 * renderer_j2c_stats() is telemetry; any out-pointer may be NULL. */
/* TAM INC-2b: `screenFloorLevel` is the caller's screen-space discard floor for
 * this texture -- the value of `screenFloorDiscard nativeDim objRadius hpx
 * distSq`, the SAME function the re-fit pass and the [TAM-CENSUS] instrument
 * use -- or NEGATIVE for "no honest floor, do not clamp". The engine admits at
 * max(discardLevel, clamp(screenFloorLevel - HEADROOM, 0, 4)), applied at Job
 * construction so it lands before the (uuid, discardLevel)-keyed BC7 cache
 * lookup. Opt out with OPENGIRL_TAM_ADMIT=0. See engine/tam_admit.h.
 *
 * This is the ONE field INC-2b is allowed to add (design sec 2.2). It is a
 * plain trailing int on an extern-"C" export, so the symbol name is unchanged
 * and no import-library regeneration is implied. */
RENDERER_API uint8_t  renderer_j2c_submit(const uint8_t uuid[16],
                                          const uint8_t* j2c, uint32_t j2cLen,
                                          int32_t discardLevel, float distSq,
                                          uint8_t inFrustum, uint8_t allow_downgrade,
                                          int32_t screenFloorLevel);
RENDERER_API uint32_t renderer_j2c_drain_failures(uint8_t* outUuids, uint32_t maxCount);

/* ---- Async J2C decode: the COMPLETION CHANNEL (Inc-2b) ----
 *
 * One terminal outcome for one submitted codestream. Every outcome travels this
 * channel — success, resolution-skip, backpressure and failure alike — because
 * the synchronous path's bookkeeping is a FOUR-way branch and async decouples
 * the outcome from the call that caused it.
 *
 * `rc` is a RENDERER_TEXUP_* code, THE SAME ENCODING the synchronous
 * renderer_queue_texture_upload_j2c() returns. That is deliberate: a second
 * encoding for the async path is how an arity mistake gets made twice, and there
 * is exactly one consumer shape for both paths. Apply the identical table:
 *   1 -> record the resident discard level AND clear retry state
 *   3 -> clear retry state ONLY (a NORMAL outcome; recording the discard level
 *        here would corrupt the resident level — see the RENDERER_TEXUP_ block)
 *   2 -> nothing; the caller retries. Do NOT mark failed.
 *   0 -> the failure path (markFailed / prefix fallback)
 *
 * `discardLevel` and `srcLen` are ECHOED from the submit, not recomputed. The
 * same UUID can legitimately be in flight at two discard levels at once
 * (progressive refinement 64->128->...->1024), so the caller cannot correlate
 * them itself, and a mis-correlated discard level is a silently WRONG residency
 * record. srcLen is echoed because by completion time the codestream is gone and
 * the failure path needs the prefix length.
 *
 * ⚠ THE LAYOUT IS FIXED AND PADDING IS EXPLICIT. A Haskell Storable peeks these
 * fields at literal byte offsets; compiler-chosen padding would agree only by
 * coincidence and then diverge with NO link error and wrong bytes at runtime.
 * sizeof == 36, alignof == 4, asserted on the C++ side.
 *
 * `width`/`height` are 0 when rc == 0 (nothing decoded). They are NOT overloaded
 * to carry anything else on that path.
 *
 * Fills `out` (room for maxCount records) and returns how many were written.
 * Drained entries are removed. Call once per frame from the render thread. */
typedef struct RendererJ2cCompletion {
    uint8_t  uuid[16];       /*  0..15 */
    uint8_t  rc;             /* 16      RENDERER_TEXUP_* */
    uint8_t  _pad[3];        /* 17..19  explicit, see above */
    int32_t  discardLevel;   /* 20..23  echoed from the submit */
    uint32_t width;          /* 24..27  0 when rc == 0 */
    uint32_t height;         /* 28..31  0 when rc == 0 */
    uint32_t srcLen;         /* 32..35  echoed codestream length */
} RendererJ2cCompletion;
RENDERER_API uint32_t renderer_j2c_drain_completions(RendererJ2cCompletion* out,
                                                     uint32_t maxCount);
RENDERER_API void     renderer_j2c_stats(uint32_t* outThreads, uint32_t* outQueued,
                                         uint64_t* outBytesInFlight,
                                         uint64_t* outDecodedOk, uint64_t* outDecodeFailed,
                                         uint64_t* outRejected);

/* ---- ImGui ---- */
RENDERER_API void renderer_toggle_imgui(void);
RENDERER_API uint8_t renderer_is_imgui_enabled(void);
/* GUI-6 (2026-09-20, dC): show/hide the engine's own "Engine" stats window -- the
 * Begin("Engine", ...) block at the tail of OverlaySystem::emitContent().  ADDITIONAL to
 * the F1 debug-overlay toggle that gates the rest of that function; default ON, so nothing
 * on screen changes until the Panels panel's Develop-section checkbox is used. */
RENDERER_API void    renderer_set_engine_panel_visible(uint8_t visible);
/* [START-WORDS] may the engine open a message box when the graphics cannot start (start_fail.h)? Default 0. Call it
 * before renderer_init. */
RENDERER_API void    renderer_allow_start_error_box(uint8_t allow);
RENDERER_API uint8_t renderer_get_engine_panel_visible(void);
RENDERER_API uint8_t renderer_imgui_wants_mouse(void);
RENDERER_API uint8_t renderer_imgui_wants_keyboard(void);
RENDERER_API uint8_t renderer_imgui_wants_text_input(void);

/* Forward a Win32 message to ImGui. Returns 1 if ImGui consumed it.
   wParam/lParam are pointer-sized (WPARAM=uintptr_t, LPARAM=intptr_t). */
RENDERER_API uint8_t renderer_forward_wndproc(void* hwnd, uint32_t msg,
                                               uintptr_t wParam, intptr_t lParam);

/* ---- ImGui UI command submission (Haskell declarative UI) ---- */

typedef struct {
    uint32_t type;        /* UICommandType enum */
    uint32_t id;          /* stable widget ID for event correlation */
    float    f[4];        /* float payload (value, min, max, step) */
    char     text[128];   /* label / window title / content */
} UICommand_C;

typedef struct {
    uint32_t type;        /* UIEventType enum */
    uint32_t id;          /* matches UICommand_C.id */
    float    f[4];        /* updated values */
} UIEvent_C;

enum {
    UI_BEGIN_WINDOW    = 1,
    UI_END_WINDOW      = 2,
    UI_TEXT             = 3,
    UI_BUTTON          = 4,  /* f0: 0=auto, 1=compact, 2=sized(f1/f2), 3=text-only(f1/f2/f3=RGB)
                                f1 (when f0 == 0): 1 = WAITING: drawn greyed, takes no click.
                                f3 (when f0 != 3): 1 = WRAP-AWARE. Preflight the button's full
                                width against GetContentRegionAvail() and start a new line when
                                it would not fit, so a button row collapses onto a second row
                                instead of clipping. Zero on every legacy emitter. */
    UI_SLIDER_FLOAT    = 5,
    UI_CHECKBOX        = 6,
    UI_SEPARATOR       = 7,
    UI_TREE_PUSH       = 8,
    UI_TREE_POP        = 9,
    UI_INPUT_TEXT      = 10,
    UI_COMBO_BEGIN     = 11,
    UI_COMBO_ITEM      = 12,
    UI_COMBO_END       = 13,
    UI_SAME_LINE       = 14,
    UI_COLOR_TEXT      = 15,
    UI_PROGRESS_BAR    = 16,
    /* Phase 1A widgets (17+) */
    UI_TAB_BAR_BEGIN   = 17,
    UI_TAB_BAR_END     = 18,
    UI_TAB_ITEM        = 19,
    UI_TAB_ITEM_END    = 20,
    UI_MENU_BAR_BEGIN  = 21,
    UI_MENU_BAR_END    = 22,
    UI_MENU_BEGIN      = 23,
    UI_MENU_END        = 24,
    UI_MENU_ITEM       = 25,
    UI_TOOLTIP         = 26,
    UI_TABLE_BEGIN     = 27,
    UI_TABLE_NEXT_COL  = 28,
    UI_TABLE_END       = 29,
    UI_SET_WINDOW_POS  = 30,  /* id=1: fit content + clamp to viewport (f0/f1=x/y, f2/f3=W/H) */
    UI_SET_WINDOW_SIZE = 31,  /* f2: 0=first use, 1=always, 2=on appearance, 3=minimum (capped to the work band) */
    UI_INDENT          = 32,
    UI_UNINDENT        = 33,
    UI_SET_SCROLL_Y    = 34,  /* f0: absolute Y (<0 = bottom), one-shot.
                                f1 = 1: FOLLOW-BOTTOM instead - stay pinned to the bottom of
                                the current child only while the view is already within one
                                text line of it. Emit per frame after the last item. */
    UI_BEGIN_CHILD     = 35,
    UI_END_CHILD       = 36,
    /* Draw primitives (37-39) — uses ImGui window draw list */
    UI_DRAW_RECT_FILLED   = 37,
    UI_DRAW_CIRCLE_FILLED = 38,
    UI_DRAW_LINE          = 39,
    /* Persistent inputs (40-41) */
    UI_INPUT_TEXT_PERSIST  = 40,
    UI_INPUT_PASSWORD     = 41,
    /* Interactive regions (42+) */
    UI_MAP_CLICK_AREA     = 42,
    UI_COLOR_BUTTON    = 43,
    UI_SELECTABLE_TEXT  = 45,
    /* Image draw (46) — draws a texture via ImGui draw list */
    UI_DRAW_IMAGE      = 46,
    /* Splitter widgets (47-48) — draggable dividers between sections */
    UI_HSPLITTER       = 47,   /* horizontal splitter (drag up/down) */
    UI_VSPLITTER       = 48,   /* vertical splitter (drag left/right) */
    /* Declarative layout + presentation primitives (login-screen polish). */
    UI_SET_CURSOR_POS  = 49,   /* window-local x/y */
    UI_PUSH_FONT       = 50,   /* f0=pixel size, f1=semibold */
    UI_POP_FONT        = 51,
    UI_COLOR_BUTTON_SIZED = 52,/* f0/f1=size, f2=packed 0xRRGGBB */
    UI_DRAW_RECT_FILLED_ROUNDED = 53,
    UI_SPACER          = 54,   /* f1=vertical pixels */
    /* Native ImGui placement (55-56).  Unlike SetWindowPos/Size these mutate
       the real dock node, which is what the visible tab bar and imgui.ini use.
       55 is RETIRED (2026-09-14): a corner cannot be expressed as an ImGui dock
       node -- ImGui merges away a split whose other half is empty, so every
       corner request became the full-height edge rail.  Corner slots are owned
       by Haskell's applyDock (a quarter rect on a FLOATING window), reached via
       56.  The number stays reserved so the wire numbering is stable. */
    UI_DOCK_WINDOW     = 55,   /* RETIRED - no emitter, no handler */
    UI_FLOAT_WINDOW    = 56,
    /* #8 in-world avatar name tag: screen-space plate + text via the foreground
       draw list. f0/f1 = head projected to screen px; text = the name. */
    UI_COMPONENT      = 58,
    UI_DRAW_TEXT_AT    = 57,
    /* The next whole-UTF-8 slice (<= 127 B) of the UI_TEXT / UI_COLOR_TEXT right before
       it; the text case joins head + CONTs and draws ONE item (ui_text_gather.h). A CONT
       with no head right before it is ignored. Emitted only for text over 127 B. */
    UI_TEXT_CONT       = 59,
    /* Marks the NEXT UI_BEGIN_WINDOW for the bottom-dock floor rule (ui_bottom_floor.h): sent every
       frame for the bottom corner slots. No payload. Alpha 5, owner 12-05. */
    UI_ANCHOR_BOTTOM_FLOOR = 60,
    /* How the buttons after it look in a theme that has more than one kind; nothing else changes and other themes ignore
       it. f[0] = 0: the next f[1] buttons are one strip (tabs, filters). f[0] = 1: the next button is the main action. */
    UI_LOOK_HINT       = 61,
    /* 62..70 are left out: other branches use them (looked up 2026-12-22 in every branch on origin). */
    /* A place to turn something with the mouse (ui_upload_widgets.h, as the next two): an invisible item at the
       cursor, f0/f1 = size, any number in a window. Answers EVT_DRAG_AREA, and EVT_BUTTON_DOUBLE_CLICKED for a
       double click of the left button. While the mouse is over it the wheel is its own and the window does not scroll;
       only a scroll that was under way before goes on until the wheel has rested for 0.7 s. */
    UI_DRAG_AREA       = 71,
    /* A picture of renderer_ui_picture_set at the cursor: f0 = slot, f1/f2 = size on the screen. A plain box of that
       size while the slot is empty. It scrolls and clips like any item; UI_DRAW_IMAGE does not. */
    UI_PICTURE         = 72,
    /* The same as a button: + f3 = 1 = picked (a 3 px rim). Answers EVT_BUTTON_CLICKED. */
    UI_PICTURE_BUTTON  = 73
};

enum {
    EVT_BUTTON_CLICKED    = 1,
    EVT_SLIDER_CHANGED    = 2,
    EVT_CHECKBOX_TOGGLED  = 3,
    EVT_TREE_TOGGLED      = 4,
    EVT_TEXT_CHANGED      = 5,
    EVT_COMBO_SELECTED    = 6,
    EVT_MENU_ITEM_CLICKED = 7,
    EVT_TAB_CHANGED       = 8,
    EVT_MAP_DOUBLE_CLICKED = 9,
    EVT_SPLITTER_DRAGGED  = 10,
    EVT_BUTTON_RIGHT_CLICKED = 11,
    EVT_MAP_SCROLLED         = 12,
    /* ADD, never a remap of an existing value: closing a tab is a NEW outcome,
       not a re-encoding of an old one. */
    EVT_TAB_CLOSED           = 13,
    /* Left DOUBLE-click on any UI_BUTTON. Emitted ALONGSIDE the two
       EVT_BUTTON_CLICKED that the same gesture already produces (same shape as
       EVT_BUTTON_RIGHT_CLICKED), so no existing consumer changes behaviour: a
       viewer that does not know id 14 never sees it. */
    EVT_BUTTON_DOUBLE_CLICKED = 14,
    /* QUARTER-DOCK DRAG (2026-09-14): a panel window was dropped on one of the
       four gold corner wedges. .id = the panel's BeginWindow id (its close/toggle
       id, which Haskell resolves with panelNameFromToggleId); f[0] = the slot,
       0=TL 1=BL 2=TR 3=BR, the declaration order of Haskell's `data DockSlot`.
       Only ever emitted for a window whose BeginWindow carried a non-zero id. */
    EVT_PANEL_DROPPED_ON_CORNER = 15,
    /* UI_DRAG_AREA (16..18 are left out: other branches use them): f0/f1 = how far the mouse went since the last
       frame while it holds the area, px, right and down positive; f2 = steps of the wheel over the area, up positive;
       f3 = the button that holds it, 0 left, 1 right. Only when something moved. */
    EVT_DRAG_AREA = 19
};

/* Submit serialized UI commands. Returns number of events written. */
RENDERER_API uint32_t renderer_submit_ui(const UICommand_C* cmds, uint32_t cmd_count,
                                          UIEvent_C* events_out, uint32_t max_events);

/* Pictures the viewer draws itself, for UI_PICTURE and UI_PICTURE_BUTTON (ui_upload_widgets.h): 24 slots, 0..23, shared by
 * all windows. _set copies width x height pixels (4 bytes each: red green blue alpha, the top row first; sRGB, shown
 * unchanged like renderer_create_texture_ui; alpha counts) into a slot and returns 1. Call it again whenever the picture
 * changes, with another size too: nothing is used up. It returns 0 and changes nothing for a slot over 23, a null
 * pointer, a side of 0 or over 4096 pixels, and before ImGui is up or after it is down. _clear empties a slot; an empty
 * one is fine.
 * RENDER THREAD ONLY, like renderer_submit_ui; inside or outside a frame. Every changed picture is one upload at the end of
 * the frame, and that waits until the GPU has finished its work: set what has changed, not all of them in every frame. */
RENDERER_API uint8_t renderer_ui_picture_set(uint32_t slot, uint32_t width, uint32_t height, const void* rgba);
RENDERER_API void    renderer_ui_picture_clear(uint32_t slot);

/* Size verification for UI structs */
RENDERER_API uint32_t renderer_sizeof_ui_command(void);
RENDERER_API uint32_t renderer_sizeof_ui_event(void);

/* Dockspace top reserve: height (px) reserved below the menu bar for the status
 * bar, so left/right-docked panels begin below it. Set each frame by the viewer
 * (status-bar height when shown, 0 when hidden) so docked panels follow the
 * toggleable status bar. */
RENDERER_API void renderer_set_dock_top_inset(float reserve_px);

/* Dockspace bottom reserve: height (px) reserved at the bottom for the toolbar so
 * docked panels sit above it. Set each frame (toolbar height when shown, 0 when
 * hidden). Mirror of renderer_set_dock_top_inset. */
RENDERER_API void renderer_set_dock_bottom_inset(float reserve_px);

/* Work-area top: client-Y just below the main menu bar. Read by the viewer to pin
 * the status bar flush against the menu bar with no gap. */
RENDERER_API float renderer_get_workarea_top(void);

/* Horizontal projection lens-shift (the proj [0][2] / column-major idx 8 element)
 * for docked-panel-aware view centering. The viewer applies this to BOTH the render
 * projection and the click-pick math so they stay consistent. 0 = no docks. */
RENDERER_API float renderer_get_lens_shift_x(void);

/* G2 (lane-GUI 2026-12-13): vertical lens shift (proj column-major idx 9); the ImGui central dock
 * node rect, window px {x, y, w, h} (w = 0 = unknown), from the last UI frame; and the push of the
 * shifts the viewer derives from it (Viewer.GUI.ViewRect). The render projection, the frustum and the
 * click ray all use the pushed pair. */
RENDERER_API float renderer_get_lens_shift_y(void);
RENDERER_API void  renderer_set_lens_shift(float sx, float sy);
RENDERER_API void  renderer_get_view_central(float* out4);
/* G2b (lane-GUI 2026-12-13, LEG 2 nit 2): the Panels column's ("Panels##hs") live rect from the last UI
 * frame, window px {x, y, w, h}. Returns 0 = not drawn last frame, 1 = floating, 2 = docked in a node. The
 * viewer re-fits the column to a changed dock band only while it still sits where it was launched. */
RENDERER_API int   renderer_get_panels_rect(float* out4);

/* UI theme (de-ugly): 0=CaliGirl, 1=Cottage Core, 2=Goth Girl. Live-switchable, no re-init. */
RENDERER_API void renderer_apply_theme(int themeId);
RENDERER_API int  renderer_get_theme(void);

/* UI scale (#10): live global UI/text scale multiplier on the 1.5 baseline,
 * s in {0.5,0.75,1,2,3}. Fonts re-bake crisp; chrome rescales from a captured
 * reference style. 1.0 == the historical 1.5x look. Live, no re-init. */
RENDERER_API void  renderer_set_ui_scale(float s);
RENDERER_API void renderer_set_ui_frost(float percent);
RENDERER_API float renderer_get_ui_frost(void);
RENDERER_API float renderer_get_ui_scale(void);

/* Hide/restore the OS hardware cursor during explicit FPS mouselook capture (F4).
 * This does not change mouse input, UI scale, or the OS ShowCursor counter. */
RENDERER_API void renderer_set_cursor_hidden(uint8_t hidden);

/* On Air visualizer: live content width (px) of the On Air panel, captured after
 * its Begin() each frame. The viewer reads it (1-frame lag) to scale the equalizer
 * bars to the window width. 0 until the panel has rendered once. */
RENDERER_API float renderer_get_onair_width(void);
RENDERER_API float renderer_get_status_height(void);

/* #1b chat input auto-grow: last-rendered height (px) of the multiline auto-grow
 * input with the given widget id (id % 16). 0 until first render. The viewer sizes
 * the scroll child above the input from this (1-frame lag). */
RENDERER_API float renderer_get_input_height(uint32_t widgetId);

/* Docked panels: fill out[] with the window ids (= panel toggle ids) that were
 * docked in the last submit_ui frame; returns the count. Read at save time so only
 * docked panels persist across launches. */
RENDERER_API uint32_t renderer_get_docked_ids(uint32_t* out, uint32_t max_ids);

/* Persistent input text buffers */
RENDERER_API void renderer_get_last_input_text(char* out, uint32_t max_len);
/* DJ command ABI v1 includes isolated input buffers and neutral meter commands.
 * v4 adds KitBroadcastSection, the dB slider readout and renderer_broadcast_state_visible.
 * v5 adds KitBroadcastPin (one scroll region) and KitNavQuiet. */
RENDERER_API uint32_t renderer_broadcast_ui_version(void);
/* 1 when the On Air phase label was on screen in the current or previous ImGui frame
 * (window not collapsed or a hidden dock tab, label not scrolled away or covered). */
RENDERER_API uint8_t renderer_broadcast_state_visible(void);
RENDERER_API void renderer_get_input_buf(uint32_t widgetId, char* out, uint32_t max_len);

/* Focused window tracking for Ctrl+W */
RENDERER_API uint32_t renderer_get_focused_window_id(void);
RENDERER_API void renderer_set_input_buf(uint32_t widgetId, const char* text);

/* ---- GPU-driven Phase 2: GPU frustum culling ---- */
RENDERER_API void renderer_gpu_cull_set_enabled(uint8_t enabled);
RENDERER_API uint32_t renderer_gpu_cull_visible_count(void);

/* ---- Oracle: G-buffer readback ---- */
RENDERER_API void renderer_capture_gbuffer(const char* output_dir);

/* β residue picture: single-image readback (G-buffer albedo) to PPM file at given path */
RENDERER_API void renderer_capture_screenshot(const char* path);

/* Read world position from G-buffer at screen pixel (x,y).
   Writes 3 floats (engine-space XYZ) to outXYZ. */
RENDERER_API void renderer_read_world_position(int x, int y, float* out_xyz);

/* Read depth at screen pixel (D32_SFLOAT, reversed-Z: 0=far, 1=near).
   Returns raw depth float. Use with inverse view-proj to reconstruct world position. */
RENDERER_API float renderer_read_depth_at(int x, int y);

/* NAME-TAG OCCLUSION (2026-09-13). Reversed-Z depth (0=far, 1=near) of the Hi-Z
   CPU readback pyramid's 2x2 tile centred on NDC (ndc_x, ndc_y), both in [-1,1].
   The value is the MIN = the FARTHEST sample in the tile, which is the conservative
   answer for an occlusion query.

   ⚠ THIS IS NOT renderer_read_depth_at. That one is a synchronous single-time
   command-buffer submit + queue wait per call and must never run per-object
   per-frame. This one reads memory the frame already copied to the host (the
   "hiz_build" pass, fenced by markStagingReadable), so it is a handful of float
   loads and is designed to be called once per visible avatar per frame.

   Returns -1.0f when no readback data exists yet or the NDC point is off-screen;
   the caller MUST treat that as "not occluded". Data is up to 2 frames old. */
RENDERER_API float renderer_hiz_depth_at_ndc(float ndc_x, float ndc_y);

/* ---- Particle system (GPU compute simulation + billboard rendering) ---- */

typedef struct {
    float position[3];
    float velocity[3];
    float acceleration[3];
    float startColor[4];
    float endColor[4];
    float startSize;
    float endSize;
    float lifetime;
    float burstRate;
    float burstRadius;
    float burstSpeedMin;
    float burstSpeedMax;
    float windWeight;
    TextureHandle_C texture;
    uint32_t maxParticles;
    uint32_t flags;         /* bit 0: additive, bit 1: follow source, bit 2: ribbon */
} ParticleSourceParams_C;

typedef uint32_t ParticleSourceHandle_C;

RENDERER_API ParticleSourceHandle_C renderer_create_particle_source(const ParticleSourceParams_C* params);
RENDERER_API void renderer_update_particle_source(ParticleSourceHandle_C handle, const ParticleSourceParams_C* params);
RENDERER_API void renderer_destroy_particle_source(ParticleSourceHandle_C handle);
RENDERER_API uint32_t renderer_get_active_particle_count(void);
RENDERER_API uint32_t renderer_get_particle_source_count(void);
RENDERER_API bool renderer_set_cloud_particle_texture(uint64_t textureHandle);
RENDERER_API void renderer_sync_cloud_particle_sources(const uint8_t* uuids, const float* positions, uint32_t count);
RENDERER_API void renderer_stamp_visible_textures(const uint8_t* uuids, uint32_t count, int protect);
// [BLURFIX] (lane B 2026-10-01). Render thread only. drain: up to cap (16-byte uuid, discard level) pairs, returns n.
RENDERER_API uint32_t renderer_drain_texture_discard_events(uint8_t* uuidsOut, uint8_t* levelsOut, uint32_t cap);
RENDERER_API void renderer_update_texture_distances(const uint8_t* uuids, const float* distSq, uint32_t count);

/* ---- Struct size verification (call from Haskell to validate Storable instances) ---- */
RENDERER_API uint32_t renderer_sizeof_draw_command(void);
RENDERER_API uint32_t renderer_sizeof_skinned_draw_command(void);  /* OPENGIRL_GPU_SKIN_SPLIT size tripwire */
RENDERER_API uint32_t renderer_sizeof_camera_params(void);
/* CPU-only legacy recipe/route control; does not initialize renderer resources. */
RENDERER_API int engine_legacy_route_cpu_control(void);
RENDERER_API uint32_t renderer_sizeof_material_params(void);
RENDERER_API uint32_t renderer_sizeof_renderer_config(void);
RENDERER_API uint32_t renderer_sizeof_pbr_vertex(void);
RENDERER_API uint32_t renderer_sizeof_sky_params(void);
RENDERER_API uint32_t renderer_sizeof_water_params(void);
RENDERER_API uint32_t renderer_sizeof_light_data(void);

/* ---- floating object text (hovertext) visibility; 1 = shown (default) ---- */
RENDERER_API void renderer_set_hovertext_visible(uint8_t visible);
/* ---- SSAO ---- */
RENDERER_API void renderer_set_ssao_enabled(uint8_t enabled);
RENDERER_API void renderer_set_ssao_quality(uint32_t quality);  /* 0=low, 1=med, 2=high */
/* ---- OPENGIRL_GPU_SKIN_SPLIT (fill-path gate) ---- */
RENDERER_API void renderer_set_gpu_skin_split(uint8_t enabled);

/* ---- Threading — P0 parallel mode control ----
 * Real DLL export (replaces the former cbits/imgui_stubs.c no-op). Sets
 * g_rendererParallelMode. Verify presence after build:
 *   dumpbin /exports sl-engine-dll.dll | findstr renderer_set_parallel_mode  */
RENDERER_API void renderer_set_parallel_mode(uint8_t mode);

/* ---- Portal effect (TP animation) ---- */
RENDERER_API uint32_t renderer_create_portal(float x, float y, float z, float dx, float dy, float dz);
RENDERER_API void renderer_update_portal(uint32_t portal_id, float delta_time);
RENDERER_API void renderer_destroy_portal(uint32_t portal_id);
RENDERER_API uint32_t renderer_get_portal_state(uint32_t portal_id);

/* ---- Ray Tracing ---- */
typedef uint32_t RTQuality_C;
RENDERER_API uint8_t renderer_rt_supported(void);
RENDERER_API void renderer_set_rt_shadows_enabled(uint8_t enabled);
RENDERER_API void renderer_set_rt_reflections_enabled(uint8_t enabled);
RENDERER_API void renderer_set_rt_shadow_quality(RTQuality_C quality);
RENDERER_API void renderer_set_rt_reflection_quality(RTQuality_C quality);

/* ---- Upscale (FSR RCAS) ---- */
RENDERER_API void renderer_set_upscale_enabled(uint8_t enabled);
RENDERER_API void renderer_set_upscale_sharpness(float sharpness);

/* ---- Engine Scene Graph (persistent draw lists, delta updates) ---- */

/* Add a draw command to the persistent scene. Returns 1 on success, 0 on failure. */
RENDERER_API uint8_t renderer_scene_add(uint32_t objectId, const DrawCommand_C* cmd);

/* Add multiple faces for one object (batch version). */
RENDERER_API uint8_t renderer_scene_add_multi(uint32_t objectId,
    const DrawCommand_C* cmds, uint32_t count);

/* Update model matrix for all draws belonging to objectId. */
RENDERER_API void renderer_scene_update_transform(uint32_t objectId,
    const float modelMatrix[16]);

/* Batch transform update: `count` objects; `objectIds` is `count` LIDs and
 * `matrices` is count*16 contiguous floats (same per-object layout as
 * renderer_scene_update_transform). One boundary crossing for all movers. */
RENDERER_API void renderer_scene_update_transforms_batch(const uint32_t* objectIds,
    const float* matrices, uint32_t count);

/* Update material for a specific face of an object. */
RENDERER_API void renderer_scene_update_material(uint32_t objectId,
    uint32_t faceIndex, MaterialHandle_C material);

/* Remove all draws for objectId. */
RENDERER_API void renderer_scene_remove(uint32_t objectId);

/* Remove all objects (call on TP). */
RENDERER_API void renderer_scene_clear(void);

/* Add a skinned draw command. avatarId groups all attachments for one avatar.
   Uses the same binary layout as renderer_submit_skinned_draws (void* for FFI). */
RENDERER_API uint8_t renderer_scene_add_skinned(uint32_t avatarId,
    uint32_t meshId, const void* cmd);

/* Update root transform for all skinned draws of an avatar. */
RENDERER_API void renderer_scene_update_skinned_transform(uint32_t avatarId,
    const float modelMatrix[16]);

/* Update model matrix for a specific mesh within an avatar. */
RENDERER_API void renderer_scene_update_skinned_mesh_transform(uint32_t avatarId,
    uint32_t meshId, const float modelMatrix[16]);

/* drawLoop lever #2 (skinned-transform batch FFI, 2026-07-11): carry one avatar
 * root + up-to-3 mesh (eye/eye/eyelash) transforms per item so the retained-avatar
 * transform pre-pass crosses the FFI ONCE per frame instead of ~4 times per avatar.
 * Flat AoS, fixed 276-byte stride, all fields 4-byte aligned (no padding). rootMM /
 * meshMM are COLUMN-MAJOR — identical layout to renderer_scene_update_skinned_transform's
 * modelMatrix[16]. */
typedef struct SkinnedXformItem_C {
    uint32_t avatarLID;      /* offset 0  */
    uint32_t meshCount;      /* offset 4  (0..3 mesh transforms follow) */
    uint32_t meshIds[3];     /* offset 8  */
    float    rootMM[16];     /* offset 20 (column-major) */
    float    meshMM[3][16];  /* offset 84 (column-major, per mesh) */
} SkinnedXformItem_C;        /* sizeof == 276 */

/* Apply `count` items via the SAME internal primitives as the single calls
 * (renderer_scene_update_skinned_transform + ..._mesh_transform per item) — pure
 * FFI-crossing elision, no semantic change. When wantChecksum!=0, ALSO returns an
 * FNV-1a-64 checksum of every field READ from the buffer (canonical order:
 * avatarLID, meshCount, meshIds[0..meshCount), rootMM[16], meshMM per mesh) so the
 * Haskell caller can assert transport integrity; returns 0 when wantChecksum==0. */
RENDERER_API uint64_t renderer_scene_update_skinned_transforms_batch(
    const SkinnedXformItem_C* items, uint32_t count, uint8_t wantChecksum);

/* Update joint matrices for an avatar (engine copies and owns the data). */
RENDERER_API void renderer_scene_update_joints(uint32_t avatarId,
    const float* jointMatrices, uint32_t jointCount);

/* Remove all skinned draws for an avatar. */
RENDERER_API void renderer_scene_remove_skinned(uint32_t avatarId);

/* Remove an avatar's skinned meshes with meshId in [meshIdBase, meshIdBase+count).
 * Stale-emit-shape purge before an object's skinned re-emit. */
RENDERER_API void renderer_scene_remove_skinned_mesh_range(uint32_t avatarId,
    uint32_t meshIdBase, uint32_t count);

/* Enable/disable scene graph (0=disabled, old submitDraws path used). */
RENDERER_API void renderer_scene_set_enabled(uint8_t enabled);

/* Add a skinned draw with palette manager reference. */
RENDERER_API uint8_t renderer_scene_add_skinned_with_palette(uint32_t avatarId,
    uint32_t meshId, const void* cmd, uint32_t paletteId);

/* Query scene graph state. */
RENDERER_API uint8_t  renderer_scene_is_enabled(void);
RENDERER_API uint32_t renderer_scene_get_object_count(void);
RENDERER_API uint32_t renderer_scene_get_skinned_count(void);
/* A3 retain verification. */
RENDERER_API uint8_t  renderer_scene_skinned_dirty(void);
RENDERER_API uint32_t renderer_scene_committed_skinned_count(void);

/* Visual-corpus/R9 readback: distinct avatar IDs with at least one minimum-ready
 * committed skinned command after rendererEndFrame. Absence is hard no-draw;
 * presence is not framebuffer proof. TRUE count; total>cap is truncation. */
/* P0 cloud presentation: same structural contract, but only actual attachment
 * body commands; no system eyes or diagnostic-highlight twins. Handoff-safe. */
RENDERER_API uint32_t renderer_scene_snapshot_committed_skinned_body_avatar_ids(
    uint32_t* out, uint32_t cap);
RENDERER_API uint32_t renderer_scene_snapshot_committed_skinned_avatar_ids(
    uint32_t* out, uint32_t cap);

/* Dirty-set Stage 4 (eviction delta) freed-buffer oracle: count committed-draw vertex/
 * index handles that no longer name a live buffer pool slot (stale = latent device-lost).
 * Walks all four committed lists; skips INVALID_BUFFER. *first_bad_idx_out/ *bad_lane_out
 * report the first offender (lane 0=opaq/1=transp/2=skinOpaq/3=skinTransp). Render thread. */
RENDERER_API uint32_t engine_committed_handles_validate(uint32_t* first_bad_idx_out,
                                                        uint32_t* bad_lane_out);

/* ---- Palette Manager (engine-owned bone palettes, stable pointers for SSBO dedup) ---- */

/* Register a palette. Returns paletteId (>0). 0 on failure. */
RENDERER_API uint32_t renderer_palette_register(const float* joints, uint32_t jointCount);

/* Update palette data in-place (for animation). */
RENDERER_API void renderer_palette_update(uint32_t paletteId,
    const float* joints, uint32_t jointCount);

/* Ranged in-place update (OPENGIRL_PAL_SPARSE_PUSH). `joints` is the FULL palette
 * base; engine copies [firstJoint, firstJoint+count) + marks that GPU dirty-range. */
RENDERER_API void renderer_palette_update_range(uint32_t paletteId,
    const float* joints, uint32_t firstJoint, uint32_t count);

/* S1a (OPENGIRL_PALGATHER_CPP): register a ROW-MAJOR worldMats source; the engine
 * transposes it col-major straight into the SSBO staging slot (replaces the Haskell
 * transpose bake + heap memcpy). Marks [firstJoint,count) dirty. */
RENDERER_API void renderer_palette_update_gather(uint32_t paletteId,
    const float* worldMatsRowMajor, uint32_t firstJoint, uint32_t count);

/* S1a UAF guard: erase a palette's gather source before its worldMats buffer is
 * freed on the Haskell render thread (avatar departure / appearance-invalidation). */
RENDERER_API void renderer_palette_gather_clear(uint32_t paletteId);

/* S0 (palette-engine port): store / echo the static avatar skeleton tables the
 * S1e engine-side solve will consume. Byte-inert until the solve lands; called
 * once at boot on the render thread. meta = [cvBaseStart, numBones, numCv]. */
RENDERER_API void renderer_skeleton_register(const int32_t* parent, const float* restPos,
    const float* cvBaseScales, uint32_t cvBaseStart, uint32_t numBones, uint32_t numCv);
RENDERER_API void renderer_skeleton_echo(int32_t* parentOut, float* restPosOut,
    float* cvScalesOut, uint32_t* metaOut);

/* S1c (palette-engine port): once-per-anim decoded-keyframe asset registry, keyed
 * by anim UUID (hi/lo). Register copies the blob engine-side (LRU-by-ref, cap 8192
 * + 256MB budget). Byte-inert until the S1d/S1e eval consumes it. Register returns
 * 0=new / 1=replaced / 2=rejected; Query outMeta=[present,byteLen,numJoints]; Echo
 * returns bytesWritten (round-trip oracle); RegistryStats out=[registered,evicted,
 * capHits,bytesLo,bytesHi]. */
RENDERER_API uint32_t renderer_anim_register(uint64_t uuidHi, uint64_t uuidLo,
    const uint8_t* blob, uint32_t byteLen);
RENDERER_API void renderer_anim_query(uint64_t uuidHi, uint64_t uuidLo, uint32_t* outMeta);
RENDERER_API uint32_t renderer_anim_echo(uint64_t uuidHi, uint64_t uuidLo,
    uint8_t* outBlob, uint32_t cap);
RENDERER_API void renderer_anim_registry_stats(uint32_t* out);

/* S1b (palette-engine port): per-avatar appearance slot (distortions + joint-
 * position overrides), keyed by avatar UUID (hi/lo). Distortions = 954 floats
 * (adScales[159*3] then adOffsets[159*3]); overrides = count-prefixed jointIdx
 * int32 + pos float3. RESERVES worldMats[159*16] + pose scratch + playback header
 * for S1d/S1e (byte-inert today). Feed/free are render-thread only. Query
 * outMeta=[present,distFloatCount,ovCount,lastFedFrame]; Echo returns distortion
 * floats written (round-trip oracle); Stats out=[slots,feeds,frees,evictions]. */
RENDERER_API void renderer_avatar_slot_feed(uint64_t uuidHi, uint64_t uuidLo,
    const float* distortions, uint32_t distFloatCount,
    const int32_t* ovIdx, const float* ovPos, uint32_t ovCount);
RENDERER_API void renderer_avatar_slot_query(uint64_t uuidHi, uint64_t uuidLo, uint32_t* outMeta);
RENDERER_API uint32_t renderer_avatar_slot_echo(uint64_t uuidHi, uint64_t uuidLo,
    float* distOut, uint32_t distCap, int32_t* ovIdxOut, float* ovPosOut, uint32_t ovCap);
RENDERER_API void renderer_avatar_slot_free(uint64_t uuidHi, uint64_t uuidLo);
RENDERER_API void renderer_avatar_slot_stats(uint32_t* out);

/* S1d (palette-engine port): one per-avatar playing-anim feed entry (32 bytes,
 * native LE, no padding). Ascending-animID-String order is the CONTRACT tie-break
 * order. Same layout the Haskell marshaller (Viewer.Skinning.AnimUnitShadow) pokes.
 * Guard-defined so this header and renderer_api.h can both carry it. */
#ifndef ANIM_PLAYBACK_FEED_DEFINED
#define ANIM_PLAYBACK_FEED_DEFINED
struct AnimPlaybackFeed {
    uint64_t animUuidHi;   /* off 0  */
    uint64_t animUuidLo;   /* off 8  */
    float    localTime;    /* off 16 */
    float    globalTime;   /* off 20 */
    uint32_t stopping;     /* off 24 (0/1) */
    float    stopTime;     /* off 28 */
};
#endif

/* PALSOLVE-MT (_THREADING_ARC_DESIGN §4 frozen FFI contract): ONE fed avatar's inputs for
 * the batched renderer_anim_unit_run_batch. AoS, one per fed avatar. mirrorOut is the
 * avatar's own off-heap worldMatsBuf' (disjoint per avatar; nullable). Native x64 LSB
 * layout — the Haskell marshaller matches it byte-for-byte (field order + natural padding
 * are load-bearing; offsets annotated, sizeof==80). distortions/ovIdx/ovPos/ovCount are
 * RESERVED (v1 reads the S1b slot, the authoritative source); may be null/0. Guard-defined
 * so this header and renderer_api.h can both carry it. */
#ifndef ANIM_UNIT_FEED_DEFINED
#define ANIM_UNIT_FEED_DEFINED
struct AnimUnitFeed {
    uint64_t                       avatarHi;    /* off 0  */
    uint64_t                       avatarLo;    /* off 8  */
    uint32_t                       paletteId;   /* off 16 */
    /* 4 pad -> 20 */
    const struct AnimPlaybackFeed* feed;        /* off 24 */
    uint32_t                       feedCount;   /* off 32 */
    /* 4 pad -> 36 */
    const float*                   distortions; /* off 40  (RESERVED) */
    const int32_t*                 ovIdx;       /* off 48  (RESERVED) */
    const float*                   ovPos;       /* off 56  (RESERVED) */
    uint32_t                       ovCount;     /* off 64  (RESERVED) */
    /* 4 pad -> 68 */
    float*                         mirrorOut;   /* off 72  (nullable) */
};                                              /* sizeof == 80 */
#endif

/* S1d (palette-engine port): SHADOW pose eval — port resolveJointPoses engine-side
 * from the S1c registry, write poseOut[159*8] for the Haskell harness to compare
 * bit-for-bit (OPENGIRL_ANIMUNIT_SHADOW). poseOut slot = [qw qx qy qz px py pz
 * packed(bit0=hasPos)]. outMeta = [missCount, missMask(bit i = feed[i] missed),
 * evaluatedJoints, feedCount]. Returns missCount. Reads only (never a rendered
 * pose); a registry miss flags missMask for Haskell self-heal. */
RENDERER_API uint32_t renderer_anim_eval_shadow(uint64_t avatarHi, uint64_t avatarLo,
    const struct AnimPlaybackFeed* feed, uint32_t feedCount,
    float* poseOut, uint32_t* outMeta);

/* S1e (palette-engine port, the arc PRIZE): FUSED engine-side eval + solve for one
 * FED avatar (eval -> solve -> worldMats into the S1b slot -> S1a gather push). A
 * registry miss returns missMask (Haskell falls back to legacy + self-heals).
 * feedCount==0 => T-pose/distorted-rest. mirrorOut (nullable) keeps the Haskell
 * worldMatsBuf' fresh for legacy CPU readers. outMeta = [missCount, missMask,
 * substantial, evaluatedJoints]. */
RENDERER_API uint32_t renderer_anim_unit_run(uint64_t avatarHi, uint64_t avatarLo,
    const struct AnimPlaybackFeed* feed, uint32_t feedCount,
    uint32_t paletteId, float* mirrorOut, uint32_t* outMeta);

/* S1e solve-oracle: eval + solve with EXPLICIT distortions/overrides (no slot, no
 * push) into outWorldMats[159*16] — the ship-gate bit-exactness harness. outMeta =
 * [missCount, missMask, substantial, evaluatedJoints]. */
RENDERER_API uint32_t renderer_anim_unit_solve_oracle(
    const struct AnimPlaybackFeed* feed, uint32_t feedCount,
    const float* distortions, uint32_t distFloatCount,
    const int32_t* ovIdx, const float* ovPos, uint32_t ovCount,
    float* outWorldMats, uint32_t* outMeta);

/* PALSOLVE-MT (the first threading increment): batch the per-avatar eval+solve+select of
 * `count` fed avatars through the PASS-A/B/C job island (default-ON; OPENGIRL_PALSOLVE_MT=0
 * => the exact per-avatar serial loop). outMetaFlat = count*4 ints [miss, missMask,
 * substantial, evalJoints] per avatar. Returns Σ missCount. Render-thread only. */
RENDERER_API uint32_t renderer_anim_unit_run_batch(
    const struct AnimUnitFeed* items, uint32_t count, uint32_t* outMetaFlat);

/* PALSOLVE-MT Amdahl stats (the ship-gate falsifier). outMeta[4] = [mathUs, copyUs,
 * gatherUs, lastBatchAvatarCount] accumulated since the last read, in MICROSECONDS, then
 * reset. Ship the thread iff median mathMs >= 0.5*median palPushMs. Render-thread only. */
RENDERER_API void renderer_pal_solve_mt_stats(uint32_t* outMeta);

/* PALSOLVE-MT Amdahl bridge (merge-gate 2026-07-11): the Haskell T5 import — the same
 * stats as above converted to ms doubles (take-and-reset). The one contract point the
 * parallel T1/T4 split diverged on; both sides survive as-is via this wrapper. */
RENDERER_API void renderer_palsolve_amdahl_take(double* outMath, double* outCopy, double* outGather);

/* Thread-throughput ledger (directive ③, `_UNIFIED_PERF_ROADMAP_2026-07-07.md` §1).
 * The ledger samples every process thread once per window on the render thread and
 * prints [THREAD-LEDGER] / [THREAD-LEDGER-JOBS] (default-ON; OPENGIRL_THREAD_LEDGER=0
 * opt-out, OPENGIRL_THREAD_LEDGER_EVERY=N cadence).
 *   renderer_thread_register(name): name the CALLING (bound) thread so the snapshot
 *     labels it. Haskell's render thread self-names "hs-render"; do NOT call for
 *     forkIO green threads (GHC HECs are named by the RTS / caught unnamed anyway).
 *   renderer_thread_ledger_sample(outMeta): pull the last printed window summary —
 *     outMeta[6] = [totalThreads, procUserMs, procKernelMs, wallMs,
 *                   impliedCoreUtilPermille(0..1000), topThreadMcyc]. */
RENDERER_API void renderer_thread_register(const char* name);
RENDERER_API void renderer_thread_ledger_sample(uint32_t* outMeta);

/* [BMAP] bottleneck-map source pull (2026-08-05). Exports the LAST printed ledger
 * window in full — every sampled thread row (the print stops at top-16), centi-ms
 * precision, plus the wall/core denominators — so the Haskell side can RANK named
 * threads against hs-render's [RTSATTR] phases and the scene worker's [DBUF-BUILD]
 * stages in one ordering, and prove the result tiles.
 *   haveSeq  window sequence already consumed; returns -1 with nothing written when
 *            no newer window exists (the cheap per-frame poll).
 *   outNames maxRows*32 bytes  — row i's name at +i*32, NUL-terminated.
 *   outVals  maxRows*2 uint32  — row i = [2i]=cpuCentiMs(user+kern), [2i+1]=Mcyc.
 *   outMeta  8 uint32 = [windowSeq, rowsTotal, procCpuCentiMs, wallCentiMs,
 *                        logicalCoresSpanPacked, physicalCores, windowFrames, totalMcyc].
 *            logicalCoresSpanPacked: low 16 bits = logical cores; bits 16-30 =
 *            spanWindows-1; bit 31 = carrySaturated. The eight-word layout is unchanged.
 * Returns rows written (<= maxRows), or -1 when there is nothing new. */
RENDERER_API int renderer_thread_ledger_rows(uint32_t haveSeq, char* outNames,
                                             uint32_t* outVals, int maxRows,
                                             uint32_t* outMeta);

/* Clear all palettes (call on TP). */
RENDERER_API void renderer_palette_clear(void);

/* Query palette count. */
RENDERER_API uint32_t renderer_palette_count(void);

/* ---- Descriptor Pool Telemetry (session-16 T1+FFI) ---- */
/* Expose ResourceManager's descriptor-pool state for Haskell-side diagnostic
 * logging + proactive back-pressure. Boolean returns use uint8_t per C ABI. */
RENDERER_API uint32_t renderer_get_descriptor_set_count(void);
RENDERER_API uint32_t renderer_get_descriptor_set_max(void);
RENDERER_API uint8_t  renderer_is_descriptor_pool_near_full(void);
RENDERER_API uint8_t  renderer_is_descriptor_pool_full(void);

/* Session-36 Item 5: ImagePool state log (TP-disconnect leak verification).
 * Prints "[ImagePool] <label> blocks=N usedMB=N empty=N" via stdout. Call
 * before TP-out cleanup and after TP-in settle to expose the leak signature. */
RENDERER_API void renderer_log_imagepool_state(const char* label);

/* ---- Frame Stats (session-28 Tier 0 instrumentation) ----
 * Flat-POD subset of the C++ FrameStats / GPUTimingStats structs (renderer_types.h).
 * Engine fills per-frame in vk_engine endFrame() via vkGetQueryPoolResults.
 * gpuValid=0 until first successful readback (typically after ~2 pipeline-depth frames).
 *
 * Layout: frameNumber first to anchor 8-alignment, then GPU timing block,
 * then bool flags + pad, then uint32 counters. Total 88 bytes for the original
 * Tier 0 layout; Step 0c (session-34) appended 6 sub-pass-component fields at
 * offsets 88-111 (size 112); session-36 Item 4 appended 2 cull-pipeline counters
 * at offsets 112-119 (size 120); session-37 Phase A appends 9 HiZ skip-reason
 * fields (offsets 120-155) + 4 texture-upload-frustum counters (offsets 156-171),
 * bringing declared bytes to 172. The struct has 8-byte alignment (frameNumber
 * is uint64_t), so sizeof rounds up to 176 with 4 bytes of tail padding past
 * offset 171. Session-40 Phase 3 RCA appended 4 VRAM-budget fields (offsets
 * 172-187, replacing the 4-byte tail pad) + 3 vk-call CPU-wall timestamp
 * fields (offsets 188-199), bringing declared bytes to 200; sizeof = 200
 * (already 8-aligned, no padding needed). Haskell's Storable sizeOf mirrors
 * 200. Verified by static_assert(sizeof(FrameStats_C) == 200). */
typedef struct {
    uint64_t frameNumber;            /* offset  0 */
    float    shadowMs;               /* offset  8 */
    float    gbufferMs;              /* offset 12 */
    float    lightingMs;             /* offset 16 */
    float    forwardMs;              /* offset 20 */
    float    bloomMs;                /* offset 24 */
    float    compositeMs;            /* offset 28 */
    float    totalGpuMs;             /* offset 32 */
    uint8_t  gpuValid;               /* offset 36 — 0=not-yet-readback, 1=valid */
    uint8_t  usingIndirectDraw;      /* offset 37 */
    uint8_t  _pad0[2];               /* offset 38..39 */
    uint32_t drawCallsOpaque;        /* offset 40 */
    uint32_t drawCallsTransparent;   /* offset 44 */
    uint32_t drawCallsSkinned;       /* offset 48 */
    uint32_t drawCallsTerrain;       /* offset 52 */
    uint32_t drawCallsWater;         /* offset 56 */
    uint32_t batchCountOpaque;       /* offset 60 */
    uint32_t batchCountShadow;       /* offset 64 */
    uint32_t indirectGroupsOpaque;   /* offset 68 */
    uint32_t indirectGroupsShadow;   /* offset 72 */
    uint32_t hizCulled;              /* offset 76 */
    uint32_t hizCulledTerrain;       /* offset 80 */
    uint32_t hizCulledTransparent;   /* offset 84 */
    /* Step 0c (session-34): gbuffer + shadow sub-pass timing (ms). Sums to parent pass ±tiny GPU
     * pipeline-stage rounding. Drives B-stack vs C-stack ranking decision tree. */
    float    gbufStaticMs;           /* offset  88 */
    float    gbufSkinnedMs;          /* offset  92 */
    float    gbufTerrainMs;          /* offset  96 */
    float    shadowStaticMs;         /* offset 100 */
    float    shadowSkinnedMs;        /* offset 104 */
    float    shadowTerrainMs;        /* offset 108 */
    /* Session-36 Item 4: cull-pipeline I/O counters. Discriminates "culling working as designed"
     * (high cullTested, low survivor count, scales with DD) vs "culling broken / leaking distant
     * objects" (high cullTested, also high survivors, doesn't scale).
     * cullTested  = total objects tested by HiZ system this frame (engine "candidates")
     * cullOccluded = objects rejected by HiZ occlusion specifically (excludes frustum/skip reasons).
     * Derive frustum-rejected = cullTested - cullOccluded - drawCalls* sum. */
    uint32_t cullTested;             /* offset 112 */
    uint32_t cullOccluded;           /* offset 116 */
    /* Session-37 Phase A axis-1: HiZ skip-reason breakdown. The cull pipeline can
     * either accept an object (drawn / Hi-Z occluded) or skip the Hi-Z test for
     * one of nine reasons. Distinguishes cull-leak mechanism per session-36
     * yeuph "design itself broken" hypothesis: closed-room workload should hit
     * 90-97 % rejection, observed 35 %, the missing 55 % must concentrate in
     * one or two of these skip buckets.
     *   skipNoData      — HiZ pyramid not yet built when object tested (drew)
     *   skipTinyRadius  — bounding sphere smaller than HiZ tile resolution (drew)
     *   skipBehindCamera/Offscreen — frustum-out, correctly rejected (didn't draw)
     *   skipTooClose / skipNearDist / skipNearTile / skipSkyTile
     *                   — boundary cases, drew without HiZ test
     *   failThreshold   — HiZ test inconclusive (drew) */
    uint32_t hizSkipNoData;          /* offset 120 */
    uint32_t hizSkipTinyRadius;      /* offset 124 */
    uint32_t hizSkipBehindCamera;    /* offset 128 */
    uint32_t hizSkipOffscreen;       /* offset 132 */
    uint32_t hizSkipTooClose;        /* offset 136 */
    uint32_t hizSkipSkyTile;         /* offset 140 */
    uint32_t hizSkipNearTile;        /* offset 144 */
    uint32_t hizSkipNearDist;        /* offset 148 */
    uint32_t hizFailThreshold;       /* offset 152 */
    /* Session-37 Phase A axis-2: texture-upload-pipeline frustum-awareness.
     * The Slot 3 priority queue sorts by camera-distance only; an out-of-frustum
     * object behind the camera at distance D ranks identically with an in-frustum
     * object in front at distance D. These counters split queueUpload + processQueue
     * activity by frustum-membership at the time the operation happens.
     *   texUploadsInFrustum    — queueUpload calls this frame where owner in frustum
     *   texUploadsOutOfFrustum — queueUpload calls this frame where owner outside frustum
     *   texUploadsCompletedInFrustum    — processQueue uploads this frame, owner in frustum
     *   texUploadsCompletedOutOfFrustum — processQueue uploads this frame, owner outside frustum
     * If queued >> completed for in-frustum, the queue is backing up on visible work.
     * If completedOutOfFrustum >> completedInFrustum, the queue is starving in-frustum work. */
    uint32_t texUploadsInFrustum;             /* offset 156 */
    uint32_t texUploadsOutOfFrustum;          /* offset 160 */
    uint32_t texUploadsCompletedInFrustum;    /* offset 164 */
    uint32_t texUploadsCompletedOutOfFrustum; /* offset 168 */
    /* Session-40 Phase 3 RCA: VRAM budget snapshot via VK_EXT_memory_budget
     * (or fallback to vkGetPhysicalDeviceMemoryProperties heap sizes when
     * extension unavailable). Per-frame query into FrameStats. Goal: empirically
     * distinguish whether 2GB-atlas wall-fps regression is driver VRAM
     * exhaustion → paging, vs heap fragmentation, vs unrelated bottleneck. */
    uint32_t vramUsageDeviceMB;      /* offset 172 — sum live usage across DEVICE_LOCAL heaps */
    uint32_t vramBudgetDeviceMB;     /* offset 176 — sum reported budget across DEVICE_LOCAL heaps */
    uint32_t vramUsageHostMB;        /* offset 180 — sum live usage across non-DEVICE_LOCAL heaps */
    uint32_t vramHeapCount;          /* offset 184 — total memory heap count */
    /* Session-40 Phase 3 RCA: vk-call CPU-wall timestamps. The engine already
     * captures these in CpuTiming (acquireMs / queueSubmitMs / queuePresentMs);
     * Phase 3 forwards them to the trace CSV. A/'s analysis: 72 % of Phase 2
     * wall time is in unmeasured gaps; vk-call wraps capture present-thread
     * wait + driver-internal cmd-buf time + swapchain backpressure. */
    float    vkSubmitMs;             /* offset 188 — vkQueueSubmit CPU-wall ms */
    float    vkPresentMs;            /* offset 192 — vkQueuePresentKHR CPU-wall ms */
    float    vkAcquireMs;            /* offset 196 — vkAcquireNextImageKHR CPU-wall ms */
} FrameStats_C;

/* Fill *out with current frame stats. Cheap (single struct copy + field-by-field
 * narrowing from C++ FrameStats). No-op if engine not initialized. */
RENDERER_API void renderer_get_frame_stats(FrameStats_C* out);
RENDERER_API uint32_t renderer_sizeof_frame_stats(void);

/* Rung 0c (2026-07-11 bottleneck report): endFrame CPU-split getter. The engine
 * already fills CpuTiming.ssboUpdateMs / cmdRecordMs / queueSubmitMs every frame
 * (vk_engine.cpp: the SSBO-upload span, the command-record span, and the
 * vkQueueSubmit span; mirrored into the overlay FrameStats), but they were never
 * exported. This surfaces them so the perf-trace can attribute the ~11.7 ms
 * endFrame body without a FrameStats_C layout change. Any out-pointer may be null.
 * Values are last-completed-frame ms. */
RENDERER_API void renderer_get_endframe_split(double* ssboMs, double* cmdMs, double* submitMs);

/* [IN1] cmdRecordMs SUB-SPANS — rung B3, render-thread campaign 2026-08-12.
 *
 * cmdRecordMs is the second-largest engine-frame phase (5.441 ms BoxName stable, 26.8 at 4x,
 * "PARREC, 2:1 imbalanced") and ~3 ms of it was UNATTRIBUTED — not unmeasured. Every field
 * below is filled every frame in VulkanEngine (vk_engine.cpp:8445-8452 / :9133-9139) and was
 * then discarded at this boundary, because renderer_c_api exported only submit/present/acquire.
 *
 *   rgBuildMs      render graph pass setup + compile
 *   texCopyMs      recordPendingTextureCopies
 *   parOverheadMs  barrier insertion + secondary execution (EXCLUDES the MT recording span)
 *   imguiMs        ImGui overlay emit + render
 *   mtParallelMs   render-graph execute, PARALLEL path
 *   mtSerialMs     render-graph execute, SERIAL path
 *   tailMs         cpuEnd - _cpuAfterImguiSaved -- the POST-IMGUI TAIL. Added 2026-08-12
 *                  because the tiling bar caught its absence: the four spans above stop at
 *                  ImGui while cmdRecordMs runs to cpuEnd, so ~0.28 ms (5.6%) was
 *                  structurally unattributable. With it the five tile BY CONSTRUCTION.
 *   mtEnabled      1 iff the parallel path ran THIS frame
 *
 *   tailMs         cpuEnd - _cpuAfterImguiSaved — the POST-IMGUI TAIL. Added 2026-08-12
 *                  because the tiling bar CAUGHT ITS ABSENCE: the four spans above stop at
 *                  ImGui while cmdRecordMs runs to cpuEnd, so ~0.28 ms (a consistent 5.6 %)
 *                  was structurally unattributable. With it the five tile BY CONSTRUCTION.
 *
 * TILING IDENTITY (the primary bar of the rung that added this):
 *     rgBuild + texCopy + parOverhead + imgui + tail + (mtEnabled ? mtParallel : mtSerial)
 *       ==  cmdRecordMs
 *
 * ⚠ mtEnabled is a COLUMN, not a footnote. It can flip mid-leg, and a consumer that guessed
 * which MT span was live would silently double-count or drop ~3 ms on exactly the frames where
 * the path changed — the frames most worth looking at.
 *
 * ⚠ SAME-FRAME BY CONSTRUCTION: these read the same Renderer_GetFrameStats() snapshot as
 * renderer_get_endframe_split, so the sub-spans and their parent cmdRecordMs always describe one
 * frame. Do NOT re-route this through a different snapshot "for tidiness" — that is precisely how
 * the legacy fenceWaitMs column acquired its one-frame lag (r=0.837 at lag -1 vs 0.042 at lag 0),
 * which silently misaligns every per-frame join built on it.
 *
 * New symbol rather than a widened signature, for the same reason as the getters above: a
 * DLL/exe mismatch must fail LOUDLY at load, not silently at measurement time. Any out-pointer
 * may be null. Values are last-completed-frame. */
RENDERER_API void renderer_get_cmdrecord_spans(double* rgBuildMs, double* texCopyMs,
                                               double* parOverheadMs, double* imguiMs,
                                               double* mtParallelMs, double* mtSerialMs,
                                               double* tailMs, uint32_t* mtEnabled);

/* Instrument-patch item (c) (2026-07-25). cpuTiming.fenceWaitMs (renderer_types.h:303,
 * filled vk_engine.cpp:6775) has never reached the perf CSV, so the trace could not
 * separate "GPU genuinely busy" from "CPU blocked in vkWaitForFences" -- the whole
 * question behind the gpuPhaseMs tail. A NEW symbol, not a 4th out-pointer on the
 * getter above: widening an existing exported signature makes a DLL/exe mismatch fail
 * silently AT MEASUREMENT TIME (garbage in the judged column); a new symbol makes it
 * fail loudly at LOAD. Out-pointer may be null. Value is last-completed-frame ms. */
RENDERER_API void renderer_get_fence_wait_ms(double* fenceWaitMs);

/* [FSPAN] 2026-08-11 -- SPLITTING THE gpFence BRACKET INTO ITS MECHANISMS
 * (_CORES_ITEMIZED_2026-08-11.md SS5.2 / SS5.4, "the cheap move that must come first").
 *
 * gpFenceMs brackets ALL of rendererPrepareFrame, and three distinct blocking mechanisms
 * wear that one name:
 *   handoffMs    -- engine-thread join, condvar wait for frame F-1's body
 *   fenceOnlyMs  -- vkWaitForFences on F-2's fence (the actual GPU wait)
 *   atlasDrainMs -- processPendingAtlasCopies -> endSingleTimeCommands -> vkQueueWaitIdle,
 *                   a FULL graphics-queue drain on the render thread, per 64 MB atlas
 *                   chunk. Never measured by any counter before this symbol.
 *   prepOtherMs  -- the rest of prepareFrame (staging cleanup, destroy/tier drains,
 *                   descriptor rewrites), BY DIFFERENCE from an end-to-end span.
 * The four sum to the prepareFrame call by construction, so the caller's residual against
 * gpFenceMs isolates only FFI/bracket overhead and is a genuine tiling check.
 *
 * A NEW SYMBOL, for the same reason renderer_get_fence_wait_ms is one: a widened signature
 * makes a DLL/exe mismatch fail SILENTLY AT MEASUREMENT TIME, in exactly the columns the
 * fence thesis gets judged on; a new symbol fails LOUDLY at load.
 *
 * ⚠ Values are CURRENT-frame, NOT last-completed-frame like the getters above. That is
 * deliberate: routing these through the FrameStats snapshot is what lags the legacy
 * fenceWaitMs column by exactly one frame (r=0.837 at lag -1 vs 0.042 at lag 0), which
 * silently misaligns every per-frame join built on it. Do not "harmonise" these onto the
 * snapshot. Any out-pointer may be null. */
RENDERER_API void renderer_get_fence_spans(double* handoffMs, double* fenceOnlyMs,
                                           double* atlasDrainMs, double* prepOtherMs);

/* [JOINWAIT] 2026-10-30 (measurement fix). Milliseconds the caller waited for the engine
 * body (depth-2 join: first caller barrier or prepareFrame) since the previous call, all
 * join sites summed; READ-AND-RESET, so call it once per perf row. Equals the [ENGTHR]
 * handoffWaitMs print on a frame that joined once. 0 at depth 0/1. New symbol (an old DLL
 * fails loudly at load). render-thread CPU = totalMs - fenceWaitMs - joinWaitMs. */
RENDERER_API void renderer_take_join_wait_ms(double* joinWaitMs);

/* [BODYVIEW] 2026-11-01 (lane-MAT). The engine body behind joinWaitMs, per perf row: body
 * wall, FB1S build wall, kick->start wake (depth 2), body-end->caller wake (joins that
 * waited), engine-frame thread Mcycles, engine-frame thread CPU ms (OS-tick quantized: read
 * summed over a window). Each is summed over the bodies JOINED since the previous call;
 * READ-AND-RESET, once per perf row, same footing as renderer_take_join_wait_ms. All 0 at
 * depth 0; wakeMs and doneWakeMs 0 at depth 1. New symbol (an old DLL fails loudly at load). */
RENDERER_API void renderer_take_body_view(double* bodyMs, double* bodyBuildMs, double* wakeMs,
                                          double* doneWakeMs, double* bodyMcyc, double* bodyCpuMs);

/* [S2G-PET] 2026-11-04 (lane-PET-C; PETB-STEP1 sec 3). Per-owner S2G coverage witness: replace
 * the watched animesh-owner set (hiLo = n pairs hi, lo, the uuidToWord64Pair / FeedAvatar
 * convention; n capped at 16; n = 0 clears). Report-only: no feed, solve or draw changes. The
 * engine prints one [S2G-PET] line per 240-frame S2G window while the set is non-empty. Called
 * by Viewer.S2gPetWatch only when the set changes; render thread. */
RENDERER_API void renderer_s2g_pet_watch(const uint64_t* hiLo, uint32_t n);

/* [SUBMITLAT] — SUBMIT→EXECUTION LATENCY (STALL348 Phase 2, instrument A, 2026-08-11).
 *
 * The scout's central claim is that ~348 ms sits between vkQueueSubmit RETURNING and the
 * GPU BEGINNING the command buffer. Every number supporting that claim so far is a
 * LEFTOVER from a subtraction — the fence wait minus the GPU span — which is exactly the
 * shape of an artefact. This instrument measures the gap directly by putting the GPU
 * timestamp domain and QPC on one axis via VK_EXT_calibrated_timestamps.
 *
 *   preMs         QPC(ts[12]) - t_submit.  **THE UNMEASURED GAP.** Time from
 *                 vkQueueSubmit returning to the GPU's TOP_OF_PIPE timestamp for that
 *                 command buffer. If the scout is right this is the ~348 ms.
 *   execMs        QPC(ts[13]) - QPC(ts[12]). Numerically identical to gpuTotal, and it
 *                 ships FOR that reason: it is the tiling control. If execMs and gpuTotal
 *                 disagree, the tick→QPC conversion is broken and preMs cannot be trusted.
 *   postMs        t_fenceSeen - QPC(ts[13]). GPU finished → vkWaitForFences returned.
 *   cpuToFenceMs  t_waitStart - t_submit. CPU-side time between submitting frame F and
 *                 the render thread arriving at the fence. NOT part of the wait; it is
 *                 subtracted in the identity below.
 *   maxDevMs      the calibration's own maxDeviation, ns→ms. **The instrument's error
 *                 bar.** It is a column, not a footnote: a preMs of 348 ms with a
 *                 maxDevMs of 0.001 ms is a finding, and one with a maxDevMs of 400 ms
 *                 is a measurement of the sampling window.
 *   qpcFrameMs    t_fenceSeen as an ABSOLUTE QPC time in ms, for row-joining to the
 *                 external [VIDMM] CSV. A timestamp, not a duration — never aggregate it.
 *
 * EXACT TILING IDENTITY:
 *     preMs + execMs + postMs - cpuToFenceMs  ==  fspanFenceMs
 *
 * ⚠ THIS IS NOT A VALIDATION OF THE CONVERSION, despite looking like one. Expand it: the
 * QPC(ts[12]), QPC(ts[13]) and t_submit terms all cancel, leaving t_fenceSeen -
 * t_waitStart. A calibration anchor wrong by delta shifts both GPU stamps by the SAME
 * delta, so preMs falls and postMs rises by equal amounts and the residual stays at
 * EXACTLY zero (verified numerically with injected anchor errors of +12345 and -999
 * ticks: residual 0.000e+00). The identity is blind to the one error mode that would
 * corrupt preMs.
 *
 * What it DOES test is FRAME COHERENCE — whether the t_waitStart/t_fenceSeen in the slot
 * are the pair that produced the fspanFenceMs on the same row. That is a live risk here:
 * the render thread writes the trace row concurrently with the engine thread's
 * readTimestampResults(), because at depth 2 endFrame kicks without joining. A non-zero
 * residual means a one-frame straddle, which is the V1-f defect class (1.81 ms mean /
 * 17.36 ms max disagreement before V1-f moved onto the FrameStats snapshot).
 *
 * The ONLY honest error bar on the conversion is maxDevMs. Never quote a preMs without
 * it. Secondary sanity: a large NEGATIVE postMs is direct evidence of anchor error,
 * because anchor error moves preMs and postMs in opposite directions.
 *
 * -1.0 in EVERY field means the instrument was unavailable this frame:
 * VK_EXT_calibrated_timestamps unsupported, the entry point unresolvable, the calibration
 * call failed, or OPENGIRL_SUBMITLAT=0. Ships DEFAULT-ON; the env var is opt-OUT only.
 * Cost: one vkGetCalibratedTimestampsEXT + two QPC reads per frame. No GPU work, no
 * command-buffer content, TIMESTAMP_COUNT unchanged at 18.
 *
 * Values are last-completed-frame (same footing as gpuTotal, describing the same GPU
 * span). Any out-pointer may be null. */
RENDERER_API void renderer_get_submit_latency(double* preMs, double* execMs, double* postMs,
                                              double* cpuToFenceMs, double* maxDevMs,
                                              double* qpcFrameMs);

/* [PROV] HOST TOPOLOGY + SWAPCHAIN EXTENT — rung A2, render-thread campaign 2026-08-12.
 *
 * Two provenance facts that decide whether two legs may be compared at all, and which
 * until now were recorded in NO artifact this project produces.
 *
 *   outLogical    std::thread::hardware_concurrency() — the ENGINE's view of the logical
 *                 processor count. Reported beside the Haskell side's getNumProcessors
 *                 rather than instead of it: if the two ever disagree (affinity mask,
 *                 container, >64-logical processor groups) that disagreement is itself
 *                 the finding, and it is only visible if both are printed.
 *   outPhysical   job_physical_core_count(). THE existing single source of truth — the
 *                 same call the [BMAP] core denominator (thread_ledger.cpp:511) and the
 *                 [JOBSYS] budget line (job_system.cpp:1071) already make, for the reason
 *                 job_system.h:194-199 states in-source: a second local copy of this
 *                 topology query is a wrong-copy-at-birth waiting to drift. 0 == the Win32
 *                 topology API was unavailable, and 0 is what gets printed. Never faked,
 *                 never silently substituted with the logical count.
 *   outSwapW/H    the LIVE achieved render extent. Every GPU column in the perf CSV (gpuTotal,
 *                 the six pass columns, the gbuf/shadow splits, hizCulled) is
 *                 pixel-count-proportional; comparing two legs that ran at different
 *                 extents is a silent category error, and today nothing in the CSV, the
 *                 [PROV] line or the leg manifest records the extent. The manifest's
 *                 display= field is the DESKTOP mode, which is not the window, and
 *                 resolutionHeight=0 only means the launcher passed no --res.
 *                 0x0 == called before the engine exists.
 *
 * PROVENANCE ONLY. Called once, when the perf CSV is opened — never on the frame path.
 * Ships unconditionally on: a gated provenance stamp is the collapsed-state bug, in the
 * artifact built to end collapsed states. Any out-pointer may be null. */
RENDERER_API void renderer_host_topology(uint32_t* outLogical, uint32_t* outPhysical,
                                         uint32_t* outSwapW, uint32_t* outSwapH);

/* M80 separate native WSI/present extent; provenance-only, read once at CSV open. */
RENDERER_API void renderer_present_extent(uint32_t* outPresentW, uint32_t* outPresentH);

/* C3 POOL-SIZING — 2026-08-13. The Haskell side's three worker pools (SkinWorkerPool,
 * the SDB ConsumerPool, the async LOD decode pool) and the GHC capability count must be
 * derived by the SAME authority as the five engine pools, or C3 has simply moved the
 * disagreement rather than retired it. This forwards job_system.h's PoolSizing.
 *
 * Fixed-order array, count-checked by the caller — a widened struct crossing the FFI is
 * the shape that breaks silently when one side is rebuilt and the other is not:
 *
 *   [0] logicalEff      [1] physical (0 = unavailable, never faked)
 *   [2] physEff         [3] legacy (1 = OPENGIRL_POOL_SIZING=legacy)
 *   [4] rtsCaps         [5] jobWorkers       [6] vkCmdWorkers
 *   [7] occlWorkers     [8] j2cThreads       [9] laneShards
 *  [10] skinWorkers    [11] worker2Threads  [12] meshLodWorkers
 *  [13] vkCmdDesired   [14] negctl
 *
 * `n` is the caller's array length; at most n entries are written and the return value is
 * the number the ENGINE would have written. A caller that gets back more than it passed
 * knows it is linked against a newer DLL and can say so, instead of reading a short
 * array as though it were complete.
 *
 * Pure read of a std::call_once-cached struct. Safe before the engine exists (it depends
 * only on hardware_concurrency() and job_physical_core_count()), which matters: Haskell
 * calls it at the TOP of main, before any pool CAF can be forced. */
RENDERER_API uint32_t renderer_pool_sizing(uint32_t* out, uint32_t n);

/* C3 — [POOLSIZE-AUDIT-ENG]: intent vs live readback for the five engine rows. Called
 * once from the Haskell frame loop, late enough that the lazily-created pools exist.
 * Emitted unconditionally; idempotent. */
RENDERER_API void renderer_pool_sizing_audit(void);

/* [PROV] VRAM AUTO-SCALE — 2026-08-12. Owner directive: size the budgets to the discrete
 * GPU Vulkan detects at launch, not to the 6 GB box this project was tuned on.
 *
 *   outTotalMB        sum of DEVICE_LOCAL heap.size — the physical VRAM. A hardware
 *                     constant, identical every launch. THIS IS THE SCALE BASE, and the
 *                     reason it is not heapBudget is a measurement reason, not a
 *                     correctness one: heapBudget is allocation-aware, so scaling off it
 *                     would give two legs launched an hour apart DIFFERENT ATLAS SIZES
 *                     and quietly void every A/B this project runs. See vram_scale.h.
 *   outBudgetMB       sum of DEVICE_LOCAL heapBudget (VK_EXT_memory_budget), or 0 when
 *                     the extension is absent. Used only as a downward safety clamp and
 *                     recorded here so a leg run under external VRAM pressure (the voice
 *                     stack is the live case) is identifiable after the fact.
 *   outVertexAtlasMB  the DERIVED vertex atlas size, in MB — what the allocator actually
 *   outIndexAtlasMB   used. 2048/341 on a 6 GB card (2048 = 6144/3 exactly), more on a
 *                     bigger one, clamped to 4095 by the uint32 wrap bound at 12 GB+.
 *   outFlags          0x1 auto · 0x2 forced (OPENGIRL_VRAMSCALE_FORCE_MB, DIAGNOSTIC —
 *                     such a run is not a measurement) · 0x4 ceiling guard fired ·
 *                     0x8 floor guard · 0x10 safe-ceiling clamp · 0x20 memory_budget ext ·
 *                     0x40 [ATLAS-SMALL] small-card atlas class (set at atlas init; 0 before;
 *                     MeshEviction.hs reads it once to scope its pause-yield).
 *                     Bit-packed because "2048 because the card is 6 GB" and "2048
 *                     because someone pinned it" must not read identically in a CSV.
 *
 * PROVENANCE ONLY. Called once, when the perf CSV is opened — never on the frame path.
 * Ships unconditionally on. Any out-pointer may be null. */
RENDERER_API void renderer_vram_scale(uint32_t* outTotalMB, uint32_t* outBudgetMB,
                                      uint32_t* outVertexAtlasMB, uint32_t* outIndexAtlasMB,
                                      uint32_t* outFlags);

/* V1-f — GPU-SPAN INTEGRITY GUARD (board _NEXTRUNG_BOARD_2026-08-10.md  4.1
 * row V1-f, bar P7). A NEW SYMBOL for the same reason renderer_get_fence_wait_ms
 * is one: widening an exported signature makes a DLL/exe mismatch fail SILENTLY
 * AT MEASUREMENT TIME (garbage in the judged column), while a new symbol makes
 * it fail LOUDLY at load. FrameStats_C's 200-byte layout and its hand-mirrored
 * Haskell peek offsets stay untouched.
 *
 *  frameSubmits   vkQueueSubmit calls for the FRAME command buffer, last
 *                 completed frame. **This is what P7 judges: == 1, every
 *                 frame.**  1.3.1 adds it as a standing regression guard --
 *                 if it ever exceeds 1, a future engine change has
 *                 reintroduced a real mid-frame CPU dependency, which TEST 2
 *                 would otherwise only catch later as a rising slope.
 *  auxSubmits     one-shot submits on the SAME graphics queue from the upload
 *                 paths (createTextureBatch / upload-chunk /
 *                 endSingleTimeCommands). Reported BESIDE frameSubmits rather
 *                 than lumped into it, because lumping would fail P7 for the
 *                 wrong reason while hiding which path caused it.
 *  gpuBubbleMs    gpuTotal - sum(6 pass timings), computed as a DIFFERENCE so
 *                 an unnamed occupant of the span reads as a number instead of
 *                 hiding in a bucket. Negative is expected and healthy: the
 *                 pass brackets overlap at barrier boundaries ( 1.3.1 TEST 1
 *                 measured a median of -0.475 ms).
 *  gpuShadowRawMs UNGATED ts[1]-ts[0]. The FrameStats shadowMs stays gated by
 *                 `_shadowDirty ? : 0.0f` (flicker-arc Fix-1 is load-bearing);
 *                 this ships beside it so the cached-frame bubble can be
 *                 decomposed from data rather than assumed from source.
 *
 * Any out-pointer may be null. Values are last-completed-frame. */
RENDERER_API void renderer_get_gpu_span_integrity(uint32_t* frameSubmits,
                                                  uint32_t* auxSubmits,
                                                  double*   gpuBubbleMs,
                                                  double*   gpuShadowRawMs);

/* [VOLUMETRIC V1 2026-10-03] GPU milliseconds of the "volumetric" render-graph
 * pass (volumetric light beams: half-res march + upsample/additive blend),
 * timestamp slots 18/19. Standalone getter, NOT a FrameStats_C field (that
 * struct's 200-byte layout must not move). Read from the same FrameStats
 * snapshot as renderer_get_gpu_span_integrity, whose gpuBubbleMs subtracts it.
 *  0  -> the pass is off (OPENGIRL_VOLUMETRIC=0: never recorded)
 *  -1 -> on, but its timestamp pair was unavailable that frame
 * Out-pointer may be null. Value is last-completed-frame. */
RENDERER_API void renderer_get_gpu_volumetric_ms(double* volumetricMs);

/* [GBSPAN] lane-HP 11-21 (GBUF paper sec 5). The G-buffer static and skinned spans' SUBMITTED
 * index sums (indexCount x instanceCount, summed on the CPU at record time: no GPU work) and
 * draw counts, from the same FrameStats snapshot as the gbuf span timings, so a per-frame join
 * of ms against triangles (idx / 3) and draws is same-frame. -1 = not counted (the static
 * non-MDI fallback lane). Any out-pointer may be null. Values are last-completed-frame.
 * New symbol, not a widened signature: a DLL/exe mismatch fails LOUDLY at load. */
RENDERER_API void renderer_get_gbuf_span_counts(double* stIdx, double* stDraws,
                                                double* skIdx, double* skDraws);

/* VRAM residency arc (P0). Standalone getters — deliberately NOT FrameStats_C
 * fields, so that struct's fixed 200-byte layout (and its hand-mirrored Haskell
 * peek offsets) stay untouched.
 *  renderer_texture_live_bytes  — m_liveTextureSizeBytes: the FAST synchronous
 *    loop sensor (booked on every upload/demote/evict; no ~0.5-1s driver-heap lag).
 *  renderer_texture_residency   — in-frustum completeness snapshot from the last
 *    stampVisibleTextures: *total stamped vs *resident-with-GPU-handle (the
 *    engine-authoritative gray-out count = total - resident). */
RENDERER_API uint64_t renderer_texture_live_bytes(void);
/* [SENSOR-TRUTH] F2 (lane-BUG 2026-10-19): the VRAM governor's drift-corrected device use
 * (lagged driver reading + image-pool commit minted since it) and its release (low-water) line,
 * both as fractions of the driver budget. Returns 1 when valid; 0 = no budget yet, or the
 * opt-out OPENGIRL_TEX_SENSOR_TRUTH=0 (both outs then 0). The Haskell SHARPEN gate reads it.
 * Render thread only. Out-pointers may be null. */
RENDERER_API int32_t  renderer_texture_device_frac(float* outUsedFrac, float* outReleaseFrac);
RENDERER_API void     renderer_texture_residency(uint32_t* outInFrustumTotal,
                                                 uint32_t* outInFrustumResident);
/* Books-vs-engine discriminator (2026-06-10): engine-honest GPU resolution
 * (width*height px) for a texture UUID; 0 = absent from the GPU. Written only
 * at upload COMPLETION (processQueue/processDowngradeQueue success paths), so
 * it disagrees with the Haskell books when an upload was recorded at queue
 * time but never completed. */
RENDERER_API uint32_t renderer_get_texture_resolution(const uint8_t* uuid);

/* C0 (cache-lineage migration): engine-authoritative texture resolved-state.
 * renderer_get_texture_state returns 1 (UPLOADED) iff the uuid has a resident GPU
 * handle in m_textureMap, else 0 (ABSENT) — the engine map is the more-correct
 * source than the Haskell tcEntries CEUploaded shadow (written at queue time,
 * lags the actual upload). renderer_snapshot_resolved_textures writes up to
 * max_out raw 16-byte UUIDs of the resident set into out_buf and returns the
 * TOTAL resident count (>= written when truncated). These repoint the Haskell
 * resolved-state readers directly onto the engine UUID map; terminal-FAIL state
 * stays Haskell-side (the engine doesn't track fail reasons). */
RENDERER_API uint8_t  renderer_get_texture_state(const uint8_t* uuid);
RENDERER_API uint32_t renderer_snapshot_resolved_textures(uint8_t* out_buf, uint32_t max_out);

/* C1 (cache-lineage migration): engine-owned texture worker-claim / in-flight set.
 * renderer_texture_try_claim returns 1 iff the uuid was NOT already claimed (the
 * fetch-worker de-dup — the caller fetches only on a 1 return); the workers call
 * renderer_texture_release_claim at every terminal (decode success / fail / TP-
 * discard, guaranteed by a Haskell `finally`). renderer_texture_clear_claims
 * empties the whole set on TP. renderer_snapshot_inflight_textures writes up to
 * max_out raw 16-byte UUIDs of the WHOLE pre-completion pipeline (claim set UNION
 * pending uploads UNION pending downgrades) into out_buf and returns the count
 * written (the Haskell side Set.fromList dedups overlap). These move the in-flight
 * de-dup off the Haskell tcEntries CEDownloading shadow so the render thread no
 * longer reads tcEntries for the CLAIM/in-flight class. */
RENDERER_API uint8_t  renderer_texture_try_claim(const uint8_t* uuid);
RENDERER_API void     renderer_texture_release_claim(const uint8_t* uuid);
/* This texture is read as plain numbers, not as colours. Say it before its download is asked for. Any thread. */
RENDERER_API void     renderer_demand_numeric_texture(const uint8_t* uuid);
RENDERER_API void     renderer_texture_clear_claims(void);
/* [UPLGATE row 69] pending-upload backlog host bytes (one relaxed atomic load, no lock, any thread) + its cap. */
RENDERER_API uint64_t renderer_get_pending_texture_upload_bytes(void);
RENDERER_API uint64_t renderer_get_pending_texture_upload_bytes_cap(void);
/* [BAKE-OVERCAP] row 69 v4: mark uuid[16] as a viewer-started avatar bake (may exceed the cap by 64 MiB). */
RENDERER_API void     renderer_texture_mark_bake(const uint8_t* uuid);
/* [UPLREJECT-SRC] row 69 v4: writes up to n u64 diag fields to out, returns the field count (13). */
RENDERER_API uint32_t renderer_get_upload_reject_diag(uint64_t* out, uint32_t n);
RENDERER_API uint32_t renderer_snapshot_inflight_textures(uint8_t* out_buf, uint32_t max_out);

/* C1 review-fix (MAJOR 1): BULK resolution snapshot — one shared_lock over the whole
 * m_textureResolution map (vs per-uuid renderer_get_texture_resolution find()+lock in
 * the render-thread refit/gauge passes). 20-byte records: uuid[16] + resolution(u32,
 * width*height). Writes up to max_out records; returns TOTAL (>= written when capped). */
RENDERER_API uint32_t renderer_snapshot_resolution(uint8_t* out_buf, uint32_t max_out);

/* C1 review-fix (MAJOR 2): BULK permanent-drop snapshot — raw 16-byte UUIDs the upload
 * pipeline gave up on after MAX_UPLOAD_ATTEMPTS. The render publish-filter subtracts
 * this (like resolved/in-flight) so a dropped uuid is NOT re-fetched/re-decoded forever
 * (the re-decode storm C1 set out to kill). Cleared on later upload + wholesale on TP. */
RENDERER_API uint32_t renderer_snapshot_permanently_dropped(uint8_t* out_buf, uint32_t max_out);

/* C4 (cache-lineage migration): engine-owned terminal-FAILED (given-up) texture set.
 * The Haskell worker records a download/decode terminal failure (mark_failed); the
 * render reads the bulk snapshot as the failed-EXEMPTION (don't-show-untextured),
 * replacing the retired tcEntries CEFailed map. DISTINCT from the permanent-drop set
 * (the upload give-up). Cleared wholesale on TP. */
RENDERER_API void     renderer_texture_mark_failed(const uint8_t* uuid);
RENDERER_API uint32_t renderer_snapshot_failed_textures(uint8_t* out_buf, uint32_t max_out);
RENDERER_API void     renderer_texture_clear_failed(void);

/* ---- Material-Destroy Queue (session-17 Option E) ---- */
/* Thread-safe MaterialHandle bulk-enqueue + render-thread FIF-deferred drain.
 * Replaces the intentional-leak workaround at TP cache-clear (see
 * resource_manager.h for full semantics). */
RENDERER_API uint64_t renderer_get_descriptor_set_created_total(void);
RENDERER_API uint64_t renderer_get_descriptor_set_destroyed_total(void);
RENDERER_API void     renderer_queue_material_destroy_batch(const uint64_t* handles, uint32_t count);
RENDERER_API uint32_t renderer_get_descriptor_destroy_failure_count(void);

/* ---- Teleport Handler (state machine + engine cache clearing) ---- */

/* Mark TP as requested (Haskell sent TP request to sim, waiting for TeleportFinish). */
RENDERER_API void teleport_set_requested(void);

/* Set pending TP params (called from EQG/UDP callback on TeleportFinish).
   Thread-safe: writes params then atomically sets phase to Pending. */
RENDERER_API void teleport_set_pending(const char* sim_ip, uint16_t sim_port,
    uint64_t region_handle, const char* seed_cap,
    uint8_t sim_access, uint32_t flags);

/* Query: is phase == Pending? */
RENDERER_API uint8_t teleport_has_pending(void);

/* Query: is phase != Idle? (any TP activity in progress) */
RENDERER_API uint8_t teleport_is_active(void);

/* Get current phase (TeleportPhase enum value). */
RENDERER_API uint32_t teleport_get_phase(void);

/* Advance to a specific phase. */
RENDERER_API void teleport_advance_phase(uint32_t new_phase);

/* Clear engine-side caches (scene graph + palettes). Sets phase to Clearing. */
RENDERER_API void teleport_clear_engine_state(void);

/* [TPMIN lane-ALPHA 2026-11-08] the teleport screen's readiness probe (ladder_pool::tp_probe):
 * out4 = [static, meshOut, meshWanted, meshResolved]. static (1/0) = the ladder load window's static
 * term latched since this TP's teleport_clear_engine_state; the other three = the last 500 ms mesh
 * probe (in-frustum wanted meshes not yet resident or dropped / wanted / resident + dropped).
 * PIN: the caller is PIN_RENDER (the TP handover on hs-render); the getter is POD out, four relaxed
 * atomic loads, no lock (no texture_manager path). */
RENDERER_API void ladder_tp_probe(uint32_t* out4);

/* [DISKCAP-SCOPE lane-BUG 2026-11-25] the engine disk caches' own totals for the viewer's [DISKCAP] line:
 * out4 = [bc7 subtree bytes, bc7 seeded (1/0), ladder .ldr bytes, ladder start scan done (1/0)].
 * The bc7 total is seeded when its writer starts (the session's first bc7 write); until then 0 with seeded 0.
 * Read-only: no lock, no file call, no callback into the viewer. PIN: FREE (POD out). */
RENDERER_API void engine_disk_cache_totals(uint64_t* out4);

/* Get TP params (only valid when phase >= Pending). */
RENDERER_API const char* teleport_get_sim_ip(void);
RENDERER_API uint16_t teleport_get_sim_port(void);
RENDERER_API uint64_t teleport_get_region_handle(void);
RENDERER_API const char* teleport_get_seed_cap(void);

/* Seconds elapsed in current phase. */
RENDERER_API float teleport_get_phase_elapsed(void);

/* Total TPs completed this session. */
RENDERER_API uint32_t teleport_get_count(void);

/* Reset to Idle (on failure or stuck). */
RENDERER_API void teleport_reset(void);

/* ---- Mesh Cache off-heap (variant B, session-22 v1-minimum FFI) ---- */
/* See engine/mesh_cache.h for full semantics. Opaque MeshBuffersHandle_C holds
 * a refcounted C-side MeshBuffers payload, eliminating the nonmoving-GC
 * marker-vs-mutator race by moving data off GHC's traced heap. */

/* Allocate + populate. Refcount=1 on return. Returns NULL on bad input.
 * All passed-in arrays (ranges, names, matrices, LODs) are caller-owned;
 * this function copies what it needs. is_rigged = 0 or 1. */
RENDERER_API MeshBuffersHandle_C mesh_buffers_create(
    BufferHandle_C vertex_buffer,
    BufferHandle_C index_buffer,
    uint32_t index_count,
    const MeshBuffersRange_C* submesh_ranges,
    uint32_t submesh_count,
    uint8_t is_rigged,
    const float* bind_shape_matrix_16f,         /* NULL or 16 floats (col-major) */
    /* Skin info — pass 0/NULL for all if no skin: */
    uint32_t skin_joint_count,
    const char* const* skin_joint_names,        /* array of skin_joint_count C-strings */
    const float* skin_inv_bind_matrices,        /* 16*skin_joint_count floats or NULL */
    const float* skin_alt_inv_bind_matrices,    /* 16*skin_joint_count floats or NULL */
    /* Lower LODs — pass NULL or present=0 for absent slots: */
    const LODBuffersC_C* medium_lod,
    const LODBuffersC_C* low_lod,
    const LODBuffersC_C* lowest_lod);

/* Stage 7: decode a complete SL .mesh asset in C++ (binary-LLSD parse + zlib inflate
 * + U16 dequantize) directly into GPU buffers and return the same refcounted handle
 * mesh_buffers_create produces — so decoded vertex data never touches the Haskell
 * heap. Handles non-rigged AND rigged meshes (rigged requires mesh_decode_set_skeleton
 * to have been called once at startup). Returns NULL on any decode failure, a
 * degenerate/>65536-vertex mesh, OR a rigged mesh whose skin block fails to parse /
 * whose skeleton table is unset (the caller falls back to the Haskell decode).
 * `asset` is caller-owned and may be freed once this returns. */
/* [MeshFail] (2026-06-10): failure reason for the most recent nullptr from
 * mesh_buffers_create_from_asset on the render thread. 0=success, 1=parse
 * (terminal), 2=atlas-capacity (retryable), 3=handle-create. */
RENDERER_API int mesh_decode_last_fail_reason(void);
RENDERER_API MeshBuffersHandle_C mesh_buffers_create_from_asset(
    const unsigned char* asset, unsigned int len);

/* Header-only rigged classifier (no decompress; touches no engine/GPU state, safe
 * off the render thread). 1 = rigged (skin block size>0), 0 = non-rigged, -1 =
 * unparseable. Lets the caller route only non-rigged meshes to the C++ decode. */
RENDERER_API int mesh_asset_is_rigged(const unsigned char* asset, unsigned int len);

/* Stage 7 RIGGED: install the skeleton joint-name -> index table consumed by the
 * rigged path of mesh_buffers_create_from_asset. Call once at startup (render
 * thread) with defaultSkeleton's names in index order. `names` = array of `count`
 * C-strings. Rebuilds the table each call. */
RENDERER_API void mesh_decode_set_skeleton(const char* const* names, unsigned int count);

/* Atomic refcount increment. No-op on NULL. Safe from any thread. */
RENDERER_API void mesh_buffers_retain(MeshBuffersHandle_C h);

/* Atomic refcount decrement. On zero: enqueues GPU buffers for FIF-deferred
 * destroy (mirrors Session-17 Option E), releases SkinInfo shared-ref if last,
 * deletes the struct. No-op on NULL. */
RENDERER_API void mesh_buffers_release(MeshBuffersHandle_C h);

/* LOD selector — ports selectLODBuffers Haskell logic. Returns 0 and fills
 * out-params on success; -1 when h is NULL. Returned ranges pointer is borrowed
 * (valid while h is retained; caller must not free). */
RENDERER_API int32_t mesh_buffers_select_lod(
    MeshBuffersHandle_C h,
    float distance,
    float radius,
    BufferHandle_C* out_vertex_buffer,
    BufferHandle_C* out_index_buffer,
    uint32_t* out_index_count,
    const MeshBuffersRange_C** out_ranges,
    uint32_t* out_range_count);

/* Per-LOD atlas residency: atomically replace the active (drawn) main-slot
 * vertex/index buffers + ranges with a newly-uploaded LOD (caller created the
 * new buffers via renderer_create_buffer). Old main-slot GPU buffers are
 * FIF-deferred for destroy. Render thread only. new_range_count MUST equal the
 * HIGH submesh count. Returns 0 on success, -1 on bad input. */
/* Rung 3 state API. PIN_RENDER: borrowed live handles; no worker calls.
 * Snapshot is diagnostic / opt-out only, never the final engine hot path.
 * TP behaviour unchanged: mesh_lod_clear_all is NOT wired to teleport. */
typedef struct MeshLodState {
    uint8_t uuid[16];
    int32_t level, high_count, band_memo;
    uint8_t locked, inflight, reserved[2];
    uint64_t swap_frame, epoch;
    uint32_t tier, reserved2;
} MeshLodState;
RENDERER_API void mesh_lod_seed(MeshBuffersHandle_C h, int32_t high_count);
RENDERER_API uint32_t mesh_lod_snapshot(MeshLodState* out, uint32_t cap);
RENDERER_API void mesh_lod_memo(const uint8_t* uuid, int32_t band);
RENDERER_API void mesh_lod_inflight(const uint8_t* uuid);
RENDERER_API void mesh_lod_outcome(const uint8_t* uuid, uint64_t frame, int32_t rc);
RENDERER_API void mesh_lod_clear_all(void);
RENDERER_API void mesh_lod_telemetry(uint64_t* out7);
RENDERER_API int32_t mesh_buffers_swap_active_lod_level(MeshBuffersHandle_C h,
    BufferHandle_C vb, BufferHandle_C ib, uint32_t count,
    const MeshBuffersRange_C* ranges, uint32_t range_count, int32_t level);

RENDERER_API int32_t mesh_buffers_swap_active_lod(
    MeshBuffersHandle_C h,
    BufferHandle_C new_vertex_buffer,
    BufferHandle_C new_index_buffer,
    uint32_t new_index_count,
    const MeshBuffersRange_C* new_ranges,
    uint32_t new_range_count);

/* Fused on-demand LOD swap, fully off the GHC heap (2026-06-13): decode the EXACT
 * target_level (0=high,1=medium,2=low,3=lowest; NO fallback) from a raw .mesh `asset`
 * (len bytes, off-heap) in C++, guard submesh count == expected_high_count + no empty
 * range, create the new GPU buffers, and atomically splice into the resident handle's
 * main slot (old main-slot GPU buffers FIF-deferred; mesh skin PRESERVED, not
 * re-marshalled). Eliminates the transient GHC-heap VS.Vector the Haskell reconciler
 * allocated. Render thread only. `asset` may be freed after return.
 * Returns 0 = swapped, 1 = retry (truncated/unparseable asset OR atlas-capacity),
 * 2 = incompatible (target LOD absent/empty / submesh count mismatch / empty range). */
RENDERER_API int32_t mesh_buffers_swap_active_lod_from_asset(
    MeshBuffersHandle_C h,
    const unsigned char* asset,
    uint32_t len,
    int32_t target_level,
    uint32_t expected_high_count);

/* 0 or 1. Returns 0 on NULL handle. */
RENDERER_API uint8_t mesh_buffers_is_rigged(MeshBuffersHandle_C h);

/* Returns the borrowed SkinInfoHandle_C (nullable). NULL on NULL handle OR
 * when mesh has no skin info. v1-minimum: only presence-check usable from
 * Haskell. Joint-count accessor below covers `length (siJointNames si)`
 * at Stage 4 consumer sites (OpenGirl.hs:3410/3435/4975, Oracle.hs:79). */
RENDERER_API SkinInfoHandle_C mesh_buffers_get_skin_info(MeshBuffersHandle_C h);

/* Stage 4 integration additions. Scoping-doc §2 listed 11 FFI functions total
 * (6 v1-min + 5 accessors). Pulling the 5 accessors forward into week 1 because
 * consumer-site rewrites cannot avoid heap-resident SkinInfo / submesh-ranges
 * lists without these — which would defeat the race-elimination goal. */
RENDERER_API uint32_t mesh_buffers_get_index_count(MeshBuffersHandle_C h);

/* Returns borrowed ptr to submesh-ranges array. Fills out_count with element
 * count. Both borrowed — valid while handle retained. */
RENDERER_API const MeshBuffersRange_C* mesh_buffers_get_submesh_ranges(
    MeshBuffersHandle_C h, uint32_t* out_count);

RENDERER_API uint32_t skin_info_get_joint_count(SkinInfoHandle_C s);

/* Returns borrowed C-string for joint[idx]. NULL on bounds / NULL / missing. */
RENDERER_API const char* skin_info_get_joint_name(SkinInfoHandle_C s, uint32_t idx);

/* Returns borrowed ptr to flat array of 16*joint_count col-major floats
 * (inverse-bind matrices). NULL on NULL handle or absent. */
RENDERER_API const float* skin_info_get_inv_bind_matrices_ptr(SkinInfoHandle_C s);

/* Returns borrowed ptr to flat array of 16*joint_count col-major floats
 * (alt-inverse-bind matrices for custom-mesh-avatar attachments).
 * NULL on NULL handle or when asset doesn't author alt_inverse_bind_matrix.
 * 2026-05-24 fix: chest-above-shoulders root-cause was BG ignoring this. */
RENDERER_API const float* skin_info_get_alt_inv_bind_matrices_ptr(SkinInfoHandle_C s);

/* ---- Mesh Cache TAM Warm-tier (Session-42 S2) ----
 * See engine/host_atlas.h + memory/project_tam_warm_tier_design.md §2 Option B
 * + §6d. UMA path = atomic state update (no DMA). Discrete path = enqueued
 * vkCmdCopyBuffer + slot reallocation, drained by per-frame budget.
 *
 * S2 SCOPE: API surface + queue infrastructure + UMA semantics complete.
 * Discrete-path GPU-copy recording lands in S3 (needs render-thread cmd-buf
 * context). Haskell-side wiring (CEWarm constructor, V2.0 demote-branch,
 * lookupMesh CEWarm-handling) also S3. */

/* Tier state values returned by mesh_buffers_get_tier (matches MeshTierState_C
 * in mesh_cache.h). Exposed here so Haskell consumers don't need engine-
 * internal headers. */
enum {
    MESH_TIER_HOT_VAL        = 0,
    MESH_TIER_WARM_VAL       = 1,
    MESH_TIER_IN_TRANSIT_VAL = 2,
    MESH_TIER_RELEASED_VAL   = 3
};

/* Demote a Hot mesh to Warm. Returns 0 on enqueued/applied, -1 on rejected
 * (NULL handle, already demoted, in-transit, or released). UMA = immediate
 * metadata update; discrete = enqueued for next frame-boundary drain. */
RENDERER_API int32_t mesh_buffers_demote_to_warm(MeshBuffersHandle_C h);

/* Promote a Warm mesh back to Hot. Returns 0 on enqueued/applied, -1 on
 * rejected. Symmetric to demote. */
RENDERER_API int32_t mesh_buffers_promote_to_hot(MeshBuffersHandle_C h);

/* Returns current tier as MESH_TIER_*_VAL. 0 (HOT) on NULL handle. Lock-free
 * read; safe from any thread. */
RENDERER_API uint32_t mesh_buffers_get_tier(MeshBuffersHandle_C h);

/* C2 cache-migration (additive): engine UUID -> MeshBuffersC_S* map. mesh_register_uuid
 * ships default-ON (the map IS the C2 deliverable, maintained at the same create/release
 * chokepoints that own the live-handle inventory). mesh_lookup_by_uuid / mesh_map_size
 * are oracle-only readers in C2 — NOTHING in the production render path reads the map yet
 * (that is C3). lookup returns a BORROWED handle (not retained) or NULL. */
RENDERER_API void               mesh_register_uuid(const uint8_t* uuid, MeshBuffersHandle_C h);
RENDERER_API MeshBuffersHandle_C mesh_lookup_by_uuid(const uint8_t* uuid);
RENDERER_API uint32_t           mesh_map_size(void);

/* Dirty-set Stage 4 (eviction delta): warm-release buffer-swapped accumulator. The
 * render thread drains the retired-mesh UUIDs (up to max_out raw 16-byte UUIDs into
 * out16) and clears the accumulator each frame; the return is the TOTAL pending (caller
 * detects total > max_out = cap-hit → full rebuild that frame). reset drops on TP. */
RENDERER_API uint32_t mesh_cache_drain_buffer_swapped(uint8_t* out16, uint32_t max_out);
RENDERER_API void     mesh_cache_reset_buffer_swapped(void);

/* Stage-4 freed-buffer FIX (2026-06-21): remove EVERY committed SkinnedMesh that still
 * names a just-retired buffer handle (old_vb / old_ib), so a LOD-swap / warm-release that
 * frees the old GPU buffers cannot leave a skinned committed draw pointing at freed memory
 * (= device-lost). Fills outAvatars with up to maxAvatars of the touched avatar ids (for
 * Haskell re-dispatch via mesh_cache_drain_skinned_redispatch) and returns the number of
 * SkinnedMesh records erased. Called from the mesh_cache.cpp retire chokepoints (render
 * thread, the same frame the old buffers are FIF-queued for destroy). NOT a Haskell-facing
 * export (no RENDERER_API / dllexport) — it is an engine-INTERNAL cross-TU call (mesh_cache.cpp
 * → renderer_api.cpp); plain extern "C" linkage matches its definition in renderer_api.cpp
 * (which does not include this header) and mesh_cache.cpp's forward decl, avoiding a
 * dllexport-decl-vs-plain-definition mismatch. */
uint32_t engine_scene_remove_skinned_by_buffer(BufferHandle_C old_vb,
                                               BufferHandle_C old_ib,
                                               uint32_t* outAvatars,
                                               uint32_t maxAvatars);

/* Stage-4 freed-buffer FIX (2026-06-21): NON-RIGGED sibling. Same engine-INTERNAL cross-TU
 * posture as the skinned remove above (plain extern "C", no RENDERER_API). Erases committed
 * non-rigged objects naming a just-retired buffer handle; called from the generic-release
 * chokepoints in mesh_cache.cpp (warm-release + tier-finalize + TP-finalize). */
uint32_t engine_scene_remove_nonrigged_by_buffer(BufferHandle_C old_vb,
                                                 BufferHandle_C old_ib,
                                                 uint32_t* outLids,
                                                 uint32_t maxLids);

/* Stage-4 freed-buffer FIX (2026-06-21): drain the avatar LIDs touched by
 * engine_scene_remove_skinned_by_buffer (accumulated at the retire chokepoints). The render
 * thread folds these into evictDelta each frame so an erased in-visible avatar re-dispatches
 * its skinned draws fresh (off-frustum erased avatars correctly draw nothing until they
 * re-enter). Copies up to max_out LIDs into out, clears the accumulator, returns the TOTAL
 * pending (caller detects total > max_out = cap-hit). Mirrors mesh_cache_drain_buffer_swapped. */
RENDERER_API uint32_t mesh_cache_drain_skinned_redispatch(uint32_t* out, uint32_t max_out);

/* Stage-4 freed-buffer FIX (2026-06-21): NON-RIGGED sibling drain. The render thread folds the
 * touched object LIDs (from engine_scene_remove_nonrigged_by_buffer at the generic-release
 * chokepoints) into evictDelta so a KEPT in-frustum object whose buffer was freed re-dispatches
 * its draws fresh (off-frustum / mesh-not-HOT erased objects correctly draw nothing until they
 * re-enter / re-upload). Copies up to max_out LIDs into out, clears the accumulator, returns the
 * TOTAL pending. Mirrors mesh_cache_drain_skinned_redispatch. */
RENDERER_API uint32_t mesh_cache_drain_nonrigged_redispatch(uint32_t* out, uint32_t max_out);

/* C5 cache-migration: engine-owned mesh LRU (retires Haskell mcEntries). The render
 * thread re-keys its eviction orchestration off the engine `last_used_frame` field via
 * these queries. See mesh_cache.h for the per-function contract + exclusion rules.
 *
 * ⚠ AMENDED BY FP-RELOCATE rung 1 AND EVICT-STAGE rung 3 (both 2026-09-08,
 * _STAGE_RELOCATION_PLAN section 4.4; the two amendments were written independently and
 * are composed here, on the rebase of rung 3 onto rung 1). This block used to say the
 * engine "does NOT own the eviction POLICY" and that the protect-set was "UNCHANGED in
 * MeshEviction.hs". That is no longer the whole truth, and it is amended in the same
 * commits that cross the line rather than left standing to mislead:
 *   STILL HASKELL POLICY: Tier1/Tier2/Preempt thresholds, batch sizes, cooldowns,
 *     min-ages, the 85% high-water, the VRAM-headroom guard, the INCREMENT-1 fire-gate
 *     predicate, the reconcile throttle/eps/stagger decisions, WHEN the stage runs, and
 *     the n-computation.
 *   NOW ENGINE-SIDE (rung 1): the DERIVATION of one protect-set component -- the
 *     in-frustum residency set `fp` (frustumProtect) -- and the last_used_frame stamp
 *     over it. See engine_fp_build / engine_fp_touch / mesh_frustum_resident_mask in
 *     draw_builder.h.
 *   NOW ENGINE-SIDE (rung 3): the LOD candidate/act COMPUTATION -- self closure, spine
 *     build, re-promotion admission, nearest-instance dedup, band/memo + survivor filters,
 *     tier gate, stable ordering, budget walk and inline-vs-queued dispatch -- is
 *     engine_evict_stage_run (evict_stage.h), and the five Haskell LOD state maps now live
 *     on the mesh handle (MeshBuffersC_S in mesh_cache.h).
 *   AND, since DP-RELOCATE rung 2 + PROTECT-UNION rung 4 (2026-09-08): a SECOND component
 *     -- the distance-protect near-floor set (engine_dp_*, the grow-then-swap superset the
 *     shard maintains; Haskell keeps the slice scan, the cursor and the force-full
 *     decision) -- and the UNION of the components for the demote pick
 *     (mesh_query_oldest_hot_v2, draw_builder.h). Haskell hands v2 only the REMAINDER of
 *     the algebra and stops materialising fp/dp into Data.Sets at all.
 *     ⛔ mesh_query_oldest_hot below is UNCHANGED and still reached, unmodified, by v2:
 *     its "last_used_frame ASC, UUID ASC" tiebreak is a standing PIN_SEQ obligation.
 *   The precedent for these moves is OPENGIRL_FRUST_SELF_SCHED (draw_builder.h:387-398),
 *   which already relocated the frustum query's SCHEDULING and left Haskell a drain.
 *   - mesh_touch_batch:        render flush-touches → set last_used_frame on HOT handles
 *   - mesh_query_oldest_hot:   oldest-N HOT by last_used_frame (Tier1/Tier2 demote pick)
 *   - mesh_query_oldest_warm:  oldest-N WARM (host-atlas-wall cold drop)
 *   - mesh_count_by_tier:      registered-handle counts by tier (eviction triggers)
 *   - mesh_release_all:        TP bulk-release every registered handle (clearMeshCache) */
RENDERER_API void     mesh_touch_batch(const uint8_t* uuids, uint32_t n, uint64_t frame);
RENDERER_API uint32_t mesh_query_oldest_hot(uint32_t n, uint64_t min_age, uint64_t cur_frame,
                                            const uint8_t* protect, uint32_t protect_n,
                                            uint8_t* out_uuids, uint64_t* out_frames);
RENDERER_API uint32_t mesh_query_oldest_warm(uint32_t n, uint64_t min_age, uint64_t cur_frame,
                                             uint8_t* out_uuids);
RENDERER_API void     mesh_count_by_tier(uint32_t* out_hot, uint32_t* out_warm);
/* rung 3b (2026-07-11): batched WARM-membership query for the kept-touch warm-promote
 * recovery pass. Reads n contiguous 16-byte UUIDs; writes one WARM-flag byte (1/0) per
 * uuid into out_warm (1 iff registered AND tier==WARM), taking g_live_mesh_mutex ONCE for
 * the whole batch (vs one acquisition per uuid in the per-item mesh_lookup_by_uuid loop).
 * Returns an FNV-1a-64 over the input uuid words when want_checksum!=0 (transport oracle),
 * else 0. Pure derivation over tier state; membership == the per-item warmMembers filter. */
RENDERER_API uint64_t mesh_warm_members_batch(const uint8_t* uuids, uint32_t n,
                                              uint8_t* out_warm, uint8_t want_checksum);
RENDERER_API void     mesh_release_all(void);

/* C4 cache-migration: engine-authoritative RESOLVED + worker-CLAIM + terminal-DROP
 * sets (mirror the C1 texture claim/perm-drop). The render thread builds the
 * requestMeshesPump `needed` filter from these (resolved ∪ in-flight ∪ dropped),
 * so it no longer reads the shared mcEntries TVar for the CLAIM/DROP classes. The
 * claim+drop sets live behind a NEW LEAF mutex that NEVER reads the live-handle map
 * (the C1 no-worker/render-race hard rule). mesh_try_claim returns 1 iff the uuid
 * was NOT already claimed (worker fetches only on 1); the worker release_claim's at
 * every terminal (Haskell `finally`). mesh_snapshot_inflight = claim set; the pump
 * UNIONs it with mesh_staging_snapshot_uuids (pushed-but-not-yet-drained) — a uuid
 * staged but not yet in g_mesh_by_uuid must NOT be re-fetched. mesh_snapshot_resolved
 * = the live-handle UUID set (the C2-oracle-proven mcEntries CEReady/CEWarm equiv).
 * All snapshots: up to max_out raw 16-byte UUIDs, return TOTAL (caller grows+retries). */
RENDERER_API uint32_t mesh_snapshot_resolved(uint8_t* out_buf, uint32_t max_out);
/* MESHPUMP-RELOCATE rung 6 (2026-09-09): engine-side requestMeshesPump `needed` filter.
 * See mesh_cache.h mesh_pump_filter_impl for the contract. */
RENDERER_API uint32_t mesh_pump_filter(const uint8_t* wanted, uint32_t n,
                                       const uint8_t* admit, uint32_t n_admit,
                                       const uint8_t* retry, uint32_t n_retry,
                                       uint32_t use_fp_gate, uint32_t park_over,
                                       uint8_t* out_mask, uint32_t* out_resolved_n,
                                       uint32_t* out_inflight_n, uint32_t* out_fp_n);
/* [lane-HPSCENE RQM-L2 fused 2026-11-29] runMeshRedrive's per-uuid membership flags.
 * See mesh_cache.h mesh_redrive_flags_impl for the contract. 0xFFFFFFFF = refused (Haskell arm runs). */
RENDERER_API uint32_t mesh_redrive_flags(const uint8_t* uuids, uint32_t n, uint32_t n_fp,
                                         uint8_t* out_flags, uint32_t* out_fp_n);
RENDERER_API uint8_t  mesh_try_claim(const uint8_t* uuid);
RENDERER_API void     mesh_release_claim(const uint8_t* uuid);
RENDERER_API void     mesh_clear_claims(void);
RENDERER_API uint32_t mesh_snapshot_inflight(uint8_t* out_buf, uint32_t max_out);
RENDERER_API void     mesh_mark_dropped(const uint8_t* uuid);
RENDERER_API uint32_t mesh_snapshot_dropped(uint8_t* out_buf, uint32_t max_out);
RENDERER_API void     mesh_clear_dropped(void);
RENDERER_API uint32_t mesh_staging_snapshot_uuids(uint8_t* out_buf, uint32_t max_out);

/* C3 cache-migration (the [MIP-BLIT] cold-load AV-KILL core): mesh worker->render
 * STAGING QUEUE. The forkIO fetch worker pushes a COPY of the raw fetched bytes
 * here instead of writing the heavy lazy CEAsset/CEDecoded into the shared Haskell
 * mcEntries TVar; the render thread drains them, decodes, and writes CEReady. No
 * heavy lazy value crosses HECs => the -xn optimistic-blackholing AV precondition
 * is gone. Ships DEFAULT-ON (it IS the C3 deliverable). Full semantics + the
 * backpressure (1GB byte cap + 4096 depth cap), byte-counter-at-free ownership,
 * COPY-at-push, and LEAF-mutex lock-safety contract are in mesh_cache.h. */

/* Initial-mesh staging payload kinds. Values 0/1 preserve the existing
 * is_unparseable byte exactly; kind 2 is the Step-2 packed CpuMesh completion. */
enum {
    MESH_PAYLOAD_RAW_ENGINE  = 0,
    MESH_PAYLOAD_RAW_HASKELL = 1,
    MESH_PAYLOAD_CPU_BLOB    = 2
};

/* FREE POD hand-back from mesh_staging_drain. `bytes` is owned by the engine's
 * outstanding registry after drain; the render consumer MUST free it or commit a
 * requeue. Layout (peeked by the Haskell FFI MeshStagedItemC Storable): uuid[16]
 * @0, bytes(ptr) @16, len(u32) @24, gen(u32) @28, payload_kind(u8) @32,
 * source_len(u32) @36. The first 33 bytes and total 40-byte ABI stay unchanged. */
typedef struct MeshStagedItem_S {
    uint8_t  uuid[16];
    uint8_t* bytes;
    uint32_t len;
    uint32_t gen;
    uint8_t  payload_kind;
    uint8_t  _pad[3];
    uint32_t source_len;
} MeshStagedItem;

/* Legacy raw-byte ABI. Values 0/1 in is_unparseable map to the payload kinds
 * above and source_len is recorded as len. Kept unchanged for Step-3 wiring. */
RENDERER_API uint8_t  mesh_staging_push(const uint8_t* uuid, const uint8_t* bytes,
                                        uint32_t len, uint32_t gen, uint8_t is_unparseable);
RENDERER_API uint32_t mesh_staging_drain(uint32_t out_cap, MeshStagedItem* out);
RENDERER_API void     mesh_staging_requeue(const uint8_t* uuid, uint8_t* bytes,
                                           uint32_t len, uint32_t gen, uint8_t is_unparseable);
RENDERER_API void     mesh_staging_free(uint8_t* bytes);
RENDERER_API void     mesh_staging_clear(void);
RENDERER_API uint64_t mesh_staging_bytes(void);
RENDERER_API uint32_t mesh_staging_depth(void);

/* Step-2 prepared-blob submission ABI. PIN_SEQ(initial-mesh-create): an accepted
 * push copies blob_len bytes and becomes the sole queued owner. A rejected push
 * transfers nothing. source_len is the original asset length used by later
 * telemetry; blob_len is the retained-byte charge. */
RENDERER_API uint8_t mesh_staging_push_prepared(const uint8_t* uuid,
                                                const uint8_t* blob,
                                                uint32_t blob_len,
                                                uint32_t source_len,
                                                uint32_t gen);

/* PIN_SEQ(initial-mesh-create): requeue the registry-authoritative outstanding
 * owner named by blob. Returns 1 only after queue insertion commits. On 0 the
 * outstanding owner and byte charge remain intact and the caller must free or
 * retry it. */
RENDERER_API uint8_t mesh_staging_requeue_prepared(uint8_t* blob);

/* One mutex-consistent FREE POD ownership/readers snapshot. retained_bytes covers
 * queued plus outstanding owners. */
typedef struct MeshStagingOwnership_S {
    uint64_t queued_owners;
    uint64_t outstanding_owners;
    uint64_t retained_bytes;
} MeshStagingOwnership;

RENDERER_API uint8_t mesh_staging_ownership_snapshot(MeshStagingOwnership* out);

/* Step-2 worker ABI. PIN_SOLE_FORCER(initial-mesh-payload): decode caller-owned
 * immutable asset bytes to a new[] packed blob without touching renderer/GPU
 * state. The caller owns the temporary and frees it with mesh_create_blob_free
 * after the queue submission call returns. Failure decodes are valid header-only
 * blobs carrying reason 10..13. Validation is FREE and returns the
 * MeshCreateBlobValidation numeric values 0=valid, 1=failure, 2=corrupt. */
RENDERER_API uint8_t* mesh_create_decode_to_blob(const uint8_t* asset, uint32_t len,
                                                 uint32_t* out_len,
                                                 int32_t* out_reason);
RENDERER_API int32_t mesh_create_blob_validate(const uint8_t* blob, uint32_t len,
                                               uint32_t* out_reason);
RENDERER_API void mesh_create_blob_free(uint8_t* blob);

/* Step-3 render half. PIN_RENDER: validate/view the prepared blob, create the
 * GPU buffers and handle, and return the same opaque handle as the legacy raw
 * apply. No CPU asset decode occurs in this entry. */
RENDERER_API MeshBuffersHandle_C mesh_buffers_create_from_blob(const uint8_t* blob,
                                                               uint32_t len);

/* Cumulative Step-3 uptake/audit counters. Fixed-width, append-only POD; queue
 * ownership remains the separate mutex-consistent MeshStagingOwnership value. */
typedef struct MeshCreateAsyncStats_S {
    uint64_t prepared_ok;
    uint64_t prepared_fail;
    uint64_t queued_ok;
    uint64_t queued_fail;
    uint64_t fallback_raw;
    uint64_t raw_haskell;
    uint64_t raw_engine_apply;
    uint64_t blob_bytes;
    uint64_t apply_attempts;
    uint64_t validated_ok_unique;
    uint64_t validated_fail_unique;
    uint64_t hash_mismatch_unique;
    uint64_t upload_attempts;
    uint64_t upload_ok;
    uint64_t cap_retry;
    uint64_t geometry_digest_count;
    uint64_t geometry_digest_xor_lo;
    uint64_t geometry_digest_xor_hi;
    uint64_t geometry_digest_sum_lo;
    uint64_t geometry_digest_sum_hi;
} MeshCreateAsyncStats;

RENDERER_API void mesh_create_async_stats(MeshCreateAsyncStats* out);

/* ===========================================================================
 *  Async LOD-swap decode pipeline (2026-06-24, _ASYNC_LOD_DESIGN.md).
 *  Moves the disk-read + single-LOD mesh-decode OFF the render thread onto a
 *  forkIO worker pool; ONLY the GPU buffer-create + main-slot splice stays on
 *  the render thread. Mirrors the C3 mesh-staging queue. Ships DEFAULT-ON.
 *  See engine/mesh_lod_staging.cpp for the full ownership + crash-safety contract.
 * =========================================================================== */

/* Per-handle lifecycle epoch read (BLOCKER H1 dispatcher hook). The Haskell LOD
 * dispatcher reads this at DISPATCH for the candidate handle and carries it in the
 * job's `epoch` field; lod_staging_apply re-reads it on the render thread and DROPS
 * the staged swap on a mismatch (free-then-recreate-same-UUID / mid-flight-promote
 * UAF guard). Returns 0 on a NULL handle (a value the dispatcher would never queue).
 * `h` is the opaque MeshBuffersHandle_C the dispatcher already holds. */
RENDERER_API uint64_t mesh_buffers_promote_epoch(MeshBuffersHandle_C h);

/* OFF-THREAD decode (worker pool). Decodes EXACTLY target_level (0=high,1=medium,
 * 2=low,3=lowest; NO fallback) from `asset` (len bytes, caller-owned, may be freed
 * after return) into a freshly-allocated engine-owned CpuMesh and returns an OPAQUE
 * pointer to it (void* — the Haskell side never dereferences it; it only carries the
 * pointer into lod_staging_push). *out_status is set to 0=ok / 1=retry (truncated/
 * inflate-fail asset) / 2=incompatible (target LOD absent/empty/structurally bad).
 * Returns NULL on any failure (with *out_status set). Touches NO handle/GPU/render
 * state — safe to call from a forkIO worker (mirrors the occlusion worker's
 * decode_asset_to_cpu). The returned CpuMesh* MUST be handed to lod_staging_push
 * (which takes ownership on accept) — it is freed ONLY by the engine (lod_staging_apply
 * or lod_staging_clear); Haskell NEVER frees it (BLOCKER H2/H3). */
RENDERER_API void* lod_decode_to_cpu(const unsigned char* asset, uint32_t len,
                                     int32_t target_level, int32_t* out_status);

/* POD hand-back from lod_staging_drain. `mesh` is the engine-owned CpuMesh* (opaque);
 * after drain the RENDER thread owns it and MUST pass every drained item to
 * lod_staging_apply (which frees the CpuMesh on EVERY path — BLOCKER H3). Haskell
 * NEVER frees `mesh`. Layout (peeked by the Haskell FFI LodStagedItemC Storable, x86-64
 * natural alignment): uuid[16] @0, mesh (ptr) @16, gen (u32) @24, level (i32) @28,
 * highCount (u32) @32, epoch (u32) @36, status (i32) @40; sizeof == 48 (4 tail pad). */
typedef struct LodStagedItem_S {
    uint8_t  uuid[16];   /* @0  : target mesh UUID */
    void*    mesh;       /* @16 : engine-owned CpuMesh* (opaque to Haskell), nullable */
    uint32_t gen;        /* @24 : mcGeneration at dispatch */
    int32_t  level;      /* @28 : target LOD level 0..3 */
    uint32_t highCount;  /* @32 : HIGH submesh count captured at dispatch (GAP6 cross-check) */
    uint32_t epoch;      /* @36 : handle promote_epoch captured at dispatch (BLOCKER H1) */
    int32_t  status;     /* @40 : worker decode status 0=ok/1=retry/2=incompatible */
} LodStagedItem;

/* Push one decoded item from a worker. Takes ownership of `mesh` IFF this returns 1.
 * Returns 0 on cap reject (depth 512 / byte cap ~512MB, GAP4) — the worker keeps the
 * SAME ptr + re-pushes after a threadDelay (mirror pushLoop). A decode-fail item
 * (mesh==NULL, status 1/2) MUST still be pushed EXACTLY ONCE so lodInFlightRef clears
 * (BLOCKER GAP1). `mesh` is the void* from lod_decode_to_cpu (nullable). */
RENDERER_API uint8_t lod_staging_push(const uint8_t* uuid, void* mesh, uint32_t gen,
                                      int32_t level, uint32_t high_count, uint32_t epoch,
                                      int32_t status);

/* Render drain: MOVE up to out_cap items from the FRONT into the caller-provided
 * `out` array; returns the count drained. Each drained `mesh` becomes render-owned —
 * the caller MUST lod_staging_apply every item. */
RENDERER_API uint32_t lod_staging_drain(uint32_t out_cap, LodStagedItem* out);

/* RENDER-THREAD apply of ONE drained item: re-resolve handle by UUID, epoch gate
 * (BLOCKER H1) + tier gate, lod_upload_and_swap (validates ranges vs the LIVE handle
 * = GAP6), and FREE the CpuMesh on EVERY path (BLOCKER H3). *out_handle (nullable) is
 * set to the re-resolved opaque handle (or NULL) so the caller can stamp cooldown on
 * every outcome (GAP3). Returns 0=swapped / 1=retry (atlas-capacity, non-HOT tier,
 * or worker-retry) /
 * 2=incompatible / 3=dropped (handle gone / epoch mismatch / released / no mesh). */
RENDERER_API int32_t lod_staging_apply_frame(const LodStagedItem* item,
    MeshBuffersHandle_C* out_handle, uint64_t frame);
RENDERER_API int32_t lod_staging_apply(const LodStagedItem* item, MeshBuffersHandle_C* out_handle);

/* Drop ALL queued items, `delete`ing every queued CpuMesh (GAP4). Call from
 * clearMeshCache. Drained-but-unapplied meshes (render-owned) are untouched. */
RENDERER_API void lod_staging_clear(void);

/* Queued depth (not yet drained). */
RENDERER_API uint32_t lod_staging_depth(void);

/* Estimated heap footprint (bytes) of the queued CpuMesh objects (GATE 4 telemetry;
 * <= the byte cap by construction). */
RENDERER_API uint64_t lod_staging_bytes(void);

/* Render-thread frame hook: drain pending demote + promote queues with
 * per-frame budgets. Pass 0 for either to use default (8 demotes / 4 promotes
 * per frame). UMA path: queues empty, fast return. Discrete path: drain up
 * to budget. Mirrors the destroy-queue drain pattern. */
RENDERER_API void mesh_cache_drain_pending_tier_transitions(uint32_t demote_budget,
                                                              uint32_t promote_budget);

/* Diagnostics — pending queue sizes (cohort harness telemetry). */
RENDERER_API uint32_t mesh_cache_get_pending_demote_count(void);
RENDERER_API uint32_t mesh_cache_get_pending_promote_count(void);

/* Diagnostic — engine memory-architecture path detected at init. Returns
 * 0=uninit, 1=UMA_UNIFIED, 2=DISCRETE_SEPARATE. Stable for the engine
 * lifetime once set by ResourceManager::init. */
RENDERER_API uint32_t mesh_cache_get_warm_tier_path(void);

/* BUG-A4-001 Option 2: tier-transition completion generation counter (FFI).
 * Returns a monotonically-increasing 64-bit gen number, incremented once per
 * mesh_cache_drain_pending_tier_transitions completion. Haskell-side xors
 * into the visFP seed so the draw-cache invalidates for all objects when
 * tier states change. O(1) per-frame. */
RENDERER_API uint64_t mesh_cache_get_tier_transition_completed_gen(void);

/* CI-2 GENMEMO (2026-07-30): READ-ONLY export of the mesh-INVENTORY change
 * generation (g_meshInvGen, mesh_cache.cpp) — the same counter
 * engine_refeed_meshes_own's own early-out gates on
 * (draw_builder.cpp REFEED-GEN). Bumped at EVERY mutation that the refeed
 * walk's projection can observe: g_mesh_by_uuid insert/erase, every
 * tier_state transition into/out of HOT, and the in-place vb/ib re-mint.
 *
 * WHY EXPORTED. snapshotMeshCache (MeshCache.hs) rebuilds EXACTLY that same
 * projection — {uuid in g_mesh_by_uuid : tier == HOT} -> handle ptr — on the
 * Haskell side every frame with no early-out, so the resident inventory is
 * walked TWICE per frame. Giving Haskell the same generation lets the Haskell
 * consumer take the same early-out the engine already takes. Acquire load,
 * O(1), no locks; safe to call from the render thread every frame.
 *
 * NOT a substitute for any avatar-side change signal: this generation says
 * NOTHING about attachment/appearance state (see the AvatarAttachmentCache
 * face-data generation, which is a separate counter for exactly that reason). */
RENDERER_API uint64_t mesh_inventory_gen(void);

#ifdef __cplusplus
}
#endif

#endif /* RENDERER_C_API_H */
