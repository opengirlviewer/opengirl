#pragma once

#include "vk_context.h"
#include "renderer_types.h"   // kEngineFramesInFlight (single source of truth)
#include <cstdint>

// S44: Hi-Z occlusion culling system.
// Builds a depth pyramid from the G-buffer depth, copies mips 3+ to CPU,
// and provides a per-draw occlusion test using projected bounding spheres.
// Double-buffered staging for 2-frame latency (acceptable for occlusion).

class HiZSystem {
public:
    void init(VulkanContext* ctx, uint32_t width, uint32_t height);
    void cleanup();
    void recreateOnResize(uint32_t width, uint32_t height);

    // Record GPU work: build pyramid from depth, copy mips to staging.
    // Call after G-buffer pass, inside a compute-capable command buffer.
    // drawnFrom: shaders of the frame before read the pyramid while they drew (the High water does): wait for them before it is thrown away.
    void recordBuildAndCopy(VkCommandBuffer cmd, VkImage depthImage, uint32_t frameIndex, bool drawnFrom = false);

    // Mark staging buffer readable after fence wait (call in prepareFrame).
    void markStagingReadable(uint32_t frameIndex);

    // ── [HIZNP] NEAR-POINT CONSERVATISM — the 2026-08-10 renderband FIX ─────────────
    // _RENDERBAND_HUNT_2026-08-10.md §3 #1 + the hizg1-probes conviction leg. The test
    // below used to compare the depth of the bounding sphere's CENTRE; worldRadius was
    // in hand but spent only on mip selection, so a building's near wall wrote near
    // depth into the readback pyramid and then false-occluded every OTHER piece of the
    // same building (the owner's "one wall renders, the rest is missing").
    //
    // An occlusion test is required to be CONSERVATIVE: it must compare the sphere's
    // NEAREST point toward the camera. That is what ships here, default-ON.
    //
    // PROOF THAT THIS CAN ONLY UN-CULL: NDC depth is monotone in view-space depth, and
    // the near point lies between the centre and the camera, so in reversed-Z
    // ndcZNear >= ndcZ always. Hence (ndcZNear < K*pyr) => (ndcZ < K*pyr): the near-point
    // test culls a STRICT SUBSET of what the centre test culled. No draw master kept can
    // be removed by this change, so it cannot create a new disappearance anywhere.
    // The same monotonicity is why the near point is only computed when the CENTRE
    // verdict is already "occluded" — if the centre passes, the near point provably
    // passes, so ~2/3 of tests pay nothing.
    void setNearPointFix(bool on) { _npFix = on; }
    bool nearPointFix() const { return _npFix; }

    // Standing regression oracle, retained from hizg1-probes-2026-08-10 with its
    // arithmetic VERBATIM (it was witnessed there with a NEGCTL that read exactly 0).
    // `centreOccluded && nearVisible` is the false-occlusion class: what the centre test
    // removed and the near point keeps. On the fixed arm that population is what the fix
    // SAVES; on the retreat arm it is the live defect. Filled only when the centre
    // verdict is "occluded", so it never runs on the whole ~10k/frame test population.
    struct NearPointOracle {
        bool     evaluated      = false;  // centre verdict was "occluded" => fields valid
        bool     centreOccluded = false;
        bool     nearVisible    = false;  // near point says NOT occluded => disagreement
        float    dist         = 0.0f;
        float    radius       = 0.0f;
        float    ndcZ         = 0.0f;
        float    ndcZNear     = 0.0f;
        float    pyramidDepth = 0.0f;     // the FOOTPRINT depth = what production compares
        uint32_t mipLevel     = 0;
        // [HIZTILE] 2026-08-11 — the window fix's own oracle, same struct, same call.
        float    pyrCentre     = 0.0f;    // master's biased 2x2 MIN (>= pyramidDepth)
        bool     tileEvaluated = false;   // master's window said "occluded" => fields valid
        bool     tileSaved     = false;   // …and the footprint window KEEPS it = Fix B's save
        // [HIZIDX] 2026-08-17 — the REGISTRATION oracle. Leg-only, OPENGIRL_HIZIDX=1.
        // Samples the identical footprint window at HALF the coordinate, (u/2, v/2) — which
        // is where the content for this draw's true screen position lives under the
        // mis-registered pyramid. On the RETREAT arm (OPENGIRL_HIZ_MIP0=0) a large
        // `idxSaved` population proves the 2x shift; on the FIXED arm it should collapse.
        bool     idxEvaluated  = false;
        float    pyrHalf       = 0.0f;    // footprint MIN taken at (u/2, v/2)
        bool     idxSaved      = false;   // production culls AND the halved index keeps
        float    screenX       = 0.0f;    // pixel coords, for the screen-side split
        float    screenY       = 0.0f;
    };
    // NEGCTL (arithmetic-comparability fixture, kept from hizg1): forces the radius term
    // to 0 in the SHARED near-point expression, so the near point collapses onto the
    // centre bit-exactly and ndcZNear == ndcZ. Disagreements must then be EXACTLY 0.
    // Note on this branch it also collapses the FIX to the centre test, so it is not the
    // A/B control — OPENGIRL_HIZ_NEARPOINT=0 (the retreat arm) is.
    void setNearPointNegCtl(bool on) { _npNegCtl = on; }
    bool nearPointNegCtl() const { return _npNegCtl; }

    // ── [HIZTILE] CONSERVATIVE FOOTPRINT WINDOW — the 2026-08-11 blinkband FIX ──────
    // #7a moved the DEPTH to the near point and closed part of the specimen (+19.3 pp on
    // the convicted in-band keys) but left it open. The residual is the tile lookup:
    // master samples a 2x2 MIN anchored at floor(u), which (a) is biased a half texel in
    // +u/+v so it is not centred on the projected position, and (b) does not cover the
    // sphere's screen footprint. (a) makes the window JUMP a whole texel when u crosses
    // an integer — a discontinuous verdict from an arbitrarily small camera rotation,
    // which is the owner's "turning a couple of degrees flips objects in and out" at
    // 17-21 m, reported live 2026-08-10.
    //
    // The fix samples a window CENTRED on (u,v) and sized to the footprint. Same subset
    // guarantee as the near-point fix: for h >= 0.5 the new window is a strict SUPERSET
    // of master's, a MIN over a superset is <=, and the cull test is monotone in the
    // pyramid depth — so the footprint window culls a STRICT SUBSET of what master culled
    // and can never remove a draw master kept. The one guard that would break that
    // (pyramidDepth > 0.70 KEEPS a draw) is deliberately fed master's own 2x2; see the
    // comment at the guard.
    //
    // NOT the near point's projected position, and provably not: the near point lies on
    // the projection ray through the centre, so it projects to the SAME screen position.
    // There is no anchor to move — only the window's bias and size.
    void setTileAnchor(bool on) { _tileAnchor = on; }
    bool tileAnchor() const { return _tileAnchor; }
    // NEGCTL: collapses the window back onto master's biased 2x2 while leaving the code
    // path armed. The oracle's `tileSaved` population must then read EXACTLY 0 over a
    // whole leg; anything else means the two windows are not comparable.
    void setTileNegCtl(bool on) { _tileNegCtl = on; }
    bool tileNegCtl() const { return _tileNegCtl; }

    // ── [WALLSFIX] MIP-0 REGISTRATION — the 2026-08-17 walls FIX ────────────────────────
    // The pyramid is created at the FULL swapchain resolution, so mip 0 is the same size as
    // the depth buffer it is built from — but the build loop ran the 2x2 MIN reduce there
    // too. Mip-L texel `p` therefore described screen region [2^(L+1)*p, ...) while
    // testOcclusion indexes it as [2^L*p, ...): EVERY pyramid read came from content
    // belonging to twice the screen coordinate, and (CLAMP_TO_EDGE) the right/bottom halves
    // were a replicated copy of the screen's last column/row. A draw at screen x=1385 was
    // tested against the depth at the screen's right edge.
    //
    // Under `ndcZ < pyr*0.20` and reversed-Z with near=0.1 that reduces to
    // "cull iff d_object > 5 * d_occluder", so club-interior edge geometry at ~4-5 m culled
    // everything past ~20-25 m — the owner's measured 23 m band, and the 26-45 m wall panels
    // of _BLINK_3601_IDENT_2026-08-17.md.
    //
    // This is a REGISTRATION fix, not a conservatism knob: mip 0 becomes a 1:1 copy and the
    // 2x reduction starts at mip 1, so texel `p` covers screen [2^L*p, 2^L*(p+1)) exactly —
    // what the CPU side always assumed and what FIRST_READBACK_MIP = 3 always meant.
    //
    // ⚠ It is NOT subset-safe in either direction, and that is expected: it changes WHICH
    // depth is compared, so draws move both ways. Correctness is the claim, not monotonicity.
    // Default-ON; OPENGIRL_HIZ_MIP0=0 retreats (opt-OUT) and is the A/B control arm.
    void setMip0Copy(bool on) { _mip0Copy = on; }
    bool mip0Copy() const { return _mip0Copy; }

    // [HIZIDX] leg-only registration oracle; see NearPointOracle above.
    void setIdxOracle(bool on) { _idxOracle = on; }
    bool idxOracle() const { return _idxOracle; }

    // ── NEAR-OCCLUDER GUARD — the constant was wrong by ~50x until 2026-08-17 ──────────
    // "Don't cull against an occluder nearer than N metres" was written as a hardcoded
    // reversed-Z depth of 0.70f with a comment claiming it meant ~7 m. Under the shipped
    // projection 0.70 is 0.143 m, so the guard never fired, and the cull rule
    // ("cull iff d_object > 5 * d_occluder") let a 1 m occluder delete the room behind it.
    // The threshold is now DERIVED from the live projection each frame and passed in —
    // a hardcoded depth constant is precisely the defect. See the guard in the .cpp.
    // Default corresponds to HIZ_NEAR_GUARD_METRES; opt-OUT OPENGIRL_HIZ_NEARGUARD=0
    // restores the inert 0.70f.
    void setNearGuardDepth(float d) { _nearGuardDepth = d; }
    float nearGuardDepth() const { return _nearGuardDepth; }

    // CPU occlusion test: returns true if the sphere is OCCLUDED (should be culled).
    // `oracle` is an optional out-param; nullptr is the zero-cost path.
    bool testOcclusion(const float worldCenter[3], float worldRadius,
                       const float viewProj[16], const float cameraPos[3],
                       uint32_t frameIndex, NearPointOracle* oracle = nullptr) const;

    // ── NAME-TAG OCCLUSION (2026-09-13) ────────────────────────────────────────────
    // A raw POINT query against the SAME already-resident CPU readback pyramid the
    // cull test uses. No GPU work, no submit, no fence, no map/unmap: the mips are
    // already copied into a persistently-mapped host buffer every frame by
    // recordBuildAndCopy, and markStagingReadable has already fenced them. Cost is a
    // handful of float loads per call, which is why the viewer may call it once per
    // visible avatar per frame where Renderer_ReadDepthAt (a synchronous
    // single-time-command submit + wait) would be catastrophic.
    //
    // Returns the MIN (reversed-Z: FARTHEST) depth of the 2x2 texel window CENTRED on
    // the given NDC position, at the finest readback mip (FIRST_READBACK_MIP = 3, i.e.
    // 8x8 render pixels per texel). MIN is the conservative choice for an occlusion
    // query: a tile that contains any far sample (sky, a gap, the room behind) reads
    // far and the caller keeps its label.
    //
    // Returns -1.0f when there is no readback data for this frame or the NDC position
    // is outside [-1,1] — the caller must treat that as "not occluded".
    float sampleReadbackNDC(float ndcX, float ndcY, uint32_t frameIndex) const;

    // S49: Debug counters for diagnosing why draws aren't culled.
    // Mutable because testOcclusion is const.
    struct DebugCounters {
        uint32_t tested = 0;
        uint32_t skip_no_data = 0;
        uint32_t skip_tiny_radius = 0;
        uint32_t skip_behind_camera = 0;
        uint32_t skip_offscreen = 0;
        uint32_t skip_too_close = 0;
        uint32_t skip_sky_tile = 0;
        uint32_t skip_near_tile = 0;
        uint32_t skip_near_dist = 0;
        uint32_t fail_threshold = 0;  // passed test but ndcZ >= pyramidDepth * K
        uint32_t culled = 0;
        // S49: extra diagnostics
        uint32_t skip_mip_too_high = 0;  // mip level clamped to max (object covers whole screen)
        float    avg_pyramid_depth = 0;  // running average of sampled pyramid depths
        uint32_t pyramid_samples = 0;    // count of pyramid samples taken
    };
    mutable DebugCounters _dbg;
    void resetDebugCounters() const { _dbg = {}; }
    const DebugCounters& debugCounters() const { return _dbg; }

private:
    VulkanContext* _ctx = nullptr;

    // [HIZNP] fix arm state. Default-ON; OPENGIRL_HIZ_NEARPOINT=0 retreats (opt-OUT).
    bool _npFix    = true;
    bool _npNegCtl = false;

    // [HIZTILE] fix arm state. Default-ON; OPENGIRL_HIZ_TILE_ANCHOR=0 retreats (opt-OUT).
    bool _tileAnchor = true;
    bool _tileNegCtl = false;

    // [WALLSFIX] mip-0 registration fix. Default-ON; OPENGIRL_HIZ_MIP0=0 retreats (opt-OUT).
    bool _mip0Copy  = true;
    // [HIZIDX] leg-only oracle. Default-OFF (diagnostic scaffolding); OPENGIRL_HIZIDX=1.
    bool _idxOracle = false;
    // Near-occluder guard threshold, set per frame from the live projection. The 0.70f
    // seed reproduces the historical (inert) behaviour until the first setNearGuardDepth.
    float _nearGuardDepth = 0.70f;

    // Pyramid image (R32_SFLOAT, full mip chain)
    VkImage       _pyramidImage = VK_NULL_HANDLE;
    VkDeviceMemory _pyramidMemory = VK_NULL_HANDLE;
    uint32_t      _mipCount = 0;
    uint32_t      _pyramidWidth = 0;
    uint32_t      _pyramidHeight = 0;
    VkImageView*  _mipViews = nullptr;  // one per mip level
public:
    // The exact full-size depth (R32F, reversed, stays in VK_IMAGE_LAYOUT_GENERAL); the High water reads it.
    VkImageView mip0View() const { return _mipViews ? _mipViews[0] : VK_NULL_HANDLE; }
private:
    VkSampler     _sampler = VK_NULL_HANDLE;

    // Compute pipeline
    VkPipelineLayout _pipelineLayout = VK_NULL_HANDLE;
    VkPipeline       _pipeline = VK_NULL_HANDLE;
    VkDescriptorSetLayout _descSetLayout = VK_NULL_HANDLE;
    VkDescriptorPool _descPool = VK_NULL_HANDLE;
    VkDescriptorSet* _descSets = nullptr;  // one per mip transition (mipCount sets)

    // Depth image view for mip 0 input (created on first use)
    VkImageView _depthInputView = VK_NULL_HANDLE;
    VkImage     _lastDepthImage = VK_NULL_HANDLE;
    bool        _descriptorsCreated = false;

    // Double-buffered staging for CPU readback
    static constexpr int FRAMES_IN_FLIGHT = kEngineFramesInFlight;  // SHARED-CLOCK alias
    struct StagingBuffer {
        VkBuffer     buffer = VK_NULL_HANDLE;
        VkDeviceMemory memory = VK_NULL_HANDLE;
        void*        mapped = nullptr;
        bool         readable = false;
        uint32_t     totalSize = 0;
    };
    StagingBuffer _staging[FRAMES_IN_FLIGHT];

    // Mip layout info for staging readback
    static constexpr uint32_t FIRST_READBACK_MIP = 3;  // skip mips 0-2 (too large)
    struct MipInfo {
        uint32_t width;
        uint32_t height;
        uint32_t stagingOffset;  // byte offset into staging buffer
    };
    MipInfo* _mipInfos = nullptr;  // mipCount entries
    uint32_t _readbackMipCount = 0;

    void createPyramidImage();
    void createComputePipeline();
    void createStagingBuffers();
    void createDescriptors(VkImage depthImage);
    void destroyPyramid();
};
