#pragma once

// ======================================================================
// Texture Manager — Phase 12A-3
//
// Engine-owned texture management. Replaces shim_texture.h/cpp.
// Owns UUID->handle map, resolution tracking, upload queue, deferred
// destruction, and diagnostic callbacks.
//
// Thread safety:
//   - pendingUploads: mutex-protected (written by viewer bg threads)
//   - textureResolution: intentionally racy read (harmless worst case)
//   - textureMap: main-thread only
//   - pendingDestroys: main-thread only
// ======================================================================

#include "renderer_types.h"

class ResourceManager;  // forward declaration for ImagePool VRAM queries

#include <atomic>
#include <cmath>
#include <cstdint>
#include <mutex>
#include <shared_mutex>
#include <unordered_map>
#include <unordered_set>
#include <vector>

// Pending texture upload (owned pixel data for deferred processing)
struct PendingTextureUpload {
    bool roleDemandEligible=false; // actual-discard asynchronous completion contract
    TexUUID       id;
    uint32_t      width       = 0;
    uint32_t      height      = 0;
    uint32_t      components  = 4;
    int32_t       discardLevel = 0;
    float         distSq       = INFINITY;  // camera-relative distance², nearest dequeues first
    bool          inFrustum    = false;     // session-37 axis-2: owner intersects camera frustum at queue time
    bool          restampedVisible = false; // pending-only admission latch; render thread under pendingUploads lock
    bool          allowDowngrade = false;   // RE-FIT: when true, bypass the resolution skip-guard (downgrade-only)
    bool          preConverted   = false;   // off-thread texconv: pixels already RGBA+dilated on the worker thread
    bool          softAlpha      = false;   // FOLIAGE-ALPHA: LL analyzeAlpha verdict (soft/antialiased alpha -> forward blend)
    // [AMCENSUS] auto-alpha-mask eligibility census (war-table GPU lever 2, 2026-08-03).
    // Computed in the SAME analyzeAlpha pass that produces softAlpha (no extra traversal,
    // no extra decode) — see queueUpload. hasAlphaChan: the source had an alpha channel at
    // all (components 2 or 4); components 1/3 are forced to alpha=255 by convert and are
    // NOT an alpha-content signal. alphaExtremesPct: percentage of RAW per-texel alpha
    // samples that are at an extreme (a <= 5 i.e. <=0.02, or a >= 250 i.e. >=0.98). This
    // is the "is the alpha effectively binary" measure the mask lever needs. It is
    // deliberately computed over RAW texels only, EXCLUDING LL's weight-4 2x2 box-sum
    // bucket: the box term deliberately mid-skews high-frequency alpha (hair cards), which
    // is the right bias for the soft/blend verdict but the WRONG measure for maskability.
    // alphaZeroPct: percentage of RAW texels at the LOW extreme only (a <= 0.02). Needed to
    // separate a real cutout from an alpha channel that is present but entirely opaque —
    // both score extremesPct ~100, but only the first one needs an alpha TEST; the second
    // can go straight to the opaque pass, which is a different (cheaper) fix.
    bool          hasAlphaChan   = false;
    uint8_t       alphaExtremesPct = 0;
    uint8_t       alphaZeroPct     = 0;
    // [ALPHACULL] RUNG D2 (2026-09-15). alphaMax: the EXACT maximum raw texel alpha over the
    // whole plane, from the same traversal. 255 when there is no alpha channel, which makes
    // such a texture permanently non-cullable -- the safe direction. alphaMaxExact: this
    // decode was the FULL-RESOLUTION level (discardLevel <= 0). A reduced level low-passes
    // the alpha plane, so its max UNDER-states the true max; publishing one would over-cull.
    // Inexact => not published => the face draws.
    uint8_t       alphaMax       = 255;
    bool          alphaMaxExact  = false;
    // [OPAQUEPROOF] (lane-MAT 2026-10-19) the EXACT minimum raw texel alpha over this decoded
    // level's plane, same traversal. 255 when there is no alpha channel. Only a full-resolution
    // decode (alphaMaxExact) may turn it into a proof: a reduced level low-passes the plane.
    uint8_t       alphaMin       = 255;
    // [NOTMINE-3B] (2026-09-22) PROVENANCE of the three AMCENSUS fields above. TRUE only on
    // the decode path, where they come either from the texel traversal (components 2/4) or
    // from the FORMAT FACT that there is no alpha channel at all (components 1/3). It stays
    // FALSE on the TAM T2 cache-hit path (queueUploadBC7), where the RGBA texels no longer
    // exist and the struct therefore carries DEFAULTS. Admitting those defaults would store
    // hasAlphaChan=0 / zeroPct=0, i.e. a POSITIVE "no alpha channel and no zero-alpha texels"
    // claim, which alphaProfile() then decorates with the 0x1000000 known-bit -- strictly
    // WORSE than unknown, because `unknown => draw` no longer covers it. Same discipline as
    // alphaMax's 255 default at :326 ("only a measured max may lower it"): only a measured
    // profile may be published.
    bool          amcMeasured    = false;
    /* TAM T2 (bake decoded-cache). isBake marks the CPU-decode class -- the
     * 5-component avatar bakes nvJPEG2000 cannot take -- which is the only class
     * whose GPU-encoded blocks are teed to disk. bc7Blocks is non-empty only on
     * a cache HIT, and then `pixels` is empty: the payload IS the compressed
     * blocks and there is nothing left to decode or encode. */
    bool          isBake        = false;
    uint32_t      bc7MipLevels  = 0;
    std::vector<uint8_t> linearPixels; // undilated numeric data when distinct
    std::vector<uint8_t> bc7Blocks;
    std::vector<uint8_t> pixels;  // owned copy of pixel data
};

// Deferred texture destruction entry
struct PendingTextureDestroy {
    TextureHandle handle;
    uint64_t      destroyAfterFrame;  // safe to destroy once frameNumber >= this
    // [UAF-FIX r2] recorded at the request, applied at the floor: the in-frustum class at the request
    // (2 = within 2 frames, 1 = within the governor window) and the kind (1 = evict / destroy, 2 = replaced
    // by a successor handle). unpublished = the retire mark has been applied.
    uint8_t       retireVis = 0;
    uint8_t       retireKind = 0;
    bool          unpublished = false;
};

// P0.2: copyable wrapper around std::atomic<uint64_t> so it can be a value type in
// std::unordered_map (std::atomic is itself non-copyable/non-movable). The map needs
// copy/move for clearAll's std::move(kept) + kept.emplace; the atomic gives the LRU
// stamp a lock-free relaxed store on the already-found value (no operator[] insert).
// All copies/moves are relaxed loads/stores — the value only monotonically increases
// per UUID, so a copy during a rehash-free emplace cannot lose a needed ordering.
struct AtomicFrame {
    std::atomic<uint64_t> v{0};
    AtomicFrame() = default;
    explicit AtomicFrame(uint64_t init) : v(init) {}
    AtomicFrame(const AtomicFrame& o) : v(o.v.load(std::memory_order_relaxed)) {}
    AtomicFrame(AtomicFrame&& o) noexcept : v(o.v.load(std::memory_order_relaxed)) {}
    AtomicFrame& operator=(const AtomicFrame& o) {
        v.store(o.v.load(std::memory_order_relaxed), std::memory_order_relaxed);
        return *this;
    }
    AtomicFrame& operator=(AtomicFrame&& o) noexcept {
        v.store(o.v.load(std::memory_order_relaxed), std::memory_order_relaxed);
        return *this;
    }
    uint64_t load() const { return v.load(std::memory_order_relaxed); }
    void     store(uint64_t x) { v.store(x, std::memory_order_relaxed); }
};

// ROUND 3 (2026-09-13) render-thread phase marker + stall watchdog. Every frame
// lane site that can wait names itself here; [RT-HEARTBEAT] prints the current
// phase every 300 frames from processQueue, and a watchdog thread prints
// [RT-WATCHDOG] STALL with the LAST phase when the frame counter stops advancing
// for 10 s -- so a freeze always leaves its location in the log even without a dump.
void rtPhaseSet(const char* phase);
const char* rtPhaseGet();

class TextureManager {
public:
    TextureManager() = default;
    ~TextureManager() = default;

    // Engine shutdown (Renderer_CleanupSingletons). The manager is RETIRED, not deleted: threads the engine does not
    // own (the Haskell texture workers, which call in through safe FFI and are never joined) may still be inside
    // queueUploadEx / queueUploadBC7 holding the bare reference getTextureManager() handed out. Deleting it
    // under them was a post-shutdown AV in m_pendingUploads.find (BoxName 09-30 09:01, leg yO1r rc=11). Retired:
    // every later upload is dropped (checked under m_pendingUploadsMutex) and the pending maps are freed.
    void retire();
    bool isRetired() const { return m_retired.load(std::memory_order_acquire); }
    void noteLateUpload();   // [TM-RETIRED] witness (first 3 late uploads)

    // --- Thread-safe upload queuing (for background threads) ---
    // Copies pixel data into PendingTextureUpload and queues it.
    // Skips if we already have equal or higher resolution on GPU.
    // inFrustum (session-37 axis-2): true when owning object intersects the
    // camera frustum at queue time. Increments per-frame queued-in/out counters.
    //
    // WHY THE ENUM EXISTS (2026-07-26). queueUpload's `false` covers FIVE distinct
    // situations that a caller must respond to in THREE different ways, and
    // collapsing them is the documented WHITE-BODIES bug (TextureCache.hs: a
    // rejection "recorded SUCCESS regardless, poisoning residency bookkeeping ->
    // white bodies"). The dangerous one is SkippedResolution: it is a NORMAL,
    // expected outcome, not an error -- so a caller that treats it as FAILURE
    // stamps retry-backoff and eventually gates the texture out of `needed`
    // entirely (white bodies), while a caller that treats it as BACKPRESSURE
    // re-requests forever (busy loop). Neither is recoverable from a bool.
    //
    // ON RATE: the P10E comment below carries a "~77% of wasted upload slots"
    // figure. Treat that as UNVERIFIED. Measured 2026-07-26 on BoxName (Haskell-side
    // counter, 5250 decodes across both arms of an A/B): this outcome fired ZERO
    // times. The correctness argument above does not depend on the rate -- it is
    // about which of three responses is correct when it DOES fire -- but nobody
    // should re-quote 77% as an observation. It is a comment, not a measurement.
    enum class UploadResult : uint8_t {
        Queued = 0,         // accepted; pixel data copied into the pending map
        RejectedArgs,       // null/degenerate data -- a hard error, not retryable
        RejectedBacklog,    // pending-upload host-byte cap -- RETRY LATER
        SkippedResolution,  // GPU already holds >= this res, or a re-fit that is not
                            // strictly smaller. NORMAL. Do NOT retry, do NOT mark failed.
        RejectedCooldown,   // re-fit oscillation cooldown not yet expired -- RETRY LATER
    };

    // Full-fidelity form. `queueUpload` below is the historical bool wrapper and
    // stays byte-identical in behaviour for every existing caller.
    UploadResult queueUploadEx(const uint8_t uuid[16], const uint8_t* data,
                               uint32_t width, uint32_t height,
                               uint32_t components, int32_t discardLevel,
                               float distSq, bool inFrustum, bool allowDowngrade,
                               bool isBake = false, bool roleDemandEligible = false);   // TAM T2: tee this one's blocks

    bool queueUpload(const uint8_t uuid[16], const uint8_t* data,
                     uint32_t width, uint32_t height,
                     uint32_t components, int32_t discardLevel,
                     float distSq, bool inFrustum, bool allowDowngrade);

    /* TAM T2 CACHE HIT: queue an upload whose payload is already GPU-ready BC7
     * blocks, read from cache/textures_bc7/. Skips the decode AND the encode.
     *
     * Deliberately a SEPARATE entry point rather than another flag on
     * queueUploadEx: that function's body is a long chain of RGBA-shaped
     * decisions (analyzeAlpha, convertAndDilateToRGBA, the resolution
     * skip-guard, the soft-alpha verdict) none of which have a meaning for
     * compressed blocks, and threading a "skip all of that" bool through it is
     * how the five-way `false` at its historical call site happened in the first
     * place. This one does the queue bookkeeping and nothing else.
     *
     * Returns false if the queue rejected it (backlog cap / already present), in
     * which case the caller must fall back to the normal decode path. */
    bool queueUploadBC7(const uint8_t uuid[16],
                        std::vector<uint8_t>&& blocks,
                        uint32_t width, uint32_t height, uint32_t mipLevels,
                        int32_t discardLevel, float distSq, bool inFrustum, bool roleDemandEligible=false);

    // --- UUID-to-handle lookup (main thread only) ---
    // Returns INVALID_TEXTURE if UUID not uploaded.
    // Updates LRU timestamp for eviction tracking.
    TextureHandle lookupTexture(const uint8_t uuid[16]);
    uint8_t uploadRoleMask(const uint8_t uuid[16]);
    bool wantsAllSizes(const uint8_t uuid[16]) const;   // demandNumericRole(uuid, true) was called
    // allSizes: keep every smaller copy down to one point (a region's wave picture: its last copy is the mean, and the far sea needs the
    // small ones). Such an upload isn't packed: BC7 stops at MAX_BC7_MIPS copies.
    void demandNumericRole(const uint8_t uuid[16], bool allSizes = false);
    // RICH2 MAT1: a declared colour use (material albedo/emissive). Keeps or restores
    // the colour role; turns a numeric-only texture into a pair on its next upload.
    void demandColourRole(const uint8_t uuid[16]);
    TextureHandle lookupNumericTexture(const uint8_t uuid[16]);
    // MATQ F-cut: lookupNumericTexture without demandNumericRole (draw_builder's event-cut
    // peek in prepare). A reader: lookupTexture, then a shared m_resolutionMutex; sequential,
    // not nested, so no new edge in the lock-order DAG and no lock on any writer.
    TextureHandle peekNumericTexture(const uint8_t uuid[16]);
    void demandNumericMaterial(const MaterialParams& params);
    int32_t roleUpgradeDiscard(const uint8_t uuid[16],int32_t requested,bool downgrade) const;

    // Engine-thread sprite admission: excludes erased/replaced handles that may
    // still own a view while awaiting the existing deferred destruction ring.
    bool isPublishedTextureHandle(TextureHandle handle) const;
    // [C1] Batch form for prepareSprites: out[i] = isPublishedTextureHandle(handles[i]) for all i,
    // with ONE shared_lock(m_lookupMutex) and ONE pass over m_textureMap (was one lock + one walk per
    // source). Reader only: same lock, same shared mode, nothing nested, no writer touched.
    // n > kPublishedBatchMax: defined fallback = the per-handle form above for every i (today's cost,
    // same answers), never a skip.
    static constexpr size_t kPublishedBatchMax = 256;
    void publishedTextureHandles(const TextureHandle* handles, size_t n, bool* out) const;
    void creditLookupResult(bool resident, uint32_t additionalCount);
    uint64_t lookupFrameNumber() const {
        return m_lastFrameNumber.load(std::memory_order_acquire);
    }

    // --- Frustum-aware eviction (main thread, per frame) ---
    // Driven each frame from the resolved visible set. ALWAYS records each
    // texture's last-visible frame (m_textureVisibleFrame) for the objective
    // eviction diagnostic. When protect=true, ALSO stamps m_textureLastUsed so
    // the age-LRU (evictLRU) can't drop an on-screen texture under VRAM
    // pressure (needed because the per-draw lookupTexture stamp is SKIPPED on
    // draw-cache-hit/replay frames). protect=false = baseline (the bug) — used
    // to A/B the fix: evictLRU then logs how many recently-VISIBLE textures it
    // evicts (>0 = bug present, ~0 = fix working). Updates resident entries only.
    void stampVisibleTextures(const uint8_t* uuids, uint32_t count, bool protect);

    // [BLURFIX] (lane B 2026-10-01, owner bug: a vendor board stuck at the 64 px TEX-FLOOR copy). Render thread
    // only, no lock (the m_textureDistSq contract). The governor's own mip drops (floor, off/in-frustum tiers,
    // compaction) were invisible to the refit pass, which reconstructs a texture's native size from its CURRENT
    // size and the level IT decoded at -- a 1024 floored to 64 read as native 64, "already sharp", never sharpened.
    // drainDiscardEvents hands the refit pass every change of a resident image's real discard level (a governor
    // drop, then the next upload landing) in render order, validated against the CURRENT handle (+generation) so a
    // destroyed / re-created texture never receives a stale level. Returns the number written (<= cap); call until 0.
    uint32_t drainDiscardEvents(uint8_t* uuidsOut, uint8_t* levelsOut, uint32_t cap);
    // Refresh the CURRENT camera distance^2 of resident textures (the refit pass's published map, min over faces),
    // so the in-frustum tier (stage 3) and compaction rank by where the camera is now, not where it was at upload.
    // Only the given UUIDs are touched; every other texture keeps its last distance.
    void updateDistances(const uint8_t* uuids, const float* distSq, uint32_t count);

    // --- Deferred destruction by UUID (main thread only) ---
    // Schedules destruction kDeferredDestroyRing frames out (> MAX_FRAMES_IN_FLIGHT).
    void destroyByUUID(const uint8_t uuid[16]);

    // --- Destroy ALL textures (main thread only, call on TP) ---
    // Schedules all textures for deferred destruction, clears all maps.
    // Also clears pending upload queue (stale downloads from old sim).
    void clearAll();

    // --- Process pending upload queue (call once per frame from main thread) ---
    // Returns number of textures uploaded this frame.
    // maxCount=0 means use internal default (128).
    uint32_t processQueue(uint64_t frameNumber, uint32_t maxCount = 0);

    // --- Process deferred texture destroys (call once per frame from main thread) ---
    // maxPerFrame=0 means unlimited (legacy behavior).
    // Returns number of textures destroyed.
    uint32_t processDeferredDestroys(uint64_t frameNumber, uint32_t maxPerFrame = 0);

    // --- Process RE-FIT downgrade queue (Increment 2 — adaptive-texture re-fit) ---
    // Call once per frame from the main thread, AFTER processDeferredDestroys (so the
    // deferred-destroy backlog is at its frame minimum). Drains up to
    // OPENGIRL_REFIT_BATCH (default 4) allowDowngrade uploads, each replacing a
    // resident texture with a STRICTLY smaller one (net VRAM drop in steady state).
    // Gated on m_pendingDestroys.size() < REFIT_DESTROY_HEADROOM so the transient
    // both-resident peak (old freed DEFERRED_DESTROY_DELAY_FRAMES later) can never
    // approach the VRAM ceiling. NEVER consults the 90% upload gate — downgrade-only
    // is safe at saturation. No-op when the downgrade bucket is empty (the only state
    // until the Haskell re-fit policy queues work). Returns textures re-fit this frame.
    uint32_t processDowngradeQueue(uint64_t frameNumber);

    // --- Session-35 ImagePool fix: synchronous TP-time drain ---
    // Destroys EVERY entry in m_pendingDestroys ignoring the destroyAfterFrame
    // gate. The first destroy uses gpuIdle=false (forces one vkDeviceWaitIdle
    // inside ResourceManager::destroyTexture); subsequent destroys use
    // gpuIdle=true (GPU is idle from the first wait). Eliminates the
    // bump-allocator fragmentation race during TP cold-load — old filled
    // ImagePool blocks (offset==capacity) get freed before new region
    // allocations start, so peak alive blocks track the larger-of-old-or-new
    // instead of old+new. Caller must invoke from the main render thread
    // outside an active frame; safe context: TP-clearing phase. Returns the
    // number of textures actually destroyed.
    uint32_t drainAllPendingDestroysImmediate();

    // --- Stats ---
    uint32_t getTextureUUIDCount() const;
    uint32_t getTextureResolution(const uint8_t uuid[16]) const;
    // FOLIAGE-ALPHA: soft-alpha verdict for draw-build classification (false if unknown).
    bool     isSoftAlpha(const uint8_t uuid[16]) const;
    // FOLIAGE-ALPHA verdict-flip drain: UUIDs whose verdict CHANGED on a later
    // refinement level (64px box-averaged alpha reads midrange-soft; the crisp
    // full-res level often flips back to mask). Copies up to maxCount UUIDs
    // (16 bytes each) into out, clears the queue, returns the count.
    uint32_t drainSoftAlphaFlips(uint8_t* out, uint32_t maxCount);
    // [AMCENSUS] alpha-content profile for the auto-alpha-mask eligibility census.
    // Returns 0 when NO profile has been published for this UUID (never uploaded, or
    // evicted) — the honest UNKNOWN bucket, which must not be scored either way. Otherwise
    // 0x1000000 | (hasAlphaChan << 16) | (alphaZeroPct << 8) | alphaExtremesPct.
    uint32_t alphaProfile(const uint8_t uuid[16]) const;
    // [OPAQUEPROOF] (lane-MAT 2026-10-19) true iff this UUID is PROVEN to sample alpha 1
    // everywhere: a measured decode with no alpha channel (a format fact, any level) or an
    // exact full-resolution plane whose minimum is 255. Monotone: never revoked (texture
    // UUIDs are content-addressed), so a face it routes deferred never flips back.
    // Returns 1 = proven; 2 = CENSUS ONLY, a downscaled level read all 255 (no proof); 0.
    uint32_t opaqueProof(const uint8_t uuid[16]) const;
    // [ALPHACULL] RUNG D2 (2026-09-15). The exact whole-plane maximum texel alpha, or
    // 0 = UNKNOWN when no FULL-RESOLUTION decode has published one (never decoded, decode
    // failed, arrived as cached BC7 blocks with no pixels to analyse, or only a reduced
    // level was seen). UNKNOWN means DRAW IT: this project's zero-resolved-inputs law.
    // Otherwise 0x100 | maxAlpha, so a published max of 0 is still distinguishable from
    // "no answer" -- which matters, because 0 is the strongest cull there is.
    uint32_t alphaMax(const uint8_t uuid[16]) const;
    // FOLIAGE-REPEAT: record/query a texture's max |TE repeat| across emitted faces
    // (LL virtual-size parity — an N-times-tiled face needs ~N-times the linear
    // resolution its projected size implies; the Haskell discard targeting divides
    // distSq by boost^2 with this). note keeps the max; unknown -> 0.
    void  noteMaxRepeat(const uint8_t uuid[16], float repeat);
    float maxRepeat(const uint8_t uuid[16]) const;
    // Bulk snapshot (uuid16 + float32 = 20B records; returns TOTAL — caller re-allocs
    // if total > maxOut, mirroring the resolution-snapshot contract). One shared_lock
    // for the whole map: the render-thread refit/sharpen pass reads this per pass.
    uint32_t snapshotMaxRepeats(uint8_t* out, uint32_t maxOut) const;
    uint32_t getPendingUploadCount();
    // [UPLGATE row 69, 2026-12-17] Host bytes held by the pending-upload backlog, and its reject cap. ONE relaxed
    // load of the existing atomic: no lock (the lock-order DAG is untouched), callable from any thread. PIN class
    // FREE (POD out). The value can be one insert stale; the Haskell gate that reads it only needs "about".
    uint64_t getPendingUploadBytes() const { return (uint64_t)m_pendingUploadBytes.load(std::memory_order_relaxed); }
    static constexpr uint64_t pendingUploadBytesCap() { return (uint64_t)kMaxPendingUploadBytes; }
    // [BAKE-OVERCAP] row 69 v4 (2026-12-18): the viewer marks a uuid as an avatar bake; a marked bake may take the
    // backlog up to the cap + 64 MiB (opt-out OPENGIRL_BAKE_OVERCAP=0). Lock-free, any thread, PIN class FREE.
    // [UPLREJECT-SRC] uploadRejectDiag writes up to n u64 fields and returns how many it has (13): rc-2 rejects
    // by source x {unmarked, marked} (cap, role-pending, cooldown), backlog peak bytes, over-cap passes, BC7 cap
    // refusals, marked ids, dropped marks, allowance bytes, cap bytes. See the block in texture_manager.cpp.
    static void     markViewerBake(const uint8_t uuid[16]);
    static uint32_t uploadRejectDiag(uint64_t* out, uint32_t n);

    // --- C0 (cache-lineage migration): engine-authoritative resolved-state query ---
    // The engine's m_textureMap (UUID -> resident GPU handle) is the MORE-CORRECT
    // source of truth than the Haskell tcEntries CEUploaded shadow (written at
    // queue time, lags the actual GPU upload). These two queries repoint the
    // Haskell resolved-state readers (snapshotResolvedTextures + the don't-show-
    // untextured gate) directly onto m_textureMap so the "ghost" divergence class
    // (book says uploaded, engine has nothing) is structurally impossible for the
    // RESOLVED set. Terminal-FAIL state stays Haskell-side (the engine doesn't
    // track fail reasons). Lock-safe: mirror lookupTexture's shared_lock pattern.
    enum class TextureState : uint8_t { ABSENT = 0, UPLOADED = 1 };
    // Single-UUID state: UPLOADED iff the uuid has a resident GPU handle in
    // m_textureMap, else ABSENT. Shared_lock read (no LRU write — pure query).
    TextureState getTextureState(const uint8_t uuid[16]) const;
    // Bulk snapshot of the resolved-UUID set (every uuid resident in m_textureMap).
    // Writes up to maxOut raw 16-byte UUIDs contiguously into outBuf and returns
    // the TOTAL resident count (which may exceed maxOut — caller can resize+retry,
    // but the live set is bounded so the default cap is generous). Shared_lock.
    uint32_t snapshotResolved(uint8_t* outBuf, uint32_t maxOut) const;

    // PIN_RENDER observer; copies under the existing pending leaf lock only.
    struct WaitUpload { TexUUID id; bool inFrustum; };
    std::vector<WaitUpload> snapshotWaitUploads() const;
    // [M6k-W2 lane M 10-02] PRESSURE LOADGATE witness: the pending uploads the LAST processQueue call held for a
    // budget (off-frustum under the VRAM latch; refused by the hard admission gate) and that call's frame.
    // PIN_RENDER observer, copied under the pending leaf lock.
    void snapshotBudgetHeld(uint64_t& frame, std::vector<TexUUID>& latch, std::vector<TexUUID>& admit) const;
    // [REV3c lane M 10-20] census read of the destroy-tombstones (m_destroyedTombstones below): true while this uuid was
    // evicted / destroyed and has not been re-uploaded since. Render thread only, NO lock -- the tombstones' own contract;
    // the census (engine_avatar_wait) runs on it, right after processQueue at the same call site in renderer_api.cpp. Pure query.
    bool hasDestroyTombstone(const uint8_t uuid[16]) const {
        TexUUID k; memcpy(k.data, uuid, 16);
        return m_destroyedTombstones.find(k) != m_destroyedTombstones.end();
    }

    // --- C1 (cache-lineage migration): engine-owned worker-claim / in-flight set ---
    // C1 moves the texture-fetch worker-claim de-dup OFF the Haskell render-readable
    // tcEntries CEDownloading shadow onto an engine-owned claim set so the RENDER
    // thread no longer reads tcEntries for the in-flight class. The 8 fetch workers
    // claim a UUID before fetching (tryClaim) and release it at every terminal
    // (releaseClaim, guaranteed by a Haskell-side `finally`). The render thread reads
    // only the BULK snapshotInFlight union to build its `needed` publish-set.
    // Lock-safe BY DESIGN: the claim set has its OWN mutex (m_claimMutex) and NEVER
    // touches m_textureMap — so the worker threads' tryClaim does NOT race the
    // unlocked render-thread m_textureMap insert/erase (the inverse-AV the C0 reads
    // avoid only by thread-locality). claimMutex is a plain mutex (the claim set is
    // small + the ops are O(1)); the only render-thread caller is the bulk snapshot
    // + the TP clearClaims (both off the per-draw hot path).
    //
    // tryClaim: insert the uuid into the claim set; returns true iff it was NOT
    //   already claimed (the de-dup — the caller fetches only on true). Null UUID
    //   → false (never claimed). NO m_textureMap / m_lookupMutex access.
    bool tryClaim(const uint8_t uuid[16]);
    // releaseClaim: erase the uuid from the claim set (worker terminal; MUST be
    //   called exactly once per successful tryClaim, guaranteed by the Haskell finally).
    void releaseClaim(const uint8_t uuid[16]);
    // clearClaims: empty the whole claim set (TP boundary — a stale old-region claim
    //   must not block the new region's fetch). Called from Renderer_TextureClearAll.
    void clearClaims();
    // snapshotInFlight: bulk snapshot of the WHOLE pre-completion pipeline — the
    //   union of the claim set + m_pendingUploads keys + m_pendingDowngrades keys
    //   (fetch→decode→queued, everything before processQueue flips m_textureMap).
    //   Writes up to maxOut raw 16-byte UUIDs into outBuf; returns the TOTAL count
    //   written (the Haskell side Set.fromList dedups any overlap between the three
    //   sources, so emitting all is correct). The ONE in-flight read the render
    //   thread does — bulk (one lock-pair copy), never per-uuid.
    uint32_t snapshotInFlight(uint8_t* outBuf, uint32_t maxOut) const;

    // C1 review-fix (MAJOR 1): BULK resolution snapshot under ONE m_resolutionMutex
    // shared_lock — replaces the per-uuid getTextureResolution() find()+lock that
    // runTextureRefitPass / getScreenFloorGauge folded over the whole resident set
    // (thousands of lock acquisitions per pass on the render thread, the exact
    // hot-loop-per-texture-lock the C1 plan forbade). Each record is 20 bytes:
    // uuid[16] + resolution(u32, width*height, little-endian native). Writes up to
    // maxOut records into outBuf; returns the TOTAL count (>= written when capped —
    // caller resizes+retries, mirroring snapshotResolved). Pure read.
    uint32_t snapshotResolution(uint8_t* outBuf, uint32_t maxOut) const;

    // C1 review-fix (MAJOR 2): engine-owned PERMANENT-DROP terminal set. When
    // processQueue gives up on a uuid after MAX_UPLOAD_ATTEMPTS (malformed asset /
    // sustained non-latch pressure) it erases the uuid from m_pendingUploads WITHOUT
    // uploading. Pre-C1 the Haskell CEUploaded shadow turned that into a quiet
    // permanent strand; post-C1 the uuid is neither resolved (never in m_textureMap)
    // nor in-flight (claim released, pending erased) nor CEFailed (decode succeeded),
    // so the render publish-filter re-publishes it FOREVER → re-fetch+re-decode churn
    // (the very re-decode storm C1 set out to kill, escaping through the engine's
    // permanent-drop erase). FIX: record the uuid here at give-up; the render filter
    // subtracts this set (snapshotPermanentlyDropped) exactly as it subtracts
    // resolved/in-flight, restoring the quiet-permanent-strand semantics WITHOUT a
    // Haskell shadow. A successful tryClaim of a force-FULL refetch (or any later
    // upload completion) clears the uuid so a genuine retry is never blocked. Own
    // mutex (small set; never touches m_textureMap).
    void markPermanentlyDropped(const uint8_t uuid[16]);
    uint32_t snapshotPermanentlyDropped(uint8_t* outBuf, uint32_t maxOut) const;

    // --- C4 (cache-lineage migration): engine-owned terminal-FAILED (given-up) set ---
    // C4 retires the Haskell tcEntries CEFailed-only map: the render thread's
    // failed-EXEMPTION (don't-show-untextured for a terminally-failed texture, the
    // C0-accepted exception) now reads this engine set instead of the shared TVar.
    // DISTINCT from m_permanentlyDropped (the UPLOAD give-up after MAX_UPLOAD_ATTEMPTS,
    // already subtracted by the render filter as enginePermDropped) — reusing that set
    // would double-count; this set is the DOWNLOAD/DECODE terminal-fail reason, written
    // by the worker at markFailed-time, carrying ONLY the binary "terminally failed"
    // flag (no reason string — the render side only needs the membership). Own mutex;
    // never touches m_textureMap. Cleared wholesale on TP (clearFailed, called from
    // Renderer_TextureClearAll alongside clearClaims). markFailed (Haskell) ALSO bumps
    // tcAttempts for the worker retry-gating (the downgraded primitive residual, C5).
    void markFailed(const uint8_t uuid[16]);
    uint32_t snapshotFailed(uint8_t* outBuf, uint32_t maxOut) const;
    void clearFailed();
    // [MUDDY P v3 DROP] per-uuid readers for the change-driven cloud-keep drop (avatar_wait.cpp): the SAME membership
    // the bulk snapshots copy, one uuid at a time, so the drop never snapshots a whole set per frame. isResolved =
    // snapshotResolved's predicate (resolvedRoleOk, shared with it); isFailed / isPermanentlyDropped = membership of the
    // sets snapshotFailed / snapshotPermanentlyDropped copy. The same locks, in the same order, as those bulk readers.
    bool isResolved(const uint8_t uuid[16]) const;
    bool isFailed(const uint8_t uuid[16]) const;
    bool isPermanentlyDropped(const uint8_t uuid[16]) const;

    // --- Lookup diagnostics ---
    void getLookupStats(uint32_t& hits, uint32_t& misses, uint32_t& nullIds);

    // --- Diagnostic callbacks ---
    void setDiagCallbacks(const TextureDiagCallbacks& cb);

    // --- ResourceManager link (for ImagePool VRAM queries) ---
    void setResourceManager(ResourceManager* rm) { m_resourceManager = rm; }

    // --- Access for diagnostics (texture map iteration) ---
    const std::unordered_map<TexUUID, TextureHandle, TexUUIDHasher>& getTextureMap() const {
        return m_textureMap;
    }

    // --- VRAM budget eviction (main thread only) ---
    // Evicts least-recently-used textures until VRAM drops below target.
    // Returns number of textures evicted.
    uint32_t evictLRU(uint64_t frameNumber, float targetVramPct = 0.80f, uint32_t maxEvict = 128);

    // Same pass, aimed by an ABSOLUTE number of megabytes to free rather than by a
    // fraction of the device budget. evictLRU delegates here. The governor below needs
    // this because a whole-device fraction is not an achievable aim for the texture
    // side alone: at 4K on 8GB, non-texture device memory (vertex/index atlas commit +
    // framebuffers/Hi-Z/shadow/swapchain) is already ~70% of the budget, so
    // "get used down to 75% of budget" asks textures for more bytes than the whole
    // resident texture set contains -> evict-everything. Render thread only.
    uint32_t evictLRUBytes(uint64_t frameNumber, float neededMB, uint32_t maxEvict);

    // ================= [VRAM-GOV] the staged shed pass (2026-09-13) ==================
    // Owner directive (2026-09-13, voice, relayed): `used` must never exceed the
    // budget; off-frustum residency gives first. One pass per driver reading while
    // the governor is armed, four stages in order, each bounded per pass:
    //   1  OFF-frustum -> lower MIP tier (GPU-side mip drop, no re-decode; the TAM
    //      downgrade shape without the disk round-trip)
    //   2  OFF-frustum -> full eviction, BLOCK-AWARE: victims are chosen so that
    //      64 MB image-pool blocks actually EMPTY (a block returns to the driver only
    //      when its refCount hits 0 -- scattered LRU evictions free occupancy the
    //      driver never sees, which is exactly how the old pass shed 512 textures
    //      and moved `used` by nothing)
    //   3  IN-frustum -> one MIP tier down (bakes excluded)
    //   4  the protected set (in-frustum bakes, everything visible) -- LAST, and only
    //      while `used` is genuinely over BUDGET (paging), never for the 93% arm.
    // Every candidate that a stage refuses is counted by reason, and the counts ride
    // the [VRAM-GOV] line so "evicted=0" can never again be silent.
    struct ShedStats {
        uint32_t cand = 0;          // resident, non-pinned textures examined
        uint32_t skipPinned = 0;    // m_pinnedUUIDs (system samplers)
        uint32_t skipVisible = 0;   // stamped visible inside the window -> not off-frustum
        uint32_t skipProtected = 0; // bake seen recently (self / in-frustum crowd bakes)
        uint32_t skipNoInfo = 0;    // engine has no residency record (dead / non-pool handle)
        uint32_t skipMinRes = 0;    // already at or below the off-frustum tier floor
        uint32_t skipCooldown = 0;  // downgraded recently (oscillation damper)
        uint32_t skipFresh = 0;     // uploaded within the last few frames
        uint32_t dwellHeld = 0;     // [GOV-RAISE-DWELL] distinct textures whose cut the dwell blocked this pass
        uint32_t skipOther = 0;     // engine refused the mip drop (format / pool)
        uint32_t downOff = 0, evictOff = 0, downIn = 0, evictProt = 0;   // ops per stage
        uint32_t visDown = 0, visEvict = 0;   // [GOV-FIDELITY] A2: of those, frustum-stamped (visible) victims
        uint32_t relocOff = 0, relocIn = 0;  // round 2: block-compaction relocations (drop 0)
        uint32_t blocksEmptied = 0; // stage-2 blocks whose every resident was moved out / evicted
        uint32_t blkTried = 0, blkStuckPinned = 0, blkStuckVisible = 0, blkStuckProt = 0, blkStuckUnknown = 0;
        // ROUND 4 (2026-09-13, BoxName forced-governor evidence): visibility witnesses,
        // the draining-block ledger and the camera-distance floor.
        uint32_t visStamp = 0;      // in-frustum by the ground-truth stamp (stampVisibleTextures)
        uint32_t visLookupOnly = 0; // lookup-stamped inside the window but NOT in the frustum stamp
                                    // (readiness probes stamp m_textureLastUsed for what they poll)
        uint32_t visDrawnOnly = 0;  // [GOV-DRAWN-STAMP] visible ONLY by the engine's committed-draw stamp (rung S)
        uint32_t visSkinnedOnly = 0; // [GOV-SKIN-STAMP] A1: visible ONLY by the committed SKINNED-draw stamp
        uint32_t protectedN = 0;    // [GOV-SKIN-STAMP] A1 G2: unpinned residents with info + block, prot || visible
        float    protectedMB = 0.0f; //   ... and their pool bytes
        uint32_t downInS3 = 0;      // [GOV-SKIN-STAMP] A1 G4: stage-3 (in-frustum one-tier) drops this pass
        uint32_t skipNearFloor = 0; // in-frustum drop refused: the camera distance needs this tier
        uint32_t blkDraining = 0;   // blocks skipped: a previous pass emptied them, the pool is draining them
        uint32_t drainFreed = 0;    // draining blocks the pool returned to the driver since the last pass
        uint32_t drainCleared = 0;  // draining marks that timed out (the block never reached refCount 0)
        float    freedMB = 0.0f;    // credited `used` gain: whole blocks returned (TRUE pool bytes)
        float    freedSlackMB = 0.0f; // bytes that became pool slack only (no driver gain yet)
        float    freedOffDownMB = 0.0f, freedOffEvictMB = 0.0f, freedInDownMB = 0.0f, freedProtMB = 0.0f;
        uint32_t floorOff = 0;      // [TEX-FLOOR] off-frustum textures kept at the floor instead of evicted
        uint32_t floorMiss = 0;     // [TEX-FLOOR] floor copy found no slack -> evicted as before
        uint32_t skipUnstamped = 0; // [TPFIX C] stage 2b: not KNOWN off-frustum (landed since its last stamp, fresh)
        float    freedFloorMB = 0.0f;
        uint8_t  stageActed = 0;    // highest stage that changed anything (0 = none)
    };
    ShedStats shedPass(uint64_t frameNumber, float neededMB, bool allowProtected, bool offFrustumOnly = false);
    // [AVDEMAND] the banded stage for band b: <= VRAM_SHED_MAX_DOWN_IN one-mip drops, farthest first; outputs the drops,
    // their MB, the band's droppable remainder, and the in-frustum residents with no distance key (held as NEVER).
    void avDemandBandStage(uint64_t frameNumber, uint8_t band, float aimMB, uint32_t& drops, float& freedMB,
                           uint32_t& left, uint32_t& unkeyed, uint32_t& never);

    // ================= [VRAM-GOV] the device-wide residency governor =================
    // Every threshold that used to steer texture residency was a fraction of the WHOLE
    // device budget applied to a TEXTURE-only quantity, which is a category error on any
    // box where textures are a minority tenant. This recomputes, from LIVE numbers on
    // every call, what the texture side is actually allowed to hold.
    //
    //   texCommitMB = image-pool COMMITTED device bytes (sum of block capacity) -- what
    //                 the driver bills us for, occupancy plus in-block slack. This is the
    //                 term the texture side can move (a 64MB block returns to the driver
    //                 only when it fully empties, hence commit and not occupancy).
    //   nonTexMB    = usedMB - texCommitMB -- atlas commit + framebuffers/Hi-Z/shadow/
    //                 swapchain/descriptor/driver overhead. NOT ours to shrink here, and
    //                 it MOVES (measured 1480 -> 2178 MB across one 4K session), which is
    //                 exactly why the allowance has to be recomputed rather than snapshot.
    //   allowanceMB = budget*target - nonTexMB, floored (never negative, never below
    //                 texFloorMB so a nonTex blowout cannot evict the crowd to nothing).
    //   shedMB      = texCommitMB - allowanceMB when positive. Note the identity: while
    //                 the floor is not binding, shedMB == usedMB - budget*target exactly.
    struct VramGovernor {
        bool  valid       = false;   // a real budget is known
        float budgetMB    = 0.0f;
        float usedMB      = 0.0f;
        float targetMB    = 0.0f;    // budget * targetPct  (steady-state ceiling)
        float shedTripMB  = 0.0f;    // budget * shedPct    (arm the shed here)
        float lowWaterMB  = 0.0f;    // ROUND 4: target - ~3 pool blocks. An episode RELEASES here
                                     // and a DEMAND-driven episode (admission rejected uploads on
                                     // the previous reading) ARMS above it, so shed and admit never
                                     // fight over the same line and an episode ends with room.
        float texCommitMB = 0.0f;
        float texLiveMB   = 0.0f;    // pool occupancy (real texture bytes)
        float reusableMB  = 0.0f;    // commit - occupancy: uploads that reuse this do
                                     // not grow the driver
        float nonTexMB    = 0.0f;
        float allowanceMB = 0.0f;
        float shedMB      = 0.0f;
    };
    VramGovernor computeVramGovernor() const;
    // [AVDEMAND] F2: one reading's B0 (off-frustum, existing stages) + the open band's 1-mip drops. Returns true when it
    // ran a shed. Render thread, inside processQueue's governor block.
    bool avDemandPass(uint64_t frameNumber, const VramGovernor& gov, bool shedRan);

    // PIN a texture against LRU eviction (2026-06-09 cloud-sprite fix): system
    // textures bound OUTSIDE the material system (the particle set-2 cloud
    // sampler caches a raw VkImageView) are never stamped visible, so the LRU
    // ages them out under pressure -> dangling view -> pool-region reuse ->
    // random textures cycling on the cloud placeholders (the material eager-
    // rebind can't reach a non-material binding). Pin by handle at bind time
    // (one reverse-lookup to UUID). Render thread only.
    void pinTextureByHandle(TextureHandle h) {
        if (h == INVALID_TEXTURE) return;
        for (const auto& kv : m_textureMap) {
            if (kv.second == h) { m_pinnedUUIDs.insert(kv.first); m_systemPinnedUUIDs.insert(kv.first); return; }
        }
    }

    // A region's own wave picture (VulkanEngine::updateWaterWavesForFrame). Its pin is no system pin: taking it back leaves the cloud sprite's,
    // the sun's, the moon's or a HUD's pin of the same picture alone. Render thread only.
    void pinWaterTexture(const TexUUID& id, bool on) {
        if (on) m_pinnedUUIDs.insert(id);
        else if (!m_systemPinnedUUIDs.count(id) && !m_hudPinnedUUIDs.count(id)) m_pinnedUUIDs.erase(id);
    }

    // [HUDPIN] (2026-09-27, owner 27b "white HUDs after every TP"): the HUD-referenced texture
    // set, published by Haskell ONLY when it changes (setHudPinnedTextures). Any thread may post
    // it; applyPendingHudPins (processQueue, render thread) swaps it into the HUD pin group: new
    // members are pinned, members that left are unpinned unless they are also a system pin (cloud
    // sprite / sun / moon). Pinned = spared by clearAll (the TP clear) and never LRU-evicted.
    // m_hudPinPostMutex is a LEAF lock (held only to move a vector; never nested).
    void postHudPinnedUUIDs(const uint8_t* uuids, uint32_t count) {
        std::vector<TexUUID> v(count);
        for (uint32_t i = 0; i < count; ++i) memcpy(v[i].data, uuids + 16u * i, 16);
        std::lock_guard<std::mutex> lk(m_hudPinPostMutex);
        m_hudPinPosted = std::move(v);
        m_hudPinPostedValid = true;
    }
    void applyPendingHudPins();

    // Pinned-set size (the [TP-TEX] clear already reports how many survived).
    uint32_t hudPinnedCount() const { return static_cast<uint32_t>(m_hudPinnedUUIDs.size()); }

    // --- Eviction stats ---
    uint32_t getEvictionCount() const { return m_totalEvictions; }
    uint64_t getLiveTextureSizeBytes() const { return m_liveTextureSizeBytes; }
    // [SENSOR-TRUTH] F2 (texture_manager.cpp): the governor's drift-corrected device use and its release
    // (low-water) line, both as fractions of the budget. False = no budget yet, or OPENGIRL_TEX_SENSOR_TRUTH=0.
    // Render thread only.
    bool getDeviceUseFrac(float& usedFrac, float& releaseFrac) const;

    // VRAM residency arc (P0): in-frustum completeness snapshot from the last
    // stampVisibleTextures — total stamped vs resident-with-GPU-handle. A
    // dropped texture is erased from m_textureMap, so this can't fake 100% the
    // way a Haskell-side CEUploaded count can. grayN = total - resident. Read-only.
    void getInFrustumResidency(uint32_t& total, uint32_t& resident) const {
        total = m_lastStampInFrustumTotal;
        resident = m_lastStampInFrustumResident;
    }

    // --- Destroy queue size (for profiling) ---
    uint32_t getDestroyQueueSize() const {
        return static_cast<uint32_t>(m_pendingDestroys.size());
    }

    // --- Session-37 Phase A axis-2: texture-upload frustum-awareness counters ---
    // POD snapshot of the four atomic counters tracked per frame.
    struct FrustumCounters {
        uint32_t queuedInFrustum    = 0;  // queueUpload calls this frame, owner in frustum
        uint32_t queuedOutOfFrustum = 0;  // queueUpload calls this frame, owner outside
        uint32_t completedInFrustum    = 0;  // processQueue uploads this frame, owner in frustum
        uint32_t completedOutOfFrustum = 0;  // processQueue uploads this frame, owner outside
    };
    // Read-and-reset semantics: returns the deltas accumulated since the last
    // call, exchanging each atomic counter with 0. Per-frame consumer should be
    // renderer_get_frame_stats() only — second caller in the same frame would
    // see zeros. Thread-safe (atomic exchange).
    FrustumCounters consumeFrustumCounters();
    // CPU-FPS draw-cache arc (Stage 1): drain the dedicated in-frustum
    // completed-upload counter (own consumer; see m_drawGateVisibleUploads).
    uint32_t consumeDrawGateVisibleUploads() {
        return m_drawGateVisibleUploads.exchange(0, std::memory_order_acq_rel);
    }

private:
    static constexpr uint32_t DEFAULT_MAX_TEXTURES_PER_FRAME = 128;
    // FIF-arm audit 2026-07-30: THIS IS THE HAZARD renderer_types.h:42 NAMES, and the
    // 2026-07-29 unification missed it — it fixed mesh_cache.cpp and vb_manager.h but
    // not this third retirement ring. It was the literal 3, i.e. exactly the clock at
    // FIF=3: margin gone, texture freed while an in-flight command buffer still
    // references it. Derived now, with the same assert vb_manager.h carries.
    static constexpr uint64_t DEFERRED_DESTROY_DELAY_FRAMES = kDeferredDestroyRing;
    static_assert(DEFERRED_DESTROY_DELAY_FRAMES > (uint64_t)kEngineFramesInFlight,
                  "deferred texture destroy must outlast the deepest in-flight frame "
                  "STRICTLY — equal is a use-after-free window");

    // UUID -> TextureHandle (main-thread only)
    std::unordered_map<TexUUID, TextureHandle, TexUUIDHasher> m_textureMap;

    // UUIDs pinned against LRU eviction (cloud sprite + future system textures
    // bound outside the material system). Tiny set; render-thread only.
    std::unordered_set<TexUUID, TexUUIDHasher> m_pinnedUUIDs;
    std::unordered_set<TexUUID, TexUUIDHasher> m_systemPinnedUUIDs;   // [HUDPIN] pins that are NOT the HUD group
    std::unordered_set<TexUUID, TexUUIDHasher> m_hudPinnedUUIDs;      // [HUDPIN] the current HUD group
    std::mutex m_hudPinPostMutex;                                     // [HUDPIN] leaf: guards the two below
    std::vector<TexUUID> m_hudPinPosted;
    bool m_hudPinPostedValid = false;

    // C1 (cache-lineage migration): engine-owned texture-fetch worker-claim set.
    // Replaces the Haskell tcEntries CEDownloading de-dup so the render thread no
    // longer reads tcEntries for the in-flight class. Written by the 8 fetch
    // workers (tryClaim/releaseClaim) + cleared by the render thread on TP
    // (clearClaims); the render thread also reads the union via snapshotInFlight.
    // Has its OWN mutex and NEVER touches m_textureMap (avoids the worker/render
    // m_textureMap race). m_claimMutex is mutable so the const snapshotInFlight
    // can lock it.
    std::unordered_set<TexUUID, TexUUIDHasher> m_claimedTextures;
    mutable std::mutex m_claimMutex;

    // C1 review-fix (MAJOR 2): UUIDs the upload pipeline permanently gave up on
    // (MAX_UPLOAD_ATTEMPTS exceeded). The render publish-filter subtracts this set so
    // a dropped uuid is NOT re-fetched/re-decoded forever (a quiet permanent strand,
    // matching the pre-C1 CEUploaded semantics — without a Haskell shadow). Cleared
    // per-uuid by a fresh tryClaim (a force-FULL refetch genuinely retrying) and by a
    // successful upload. Own mutex; never touches m_textureMap. mutable so the const
    // snapshot can lock it.
    std::unordered_set<TexUUID, TexUUIDHasher> m_permanentlyDropped;
    mutable std::mutex m_permanentDropMutex;
    // [TPFIX A2] (lane B 2026-09-30, owner bug P/_LANEB_WED_TP_TEXLOSS_2026-09-30.md) the drop set is BOUNDED:
    // only a MALFORMED payload accrues give-up attempts (a batch-level failure -- staging slot busy, staging defer,
    // BC7 buffer full, texture pool or VRAM allocation -- is the batch's, not the texture's); a pinned texture
    // (HUD + the self bakes, TPFIX A1) is never given up on; and a given-up BAKE leaves the set after
    // BAKE_DROP_COOLDOWN_MS of wall time (m_dropExpiry = steady-clock ms, guarded by m_permanentDropMutex) so a bake
    // still in use is re-requested. The attempt counts are a member now (render thread only) so the TP reset
    // (clearClaims) clears them with the set -- before, a bake carried attempts across TPs.
    std::unordered_map<TexUUID, uint64_t, TexUUIDHasher> m_dropExpiry;
    std::unordered_map<TexUUID, uint32_t, TexUUIDHasher> m_uploadAttempts;
    uint64_t m_dropPinnedRetries = 0, m_dropBakeCooldowns = 0, m_dropExpired = 0, m_dropBatchLevel = 0;

    // C4 (cache-lineage migration): engine-owned terminal-FAILED (given-up) set.
    // The render thread's failed-EXEMPTION (don't-show-untextured for a terminally-
    // failed texture) now reads this set instead of the retired Haskell tcEntries
    // CEFailed map. DISTINCT from m_permanentlyDropped (the upload give-up, already a
    // separate render-filter subtraction). Written by the worker at markFailed; read
    // bulk by the render snapshotResolved/snapshotFailed/histogram folds. Own mutex;
    // never touches m_textureMap. mutable so the const snapshot can lock it.
    std::unordered_set<TexUUID, TexUUIDHasher> m_failedTextures;
    mutable std::mutex m_failedMutex;

    // UUID -> resolution (width*height) for skip logic
    // Protected by m_resolutionMutex (shared_lock readers, unique_lock writers).
    // Fix#1 (session-8): textbook-wrong unlocked concurrent access replaced with shared_mutex
    // after WSL TSan reproducer confirmed rehash-race at queueUpload::find vs processQueue::operator[].
    std::unordered_map<TexUUID, uint32_t, TexUUIDHasher> m_textureResolution;
    // Refit-oscillation cooldown (2026-07-03 host-RAM churn fix): UUID -> frame the
    // texture was last DOWNGRADED by processDowngradeQueue. queueUpload's resolution
    // guard rejects an UPGRADE (newRes > stored) until OPENGIRL_TEX_UPGRADE_COOLDOWN_FRAMES
    // pass, breaking the downgrade->re-upload-512->pressure->downgrade churn (CYCLE-2).
    // Shares m_resolutionMutex — SAME lock discipline as m_textureResolution (shared_lock
    // readers in queueUpload, unique_lock writers in processDowngradeQueue/evict/clear).
    std::unordered_map<TexUUID, uint64_t, TexUUIDHasher> m_textureDowngradeFrame;
    // FOLIAGE-ALPHA (2026-07-05): UUID -> soft-alpha verdict (LL LLImageGL::analyzeAlpha
    // semantics). true = the texture's own alpha channel has soft/antialiased content
    // (midrange histogram / clumped-but-not-extreme), so faces using it must alpha-BLEND
    // in the forward pass instead of hard-cutout in the deferred gbuffer (where the SSAO
    // resolve rims the silhouette black). Computed in queueUpload on the decode worker,
    // strictly BEFORE the texture becomes resident — so draw-build classification (which
    // only runs on resolved materials) always sees the verdict. Shares m_resolutionMutex,
    // SAME lock discipline as m_textureResolution.
    std::unordered_map<TexUUID, bool, TexUUIDHasher> m_textureSoftAlpha;
    // [AMCENSUS] parallel to m_textureSoftAlpha (SAME m_resolutionMutex, written and erased
    // at exactly the same sites). Value: (hasAlphaChan << 16) | (zeroPct << 8) | extremesPct.
    // Kept as a separate map rather than widening m_textureSoftAlpha's value type so the
    // journalfix-hardened verdict-flip logic that reads saIt->second as a bool is untouched.
    std::unordered_map<TexUUID, uint32_t, TexUUIDHasher> m_textureAlphaProfile;
    // [ALPHACULL] RUNG D2. Parallel to m_textureAlphaProfile (SAME m_resolutionMutex, same
    // erase sites). Value: 0x100 | maxAlpha, present ONLY when a full-resolution decode
    // published it. Written MONOTONE-UPWARD: a texture UUID is content-addressed, so its
    // true max is a fixed property of the asset, and a later decode may only raise the
    // published value -- it can never be revised DOWN into a cull.
    std::unordered_map<TexUUID, uint32_t, TexUUIDHasher> m_textureAlphaMax;
    // [NOTMINE-3D] (2026-09-22) ids whose ADMITTED profile came from an INEXACT (downscaled)
    // decode. Same m_resolutionMutex, same erase sites as m_textureAlphaProfile.
    //
    // In 3b this set meant "measured but WITHHELD"; under the 3d ruling the inexact profile is
    // admitted (see admitSoftAlphaVerdict for why that is conservative), so the set records
    // PROVENANCE of a published profile instead of the reason for its absence. An exact admit
    // erases the id from it, so it always describes the profile currently in the map.
    //
    // Nothing that can drop a face reads it. It exists so the acceptance census can still say
    // how much of the profiled mass is exact versus downscaled -- which is precisely the
    // quantity the 3d ruling trades on, so collapsing it would hide the ruling's own cost.
    std::unordered_set<TexUUID, TexUUIDHasher> m_profileInexact;
    // [OPAQUEPROOF] proven-opaque UUIDs. Same m_resolutionMutex. NEVER erased (no eviction
    // site touches it): the proof is a fixed property of the asset. Capped; at the cap new
    // UUIDs stay unproven (= authored blend), which is the safe direction.
    std::unordered_set<TexUUID, TexUUIDHasher> m_opaqueProof;
    // [OPAQUEPROOF] CENSUS ONLY: measured downscaled planes that read all 255 (NOT a proof),
    // removed (and m_opDownLiars counted) when a later level shows a texel below 255.
    std::unordered_set<TexUUID, TexUUIDHasher> m_all255Down;
    std::atomic<uint64_t> m_opDownLiars{0};
    // FOLIAGE-ALPHA verdict-flip queue (2026-07-05, yeuph launch-transient find):
    // a face emitted while its texture's verdict came from a low-res level keeps
    // the wrong pool when the full-res level flips the verdict (blend-stuck ghost
    // canopies). processQueue appends changed UUIDs here; the draw builder drains
    // them into the D4 ready-UUID refeed each frame so owners re-emit/reclassify.
    std::vector<TexUUID> m_softAlphaFlips;
    std::mutex m_softAlphaFlipMutex;
    // [JOURNALFIX] (2026-08-02, LOWS WAR battle 5) — publish ONE verdict-change event
    // (flip queue + the non-rigged ready-UUID carrier) for a texture whose soft-alpha
    // verdict is about to change value, INCLUDING the two cases the 2026-07-05 site
    // could not see: (1) first-set-to-true (no prior entry, so the `saIt != end()`
    // guard silently no-ops), and (2) the ERASE on eviction/destroy, after which
    // isSoftAlpha() reports false and every face of every owner re-resolves to the
    // opaque material variant. Both change getOrCreateMaterial's `blend` key => a
    // different MaterialHandle AND a different dc.renderLayer on retained draws with
    // no journal event, i.e. exactly the [NRDRIFT] `material|renderLayer` census class.
    // Caller must NOT hold m_softAlphaFlipMutex. Safe to call redundantly (a spurious
    // refeed costs one delta re-emit).
    void publishSoftAlphaFlip(const TexUUID& id);

    // ─── [MATFLIP] MONOTONE SOFT-ALPHA VERDICT (2026-08-03) ───────────────────────────
    // THE DEFECT. The verdict above is the ONE resolve input of getOrCreateMaterial's
    // `blend` key (draw_builder.cpp:3808/3918 -> :1801) and of dc.renderLayer (:3848) that
    // is keyed by TEXTURE rather than by the object. It had THREE writers and not one of
    // them was monotone:
    //   1. processQueue (:1457)          — last write wins, unconditionally
    //   2. processDowngradeQueue (:1747) — same, from a re-fit DOWNGRADE, i.e. a STRICTLY
    //                                      LOWER-RESOLUTION level of the same image
    //   3. evictLRU (:528) / destroyByUUID (:2178) — ERASE, after which isSoftAlpha()
    //                                      reports false for the whole absent window
    // So the verdict oscillates with VRAM pressure, and every oscillation re-points every
    // face of every owner at a different material handle + a different render layer. That
    // is the measured `material|renderLayer` residual: [MATFLIP] on the Blue Moon bench
    // shows both `blend`-variant materials LIVE in g_materialCache for the same face, and
    // the ordering proves it flip-FLOPPED (blend variant minted at index 0x247, opaque at
    // 0x40d, verdict true again at sample time).
    //
    // WHY LOWER RESOLUTION IS ALSO LESS CORRECT, not merely different. analyzeAlpha's
    // histogram carries a 2x2 BOX-SUM term with weight 4 (`sample[asum/64] += 4`, :270).
    // At a smaller level, adjacent texels straddle an alpha edge more often, so the box
    // term lands mid-bucket more often — a downgraded level is BIASED TOWARD "soft".
    // A hard-cutout leaf strip therefore turns alpha-BLEND after a re-fit downgrade,
    // which is the "blend-stuck ghost canopy" the 2026-07-05 note describes, arriving
    // from the other direction. Corroborated on the bench: a flagged texture read
    // alphaExtremesPct=97 (97% of texels at 0 or 255 = a hard cutout) while its stored
    // verdict said SOFT.
    //
    // THE FIX. Anchor the verdict to the resolution it was computed at, and admit a new
    // one only from a level at least as large. Eviction no longer erases it: residency is
    // a memory-management event, the verdict is a fact about the IMAGE. The verdict then
    // moves at most once per genuine resolution upgrade, monotonically — journalfix's fan
    // still carries those rare legitimate flips, but it is no longer chasing a value that
    // moves with every evict/re-fit cycle.
    // Default-ON, opt-OUT OPENGIRL_SOFTALPHA_MONOTONE=0 (CLAUDE.md ship-default-on rule;
    // the flag exists so the bench can run a base arm on the same binary).
    std::unordered_map<TexUUID, uint32_t, TexUUIDHasher> m_softAlphaRes;
    // Admit a freshly computed verdict + profile for `id` from a level of `res` = w*h
    // texels. Returns true iff the STORED VERDICT CHANGED VALUE (i.e. the caller must
    // publish a flip). Caller MUST hold m_resolutionMutex for write.
    // [ALPHACULL] aMax/aMaxExact ride the same admission call because they are the same
    // measurement of the same pixels. They do NOT ride the same monotone RES gate: the max
    // is admitted only from an EXACT (full-resolution) decode and only ever UPWARD, which is
    // a strictly stronger guard than the resolution anchor and is independent of it.
    // [NOTMINE-3B] profileMeasured / profileExact gate the PROFILE WRITE only -- never the
    // verdict admit, which keeps its existing behaviour exactly. See the .cpp for the rule.
    bool admitSoftAlphaVerdict(const TexUUID& id, bool verdict, uint32_t profile, uint32_t res,
                               uint8_t aMax, bool aMaxExact,
                               bool profileMeasured, bool profileExact);
    // [OPAQUEPROOF] insert into m_opaqueProof when the measurement proves alpha 1 everywhere
    // (see opaqueProof). Caller MUST hold m_resolutionMutex for write.
    void admitOpaqueProof(const TexUUID& id, bool hasAlphaChan, uint8_t aMin, bool exact,
                          bool measured);
    // [MATFLIP] witnesses, printed on the existing texture-stats cadence.
    //   admitted      = verdicts accepted (first-ever or a level >= the anchor)
    //   rejectedLowRes= verdicts DROPPED because they came from a smaller level -- the
    //                   flip-flop's fuel, and the number that prices this fix
    //   flips         = admitted verdicts that actually changed value (fan events)
    //   evictKept     = evict/destroy events that would have erased a verdict and no
    //                   longer do (each one was a full false-flip of every owner)
    std::atomic<uint64_t> m_saAdmitted{0};
    std::atomic<uint64_t> m_saRejectedLowRes{0};
    std::atomic<uint64_t> m_saFlips{0};
    std::atomic<uint64_t> m_saEvictKept{0};
    // FOLIAGE-REPEAT: UUID -> max |TE repeat| seen at emit. Shares m_resolutionMutex.
    std::unordered_map<TexUUID, float, TexUUIDHasher> m_texMaxRepeat;
    mutable std::shared_mutex m_resolutionMutex;

    // Thread-safe upload queue (written by viewer bg threads, read by main thread)
    // C1: mutable so the const snapshotInFlight can take the lock to read the
    // pending-upload/downgrade keys (read-only union snapshot).
    mutable std::mutex m_pendingUploadsMutex;
    std::unordered_map<TexUUID, PendingTextureUpload, TexUUIDHasher> m_pendingUploads;

    // Memory-runaway fix (task #20, 2026-06-13): bound the host backlog. At a TestVenue
    // cold-load 8 decode workers outran the 32-uploads/frame drain and m_pendingUploads
    // (each entry owns a full RGBA copy) grew to ~13GB host RAM (the OOM machine-killer).
    // m_pendingUploadBytes = running host-byte sum: incremented on queueUpload insert,
    // recomputed authoritatively each frame at the top of processQueue (drift-free).
    // queueUpload rejects when over kMaxPendingUploadBytes BEFORE allocating the RGBA
    // copy; the Haskell caller honors the false return and re-requests later.
    std::atomic<size_t> m_pendingUploadBytes{0};
    // Set once by retire() at engine shutdown; read under m_pendingUploadsMutex by the upload paths.
    std::atomic<bool> m_retired{false};
    static constexpr size_t kMaxPendingUploadBytes = 512ull * 1024 * 1024;  // 512 MB cap

    // RE-FIT downgrade queue (Increment 2). allowDowngrade=true uploads are routed
    // here instead of m_pendingUploads and drained by processDowngradeQueue. Kept
    // separate so the normal 90% upload gate / nearest-first selection never touch
    // them. Written by bg threads under m_pendingUploadsMutex (shared with above).
    std::unordered_map<TexUUID, PendingTextureUpload, TexUUIDHasher> m_pendingDowngrades;

    // Deferred texture destruction queue (main-thread only)
    std::vector<PendingTextureDestroy> m_pendingDestroys;

    // [WHITEDIAG] destroy-tombstones (white-avatar-bodies fix, 2026-07-17):
    // UUID -> last destroyed handle. Both destroy paths (destroyByUUID, evictLRU)
    // erase m_textureMap BEFORE the handle dies, so the REPLACE-path eager rebind
    // (gated on the UUID still being resident) structurally never fires on
    // destroy-then-reupload: live materials keep the dead handle forever,
    // validateMaterialTextures downgrades their descriptors to the 1x1 white
    // default on every bind, and the xmat skinned lane binds defaultWhiteView =
    // permanent WHITE avatar bodies. The destroy sites record the dying handle
    // here; the upload-insert sites (processQueue/processDowngradeQueue) heal by
    // queueing the SAME deferred material rebind the REPLACE path uses
    // (old handle -> new handle), then erase the tombstone. Cleared wholesale by
    // clearAll (TP boundary — cross-region heals are meaningless and stale
    // old-region tombstones would only queue dead->new no-op scans).
    // NO mutex — render-thread only BY CONTRACT: all four touch sites
    // (destroyByUUID / evictLRU / processQueue / processDowngradeQueue) are
    // main-thread-only per the file-top thread-safety contract, the same no-lock
    // discipline as m_pendingDestroys. Nothing off-thread ever reads this map.
    std::unordered_map<TexUUID, TextureHandle, TexUUIDHasher> m_destroyedTombstones;
    static constexpr size_t MAX_DESTROY_TOMBSTONES = 8192;
    // Record a tombstone at a destroy site (bound-checked + [WHITEDIAG-EVICT]
    // print, throttled to 20 prints/frame — eviction churns up to 64+/call).
    void recordDestroyTombstone(const TexUUID& id, TextureHandle h, uint64_t frameNumber);

    // Diagnostic callbacks (optional)
    TextureDiagCallbacks m_diagCallbacks;

    // Lookup stats (P12e: atomic for thread-safe reads from parallel geometry extraction)
    std::atomic<uint32_t> m_lookupHits{0};
    std::atomic<uint32_t> m_lookupMisses{0};
    std::atomic<uint32_t> m_lookupNullId{0};

    // P12e + BUG-A3-003: shared_mutex protecting m_textureMap reads in
    // lookupTexture and m_textureLastUsed writes during concurrent lookups.
    // Readers acquire shared_lock; writers (destroyByUUID, clearAll,
    // LRU stamp) acquire unique_lock. evictLRU + processQueue's insertion
    // path are main-thread-only per design intent (see file-top comment).
    mutable std::shared_mutex m_lookupMutex;

    // Last known frame number (updated by processQueue/processDeferredDestroys/
    // processDowngradeQueue — all render-thread-only WRITERS via release store).
    // P0.2: atomic<uint64_t> with release stores in the setters and relaxed/acquire
    // loads at the read sites — monotonically increasing, stale reads safe for the
    // frame-delay accounting (an off-by-one frame lag is harmless). Workers never
    // write it, only read; the lookupTexture hot path uses an acquire load to
    // synchronize-with processQueue's release store should a future brick add a worker.
    std::atomic<uint64_t> m_lastFrameNumber{0};

    // --- LRU eviction tracking ---
    // P0.2: value type changed to a copyable atomic-wrapper (AtomicFrame) so the
    // hot-path LRU stamp (lookupTexture) does find()+atomic-store under shared_lock,
    // never an operator[] insert (which would need the exclusive lock + could rehash).
    // The wrapper has explicit relaxed copy/move so the map stays copyable for
    // clearAll's std::move(kept) + kept.emplace. Pre-insertion at upload time
    // (processQueue/processDowngradeQueue) guarantees every resident UUID has an
    // entry, so the hot path never inserts.
    std::unordered_map<TexUUID, AtomicFrame, TexUUIDHasher> m_textureLastUsed;  // UUID -> frame number
    // Last frame each texture was VISIBLE (in the resolved frustum set), tracked
    // ALWAYS (independent of the protect flag) so evictLRU can report how many
    // recently-visible textures it evicts — the objective Fix-1 A/B metric.
    std::unordered_map<TexUUID, uint64_t, TexUUIDHasher> m_textureVisibleFrame;
    std::unordered_map<TexUUID, uint32_t, TexUUIDHasher> m_textureSizeBytes; // UUID -> VRAM bytes
    uint64_t m_liveTextureSizeBytes = 0;
    // [SENSOR-TRUTH] F1: the ledger's bytes for one resident image (texture_manager.cpp).
    uint32_t ledgerBytesFor(TextureHandle h, uint32_t w, uint32_t hgt) const;
    // [TEX-FLAP] per-texture cut / raise witness (texture_manager.cpp, flapNote). Render thread only.
    enum : uint8_t { FLAP_SRC_FRESH = 0, FLAP_SRC_UPLOAD = 1, FLAP_SRC_DEMOTE = 2, FLAP_SRC_GOV = 3,
                     FLAP_SRC_EVICT = 4, FLAP_SRC_N = 5 };
    static constexpr uint64_t FLAP_WINDOW_FRAMES = 1500;
    struct FlapState { uint64_t frame = 0; uint32_t px = 0; int8_t dir = 0; uint8_t revs = 0; };
    std::unordered_map<TexUUID, FlapState, TexUUIDHasher> m_flapState;
    uint64_t m_flapLands = 0, m_flapRaises = 0, m_flapRaiseAfterCut = 0, m_flapTex = 0, m_flapCyclers = 0;
    uint64_t m_flapCuts[FLAP_SRC_N] = {};
    uint64_t m_flapCutAfterRaise[FLAP_SRC_N] = {};
    void flapNote(const TexUUID& id, uint32_t newPx, uint8_t src, uint64_t frameNumber, uint8_t govStage = 0);
    // [TEX-CUT] (P-a) one capped line per cut that keeps the texture resident, writer named (texture_manager.cpp,
    // texCutNote). Render thread only. m_texCutN = stage3 / demote / other totals, including suppressed lines.
    void texCutNote(const TexUUID& id, uint32_t fromPx, uint32_t toPx, uint8_t src, uint8_t govStage,
                    uint64_t frameNumber);
    uint64_t m_texCutN[3] = {};
    uint64_t m_texCutSup = 0, m_texCutWinF = 0;
    uint64_t m_texCutPrinted[3] = {};  // lines printed this session, per writer (stage3 / demote / other)
    uint32_t m_texCutWinN[3] = {};     // lines printed this window, per writer
    uint32_t m_totalEvictions = 0;
    uint32_t m_evictHoldNotes = 0;   // [EVICT-HOLD] evictions noted to the material cache at evict time
    // Objective Fix-1 metric: cumulative count of textures evicted by evictLRU
    // while they were VISIBLE within the last few frames. With the fix ON this
    // should stay ~0; with it OFF it climbs (on-screen textures wrongly evicted).
    uint64_t m_visibleEvictionsTotal = 0;

    // (The re-arm hysteresis that briefly lived here is REFUTED and deleted --
    // see the DO-NOT-RE-PROPOSE block at the evictLRU call site.)
    //
    // Aims the NEXT increment. evictLRU has two victim sources: the
    // AGED list (lastUsed older than MIN_AGE_FRAMES) and the WEDGE-GUARD fallback,
    // which fires when every resident texture is younger than the age gate and
    // evicts the oldest ACTIVELY-USED textures anyway. The wedge path is
    // thrash-by-construction -- its victims are in use, so they come straight back --
    // and nothing has ever measured how much of the eviction volume comes from it.
    uint64_t m_evictWedgePasses = 0;   // passes that fell through to the wedge guard
    uint64_t m_evictAgedPasses  = 0;   // passes served from the aged candidate list

    // VRAM query throttle (avoid 10-50ms DXGI overhead every frame)
    float    m_cachedVramUsedMB  = 0.0f;
    float    m_cachedVramBudgetMB = 0.0f;
    uint64_t m_vramQueryFrame    = 0;
    static constexpr uint64_t VRAM_QUERY_INTERVAL_FRAMES = 30;  // ~0.5s at 60fps

    // [GOV-YARDSTICK] (lane-CLOUD FIX12 item 1, prereg 12E99DCD). The governor and R1 measure the heap the mesh
    // atlas grows in, not the sum of every device-local heap: the atlas refuses growth on its own heap, so a
    // governor that releases on the sum can sit, satisfied, above the atlas's growth limit for a whole session.
    // m_cachedVram* keeps the sum for every other reader. Taken at the same throttle from the same engine reading.
    // Render thread only, unlocked (the m_cachedVram* contract, lock audit P6). PIN_RENDER.
    VramHeapReading m_govYard;             // last good reading of the atlas heap (both yardsticks)
    bool     m_govYardValid    = false;    // the heap yardstick is in force this reading
    bool     m_govYardSeen     = false;    // a good reading has ever been taken (witness)
    bool     m_govHeapMismatch = false;    // heapAtlas != heapPool: premise false here -> sum kept, STOP to Envy
    uint32_t m_govHeapAtlas = UINT32_MAX, m_govHeapPool = UINT32_MAX, m_govHeapVertex = UINT32_MAX;
    uint64_t m_govYardLogFrame = 0;
    // A3: peaks of both yardsticks over the session, with the budget at the peak and the tightest heap room seen.
    uint32_t m_govPeakHeapUsedMB = 0, m_govPeakHeapBudgetMB = 0, m_govPeakSumUsedMB = 0, m_govPeakSumBudgetMB = 0;
    int32_t  m_govMinHeapRoomMB = INT32_MAX;
    uint64_t m_govPeakHeapFrame = 0, m_govOverHeapReadings = 0;
    // A2: in-frustum (frustum-stamped = in the culled draw set, so within draw distance) textures the governor
    // downgraded / evicted, cumulative; [GOV-FIDELITY] prints them with the in-frustum mean tier every 600 frames.
    uint64_t m_govVisDownTotal = 0, m_govVisEvictTotal = 0;
    uint64_t m_govFidelityLogFrame = 0;
    float govUsedMB() const   { return m_govYardValid ? (float)m_govYard.heapUsedMB   : m_cachedVramUsedMB; }
    float govBudgetMB() const { return m_govYardValid ? (float)m_govYard.heapBudgetMB : m_cachedVramBudgetMB; }
    void refreshGovYardstick(uint64_t frameNumber);
    void logGovYardstick(uint64_t frameNumber, const VramGovernor& gov, bool demand, bool force, uint64_t cadence);
    void logGovFidelity(uint64_t frameNumber);

    // [GOV-YARDSTICK] budget-refused atlas growths, per driver reading: a WITNESS only, never demand (FIX12 Amendment 3
    // deleted item 2). The counters live on the atlas side (ResourceManager::atlasGrowRefusedCum, atomic); the delta is
    // taken once per driver reading. Render thread only.
    uint64_t m_govAtlasRefCumSeen = 0, m_govAtlasRefLastReading = 0;   // both pools (the witness's atlasRefused*)
    uint64_t m_govAtlasRefIdxSeen = 0, m_govAtlasRefVtxSeen = 0, m_govAtlasRefIdxLast = 0, m_govAtlasRefVtxLast = 0;

    // [AVDEMAND] F2 (Muddy's fix, lane-GUI 2026-12-20; engine/tex_band_policy.h): the avatar-demand latch and its band
    // progress. Stepped once per driver reading inside processQueue's governor block; PIN_RENDER (render thread only).
    // Separate from m_vramShedding on purpose: an avDemand-only episode never sets the shed latch, so the atlas shed
    // request (Renderer_AtlasShedRequest) stays false and the mesh atlas keeps the room it is waiting for.
    bool     m_avdNow = false;            // this reading's avDemandNow
    bool     m_avdArmed = false;          // the latch (texband::Latch, mirrored)
    uint32_t m_avdFalseRun = 0;
    uint8_t  m_avdBand = 0;               // texband::Band
    uint32_t m_avdBandReadings = 0;
    uint32_t m_avdHeldAv = 0;             // the census's atlas-held avatars at this reading
    uint32_t m_avdEpisodes = 0;
    uint64_t m_avdDropsCum[5] = {0, 0, 0, 0, 0};   // per band (B0 = stage ops), cumulative
    double   m_avdFreedCumMB[5] = {0, 0, 0, 0, 0};
    uint64_t m_avdNeverCum = 0;           // banded drops of a texture whose own band is NEVER: POS bar 0, by construction

    // [VRAM-GOV] shed latch. ARMS at usedMB > budget*shedPct, RELEASES at
    // usedMB <= budget*targetPct. Two DIFFERENT thresholds on purpose: the 2026-08-03
    // evictfix result (see the DO-NOT-RE-PROPOSE block in processQueue) killed
    // re-arm hysteresis around a SINGLE threshold, whose trigger and release were the
    // same number and therefore an oscillator by construction. Render thread only.
    bool     m_vramShedding  = false;
    uint64_t m_govShedFrame  = 0;   // last shed pass (one pass per driver reading)
    uint32_t m_govShedPasses = 0;   // passes in THIS armed episode (witness only, no cap:
                                    // the cap is what left the owner's 3070 at pass=8/8,
                                    // evicted=0, 97% used, forever -- see processQueue)
    uint64_t m_govLogFrame   = 0;   // [VRAM-GOV] log throttle
    uint64_t m_govEvictions  = 0;   // cumulative textures evicted by the governor
    uint64_t m_govDowngrades = 0;   // cumulative mip-tier downgrades by the governor
    uint64_t m_govPassesTotal = 0;
    uint64_t m_govLastPassReadingFrame = UINT64_MAX;  // the driver reading the last pass acted on
    float    m_govTexCommitAtReading = 0.0f;  // pool commit when the reading was taken:
                                              // usedEst = used + (commitNow - this)
    // [GOV-DRIFT] (lane-CLOUD FIX12 Amendment 2, header 4F05D4EA). 3a: the base above (and the atlas base) moves only
    // with a reading refreshed in the same call; 3b: usedEst adds max(0, atlasAllocNow - m_govAtlasAtReadingMB).
    // One [GOV-DRIFT] line per 30-frame query (oracle Z4). Render thread only, unlocked. PIN_RENDER.
    float    m_govAtlasAtReadingMB = 0.0f;
    uint64_t m_govDriftPrevSerial = 0;           // the serial of the previous query line
    bool     m_govDriftHavePrev = false;         // a new-serial line has been seen (untracked needs two)
    uint32_t m_govDriftPrevHeapUsed = 0;
    float    m_govDriftPrevPool = 0.0f, m_govDriftPrevAtlas = 0.0f;
    uint64_t m_govStaleMovesCum = 0;             // base moved on a line without a new serial (opt-out only)
    void  govDriftQuery(uint64_t frameNumber, const VramRefreshStats& rs0, bool gotReading);
    float govAtlasDriftMB() const;               // 0 with OPENGIRL_GOV_ATLAS_DRIFT=0
    uint64_t m_govAdmitRejected = 0;  // uploads refused by the hard admission gate
    uint32_t m_govShedGrewN = 0;      // [VRAM-GOV no-mint oracle, lane M 10-05] shed passes after which the image pool was LARGER
    float    m_govShedGrewMB = 0.0f;  //   ... and by how much in total (must stay 0: a shed pass may never grow the pool)
    std::vector<TexUUID> m_bdHeldLatch, m_bdHeldAdmit;  // [M6k-W2] this call's budget holds (m_pendingUploadsMutex)
    uint64_t m_bdHeldFrame = UINT64_MAX;                // [M6k-W2] the frame of those holds
    ShedStats m_govLastStats;         // last pass's histogram (for the witness line)
    // Bakes (isBake at upload): the protected class of stage 4. Self-avatar bakes are
    // bakes; the in-frustum crowd's bakes are bakes seen recently.
    std::unordered_set<TexUUID, TexUUIDHasher> m_bakeUUIDs;
    // Frame each resident texture last landed (upload / re-fit / mip drop): a texture
    // uploaded moments ago is never a downgrade victim (skipFresh).
    std::unordered_map<TexUUID, uint64_t, TexUUIDHasher> m_textureUploadFrame;
    std::unordered_map<TexUUID, uint64_t, TexUUIDHasher> m_textureRaiseFrame;   // [GOV-RAISE-DWELL] last landing that grew it
    // The one destroy-and-forget site every eviction path shares (evictLRUBytes,
    // shedPass stages 2/4). Erases the UUID from every ledger. Returns claimed bytes.
    uint32_t evictResident(const TexUUID& id, uint64_t frameNumber, bool diag);
    // Replace a UUID's handle with its downgraded twin: rebind, defer-destroy the old
    // handle, re-stamp resolution / size / cooldown. Mirrors processDowngradeQueue.
    void applyMipDrop(const TexUUID& id, TextureHandle oldH, TextureHandle newH,
                      uint32_t newW, uint32_t newH_, uint64_t frameNumber, uint64_t cooldownStamp,
                      bool stampCooldown, uint8_t govStage = 0);   // govStage 3 = [TEX-CUT] writer=stage3
    // [UAF-FIX] unpublish a handle the moment it enters m_pendingDestroys. `id` (may be
    // null) supplies the in-frustum stamp so the early fallback can be proven invisible.
    void markRetiring(TextureHandle h, const TexUUID* id, uint64_t frameNumber, uint8_t kind);
    // ROUND 3: no shedding / compaction for the first 600 frames of a session and
    // for 600 frames after every clearAll (login arrival, teleport).
    uint64_t m_govQuiesceUntilFrame = 600;
    uint64_t m_govAdmitFit = 0;        // uploads admitted because they fit existing pool slack
    uint64_t m_govAdmitNew = 0;        // uploads admitted that mint a new block, under target
    uint32_t m_govNewBlocksNeeded = 0; // last frame: uploads that could not fit in slack
    // ROUND 4: demand-driven arm. Rejections are counted per driver reading; > 0 on the
    // previous reading = uploads are waiting on room = shed down to the low-water mark
    // even though `used` is under target. Without this the governor sat at
    // used in (target, shedTrip] with admitRej climbing 23k per sample and the world
    // stuck at whatever tier it had (BoxName run_hang5e, 2026-09-13).
    uint64_t m_govAdmitRejSinceReading = 0;
    uint64_t m_govAdmitRejLastReading  = 0;
    uint64_t m_govLastReadingSeen      = UINT64_MAX;
    bool     m_govArmedByDemand        = false;
    // [GOV-REFUSE] (lane M 2026-10-10, Envy GO (A)): an admission refusal is an EVENT. While the ROUND-3 quiesce holds
    // every normal pass, it triggers ONE off-frustum-only pass per driver reading (stage 1, stage 2 on blocks with no
    // visible / protected resident, stage 2b; never stage 3 / 4). Opt-out OPENGIRL_VRAM_REFUSE_SHED=0. Render thread only.
    bool     m_govRefuseEvt              = false;
    uint64_t m_govLastRefusePassReading  = UINT64_MAX;
    uint32_t m_govRefusePasses           = 0;
    uint32_t m_govStage3Passes           = 0;   // [GOV-SKIN-STAMP] A1 G4: passes where stage 3 dropped >= 1;
                                                //   SESSION total, NOT reset at clearAll (as m_govRefusePasses)
    uint64_t m_govFirstRejFrame          = UINT64_MAX;   // witness: frame of the first admission refusal since clearAll
    // Ground-truth in-frustum stamp: written ONLY by stampVisibleTextures (the Haskell
    // frustum set, every ~8 frames), never by lookups. m_textureLastUsed is stamped by
    // every readiness probe for every texture it polls, which made 4078 of 4079
    // residents "visible" at a club and sent the shed straight to the in-frustum stage.
    std::unordered_map<TexUUID, uint64_t, TexUUIDHasher> m_textureFrustumFrame;
    // Camera distance^2 at the last queue time (the nearest-first upload sort key): the
    // tier a texture's distance needs, for the shed's per-texture floors.
    // [TEX-CUT] keySer = m_distPubSer of the last updateDistances publish that carried this texture (0 = none since
    // it landed). m_distPubSer counts publishes; 0 = none yet (OPENGIRL_BLURFIX=0, or before the first).
    struct DistKey { float dsq = 0.0f; uint32_t keySer = 0; };
    std::unordered_map<TexUUID, DistKey, TexUUIDHasher> m_textureDistSq;
    uint32_t m_distPubSer = 0;
    // [BLURFIX] state (render thread only, no lock; see drainDiscardEvents). Per resident texture: the discard level
    // its image landed at, and the mips the governor dropped since. The event queue is bounded: on overflow it is
    // cleared and the next drain re-derives one event per resident texture from this state (m_blurResync).
    struct BlurEvent { TexUUID id; TextureHandle h; uint8_t level; };
    std::unordered_map<TexUUID, uint8_t, TexUUIDHasher> m_texUploadDiscard;
    std::unordered_map<TexUUID, uint8_t, TexUUIDHasher> m_texGovDrops;
    std::vector<BlurEvent> m_blurEvents;
    bool     m_blurResync    = false;
    uint32_t m_blurOverflows = 0;
    uint64_t m_blurEventsTotal = 0, m_blurDelivered = 0, m_blurStale = 0, m_blurDistUpdates = 0;
    // [BLURFIX] leg-only witness (OPENGIRL_BLURFIX_WITNESS=1): first frame a governor-dropped texture was stamped
    // in-frustum, the restore latency (frames) when its next upload landed, and near in-frustum drops.
    std::unordered_map<TexUUID, std::pair<uint64_t, uint64_t>, TexUUIDHasher> m_blurVisDroppedSince;   // (first, last) in-frustum frame
    std::vector<uint32_t> m_blurRestoreFrames;
    uint64_t m_blurNearInDrops = 0, m_blurInDrops = 0;
    void blurNoteDrop(const TexUUID& id, TextureHandle newH, uint32_t drop);
    void blurNoteLanding(const TexUUID& id, TextureHandle h, uint32_t discardLevel, uint64_t frameNumber);
    void blurForget(const TexUUID& id);
    void blurPushEvent(const TexUUID& id, TextureHandle h, uint8_t level);
    // Pool blocks a compaction pass emptied, keyed by the frame it happened. Marked
    // draining in the pool (no new allocation lands there -- first-fit would otherwise
    // refill the emptiest block first) until the pool frees it or the mark times out.
    std::unordered_map<int32_t, uint64_t> m_govDrainingBlocks;
    // The compaction target carried across passes (-1 = none): chosen by fewest
    // residents, draining from the moment it is chosen, worked until empty.
    int32_t m_govCompactBlock = -1;

    // Optional link to ResourceManager for ImagePool VRAM queries
    // Same mutex as actual resolution; role completeness never falsifies dimensions.
    // demanded/resident bits: 1 colour, 2 numeric. colourExplicit: the colour bit came
    // from a declared colour use (demandColourRole), not the default assumption every
    // unknown upload gets -- only an ASSUMED colour bit may be dropped by a numeric
    // demand (RICH2 MAT1: authored maps become numeric-only, one image).
    struct RoleState1176 { uint8_t demanded=1,resident=0,colourExplicit=0,allSizes=0; int32_t discard=0; };
    std::unordered_map<TexUUID,RoleState1176,TexUUIDHasher> m_textureRoles;
    // [MUDDY P v3 DROP] the resolved-set role clause, shared by snapshotResolved and isResolved: a texture whose
    // demanded role is not resident is not resolved. Caller holds m_resolutionMutex (shared).
    bool resolvedRoleOk(const TexUUID& id) const {
        const auto role = m_textureRoles.find(id);
        return role == m_textureRoles.end() || !(role->second.demanded & ~role->second.resident);
    }
    static constexpr size_t ROLE_STATE_CAP1176=4096;
    // PIN_RENDER/resolution mutex: upload decisions, not unique UUIDs or GPU completions.
    uint64_t m_rolePairCapacity4396=0, m_rolePairResident4396=0, m_roleDemandRefused4396=0;
    // RICH2 MAT1 [BC7-ROLES]: under m_resolutionMutex (drops/promotions); uploads by batch
    // code on the render thread that builds the batch (0 colour, 1 pair, 2 numeric only).
    uint64_t m_roleColourDropsMat1=0, m_roleColourPromotionsMat1=0;
    uint64_t m_roleUploadsMat1[3]={0,0,0};
    ResourceManager* m_resourceManager = nullptr;

    // Session-37 Phase A axis-2: texture-upload frustum-awareness counters.
    // Incremented under m_pendingUploadsMutex (queueUpload) or main thread
    // (processQueue) — atomics chosen for cross-thread visibility, not locking.
    // Reset by consumeFrustumCounters() via atomic exchange.
    std::atomic<uint32_t> m_queuedInFrustumThisFrame{0};
    std::atomic<uint32_t> m_queuedOutOfFrustumThisFrame{0};
    std::atomic<uint32_t> m_completedInFrustumThisFrame{0};
    std::atomic<uint32_t> m_completedOutOfFrustumThisFrame{0};

    // CPU-FPS draw-cache arc (Stage 1): DEDICATED in-frustum completed-upload
    // counter for the draw-cache gate. Mirrors m_completedInFrustumThisFrame but
    // owns its own consumer so the once-per-frame gate drain does NOT race the
    // PerfTrace consumeFrustumCounters() exchange. Render thread only.
    std::atomic<uint32_t> m_drawGateVisibleUploads{0};

    // VRAM residency arc (P0): last stampVisibleTextures in-frustum residency
    // snapshot — total UUIDs stamped this call vs how many were resident in
    // m_textureMap (have a GPU handle). Plain (not atomic): written + read on
    // the render thread only.
    uint32_t m_lastStampInFrustumTotal = 0;
    uint32_t m_lastStampInFrustumResident = 0;
    // PIN_RENDER: most recently stamped visibility, including nonresident UUIDs.
    // Workers never read this set. processQueue reads it without lookupMutex:
    // taking lookupMutex under pendingUploads would invert clearAll's lock order.
    // Replaced on each stamp and cleared on TP; not an eviction/protection term.
    std::unordered_set<TexUUID, TexUUIDHasher> m_uploadVisible;
    uint64_t m_uploadRedriveRestamped = 0;
    uint64_t m_uploadRedriveCompleted = 0;
};
