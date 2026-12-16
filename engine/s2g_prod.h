#pragma once

// ============================================================================
// [S2G-ES v1] PRODUCTION eval+solve on the GPU — SHADOW-FIRST machinery.
// (_S2G_PRODUCTION_DESIGN_2026-07-07.md — stages ES.0 + ES.1 + ES.2)
// ============================================================================
//
// This is the PRODUCTION-shaped sibling of the s2g_shadow.cpp diagnostic. It runs
// the batched anim eval+solve on the graphics-queue timeline (ONE dispatch/frame,
// on the frame command buffer — NO submit+wait).
//
//   v1 SHADOW  (OPENGIRL_S2G_AUTH=0): the compute writes the palette into a device-
//              local SCRATCH buffer while the CPU S1e lane stays AUTHORITATIVE. The
//              oracle deferred-reads a round-robin sample of the scratch slots
//              (2-frame-old fence, no stall) and Frobenius-compares vs the CPU slot.
//   ES.2 FLIP  (OPENGIRL_S2G_AUTH unset/=1, DEFAULT-ON when armed): fed avatars go
//              GPU-AUTHORITATIVE. The compute writes each fed palette COL-MAJOR
//              directly into the engine device _jointSSBO[currentFrame] at the
//              avatar's _palResident slot; updateJointSSBO skips those avatars' CPU
//              transpose-gather staging write + _palUploadRanges + cold-fill upload
//              (KEEPS the slot assignment + pool accounting). One widened barrier
//              (compute-write | transfer-write -> vertex-read) covers both disjoint
//              writer classes. The CPU eval+solve still runs (mirrorOut stays fresh
//              for the ≤47-joint attachment readers; the ES.3 mini-solve is later).
//              The oracle INVERTS: GPU authoritative, CPU is the reference; the same
//              deferred readback ring now samples the authoritative device slots and
//              prints [S2G-AUTH] (withinBand / maxNormErr / selChecksumMism +
//              fedTransitions). Fail-soft/registry-miss/disarm is per-frame (never
//              sticky): the un-fed frame the CPU staging path resumes full-range.
//              FIF EDGE (documented, not built): each fed frame writes only
//              _currentFrame's device buffer; fed-every-frame self-converges BOTH
//              FIFs within 2 frames. The frame an avatar STOPS being fed the other
//              FIF is one frame stale (imperceptible); a speculative both-FIF write on
//              the last-fed frame is the optional refinement (KILL-LIST for now).
//
// FLAG: OPENGIRL_S2G, device-conditional default (dGPU=ON meaning the shadow-first
// machinery runs; integrated=OFF; env =1/=0 overrides both ways). Independent of
// the prototype's OPENGIRL_S2G_SHADOW (which stays as-is). Ship path is
// byte-identical when OPENGIRL_S2G resolves OFF: every entry point below early-
// returns, no GPU resources are allocated, and anim_solve gates the prod feed on
// S2G_Prod_Armed().

#include <cstdint>
#include <memory>

#include "s2g_shadow.h"   // struct S2GJointSel (the Layer-1 selection record)

struct VulkanContext;

// Move-only caller feed detached at the depth-2 publication boundary. The
// implementation is opaque so the large production feed records remain private.
class S2GProdFrameFeed {
public:
    S2GProdFrameFeed();
    ~S2GProdFrameFeed();
    S2GProdFrameFeed(S2GProdFrameFeed&&) noexcept;
    S2GProdFrameFeed& operator=(S2GProdFrameFeed&&) noexcept;
    S2GProdFrameFeed(const S2GProdFrameFeed&) = delete;
    S2GProdFrameFeed& operator=(const S2GProdFrameFeed&) = delete;
    struct Impl;
private:
    std::unique_ptr<Impl> _impl;
    friend void S2G_Prod_DetachFrameFeed(S2GProdFrameFeed&);
    friend uint64_t S2G_Prod_FrameFeedHash(const S2GProdFrameFeed&);
    friend uint64_t S2G_Prod_CallerFrameFeedHash();
    friend void S2G_Prod_RecordDispatch(S2GProdFrameFeed&, void*, uint32_t, void*);
    friend void S2G_Prod_PrepareEcho(S2GProdFrameFeed&, uint32_t);
};

void S2G_Prod_DetachFrameFeed(S2GProdFrameFeed& out);
uint64_t S2G_Prod_FrameFeedHash(const S2GProdFrameFeed& feed);
uint64_t S2G_Prod_CallerFrameFeedHash();

// Store the engine's Vulkan context (called once at init, alongside S2G_Shadow_Init).
// Does NOT create GPU resources — the pipeline/buffers are lazily built on the first
// armed frame, so a flag-off run allocates nothing.
void S2G_Prod_Init(VulkanContext* ctx);

// True iff production S2g is armed. OPENGIRL_S2G: "1" force-on, "0" force-off, unset
// => device-conditional (dGPU on, integrated off). Cached env + device-type read.
bool S2G_Prod_Armed();

// ES.2 AUTHORITATIVE FLIP gate (OPENGIRL_S2G_AUTH, opt-OUT sub-lever: unset/=1 =>
// authoritative when armed; =0 => v1 shadow behaviour). True only when the flip
// should skip the CPU staging path for fed avatars: armed AND lever-on AND the GPU
// path is fully LIVE (inited + skeleton uploaded + not failed). The ready-gate makes
// the first armed frame(s) run CPU-authoritative until the batched dispatch has
// actually initialised, so no fed avatar is ever left with a dead/uninitialised slot
// during warm-up. Read at feed time; all fed avatars in one frame observe the SAME
// value (the residency/init globals only change in RecordDispatch, between frames).
bool S2G_Prod_AuthActive();

// True iff the last S2G_Prod_RecordDispatch recorded an AUTHORITATIVE compute write
// into the device joint SSBO this frame (>=1 fed avatar dispatched under the flip).
// The engine reads this after RecordDispatch to widen the skinned-upload barrier
// (compute-writer -> vertex-read) that covers both writer classes. False under the
// v1 shadow path (compute wrote only the scratch buffer).
bool S2G_Prod_DidAuthWrite();

// Discard this frame's accumulated fed avatars WITHOUT dispatching. Call at frame START
// (before the draw loop feeds) so an endFrame that early-returns before RecordDispatch
// (swapchain recreate / surface lost / acquire fail) cannot leak stale feeds into the
// next frame. Clears only the per-frame fed list; the fedTransitions / deferred-oracle /
// blob-miss-latch cross-frame state is preserved (no dispatch ran). Render-thread only.
void S2G_Prod_ResetFrameFeed();

// Register one FED avatar for this frame's batched dispatch (called from
// Renderer_AnimUnitRun when armed). Copies the ES.0 selection table, the reference
// (CPU-authoritative) worldMats, distortions, and the override list — the slot
// pointers are only transiently valid. Returns true iff ACCEPTED (below the per-
// frame cap); false if disarmed / over cap — the caller uses this to decide whether
// the CPU staging path may be skipped (never skip the CPU for a dropped feed).
//   paletteId           : the avatar's split-palette id (dlbSgAvatarPidRef). Under
//                         the ES.2 flip RecordDispatch resolves it to the device
//                         palette slot the compute writes authoritatively.
//   authoritative       : this frame's S2G_Prod_AuthActive() — stored per avatar so
//                         RecordDispatch writes the authoritative device slot (true)
//                         or the v1 scratch buffer (false, shadow / warm-up). All fed
//                         avatars in one frame share this value.
//   sel[159]            : the ES.0 Layer-1 selection table (S2G_ProdSelectOnly).
//   refWorldMats[159*16]: the CPU-authoritative slot.worldMats (row-major) — the
//                         oracle reference the GPU output is compared against.
//   distortions[954]    : adScales[159*3] then adOffsets[159*3].
//   ovIdx/ovPos/ovCount : the sparse per-joint position override list.
bool S2G_Prod_FeedAvatar(uint64_t avatarHi, uint64_t avatarLo,
                         uint32_t paletteId, bool authoritative,
                         const S2GJointSel* sel,
                         const float* refWorldMats,
                         const float* distortions, uint32_t distFloatCount,
                         const int32_t* ovIdx, const float* ovPos, uint32_t ovCount);

// PALSOLVE-C3 (2026-09-04): S2G_Prod_FeedAvatar SPLIT into a serial RESERVE (every accept
// gate above + the per-frame fed-table entry + its header fields) and a payload FILL (the
// sel / refWM / dist / override memcpys), so the batch driver (anim_solve.cpp PASS C) can
// run the fills in PARALLEL over DISJOINT reserved entries. S2G_Prod_FeedAvatar is now
// literally Reserve-then-Fill, so the serial path is byte-identical by construction.
//   Reserve    : same arguments/gates as FeedAvatar (sel / refWorldMats are only
//                null-checked here; the payload is not read). Returns the reserved
//                fed-table index, or -1 == refused (== FeedAvatar's `false`). Order-
//                carrying (PIN_SEQ: the cap and the ES.3b round-robin sample cursor read
//                the running fed count) and render-thread only.
//   FedSlotPtr : opaque pointer to a reserved entry. Resolve it ON THE RENDER THREAD after
//                the frame's LAST Reserve — the fed vector is reserve()d to the cap at init
//                and no Reserve runs during a fill, so the pointer is stable for the fill.
//                Never call from a worker: it reads the thread_local frame-feed selector.
//   Fill       : pure memcpy into ONE entry through that pointer. Thread-safe for disjoint
//                entries; touches no shared state, no TLS, no Vulkan.
//   FillOracle : re-fill a render-thread scratch entry from the SAME inputs and byte-
//                compare the payload regions Fill writes against the live entry. Returns
//                the mismatching byte count (0 == exact). `negctl` flips one scratch byte
//                first so a green compare is proven LIVE, never dead. Render-thread only.
int32_t  S2G_Prod_FeedAvatarReserve(uint64_t avatarHi, uint64_t avatarLo,
                                    uint32_t paletteId, bool authoritative,
                                    const S2GJointSel* sel, const float* refWorldMats,
                                    uint32_t ovCount);
void*    S2G_Prod_FedSlotPtr(uint32_t fedIdx);
void     S2G_Prod_FeedAvatarFill(void* fedSlot,
                                 const S2GJointSel* sel, const float* refWorldMats,
                                 const float* distortions, uint32_t distFloatCount,
                                 const int32_t* ovIdx, const float* ovPos, uint32_t ovCount);
uint32_t S2G_Prod_FeedFillOracle(const void* fedSlot,
                                 const S2GJointSel* sel, const float* refWorldMats,
                                 const float* distortions, uint32_t distFloatCount,
                                 const int32_t* ovIdx, const float* ovPos, uint32_t ovCount,
                                 bool negctl);

// Record this frame's ONE batched compute dispatch onto the frame command buffer,
// immediately before recordSkinnedSSBOUpload. Also: harvests the previous same-FIF
// submission's deferred readback + timestamps (fence already waited by the engine
// at frame start), builds this frame's residency + batch SSBOs, and advances the
// 240-frame [S2G-V1]/[S2G-AUTH] print window. No-op if disarmed. Render-thread only.
//   jointSSBODevice : the ENGINE's device-local _jointSSBO[currentFrame] VkBuffer
//                     (passed as void* to keep Vulkan types out of the C API). Under
//                     the ES.2 flip the compute writes fed palettes directly into it
//                     at each avatar's _palResident slot; also the oracle readback
//                     source. Ignored under the v1 shadow path (scratch buffer).
void S2G_Prod_RecordDispatch(S2GProdFrameFeed& feed, void* cmdBuffer,
                             uint32_t currentFrame, void* jointSSBODevice);

// ============================================================================
// ES.3a — ECHO INFRASTRUCTURE (SHADOW). _ES3_DESIGN_2026-07-09.md, stage ES.3a.
// ============================================================================
//
// The engine ECHO (recon-2 option (b)): the fif NOT written by the last real
// authoritative dispatch is re-written on the frame that OWNS it, by re-dispatching
// the CACHED feed inputs of avatars that were fed on the OTHER fif but are HELD (not
// fed) this frame. Fence-safe by construction (writes only _currentFrame's fif, which
// prepareFrame already retired). In ES.3a this is SHADOW: the echo compute writes the
// v1 SCRATCH buffer (never the device _jointSSBO), no s2gFed marks, no dirty-erase —
// pure plumbing/determinism proof via the deferred oracle ([S2G-ES3A] print). The
// device path stays exact ES.2. Flag OPENGIRL_S2G_ES3_ECHO_SHADOW (default ON when
// S2G armed, opt-out =0 => byte-identical ES.2).

// Called at the TOP of VulkanEngine::updateJointSSBO (all feeds + fed marks complete
// by then). Selects, for the CURRENT fif's g_echoPend, the held avatars (NOT fed this
// frame + palette slot still resolves) and queues them for this frame's echo dispatch
// append. SHADOW: no s2gFed marks. No-op when disarmed / echo flag off / non-authoritative.
void S2G_Prod_PrepareEcho(S2GProdFrameFeed& feed, uint32_t currentFrame);

// Echo lifecycle. Full clear from Renderer_PaletteClear (TP choke point) + on fail-
// soft/device-lost. Per-avatar clear at every palette/gather free site (hooked into
// Renderer_PaletteGatherClear so Haskell needs no change) — kills the reused-pid
// wrong-avatar-bytes lineage (red-team F2). Render-thread only.
void S2G_Prod_EchoClear();
void S2G_Prod_EchoClearPalette(uint32_t paletteId);

// ============================================================================
// ES.3c — THE FLIP (probe-first + mini-solve + device echo + dirty-erase).
// _ES3_DESIGN_2026-07-09.md §1 Moves A+B+C + §2 mini-solve + §3 ES.3c. ONE coherent
// mode under ONE lever OPENGIRL_S2G_ES3 (default ON when S2G auth resolves armed;
// =0 restores exact ES.2/ES.3a semantics). Partial sub-mode combos are NOT exposed.
// ============================================================================

// True iff the ES.3c flip is active (OPENGIRL_S2G_ES3 on AND the authoritative lever
// on). When true: probe-first refusal, the 63-joint mini eval+solve for fed avatars,
// the engine echo writes the DEVICE joint SSBO (not the v1 scratch), echoed palettes
// get s2gFed marks, and updateJointSSBO erases both-FIF dirty for s2gFed palettes
// (Move C). Read by anim_solve (lane select) + vk_engine (dirty-erase). Constant
// across a frame (levers move only between frames).
bool S2G_Prod_Es3cActive();

// PROBE-FIRST (Move A). Folds EXACTLY the accept checks S2G_Prod_FeedAvatar does today
// (Armed && AuthActive && Renderer_S2gAuthUsable && cap && the g_authFailPrev latch
// with the ++count%8 re-probe increment MOVED here — FeedAvatar no longer increments it
// under the flip — && fresh-slot Renderer_PaletteAuthSlot) PLUS the one-shot force-full
// set (F1 / restW hygiene). Returns the accept decision BEFORE any eval, so a refusal
// (=> full CPU solve) is decided before anything consumes the pose. *outSample receives
// the ES.3c oracle-sample decision (read-only here; FeedAvatar commits it) so the caller
// can run the FULL solve + mini-vs-full compare for the sampled subset. Render-thread only.
bool S2G_Prod_ProbeAuth(uint32_t paletteId, bool* outSample);

// Read-only render-thread planning query for C2. Returns the slots available at
// the next ES3c PASS-A boundary. Production is always the real 128 cap; the
// harness-only OPENGIRL_S2G_TEST_MAX_FED may lower, never raise, that value.
uint32_t S2G_Prod_FeedSlotsRemaining();

// restW hygiene / F1 (Move B refinement): force the NEXT probe of this palette to refuse
// (=> a full CPU solve + both-FIF dirty, restoring blob-independent convergence). One-shot
// (consumed by the next ProbeAuth). Used engine-side by the echo blob-miss path; exposed so
// a future Haskell hook (Renderer_S2gForceFullNext, an inert wrapper today) can call it from
// ensureAvatarRestW's miss branch without any other plumbing. Render-thread only.
void S2G_Prod_ForceFullNext(uint32_t paletteId);

// ES.3c mini-vs-full oracle sink: anim_solve computes BOTH the mini and the full solve for
// the sampled subset and reports the closure-row memcmp result here (mismRows must be 0;
// maxAbsDiff is magnitude context on a divergence). Folded into the [S2G-AUTH] window
// (miniVsFullMism). Render-thread only.
void S2G_Prod_NoteMiniVsFull(uint32_t mismRows, uint32_t rowsCompared, float maxAbsDiff);

// ============================================================================
// [S2G-PET] per-owner coverage witness (PETB-STEP1 sec 3; report-only, default-ON census line).
// ============================================================================
//
// The [S2G-AUTH] oracle is AGGREGATE: its round-robin sampler has no per-avatar identity, so
// withinBand=100% does not prove a given animesh owner (a pet) was ever solved, fed or sampled.
// Haskell pushes the owners it expects to animate (playing > 0) as a WATCH set; per 240-frame
// window the engine counts, per watched owner, the frames it was solved (anim_solve hand-off),
// accepted into the S2G feed, dispatched, and Frobenius-sampled, and prints one [S2G-PET] line
// beside [S2G-AUTH]. Behaviour is unchanged: nothing here gates, reorders or skips work.
// Empty watch set (a scene without pets) = every hook returns at once and no line is printed.
// PIN: the watch set is written and read on the feed side (render thread, same as FeedAvatar);
// the per-frame marks ride IN the detached frame feed and are folded inside RecordDispatch,
// like miniMism. No new thread, no new lock.
//   hiLo : n pairs (hi, lo) in the FeedAvatar avatarHi/avatarLo convention; n capped at 16.
void S2G_Prod_PetWatchSet(const uint64_t* hiLo, uint32_t n);
// anim_solve's serial hand-off sites: this avatar reached the S2G feed decision this frame.
void S2G_Prod_NotePetSolved(uint64_t avatarHi, uint64_t avatarLo);
// Read-only queries on the same watch set for anim_solve's opt-in PALSOLVE-MT oracle, which
// compares every watched owner beside its sampled subset (petCompared / petDrift). Render-thread
// only (the PetWatchSet thread); nothing gates on them.
uint32_t S2G_Prod_PetWatchCount();
bool     S2G_Prod_PetWatched(uint64_t avatarHi, uint64_t avatarLo);
