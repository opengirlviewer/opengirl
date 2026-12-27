// j2c_decode.h — engine-side CPU JPEG-2000 (J2C) decode.
//
// WHY THIS EXISTS
// ---------------
// Until now the ONLY CPU J2C decoder in the viewer lived in Haskell
// (src/LLImage/OpenJPEG.hs), reached through `safe` FFI calls. At the time an
// nvJPEG2000 GPU lane covered NVIDIA hardware only, so on every other machine
// 100% of texture decodes took the Haskell CPU path, which "pins the CPU decode
// cores". (That GPU lane was deleted 2026-10-28, NVJ-DELETE; this module is now
// the engine's only J2C decoder on every box.)
//
// Each of those decodes is a `safe` FFI call: it releases its capability, but
// the work still lands on an RTS-scheduled OS thread, competing with the render
// thread and every other Haskell worker, at normal priority, capped by a
// QSem of 8. That is the throughput problem this module removes.
//
// NOT a memory fix. Measured 2026-07-26 (BoxName, 81-avatar cold load): tracked
// off-heap is ~679 MB of a ~12 GB peak, so moving these buffers out of the GHC
// heap is a small memory win at best. The case for this module is DECODE
// THROUGHPUT and getting the work off the Haskell runtime entirely.
//
// THREADING MODEL — the design requirement, from yeuph 2026-07-26:
// "make it N-threaded where N = threads available minus the hot-path workers
//  ... as parallel as possible across as many cores as possible, with the
//  absolutely critical exception that they can't interfere with the hot path."
//
// Reserving (hw - hotPath) threads was considered and rejected. On this
// codebase the hot path already CLAIMS almost everything: the RTS is pinned to
// 6 capabilities (-N6 -qn6, opengirlH.cabal) and engine/job_system.cpp spawns
// max(2, min(8, hw-2)) fork-join workers that run the per-frame palette solve
// (anim_solve.cpp) and skinned draw build (draw_builder.cpp). On a 16-thread
// box that is 6 + 8 = 14 of 16 spoken for, which would leave a 2-thread decode
// pool.
//
// But those 14 are not SATURATED — the job pool is fork-join and dormant
// between frames, and the RTS capabilities are near-idle during a cold load,
// which is precisely when decode throughput matters most. So this pool is sized
// GENEROUSLY and isolated by OS PRIORITY instead:
//
//   * pool size defaults to clamp(hw - 4, 2, 12)  — 12 on a 16-thread box;
//   * every worker runs at THREAD_PRIORITY_BELOW_NORMAL.
//
// Priority beats reservation on both ends: during a cold load decode gets every
// otherwise-idle core, and the moment a hot-path thread becomes runnable the
// scheduler preempts decode. A fixed 2-thread reservation would have capped
// decode at 2 even with 14 cores idle. On Intel hybrid parts, below-normal
// priority is also the signal Windows' scheduler uses to migrate work onto the
// E-cores, leaving the P-cores for frames.
//
// BOUNDED BY BYTES, NOT JUST THREADS. Each in-flight decode holds its own
// working set (opj_image component planes are OPJ_INT32 — 4 bytes per sample
// per component, so ~4x the RGBA output — plus the RGBA output itself). Twelve
// concurrent 2048x2048 decodes would be ~1 GB in flight. Since memory is the
// measured pressure point, submissions are also capped by a byte budget.
//
// ENV OVERRIDES (both opt-OUT style; the feature is on by default):
//   OPENGIRL_J2C_DECODE_THREADS    pool size      (default clamp(hw-4, 2, 12))
//   OPENGIRL_J2C_DECODE_BUDGET_MB  in-flight cap  (default 512)
//
// LICENSE: links OpenJPEG (libopenjp2), 2-clause BSD — see
// engine/vendor/openjpeg/LICENSE. This is NOT Kakadu/KDU, the proprietary codec
// Linden Lab licenses for the official viewer (their indra/cmake/LLKDU.cmake:
// "when building using proprietary binaries ... we always build with KDU").
// The vendored openjpeg.h is fetched from upstream at tag v2.5.3, matching the
// version string in the openjp2.dll we link; nothing is sourced from any
// third-party viewer tree.
#pragma once

#include <cstddef>
#include <cstdint>
#include <vector>

// For RendererJ2cCompletion and the RENDERER_TEXUP_* codes. This is the pure-C
// wrapper header, NOT renderer_api.h — no Vulkan, no C++ renderer surface, just
// stdint — so including it here does not violate the "keep the decode TU light"
// rule that makes the Renderer_* forward declarations in the .cpp necessary.
// Including it is what lets the completion record have exactly ONE definition.
#include "renderer_c_api.h"

namespace j2c {

// True if the CPU decoder is usable. Always true when the module is compiled in
// (openjp2 is a link-time dependency, not a runtime probe).
bool available();

// Decode a JPEG-2000 codestream to interleaved RGBA8.
//
// discardLevel maps to opj_dparameters_t::cp_reduce: 0 = full resolution, N
// skips the N finest wavelet levels (~1/4^N of the entropy-decode work).
// OpenJPEG clamps an over-large value to the codestream's available levels, so
// outW/outH are the TRUE decoded dimensions, not the requested ones.
//
// Component -> RGBA mapping is byte-for-byte the behaviour of the Haskell path
// it replaces (LLImage.OpenJPEG.extractRGBA): 4 = RGBA, 3 = RGB + opaque,
// 2 = gray + alpha, 1 = gray + opaque, anything else = neutral grey. Each
// component is sampled at its OWN resolution (nearest-neighbour), so chroma
// subsampling never indexes past a component's allocation, and values are
// scaled from `prec` bits to 8-bit. No Y-flip: OpenJPEG stores row 0 = top,
// which is what Vulkan expects; the SL UV convention is handled separately.
//
// Thread-safe: allocates no shared state. Returns false on any decode failure.
bool decodeToRGBA(const uint8_t* j2c, size_t len, int discardLevel,
                  std::vector<uint8_t>& outRGBA, uint32_t& outW, uint32_t& outH);

// --- Component-count census -------------------------------------------------
//
// How many components the codestreams in a real scene actually carry. This
// exists because the 2-component (luminance+alpha) mapping above is the branch
// an alpha-blend routing fault shows up on first, and its POPULATION was never
// measured — only the branch's correctness was read. An unmeasured population
// is the same defect class as the withdrawn "~77%" res-skip figure: a number
// that sounds like an observation and is not one.
//
// lastNumComps() returns the raw numcomps of the most recent decode ON THE
// CALLING THREAD, or 0 if this thread has not decoded since the last reset.
// It is exact rather than racy because a decode does not migrate threads — but
// it is only meaningful if the caller calls resetLastNumComps() BEFORE entering
// a decoder fallback chain, so that a stale value cannot be attributed to a
// decoder that never ran through here (a TAM cache hit does not touch this file).
uint32_t lastNumComps();
void     resetLastNumComps();

// Cumulative census, process-wide, over SUCCESSFUL extractions:
//   out[0] = numcomps not in [1,4]   out[1..4] = that component count
//   out[5] = total
// Also emitted to stdout as [TEX-NCHIST] at the first decode and every 500.
void numCompsCensus(uint64_t out[6]);

// Asynchronous submit: copies the codestream into engine memory, enqueues it,
// and returns immediately. A pool worker decodes it and hands the result
// straight to TextureManager::queueUpload, which is mutex-protected for exactly
// this ("pendingUploads: mutex-protected (written by viewer bg threads)",
// texture_manager.h:11).
//
// This is the shape that actually removes decode from the Haskell runtime —
// the caller neither blocks nor holds a capability.
//
// Returns false when the byte budget or queue depth is exceeded; the caller
// should treat that as backpressure and retry later, NOT as a decode failure
// (they are different outcomes and conflating them poisons residency
// bookkeeping — see the WHITE-BODIES note in TextureCache.hs).
//
// TAM INC-2b: `screenFloorLevel` is the caller's screen-space floor for this
// texture (`screenFloorDiscard`, the SAME function the re-fit pass and the
// [TAM-CENSUS] instrument use), or NEGATIVE for "no honest floor — do not
// clamp". It is applied to `discardLevel` at Job construction, which is BEFORE
// the worker's (uuid, discardLevel)-keyed BC7 cache lookup. See tam_admit.h.
bool submit(const uint8_t uuid[16], const uint8_t* j2c, uint32_t len,
            int32_t discardLevel, float distSq, bool inFrustum,
            bool allowDowngrade, int32_t screenFloorLevel);

// Drain terminal outcomes. See the RendererJ2cCompletion block in
// renderer_c_api.h for the record layout and the rc -> bookkeeping table; that
// header is the SINGLE definition of the wire type, deliberately not mirrored
// here, so the two cannot drift.
//
// Writes up to maxCount records into `out` and returns how many were written.
// Drained entries are removed. Call once per frame from the render thread.
//
// Never drops: submit() refuses new work once queue+completions reaches the
// in-flight bound, so this deque cannot overflow. A dropped completion would be
// a texture stuck in flight forever, which no counter can make survivable.
uint32_t drainCompletions(RendererJ2cCompletion* out, uint32_t maxCount);

// ⛔ SUPERSEDED BY THE COMPLETION CHANNEL (Inc-2a). ALWAYS RETURNS 0.
//
// This was the failures-only drain: UUIDs of codestreams whose DECODE FAILED on
// a pool thread, so a failure could reach markFailed/prefixFailFallback instead
// of looking like a texture still in flight forever.
//
// It was NOT ENOUGH, and the reason is the whole point of Inc-2. The caller's
// bookkeeping branches FOUR ways on the synchronous return, not two:
//
//   rc 1 queued OK  -> recordDecodedDiscard + noteUploadSuccess + tcDecoded
//   rc 3 res-skip   -> noteUploadSuccess ONLY (a NORMAL outcome; calling
//                      recordDecodedDiscard here would corrupt the resident level)
//   rc 2 backlog    -> nothing; retry. Must NOT mark failed.
//   rc 0 failed     -> markFailed
//
// A failures-only channel reports rc 0 and nothing else, so on the async path a
// texture that decodes FINE is believed resident and never recorded — the
// WHITE-BODIES class by another route, which is the same bug this function was
// written to prevent, with the arms swapped again. Hence one channel carrying
// every outcome and the full RENDERER_TEXUP_* code.
//
// WHY THE SYMBOL STILL EXISTS: removing an export forces the import lib to be
// regenerated, and the import lib and the DLL move together or not at all — if
// either side is reverted independently the exe dies at load with 0xC0000139.
// Keeping a no-op costs nothing and removes that hazard.
//
// WHY A HARD NO-OP AND NOT A FILTERED VIEW: a filter would silently drop the
// successes a caller also needs, and hand back a subset it believes to be the
// whole set. It warns once, loudly, naming the replacement.
uint32_t drainFailures(uint8_t* outUuids, uint32_t maxCount);

// Telemetry. Any pointer may be null.
void stats(uint32_t* outThreads, uint32_t* outQueued, uint64_t* outBytesInFlight,
           uint64_t* outDecodedOk, uint64_t* outDecodeFailed,
           uint64_t* outRejected);

// Stop the pool and join the workers. Idempotent; safe to call at shutdown.
//
// DISCARDS the queued backlog rather than draining it (Inc-2a). Draining meant
// DECODING, and every decoded job re-enters Renderer_QueueTextureUploadEx ->
// getTextureManager(); past Renderer_CleanupSingletons() that either races the
// delete or builds a fresh TextureManager against a destroyed VkDevice.
// Discarded jobs are simply never completed, which the caller's retry path
// already handles — the same contract as backpressure.
//
// ⚠ CALL ORDER IS LOAD-BEARING: this must complete (it JOINS, so no worker is
// still inside a decode when it returns) BEFORE the renderer tears down its
// singletons. renderer_shutdown() does exactly that. Until Inc-2a this function
// had ZERO callers and no C export, so the workers were never joined at all.
void shutdown();

// True from the first line of shutdown() on: the viewer is closing and nobody waits for a decode any more. For callers
// that decode on their own thread (renderer_queue_texture_upload_j2c); submit() refuses from then on.
bool stopped();
// A new session of the same process (the login menu again after a refused login). Called by Renderer_Init.
void reopen();

}  // namespace j2c
