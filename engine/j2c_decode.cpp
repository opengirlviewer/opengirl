// j2c_decode.cpp — engine-side CPU JPEG-2000 decode. See j2c_decode.h for the
// design rationale (why priority isolation rather than thread reservation, why
// this is a throughput fix and not a memory fix, and the licensing position).

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "j2c_decode.h"

#include "tam_bc7_cache.h"     // TAM T2: decoded-form cache, checked before any decode
#include "tam_admit.h"         // TAM INC-2b: the admission clamp, applied at submit
#include "thread_ledger.h"     // L0: name the 8 decode workers (were anonymous tid-N)
#include "job_system.h"        // C3: pool_sizing() — the ONE sizing authority
#include "j2c_header_guard.h"  // header checks before OpenJPEG allocates (SIZ costs, tile-part lengths)
#include "vendor/openjpeg/openjpeg.h"

#include <algorithm>
#include <array>
#include <atomic>
#include <condition_variable>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <deque>
#include <mutex>
#include <thread>

#if defined(_WIN32)
#  ifndef WIN32_LEAN_AND_MEAN
#    define WIN32_LEAN_AND_MEAN
#  endif
#  include <windows.h>
#endif

// Declared in renderer_api.h; re-declared here to avoid dragging the whole
// renderer surface (and its Vulkan includes) into a decode translation unit.
int32_t Renderer_TextureRoleUpgradeDiscard(const uint8_t uuid[16],int32_t requested,bool downgrade);
bool Renderer_QueueTextureUpload(const uint8_t uuid[16], const uint8_t* data,
                                 uint32_t width, uint32_t height,
                                 uint32_t components, int32_t discardLevel,
                                 float distSq, bool inFrustum,
                                 bool allowDowngrade);

// INC-2a: the QUAD-STATE variant (renderer_api.h:397, added by Inc-1a). The bool
// above cannot distinguish "queued" from "rejected, retry later" from "already
// resident at >= this resolution", and the async path MUST keep those apart --
// conflating a rejection with a failure is the documented white-bodies bug, and
// conflating a resolution-skip with a failure gates the texture out of `needed`
// entirely. Returns a RENDERER_TEXUP_* code.
uint8_t Renderer_QueueTextureUploadRoleEx(const uint8_t uuid[16], const uint8_t* data,
                                      uint32_t width, uint32_t height,
                                      uint32_t components, int32_t discardLevel,
                                      float distSq, bool inFrustum,
                                      bool allowDowngrade,
                                      bool isBake);

// TAM T2: the cache-hit twin. Payload is GPU-ready BC7 blocks, so there is no
// decode and no encode. Returns a RENDERER_TEXUP_* code, same contract.
uint8_t Renderer_QueueTextureUploadRoleBC7(const uint8_t uuid[16], const uint8_t* blocks,
                                       uint32_t blockBytes, uint32_t width, uint32_t height,
                                       uint32_t mipLevels, int32_t discardLevel,
                                       float distSq, bool inFrustum);

namespace j2c {
namespace {

// ---------------------------------------------------------------------------
// Memory-backed opj_stream
// ---------------------------------------------------------------------------
// OpenJPEG streams are callback-driven. The Haskell path built these with
// Foreign.Concurrent trampolines (four FunPtrs + a StablePtr per decode, each a
// leak on the exception path — see the ownership inventory §5F). Here they are
// four free functions and a POD, so the leak class does not exist.

struct MemStream {
    const uint8_t* data;
    OPJ_SIZE_T     len;
    OPJ_SIZE_T     pos;
};

OPJ_SIZE_T memRead(void* buf, OPJ_SIZE_T nbytes, void* user) {
    auto* st = static_cast<MemStream*>(user);
    if (st->pos >= st->len) return (OPJ_SIZE_T)-1;   // EOF, per opj contract
    OPJ_SIZE_T n = std::min(nbytes, st->len - st->pos);
    std::memcpy(buf, st->data + st->pos, n);
    st->pos += n;
    return n;
}

// A skip that runs off either end is a STREAM ERROR (-1), not a short success.
//
// This matches 'memSkipCB' in src/LLImage/OpenJPEG.hs:381-389 exactly -- clamp
// the position into range, then return -1 -- and the match is load-bearing.
// Both decoders run with opj_decoder_set_strict_mode(0), because SL serves
// truncated codestreams routinely, so an out-of-range skip is a LIVE input
// class here rather than an edge case. The previous form clamped to whatever
// was available and returned that count, which opj reads as "the skip
// succeeded"; decoding then continued from a position the stream never
// actually reached, turning a cleanly-detectable truncation into silently
// wrong pixels. Failing here lets the caller fall back or drop the texture.
//
// Written overflow-safely: 'cur + nbytes' is only evaluated once both bounds
// checks have passed, so it cannot overflow OPJ_OFF_T on a bogus skip value
// out of a corrupt codestream, and the comparisons avoid negating nbytes
// (which is UB at INT64_MIN).
OPJ_OFF_T memSkip(OPJ_OFF_T nbytes, void* user) {
    auto* st = static_cast<MemStream*>(user);
    const OPJ_OFF_T cur = (OPJ_OFF_T)st->pos;
    const OPJ_OFF_T end = (OPJ_OFF_T)st->len;
    if (nbytes >= 0) {
        if (nbytes > end - cur) { st->pos = (OPJ_SIZE_T)end; return -1; }
    } else {
        if (nbytes < -cur)      { st->pos = 0;               return -1; }
    }
    st->pos = (OPJ_SIZE_T)(cur + nbytes);
    return nbytes;
}

OPJ_BOOL memSeek(OPJ_OFF_T nbytes, void* user) {
    auto* st = static_cast<MemStream*>(user);
    if (nbytes < 0 || (OPJ_SIZE_T)nbytes > st->len) return OPJ_FALSE;
    st->pos = (OPJ_SIZE_T)nbytes;
    return OPJ_TRUE;
}

// The stream's user-data free callback. MemStream is stack-owned by the caller
// for the whole decode, so there is nothing to free — but the callback must
// exist, because opj_stream_destroy invokes it unconditionally.
void memFree(void* /*user*/) {}

// ---------------------------------------------------------------------------
// RGBA extraction
// ---------------------------------------------------------------------------
// Port of LLImage.OpenJPEG.extractRGBA, preserved behaviour-for-behaviour so a
// texture decoded here is byte-identical to one decoded by the path it
// replaces. Deliberately NOT "improved" while it is being moved: a port and a
// behaviour change at the same time is unbisectable.

constexpr uint32_t kMaxPixels = 16u * 1024u * 1024u;   // 16 MP sanity cap

// The same 16 MP test, taken from the header before opj_decode allocates. A codestream of under 1 KB can
// declare an image of millions of rows; opj_decode then allocates or touches gigabytes before extractRGBA
// can refuse it. This uses a LOWER bound on the component-0 size opj_decode produces at reduce level r:
// ceil(ceil(x1/dx)/2^r) - ceil(ceil(x0/dx)/2^r) >= floor(floor((x1-x0)/dx)/2^r) per axis, so it refuses
// only images the post-decode test (extractRGBA) refuses anyway, and a texture that decodes today still does.
bool headerOverPixelCap(const opj_image_t* img, uint32_t reduce) {
    if (!img || img->numcomps == 0 || !img->comps) return false;
    const opj_image_comp_t& c = img->comps[0];
    if (c.dx == 0 || c.dy == 0 || img->x1 <= img->x0 || img->y1 <= img->y0 || reduce >= 32) return false;
    const uint64_t w = ((uint64_t)(img->x1 - img->x0) / c.dx) >> reduce;
    const uint64_t h = ((uint64_t)(img->y1 - img->y0) / c.dy) >> reduce;
    return w > kMaxPixels || h > kMaxPixels || w * h > kMaxPixels;
}

inline uint8_t sampleComp(const opj_image_comp_t& c, uint32_t x, uint32_t y,
                          uint32_t width, uint32_t height) {
    // Nearest-neighbour into the component's OWN grid, so a subsampled chroma
    // plane is never indexed past its allocation.
    const uint32_t cx = (uint32_t)(((uint64_t)x * c.w) / width);
    const uint32_t cy = (uint32_t)(((uint64_t)y * c.h) / height);
    const int32_t  v  = c.data[(size_t)cy * c.w + cx];

    uint32_t prec = c.prec;
    if (prec < 1 || prec > 16) prec = 8;               // matches the Haskell guard
    const int32_t maxV = (int32_t)((1u << prec) - 1u);
    const int32_t cl   = std::max(0, std::min(maxV, v));
    return (uint8_t)((cl * 255) / maxV);
}

// ---------------------------------------------------------------------------
// Component-count census
// ---------------------------------------------------------------------------
// The 2-component (luminance+alpha) branch below is the one an alpha-blend
// routing fault surfaces on first, and Inc-1c shipped without anyone knowing
// whether that branch runs on a real scene AT ALL. Reading the branch and
// finding it byte-identical to the Haskell original licenses "this branch is
// correct"; it does not license "this branch is the one you are looking at".
// That gap — a population asserted rather than counted — is exactly what
// produced the withdrawn "~77%" figure two files over, so it gets a counter
// instead of an estimate.
//
// Buckets are the RAW img->numcomps, not the clamped `nc`: a 5-component
// codestream is worth seeing, and folding it into the 4 bucket would hide it.
// Counted on SUCCESSFUL extraction only, so the census describes pixels that
// actually reached the GPU rather than decode attempts.
std::atomic<uint64_t> s_ncHist[6];          // [0]=other, [1..4]=that count, [5]=total
std::atomic<uint64_t> s_ncNextReport{1};

// Storm-war A: the pool's own decode count (see the block at the decode site
// in workerLoop). Separate from the [TEX-NVJ] counters in renderer_c_api.cpp,
// which cover the SYNCHRONOUS entry point only -- with async default-ON those
// two call sites see completely different traffic. NVJ-DELETE (2026-10-28):
// the GPU lane is gone, so the [TEX-NVJPOOL] line prints gpu=0 as a literal --
// it is the fix arm's control, not a counter.
std::atomic<uint64_t> s_poolCpu;
std::atomic<uint64_t> s_poolNextReport{1};

// Component count of the most recent decode ON THIS THREAD, for call sites that
// want to name the texture (they hold the UUID; extractRGBA does not).
//
// Exact, not racy: one decode runs start-to-finish on one thread, so a read
// taken immediately after decodeToRGBA returns on that same thread cannot
// observe another decode's value. The caller must reset it before entering a
// decoder fallback chain — otherwise a value left over from an earlier decode
// on this thread would be misattributed to a decode (e.g. a TAM cache hit) that
// never entered this function at all. 0 means "not decoded here / unknown".
thread_local uint32_t t_lastNumComps = 0;

bool extractRGBA(const opj_image_t* img, std::vector<uint8_t>& out,
                 uint32_t& outW, uint32_t& outH) {
    if (!img || img->numcomps == 0 || !img->comps) return false;

    const opj_image_comp_t* comps = img->comps;
    const uint32_t width  = comps[0].w;
    const uint32_t height = comps[0].h;
    if (width == 0 || height == 0) return false;

    const uint64_t pixCount = (uint64_t)width * height;
    if (pixCount == 0 || pixCount > kMaxPixels) return false;

    const uint32_t nc = std::min<uint32_t>(img->numcomps, 4);
    for (uint32_t i = 0; i < nc; ++i) {
        // opj_decoder_set_strict_mode(0) lets a truncated codestream decode
        // "successfully" with a null or zero-sized component.
        if (!comps[i].data || comps[i].w == 0 || comps[i].h == 0) return false;
    }

    out.resize((size_t)pixCount * 4);
    uint8_t* dst = out.data();

    for (uint32_t y = 0; y < height; ++y) {
        for (uint32_t x = 0; x < width; ++x) {
            const size_t o = ((size_t)y * width + x) * 4;
            switch (nc) {
                case 4:
                    dst[o + 0] = sampleComp(comps[0], x, y, width, height);
                    dst[o + 1] = sampleComp(comps[1], x, y, width, height);
                    dst[o + 2] = sampleComp(comps[2], x, y, width, height);
                    dst[o + 3] = sampleComp(comps[3], x, y, width, height);
                    break;
                case 3:
                    dst[o + 0] = sampleComp(comps[0], x, y, width, height);
                    dst[o + 1] = sampleComp(comps[1], x, y, width, height);
                    dst[o + 2] = sampleComp(comps[2], x, y, width, height);
                    dst[o + 3] = 255;
                    break;
                case 2: {                     // grayscale + alpha
                    const uint8_t g = sampleComp(comps[0], x, y, width, height);
                    dst[o + 0] = g; dst[o + 1] = g; dst[o + 2] = g;
                    dst[o + 3] = sampleComp(comps[1], x, y, width, height);
                    break;
                }
                case 1: {
                    const uint8_t g = sampleComp(comps[0], x, y, width, height);
                    dst[o + 0] = g; dst[o + 1] = g; dst[o + 2] = g; dst[o + 3] = 255;
                    break;
                }
                default:                      // numcomps == 0 is rejected above
                    dst[o + 0] = 128; dst[o + 1] = 128; dst[o + 2] = 128; dst[o + 3] = 255;
                    break;
            }
        }
    }

    outW = width;
    outH = height;

    // Census (see the block above extractRGBA). Recorded here, past every guard
    // and past the pixel loop, so it counts extractions that actually produced
    // an RGBA plane.
    t_lastNumComps = img->numcomps;
    {
        const uint32_t b = (img->numcomps >= 1 && img->numcomps <= 4)
                           ? (uint32_t)img->numcomps : 0u;
        s_ncHist[b].fetch_add(1, std::memory_order_relaxed);
        const uint64_t tot = s_ncHist[5].fetch_add(1, std::memory_order_relaxed) + 1;
        // Report at the first decode, then every 500. A census nobody reads is
        // not a measurement. CAS so concurrent pool workers emit one line, not N.
        uint64_t due = s_ncNextReport.load(std::memory_order_relaxed);
        if (tot >= due &&
            s_ncNextReport.compare_exchange_strong(due, tot + 500,
                                                   std::memory_order_relaxed)) {
            printf("[TEX-NCHIST] decodes=%llu  nc1(gray)=%llu  nc2(gray+alpha)=%llu  "
                   "nc3(rgb)=%llu  nc4(rgba)=%llu  ncOther=%llu\n",
                   (unsigned long long)tot,
                   (unsigned long long)s_ncHist[1].load(std::memory_order_relaxed),
                   (unsigned long long)s_ncHist[2].load(std::memory_order_relaxed),
                   (unsigned long long)s_ncHist[3].load(std::memory_order_relaxed),
                   (unsigned long long)s_ncHist[4].load(std::memory_order_relaxed),
                   (unsigned long long)s_ncHist[0].load(std::memory_order_relaxed));
            fflush(stdout);
        }
    }
    return true;
}

// ---------------------------------------------------------------------------
// Pool
// ---------------------------------------------------------------------------

struct Job {
    uint8_t              uuid[16];
    std::vector<uint8_t> src;          // engine-owned copy of the codestream
    int32_t              discardLevel;
    float                distSq;
    bool                 inFrustum;
    bool                 allowDowngrade;
};

// INC-2a: what a worker publishes when a job reaches a terminal outcome.
//
// `rc` is a RENDERER_TEXUP_* code, the SAME encoding the synchronous path
// returns. Reusing it verbatim is deliberate: minting a second encoding for the
// async path is how you make the arity mistake twice, and there is exactly one
// consumer shape for both paths.
//
// `discardLevel` is ECHOED from the submit rather than recomputed, because
// recordDecodedDiscard needs the level the job was SUBMITTED at and the same
// UUID can legitimately be in flight at two levels at once (progressive
// refinement 64->128->...->1024). A mis-correlated discard level is a silently
// wrong residency record, which is worse than no record.
// INC-2b: the completion record is now the FFI wire type, defined ONCE in
// renderer_c_api.h and used here directly rather than mirrored — two definitions
// of a layout that a Haskell Storable peeks at literal byte offsets is a drift
// waiting to happen.
//
// ⚠ THE STRIDE CHANGED FROM 32 TO 36, DELIBERATELY. Inc-2a's record had no
// srcLen, and the failure path needs it: noteDecodeFailure -> prefixFailFallback
// reports the prefix length, and by completion time the codestream has been
// freed, so the producer must echo what it knew. The alternative — reusing the
// width/height slots, which are 0 on the failure path — is one field with two
// meanings, i.e. exactly the arity smell this arc keeps tripping over.
//
// This is the static_assert working as intended: adding a field to the record
// broke the BUILD rather than silently shifting every offset the Haskell side
// peeks. That is why the assert exists.
using Completion = RendererJ2cCompletion;
static_assert(sizeof(Completion) == 36, "J2C completion wire layout must stay 36 bytes");
static_assert(alignof(Completion) == 4,  "J2C completion alignment must stay 4");
static_assert(offsetof(Completion, rc)           == 16, "wire offset: rc");
static_assert(offsetof(Completion, discardLevel) == 20, "wire offset: discardLevel");
static_assert(offsetof(Completion, width)        == 24, "wire offset: width");
static_assert(offsetof(Completion, height)       == 28, "wire offset: height");
static_assert(offsetof(Completion, srcLen)       == 32, "wire offset: srcLen");

// Bound on work the pool is holding on the caller's behalf: queued jobs plus
// completions not yet drained. See the `completions` comment for why this is a
// bound on INTAKE rather than a cap on the output deque.
constexpr size_t kMaxInFlight = 4096;

struct Pool {
    std::mutex               m;
    std::condition_variable  cv;
    std::deque<Job>          q;
    std::vector<std::thread> workers;
    bool                     stop = false;

    uint64_t budgetBytes  = 512ull * 1024 * 1024;
    uint64_t bytesInFlight = 0;        // guarded by m

    // INC-2a: ONE outcome channel, carrying EVERY outcome — not a failures-only
    // queue. Guarded by m.
    //
    // The old design published rc==0 (decode failed) and nothing else, because
    // the synchronous path did its bookkeeping on the return value. Async
    // decouples the outcome from the call, so a texture that decodes FINE is
    // believed resident and never recorded: the white-bodies class by another
    // route. And rc==3 (resolution-skip) needs noteUploadSuccess WITHOUT
    // recordDecodedDiscard, so a bool cannot carry it either.
    //
    // Two deques would mean two orderings and a window in which a texture is in
    // neither, so there is exactly one.
    //
    // ⚠ THESE ENTRIES ARE NEVER DROPPED. A dropped completion is a texture stuck
    // in flight forever, and the previous design's answer to that was a
    // `failuresDropped` counter with NO GETTER — i.e. exactly the silent loss the
    // header claimed was impossible. Counting a drop does not make it
    // survivable. Instead submit() refuses new work when queue+completions is
    // saturated (see kMaxInFlight), which is ordinary backpressure the caller
    // already handles correctly, so overflow cannot arise.
    std::deque<Completion> completions;

    std::atomic<uint64_t> decodedOk{0};
    std::atomic<uint64_t> decodeFailed{0};
    std::atomic<uint64_t> rejected{0};
};

Pool*          g_pool = nullptr;
std::once_flag g_poolInit;
std::atomic<bool> g_stopped{false};   // see stopped()

int envInt(const char* name, int fallback) {
    const char* v = og_getenv(name);
    if (!v || !*v) return fallback;
    char* end = nullptr;
    long n = std::strtol(v, &end, 10);
    if (end == v) return fallback;
    return (int)n;
}

void lowerPriority() {
#if defined(_WIN32)
    // THREAD_PRIORITY_BELOW_NORMAL, not BACKGROUND_BEGIN: the latter also drops
    // I/O priority to the lowest band, which would starve these threads behind
    // the asset streamer's disk traffic — the opposite of the goal.
    ::SetThreadPriority(::GetCurrentThread(), THREAD_PRIORITY_BELOW_NORMAL);
#endif
}

void workerLoop(Pool* p, int idx) {
    lowerPriority();
    // L0 (JOBSYS design §2.3): these 8 threads never registered with the ledger, so
    // every [THREAD-LEDGER] "who is burning cycles" reading MISATTRIBUTED the decode
    // pool — they ranked as anonymous `tid-N` rows, and during a storm they outrank
    // hs-render itself. Naming them is the whole of the fix; no behaviour changes.
    {
        char nm[32];
        snprintf(nm, sizeof(nm), "j2c-decode-%d", idx);
        ThreadLedger_RegisterThisThread(nm);
    }
    for (;;) {
        Job job;
        {
            std::unique_lock<std::mutex> lk(p->m);
            p->cv.wait(lk, [p] { return p->stop || !p->q.empty(); });
            // INC-2a: exit on stop ALONE. This used to read
            // `if (p->stop && p->q.empty()) return;`, which means a worker only
            // leaves once the queue is EMPTY — i.e. at shutdown the pool
            // DECODES THE ENTIRE BACKLOG, and every drained job re-enters
            // Renderer_QueueTextureUpload -> getTextureManager(). After
            // Renderer_CleanupSingletons() has run that either races the delete
            // or constructs a fresh TextureManager against a destroyed
            // VkDevice. Shutdown must DISCARD, not drain; the queue is cleared
            // under the lock in shutdown().
            if (p->stop) return;
            job = std::move(p->q.front());
            p->q.pop_front();
        }

        std::vector<uint8_t> rgba;
        uint32_t w = 0, h = 0;
        // ------------------------------------------------------------------
        // NVJ-DELETE (2026-10-28): CPU OpenJPEG is the ONLY decode lane. The
        // nvJPEG2000 GPU lane that storm-war A put in front of it here is
        // deleted from the engine (S5R A/B, primtan/S5R_NVJ_AB_RESULT_2026-10-28.md;
        // pick accepted by the coordinator). Do not re-add a GPU-first branch
        // without a new A/B against that result.
        /* ------------------------------------------------------------------
         * TAM T2 READ — the decoded-form cache, checked BEFORE any decode.
         *
         * A hit costs one file read and zero decode: it skips the ~70ms CPU
         * OpenJPEG pass AND the GPU BC7 encode that would follow it, because
         * the blocks on disk are that encode's own output from a previous
         * residency cycle. This is the entire read side of increment 1.
         *
         * It is tried for every job, not only for bakes, because the class is
         * not knowable until the codestream has been parsed -- and a miss is
         * one failed fopen, which is far cheaper than the parse it precedes.
         * Only bakes are ever WRITTEN (see the tee in resource_manager.cpp),
         * so in practice only bakes ever hit.
         *
         * OPENGIRL_TAM_BC7=0 makes tam::lookup() return false without touching
         * the disk at all, which is what makes the A/B control arm honest.
         * ---------------------------------------------------------------- */
        bool     tamHit   = false;
        uint8_t  tamRc    = 0;
        {
            std::vector<uint8_t> blocks;
            uint32_t bm = 0;
            if (tam::lookup(job.uuid, job.discardLevel, blocks, w, h, bm)) {
                tamRc = Renderer_QueueTextureUploadRoleBC7(job.uuid, blocks.data(),
                                                       (uint32_t)blocks.size(), w, h, bm,
                                                       job.discardLevel, job.distSq,
                                                       job.inFrustum);
                if (tamRc == 1) {
                    tamHit = true;
                } else {
                    // Queue refused it (backlog). Fall through and decode
                    // normally rather than dropping the texture -- a cache tier
                    // may never be the reason a texture fails to appear.
                    w = 0; h = 0;
                }
            }
        }

        bool decoded = tamHit;
        bool tookCpuLane = false;
        if (!tamHit) {
            s_poolCpu.fetch_add(1, std::memory_order_relaxed);
            tookCpuLane = true;
            decoded = decodeToRGBA(job.src.data(), job.src.size(),
                                   job.discardLevel, rgba, w, h);
        }
        if (!tamHit) {
            const uint64_t c = s_poolCpu.load(std::memory_order_relaxed);
            uint64_t due = s_poolNextReport.load(std::memory_order_relaxed);
            if (c >= due && s_poolNextReport.compare_exchange_strong(due, c + 500,
                                                                    std::memory_order_relaxed)) {
                printf("[TEX-NVJPOOL] decodes=%llu gpu=0 cpu=%llu gpuPct=0.0 | "
                       "GPU lane deleted 2026-10-28: CPU OpenJPEG only\n",
                       (unsigned long long)c, (unsigned long long)c);
                fflush(stdout);
            }
        }
        // RENDERER_TEXUP_DECODE_FAILED == 0; see renderer_c_api.h for the contract.
        uint8_t rc = tamRc;   // TAM T2: a hit already has its queue verdict
        if (decoded && !tamHit) {
            // queueUpload copies synchronously and PendingTextureUpload holds no
            // pointer into our buffer, so `rgba` may die at the end of this
            // scope — there is no GPU-in-flight reference to outlive.
            //
            // INC-2a: the Ex variant, and the return is KEPT. The old code called
            // the bool form as a bare expression statement and counted the job
            // decodedOk regardless — so a queue REJECTION was recorded as a
            // success and published through nothing. That is the same conflation
            // Inc-1a fixed on the synchronous side, which had survived here.
            /* TAM T2 BAKE IDENTIFICATION, and the primary metric's counter.
             *
             * "The CPU lane decoded it reporting numcomps >= 5" IS the bake
             * class -- the same discriminator [TEX-NCHIST]'s ncOther bucket
             * counts. (Before NVJ-DELETE this also required "the GPU lane
             * rejected it", since nvJPEG2000 capped at 4 components; with the
             * CPU lane the only lane, that half is always true.)
             * Identifying by component count rather than by TE index
             * keeps the whole decision inside the engine: AssetCollect.hs owns
             * the TE-index list, and reaching for it here would have cost the
             * FFI export this increment is scoped to avoid.
             *
             * t_lastNumComps is thread-local and written by THIS thread's
             * decodeToRGBA a few lines above, with no intervening decode, so it
             * is this job's value. Guarded on tookCpuLane so a stale value from
             * an earlier job on this thread cannot be read after a GPU decode
             * (which never writes the slot). */
            const bool isBake = tookCpuLane && t_lastNumComps >= 5;
            if (isBake) tam::noteBakeCpuDecode();
            rc = Renderer_QueueTextureUploadRoleEx(job.uuid, rgba.data(), w, h, 4,
                                               job.discardLevel, job.distSq,
                                               job.inFrustum, job.allowDowngrade,
                                               isBake);
        }
        // Only a genuine queue-accept counts as decodedOk (1 == RENDERER_TEXUP_OK).
        //
        // rc==2 (backlog) and rc==3 (resolution-skip) deliberately touch NO
        // counter here. They are already published, exactly and per-texture, in
        // the completion record below. Folding them into `rejected` would make
        // that counter mean "refused at the submit gate OR at the upload gate" —
        // two different things behind one number, which is the arity smell this
        // arc keeps tripping over — and would double-report outcomes the caller
        // can already see. `rejected` therefore keeps its original meaning:
        // refused at submit(), the one rejection with no other channel.
        //
        // Consequence, stated rather than discovered later: decodedOk +
        // decodeFailed does NOT equal jobs completed. The completion channel is
        // the complete account; these counters are a coarse health signal.
        if (rc == 1)       p->decodedOk.fetch_add(1, std::memory_order_relaxed);
        else if (!decoded) p->decodeFailed.fetch_add(1, std::memory_order_relaxed);

        {
            std::lock_guard<std::mutex> lk(p->m);
            const uint64_t charged = (uint64_t)job.src.size();
            p->bytesInFlight = (p->bytesInFlight > charged) ? (p->bytesInFlight - charged) : 0;
            // Publish EVERY outcome, not just failures. Cannot overflow: submit()
            // refuses intake once queue+completions hits kMaxInFlight.
            Completion c{};
            std::memcpy(c.uuid, job.uuid, 16);
            c.rc           = rc;
            c.discardLevel = job.discardLevel;
            c.width        = w;
            c.height       = h;
            c.srcLen       = (uint32_t)job.src.size();   // echoed; job.src dies below
            p->completions.push_back(c);
        }
        p->cv.notify_all();   // a waiter may now fit under the budget
    }
}

Pool* pool() {
    std::call_once(g_poolInit, [] {
        auto* p = new Pool();

        // C3 2026-08-13: sized by the ONE authority (job_system.h PoolSizing).
        // Pre-C3 this was a local clamp(hw-4, 2, 12) off its OWN hw==0 fallback of
        // 4 — job_system used 2 and vk_engine used 4 for the same condition. The
        // authority carries one fallback for all three.
        //
        // Generous by default; isolation comes from thread PRIORITY, not from
        // leaving cores unused. See the header for why reservation loses.
        // The env override and its defensive clamp(1,64) are UNCHANGED and still
        // outrank the authority — an explicit operator value must keep winning.
        int n = (int)pool_sizing().j2cThreads;
        n = envInt("OPENGIRL_J2C_DECODE_THREADS", n);
        n = std::max(1, std::min(64, n));

        int budgetMB = envInt("OPENGIRL_J2C_DECODE_BUDGET_MB", 512);
        if (budgetMB < 16) budgetMB = 16;
        p->budgetBytes = (uint64_t)budgetMB * 1024 * 1024;

        p->workers.reserve((size_t)n);
        for (int i = 0; i < n; ++i) p->workers.emplace_back(workerLoop, p, i);
        pool_sizing_report_actual(PSR_J2C, (unsigned)p->workers.size());

        g_pool = p;
    });
    return g_pool;
}

}  // namespace

// ---------------------------------------------------------------------------
// Public API
// ---------------------------------------------------------------------------

bool available() { return true; }

uint32_t lastNumComps() { return t_lastNumComps; }

void resetLastNumComps() { t_lastNumComps = 0; }

void numCompsCensus(uint64_t out[6]) {
    if (!out) return;
    for (int i = 0; i < 6; ++i)
        out[i] = s_ncHist[i].load(std::memory_order_relaxed);
}

bool decodeToRGBA(const uint8_t* j2c, size_t len, int discardLevel,
                  std::vector<uint8_t>& outRGBA, uint32_t& outW, uint32_t& outH) {
    if (!j2c || len == 0) return false;

    // Before OpenJPEG sees the bytes (j2c_header_guard.h): refuse a SIZ whose tile x component grid
    // or total samples would make opj_read_header / opj_decode allocate far past any texture, and
    // hand OpenJPEG a copy whose tile-part length (Psot) does not run past the bytes we hold.
    if (j2c_guard::sizRefusal(j2c, len, (uint32_t)std::max(0, discardLevel)) != j2c_guard::kAccept)
        return false;
    std::vector<uint8_t> clamped;
    if (const size_t sot = j2c_guard::psotOverrunAt(j2c, len)) {
        try { clamped.assign(j2c, j2c + len); } catch (...) { return false; }
        j2c_guard::clampPsot(clamped.data(), clamped.size(), sot);
        j2c = clamped.data();
    }

    opj_dparameters_t params;
    std::memset(&params, 0, sizeof(params));
    opj_set_default_decoder_parameters(&params);
    // MUST be after set_default (which resets it) and before setup_decoder.
    params.cp_reduce = (OPJ_UINT32)std::max(0, discardLevel);

    opj_codec_t* codec = opj_create_decompress(OPJ_CODEC_J2K);
    if (!codec) return false;

    opj_stream_t* stream = nullptr;
    opj_image_t*  image  = nullptr;
    bool result = false;

    // Single cleanup path, for BOTH exit kinds.
    //
    // The Haskell original had four early-return sites and leaked the opj_image
    // plus four FunPtr trampolines whenever extractRGBA threw — and its thrower
    // was mallocBytes, i.e. OOM, the exact condition this whole arc exists to
    // prevent (ownership inventory §5, exception-path table). The do{}while(false)
    // collapses the four RETURN paths into one.
    //
    // It does NOT, on its own, cover the THROW path — an earlier version of this
    // comment claimed it made the leak class "impossible", which was false: the
    // three opj_*_destroy calls sit after the loop, so a throw inside the body
    // would unwind straight past them and leak the codec, the stream and the
    // image. The thrower is still live and still OOM: extractRGBA's out.resize()
    // asks for up to 64 MiB and throws std::bad_alloc under memory pressure —
    // and this decoder is the only lane (NVJ-DELETE 2026-10-28), so every
    // memory-pressure decode runs through here.
    //
    // Hence the catch(...): it runs the same three destroys and reports failure.
    // Swallowing rather than rethrowing is deliberate — this function is reached
    // through extern "C" entry points, so letting an exception cross that
    // boundary would be undefined behaviour, and the contract here is already
    // "false means no decode".
    try {
        do {
            if (!opj_setup_decoder(codec, &params)) break;

            stream = opj_stream_create((OPJ_SIZE_T)len, OPJ_TRUE /* is_input */);
            if (!stream) break;

            MemStream st{ j2c, (OPJ_SIZE_T)len, 0 };
            opj_stream_set_user_data(stream, &st, memFree);
            opj_stream_set_user_data_length(stream, (OPJ_UINT64)len);
            opj_stream_set_read_function(stream, memRead);
            opj_stream_set_skip_function(stream, memSkip);
            opj_stream_set_seek_function(stream, memSeek);

            // Non-strict: SL serves truncated/prefix codestreams by design (the
            // ranged-prefix fetch path), and a partial decode is a useful result.
            opj_decoder_set_strict_mode(codec, OPJ_FALSE);

            if (!opj_read_header(stream, codec, &image) || !image) break;
            if (headerOverPixelCap(image, params.cp_reduce)) break;   // before opj_decode allocates
            if (!opj_decode(codec, stream, image)) break;
            opj_end_decompress(codec, stream);

            result = extractRGBA(image, outRGBA, outW, outH);
        } while (false);
    } catch (...) {
        if (image)  opj_image_destroy(image);
        if (stream) opj_stream_destroy(stream);
        opj_destroy_codec(codec);
        return false;
    }

    if (image)  opj_image_destroy(image);
    if (stream) opj_stream_destroy(stream);
    opj_destroy_codec(codec);
    return result;
}

bool submit(const uint8_t uuid[16], const uint8_t* j2c, uint32_t len,
            int32_t discardLevel, float distSq, bool inFrustum,
            bool allowDowngrade, int32_t screenFloorLevel) {
    if (!uuid || !j2c || len == 0) return false;
    if (stopped()) return false;      // also: never build the pool after the end
    Pool* p = pool();

    // TAM INC-2b — THE ADMISSION CLAMP (design sec 2.1, hook H1).
    //
    // Applied HERE, before the job is queued, because `job.discardLevel` is the
    // single field every downstream stage reads: the (uuid, discardLevel) BC7
    // cache lookup (hook H2, :455 below), OpenJPEG's
    // cp_reduce, the BC7 encode input, the VkImage extent, and the level echoed
    // back on the completion record (which is what Haskell writes into its
    // residency ledger). Clamping the field once, at the door, keeps all five
    // consistent by construction — a clamp applied later would leave the cache
    // free to serve a sharper blob than admission allowed.
    //
    // Deliberately OUTSIDE the pool mutex, which is why it is here and not down
    // at the Job initialiser it feeds: admitFloor emits a cadenced witness line,
    // and holding the submit lock across stdout would put file I/O on the path
    // every decode worker contends for. The cost of that placement is that the
    // counters price submit ATTEMPTS, so a codestream rejected for backpressure
    // and retried is counted twice. On this bench that is exactly zero events
    // (`inlineDeclined=0` across the INC-2d legs); it is stated rather than
    // engineered around, because the alternative buys counter purity with a
    // printf under a hot mutex.
    discardLevel = ::tam::admitFloor(discardLevel, screenFloorLevel);
    discardLevel = Renderer_TextureRoleUpgradeDiscard(uuid,discardLevel,allowDowngrade);

    {
        std::lock_guard<std::mutex> lk(p->m);
        if (p->stop || stopped()) return false;   // stopped(): shutdown() came before this call built the pool
        // INC-2a: bound TOTAL work held on the caller's behalf — queued jobs plus
        // completions the caller has not drained yet. This is what makes
        // "a completion is never dropped" true rather than aspirational: the
        // output deque cannot overflow if intake stops first. Refusing here is
        // ordinary backpressure, which the caller must NOT treat as a decode
        // failure (see the rejected counter and the WHITE-BODIES note).
        if (p->q.size() + p->completions.size() >= kMaxInFlight) {
            p->rejected.fetch_add(1, std::memory_order_relaxed);
            // FAIL LOUD ONCE. If the caller never drains, completions accumulate
            // to the bound and submit() then refuses FOREVER — a permanent stall
            // that looks exactly like "textures stopped loading" with no error
            // anywhere. The bound is correct (a dropped completion is worse), but
            // a silent one is not diagnosable, so say which half is full.
            static std::atomic<bool> warned{false};
            bool expected = false;
            if (warned.compare_exchange_strong(expected, true)) {
                printf("[J2C] in-flight bound hit: queued=%zu completions=%zu "
                       "(cap %zu). If completions is the large half, NOTHING IS "
                       "DRAINING THEM and submit() will refuse from here on.\n",
                       p->q.size(), p->completions.size(), kMaxInFlight);
                fflush(stdout);
            }
            return false;
        }
        if (p->bytesInFlight + len > p->budgetBytes) {
            // Backpressure, NOT a decode failure. The caller must be able to
            // tell these apart: a decode failure marks the texture failed, a
            // rejection must not (conflating them is the documented
            // WHITE-BODIES bookkeeping bug).
            p->rejected.fetch_add(1, std::memory_order_relaxed);
            return false;
        }
        Job job;
        std::memcpy(job.uuid, uuid, 16);
        job.src.assign(j2c, j2c + len);
        job.discardLevel   = discardLevel;
        job.distSq         = distSq;
        job.inFrustum      = inFrustum;
        job.allowDowngrade = allowDowngrade;
        p->bytesInFlight += len;
        p->q.push_back(std::move(job));
    }
    p->cv.notify_one();
    return true;
}

uint32_t drainCompletions(RendererJ2cCompletion* out, uint32_t maxCount) {
    Pool* p = g_pool;      // do NOT force pool construction from a drain call
    if (!p || !out || maxCount == 0) return 0;

    std::lock_guard<std::mutex> lk(p->m);
    uint32_t n = 0;
    while (n < maxCount && !p->completions.empty()) {
        out[n] = p->completions.front();
        p->completions.pop_front();
        ++n;
    }
    return n;
}

// INC-2a: SUPERSEDED. The failures-only deque this drained no longer exists;
// every outcome now goes through the single `completions` channel (see the Pool
// comment), because a failures-only channel cannot report the rc==1 and rc==3
// outcomes that the caller's bookkeeping depends on.
//
// The SYMBOL is kept deliberately. Removing an export forces the import lib to
// be regenerated, and the import lib and the DLL move together or not at all --
// if either side is reverted independently the exe dies at load with
// 0xC0000139. Keeping it costs nothing and removes that hazard entirely.
//
// It is a HARD NO-OP with a one-time warning rather than a filtered view over
// `completions`, because a filtered view would silently discard the successes a
// caller also needs, and a caller reading a subset it believes to be the whole
// set is precisely the failure this arc keeps finding. Grep confirms zero
// callers today (`renderer_j2c_drain_failures` appears nowhere in src/ or app/),
// so nothing regresses; anyone who adds one finds out immediately and loudly.
uint32_t drainFailures(uint8_t* /*outUuids*/, uint32_t /*maxCount*/) {
    static std::atomic<bool> warned{false};
    bool expected = false;
    if (warned.compare_exchange_strong(expected, true)) {
        printf("[J2C] renderer_j2c_drain_failures is SUPERSEDED and returns 0. "
               "Use the completion channel (all outcomes, quad-state) instead — "
               "a failures-only drain cannot report rc=1/rc=3 and will strand "
               "textures as 'in flight forever'.\n");
        fflush(stdout);
    }
    return 0;
}

void stats(uint32_t* outThreads, uint32_t* outQueued, uint64_t* outBytesInFlight,
           uint64_t* outDecodedOk, uint64_t* outDecodeFailed,
           uint64_t* outRejected) {
    Pool* p = g_pool;      // do NOT force pool construction from a stats call
    if (!p) {
        if (outThreads)       *outThreads = 0;
        if (outQueued)        *outQueued = 0;
        if (outBytesInFlight) *outBytesInFlight = 0;
        if (outDecodedOk)     *outDecodedOk = 0;
        if (outDecodeFailed)  *outDecodeFailed = 0;
        if (outRejected)      *outRejected = 0;
        return;
    }
    {
        std::lock_guard<std::mutex> lk(p->m);
        if (outThreads)       *outThreads = (uint32_t)p->workers.size();
        if (outQueued)        *outQueued = (uint32_t)p->q.size();
        if (outBytesInFlight) *outBytesInFlight = p->bytesInFlight;
    }
    if (outDecodedOk)    *outDecodedOk    = p->decodedOk.load(std::memory_order_relaxed);
    if (outDecodeFailed) *outDecodeFailed = p->decodeFailed.load(std::memory_order_relaxed);
    if (outRejected)     *outRejected     = p->rejected.load(std::memory_order_relaxed);
}

bool stopped() { return g_stopped.load(std::memory_order_acquire); }
void reopen()  { g_stopped.store(false, std::memory_order_release); }

void shutdown() {
    g_stopped.store(true, std::memory_order_release);
    Pool* p = g_pool;
    if (!p) return;
    {
        std::lock_guard<std::mutex> lk(p->m);
        p->stop = true;
        // DISCARD the backlog. Draining it would mean decoding it, and every
        // decoded job re-enters Renderer_QueueTextureUpload -> the TextureManager
        // singleton — which Renderer_CleanupSingletons() is about to destroy (or
        // already has). Discarded jobs are simply never completed; the caller's
        // retry path re-requests, which is the same contract as backpressure.
        p->q.clear();
        p->bytesInFlight = 0;
        p->completions.clear();
    }
    p->cv.notify_all();
    size_t joined = 0;
    for (auto& t : p->workers) if (t.joinable()) { t.join(); ++joined; }
    p->workers.clear();
    printf("[J2C] decode pool shut down (queue discarded, %zu workers joined)\n", joined);
    fflush(stdout);
}

}  // namespace j2c
