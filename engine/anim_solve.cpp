// anim_solve.cpp — engine-side anim eval/solve substrate (palette-engine port)
//
// S0 (2026-07-06, palette-engine port design `_PALETTE_S1D_DESIGN_2026-07-06.md`):
// the FIRST increment stands up this TU as the PERMANENT home of the stored static
// skeleton tables (parent indices, rest positions, collision-volume base scales)
// that S1e's engine-side solve will consume. It is byte-INERT today: nothing reads
// the store yet, so registering it (once, at boot) changes no pixel. The value of
// landing it now is that the TU + its `-ffp-contract=off` compile flag (CMakeLists,
// scene_resolve.cpp precedent) + the FFI 3-hop are in place BEFORE any FP math goes
// on the line — the EXACT-0 determinism switch is present from the first commit even
// though S0 itself does no floating-point work (pure store/echo round-trip).
//
// Storage is fixed-size (no allocation): 256-bone cap, 32-CV cap. The canonical
// avatar skeleton is 159 bones (133 skeleton + 26 collision volumes), cvBaseStart=133.
// Register clamps to capacity defensively; the boot oracle (OpenGirl.hs) round-trips
// register→echo and asserts field-wise EXACT equality (Int32 ==, Float bit-equality).

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "renderer_api.h"
#include "s2g_shadow.h"   // S2G_Shadow_* (morphism P2 GPU shadow) + S2GJointSel (Layer-1)
#include "s2g_prod.h"     // S2G_Prod_* (S2g-ES v1 production feed) + S2G_ProdSelectOnly host
#include "job_system.h"   // PALSOLVE-MT: reuse the dormant fork-join pool (zero new threads)
#include "palframe_chunk.h" // C2: capacity-aware complete A/B/C slice planner
#include "palskin_wide.h"
#include <atomic>
#include <thread>
#include <type_traits>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <cmath>
#include <chrono>         // PALSOLVE-MT: per-pass Amdahl micro-timers (steady_clock, ns)
#include <vector>
#include <unordered_map>
#include <unordered_set>

namespace {

// Fixed capacities — no dynamic allocation, no surprises. Canonical is 159/26.
constexpr uint32_t kMaxBones = 256;
constexpr uint32_t kMaxCv    = 32;

// The one engine-side skeleton store. Zero-initialized at load; `registered`
// stays false until the boot register call fills it. S1e's solve reads this
// (parent walk + rest chain + cvBase scale asymmetry) once it lands.
struct SkeletonStore {
    bool     registered;
    uint32_t cvBaseStart;
    uint32_t numBones;
    uint32_t numCv;
    int32_t  parent[kMaxBones];
    float    restPos[kMaxBones * 3];        // row-major (x,y,z) per bone
    float    cvBaseScales[kMaxCv * 3];      // row-major (sx,sy,sz) per CV
};

SkeletonStore g_skeletonStore = {};

// ================================================================
// Fix R (2026-09-15) — collision-volume REST ROTATIONS
// ================================================================
//
// The engine-side twin of `Viewer.Skeleton.cvRestRotTable`. Thirteen of the 26
// collision volumes carry a non-zero canonical rest rotation that our JointDef
// never had a field for, so the neutral skeleton chained pure translations and
// every CV-weighted vertex came out rotated about its own volume by exactly the
// angle we dropped.
//
// Unit quaternions (w,x,y,z), index i = skeleton index (cvBaseStart + i).
// PROVENANCE, and it is our own: the values were measured out of the assets
// themselves -- restW_neutral[j] * invBind[j] == IDENTITY is the specification,
// so whatever that product is NOT is the error we apply; 2,541 collision-volume
// measurements over the 242 bone-clean meshes of the owner's 2026-09-13 capture
// give thirteen non-zero residuals and thirteen exactly-zero ones, magnitudes
// and axes reproduced independently by ~100 assets each. Cross-checked against
// the degree triples tabulated in docs/HAND-DROOP-DIRECTIVE.md:33-47 (in-repo
// since 2026-03-08): same partition, same signs, same axes, and those triples are
// what ship -- the four measured magnitudes that read high (BELLY, CHEST,
// UPPER_ARM, LOWER_ARM) are exactly the volumes whose 's=' column norms depart
// from 1.0, i.e. a cvBaseScales disagreement inflating the extracted angle, and
// the two volumes with s == 1.0 exactly (FEET, R_HAND) measured their in-repo
// value exactly. Full derivation: the header comment on
// Viewer.Skeleton.cvRestRotTable, and memory/_FIX_R_CV_REST_ROTATIONS_2026-09-15.md.
//
// THESE LITERALS MUST STAY BIT-IDENTICAL TO THE HASKELL TABLE. The tiers cannot
// share a computation (Haskell / C++ / GLSL), so they share values instead. The
// existing ANIMUNIT + S2G differential oracles compare CPU and GPU world
// matrices joint-by-joint and will fire loudly on any divergence.
constexpr uint32_t kNumCvRestRot = 26u;
alignas(16) constexpr float kCvRestRot[kMaxCv * 4] = {
    0.9975640502598242f,   0.0f,                   0.0697564737441253f,    0.0f,                   // 133 PELVIS        (0, 8, 0)
    1.0f,                  0.0f,                   0.0f,                   0.0f,                   // 134 BUTT
    0.9975640502598242f,   0.0f,                   0.0697564737441253f,    0.0f,                   // 135 BELLY         (0, 8, 0)
    1.0f,                  0.0f,                   0.0f,                   0.0f,                   // 136 LEFT_HANDLE
    1.0f,                  0.0f,                   0.0f,                   0.0f,                   // 137 RIGHT_HANDLE
    1.0f,                  0.0f,                   0.0f,                   0.0f,                   // 138 LOWER_BACK
    0.99619469809174555f,  0.0f,                  -0.087155742747658166f,  0.0f,                   // 139 CHEST         (0, -10, 0)
    0.99929930566211544f,  0.0f,                   0.037428568009129359f,  0.0f,                   // 140 LEFT_PEC      (0, 4.290, 0)
    0.99929930566211544f,  0.0f,                   0.037428568009129359f,  0.0f,                   // 141 RIGHT_PEC     (0, 4.290, 0)
    1.0f,                  0.0f,                   0.0f,                   0.0f,                   // 142 UPPER_BACK
    1.0f,                  0.0f,                   0.0f,                   0.0f,                   // 143 NECK
    1.0f,                  0.0f,                   0.0f,                   0.0f,                   // 144 HEAD
    1.0f,                  0.0f,                   0.0f,                   0.0f,                   // 145 L_CLAVICLE
    0.9990482215818578f,  -0.043619387365336f,     0.0f,                   0.0f,                   // 146 L_UPPER_ARM   (-5, 0, 0)
    0.99965732497555726f, -0.026176948307873153f,  0.0f,                   0.0f,                   // 147 L_LOWER_ARM   (-3, 0, 0)
    0.99585332704922724f, -0.026077337116524924f,  0.0022814713726397383f,-0.087125876651381787f,  // 148 L_HAND        (-3, 0, -10)
    1.0f,                  0.0f,                   0.0f,                   0.0f,                   // 149 R_CLAVICLE
    0.9990482215818578f,   0.043619387365336f,     0.0f,                   0.0f,                   // 150 R_UPPER_ARM   (5, 0, 0)
    0.99965732497555726f,  0.026176948307873153f,  0.0f,                   0.0f,                   // 151 R_LOWER_ARM   (3, 0, 0)
    0.99585332704922724f,  0.026077337116524924f,  0.0022814713726397383f, 0.087125876651381787f,  // 152 R_HAND        (3, 0, 10)
    1.0f,                  0.0f,                   0.0f,                   0.0f,                   // 153 L_UPPER_LEG
    1.0f,                  0.0f,                   0.0f,                   0.0f,                   // 154 L_LOWER_LEG
    0.99619469809174555f,  0.0f,                   0.087155742747658166f,  0.0f,                   // 155 L_FOOT        (0, 10.000, 0)
    1.0f,                  0.0f,                   0.0f,                   0.0f,                   // 156 R_UPPER_LEG
    1.0f,                  0.0f,                   0.0f,                   0.0f,                   // 157 R_LOWER_LEG
    0.99619469809174555f,  0.0f,                   0.087155742747658166f,  0.0f,                   // 158 R_FOOT        (0, 10.000, 0)
    // kMaxCv(32) - 26 = 6 unused slots, identity so an over-sized skeleton is inert.
    1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,
    1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,
};

// All-identity twin, handed out when OPENGIRL_CV_REST_ROT=0 so the OFF arm is
// the pre-Fix-R build byte-for-byte (q=identity makes the compose a no-op).
alignas(16) constexpr float kCvRestRotIdentity[kMaxCv * 4] = {
    1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,
    1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,
    1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,
    1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,
    1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,
    1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,
    1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,
    1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,  1.0f, 0.0f, 0.0f, 0.0f,
};

} // namespace

// The live table: kCvRestRot, or the identity twin under OPENGIRL_CV_REST_ROT=0.
// Resolved once, on first call. Consumed by animSolveWorldMats here and by the
// S2G skeleton uploads (s2g_prod.cpp / s2g_shadow.cpp) so the compute tier gets
// exactly the same 26 quaternions the CPU tier uses.
const float* Renderer_CvRestRotTable() {
    // Magic static: thread-safe one-shot init, so the solve may call this from
    // any worker without a race on the env read.
    static const float* const resolved = []() -> const float* {
        const char* e = og_getenv("OPENGIRL_CV_REST_ROT");
        const bool off = (e && (e[0] == '0' || e[0] == 'f'));
        std::fprintf(stdout, "[CVRESTROT] %s (%u volumes, opt-out OPENGIRL_CV_REST_ROT=0)\n",
                     off ? "OFF -- pre-Fix-R behaviour" : "ON", kNumCvRestRot);
        std::fflush(stdout);
        return off ? kCvRestRotIdentity : kCvRestRot;
    }();
    return resolved;
}

// Store copies of the canonical skeleton tables (clamped to fixed capacity).
// Marshalled from Skeleton.hs constants on the render thread at boot, once.
void Renderer_SkeletonRegister(const int32_t* parent, const float* restPos,
                               const float* cvBaseScales, uint32_t cvBaseStart,
                               uint32_t numBones, uint32_t numCv) {
    Renderer_CallerMutationBarrier("Renderer_SkeletonRegister");
    SkeletonStore& s = g_skeletonStore;
    const uint32_t nb = numBones < kMaxBones ? numBones : kMaxBones;
    const uint32_t nc = numCv    < kMaxCv    ? numCv    : kMaxCv;
    s.cvBaseStart = cvBaseStart;
    s.numBones    = nb;
    s.numCv       = nc;
    if (parent)       std::memcpy(s.parent,       parent,       nb * sizeof(int32_t));
    if (restPos)      std::memcpy(s.restPos,      restPos,      nb * 3 * sizeof(float));
    if (cvBaseScales) std::memcpy(s.cvBaseScales, cvBaseScales, nc * 3 * sizeof(float));
    s.registered  = true;
}

// Echo back exactly what was stored (or all-zero meta + untouched arrays if the
// store was never registered). meta = [cvBaseStart, numBones, numCv]. Caller sizes
// its out-arrays to the canonical counts and reads meta to confirm before comparing.
void Renderer_SkeletonEcho(int32_t* parentOut, float* restPosOut,
                           float* cvScalesOut, uint32_t* metaOut) {
    const SkeletonStore& s = g_skeletonStore;
    if (metaOut) {
        metaOut[0] = s.registered ? s.cvBaseStart : 0u;
        metaOut[1] = s.registered ? s.numBones    : 0u;
        metaOut[2] = s.registered ? s.numCv       : 0u;
    }
    if (!s.registered) return;   // zeroed meta, arrays left as caller supplied
    if (parentOut)  std::memcpy(parentOut,  s.parent,       s.numBones * sizeof(int32_t));
    if (restPosOut) std::memcpy(restPosOut, s.restPos,      s.numBones * 3 * sizeof(float));
    if (cvScalesOut) std::memcpy(cvScalesOut, s.cvBaseScales, s.numCv * 3 * sizeof(float));
}

// ================================================================
// S1c — anim-asset registry (once-per-anim upload of decoded keyframe tables)
// ================================================================
//
// Substrate for the S1d/S1e engine-side pose eval+solve: the render thread
// drains a Haskell-side queue once per frame and uploads each decoded anim's
// serialized keyframe blob HERE, keyed by anim UUID (hi/lo). NOTHING consumes
// the registry yet — it is byte-inert store/echo, proven by the boot oracle.
//
// The blob is stored CONTIGUOUSLY (one allocation per asset; engine copies on
// register). Its layout is Haskell-owned (Viewer.Skinning.AnimBlob) and the
// engine treats it opaquely except for header[0] (numJoints) read for the
// query meta. Serialize/echo are byte-identical (store the received bytes,
// re-emit them), which is exactly what the round-trip oracle asserts.
//
// LIFECYCLE = LRU-by-last-referenced-frame (design #2). Register touches the
// logical ref-clock; the FUTURE per-frame feed will touch it too. Eviction is
// ONLY from the registry itself (NO unregister-on-Haskell-eviction FFI): the
// Haskell FIFO can evict a still-playing anim, so the future feed self-heals
// via a miss re-register. Cap = >=8192 assets AND a 256MB byte budget; evict
// LRU beyond EITHER. Per-asset reject threshold guards pathological input.

namespace {

// Cap: at least the Haskell animCacheCap (8192). Byte budget: 256MB. A single
// asset larger than the per-asset reject threshold is refused (status 2) — real
// anims are 1-16KB, so 64MB is astronomically safe while bounding bad input.
constexpr uint32_t kAnimCapCount      = 8192u;
constexpr uint64_t kAnimByteBudget    = 256ull * 1024ull * 1024ull;
constexpr uint32_t kAnimMaxAssetBytes = 64u * 1024u * 1024u;

struct AnimAssetEntry {
    std::vector<uint8_t> blob;         // owned contiguous copy of the register blob
    uint32_t numJoints = 0;            // header[0], read once at register for query meta
    uint64_t lastRef   = 0;            // logical ref-clock value at last reference (LRU key)
};

// 128-bit key = anim UUID (hi,lo). Custom hash/eq — no std::pair hash on MSVC/clang.
struct AnimKey { uint64_t hi; uint64_t lo; };
struct AnimKeyHash {
    size_t operator()(const AnimKey& k) const {
        // FNV-ish mix of the two halves; splitmix-style avalanche is overkill here.
        uint64_t h = k.hi * 1099511628211ull;
        h ^= (k.lo + 0x9e3779b97f4a7c15ull + (h << 6) + (h >> 2));
        return static_cast<size_t>(h);
    }
};
struct AnimKeyEq {
    bool operator()(const AnimKey& a, const AnimKey& b) const {
        return a.hi == b.hi && a.lo == b.lo;
    }
};

std::unordered_map<AnimKey, AnimAssetEntry, AnimKeyHash, AnimKeyEq> g_animRegistry;
uint64_t g_animRefClock  = 0;   // monotonic logical clock; ++ on every reference
uint64_t g_animBytes     = 0;   // sum of resident blob sizes
uint64_t g_animRegistered = 0;  // total successful registers (new + replaced)
uint64_t g_animEvicted   = 0;   // total assets evicted by LRU
uint64_t g_animCapHits   = 0;   // times an evict pass actually dropped something

// Evict the least-recently-referenced entries until BOTH the count cap and the
// byte budget hold. Rare (only when over-cap); O(n) min-scan is fine at 8192.
void animEvictLRU() {
    bool hit = false;
    while ((g_animRegistry.size() > kAnimCapCount || g_animBytes > kAnimByteBudget)
           && !g_animRegistry.empty()) {
        auto victim = g_animRegistry.begin();
        for (auto it = g_animRegistry.begin(); it != g_animRegistry.end(); ++it) {
            if (it->second.lastRef < victim->second.lastRef) victim = it;
        }
        g_animBytes -= victim->second.blob.size();
        g_animRegistry.erase(victim);
        g_animEvicted++;
        hit = true;
    }
    if (hit) g_animCapHits++;
}

} // namespace

// Register (or replace) one anim asset's serialized keyframe blob, keyed by UUID
// hi/lo. Returns 0 = stored new, 1 = replaced existing, 2 = rejected (null/empty
// blob or larger than the per-asset threshold). Copies the blob engine-side.
uint32_t Renderer_AnimRegister(uint64_t uuidHi, uint64_t uuidLo,
                               const uint8_t* blob, uint32_t byteLen) {
    Renderer_CallerMutationBarrier("Renderer_AnimRegister");
    if (!blob || byteLen == 0 || byteLen > kAnimMaxAssetBytes) return 2u;
    const AnimKey key{uuidHi, uuidLo};
    uint32_t numJoints = 0;
    if (byteLen >= sizeof(uint32_t)) std::memcpy(&numJoints, blob, sizeof(uint32_t));

    uint32_t status = 0u;
    auto it = g_animRegistry.find(key);
    if (it != g_animRegistry.end()) {
        g_animBytes -= it->second.blob.size();   // account for the blob we replace
        status = 1u;
    }

    AnimAssetEntry& e = g_animRegistry[key];      // insert-or-fetch
    e.blob.assign(blob, blob + byteLen);
    e.numJoints = numJoints;
    e.lastRef   = ++g_animRefClock;               // register = referenced (LRU touch)
    g_animBytes += byteLen;
    g_animRegistered++;

    animEvictLRU();
    return status;
}

// Query presence/size/joint-count without copying the blob. outMeta must hold 3
// uint32: [present(0/1), byteLen, numJoints]. A present query is NOT an LRU touch
// (only register / the future feed touch); keeps the oracle's query side-effect-free.
void Renderer_AnimQuery(uint64_t uuidHi, uint64_t uuidLo, uint32_t* outMeta) {
    if (!outMeta) return;
    const AnimKey key{uuidHi, uuidLo};
    auto it = g_animRegistry.find(key);
    if (it == g_animRegistry.end()) {
        outMeta[0] = 0u; outMeta[1] = 0u; outMeta[2] = 0u;
        return;
    }
    outMeta[0] = 1u;
    outMeta[1] = static_cast<uint32_t>(it->second.blob.size());
    outMeta[2] = it->second.numJoints;
}

// Round-trip oracle: copy the stored blob back out (up to `cap` bytes) and return
// the number of bytes written. 0 = not present. Byte-for-byte identical to what
// was registered — the boot oracle byte-compares this against its serialized blob.
uint32_t Renderer_AnimEcho(uint64_t uuidHi, uint64_t uuidLo,
                           uint8_t* outBlob, uint32_t cap) {
    const AnimKey key{uuidHi, uuidLo};
    auto it = g_animRegistry.find(key);
    if (it == g_animRegistry.end()) return 0u;
    uint32_t n = static_cast<uint32_t>(it->second.blob.size());
    if (n > cap) n = cap;
    if (outBlob && n > 0) std::memcpy(outBlob, it->second.blob.data(), n);
    return n;
}

// Registry counters. out must hold 5 uint32:
// [registered(total), evicted(total), capHits, bytesLo, bytesHi(resident bytes)].
void Renderer_AnimRegistryStats(uint32_t* out) {
    if (!out) return;
    out[0] = static_cast<uint32_t>(g_animRegistered);
    out[1] = static_cast<uint32_t>(g_animEvicted);
    out[2] = static_cast<uint32_t>(g_animCapHits);
    out[3] = static_cast<uint32_t>(g_animBytes & 0xffffffffull);
    out[4] = static_cast<uint32_t>(g_animBytes >> 32);
}

// S2G shadow blob accessor (declared in s2g_shadow.h): fetch a registered anim's
// blob bytes by UUID for the GPU compute shadow to upload. Read-only, NOT an LRU
// touch (the shadow stays side-effect-free on the registry ref-clock). Same-TU
// access to the S1c registry; the returned pointer is valid until the next registry
// mutation (the shadow copies immediately on the same render thread). Returns true
// and sets *outPtr/*outLen when present.
bool S2G_FetchAnimBlob(uint64_t hi, uint64_t lo, const uint8_t** outPtr, uint32_t* outLen) {
    const AnimKey key{ hi, lo };
    auto it = g_animRegistry.find(key);
    if (it == g_animRegistry.end()) return false;
    if (outPtr) *outPtr = it->second.blob.data();
    if (outLen) *outLen = static_cast<uint32_t>(it->second.blob.size());
    return true;
}

// ================================================================
// S1b — per-avatar appearance slot (distortions + joint-position overrides)
// ================================================================
//
// The on-change per-avatar feed: an avatar's decoded distortions (159*3 scale
// deltas + 159*3 position offsets = 954 floats, matching the Haskell
// Viewer.VisualParams.AvatarDistortions shape EXACTLY — adScales[159] then
// adOffsets[159], each a V3) plus a count-prefixed joint-position override list
// (jointIdx int32 + pos float3). Keyed by avatar UUID hi/lo (design #10 avatar-
// key resolution — the SAME uint64-pair key the anim registry above uses, reusing
// AnimKey/AnimKeyHash/AnimKeyEq). NOTHING consumes the slot yet — it is a
// transport precondition (honest ~0 win, design F3), proven only by the boot
// round-trip oracle + the runtime shadow oracle.
//
// The slot RESERVES (allocates but NEVER reads/writes in S1b) a worldMats[159*16]
// block (the S1a gather-transport target the S1e solve will write per design #10),
// a per-joint pose scratch block, and a small playback header — so the slot layout
// does NOT churn when S1d/S1e fill them in.
//
// LIFECYCLE: fed on the render thread (Haskell drains an off-thread queue — the
// FFI feed NEVER crosses on the UDP thread); freed on the avatar-departure signal
// (Renderer_AvatarSlotFree at the render-thread prune site). Slot count is bounded
// by an LRU-by-last-fed cap (kSlotCapCount) as a backstop for any slot whose
// avatar departed without a departure signal.

namespace {

constexpr uint32_t kSlotBones        = 159u;                  // canonical avatar skeleton (133 + 26 CV)
constexpr uint32_t kSlotDistFloats   = kSlotBones * 3u * 2u;  // 954: scales[159*3] then offsets[159*3]
constexpr uint32_t kSlotMaxOverrides = kSlotBones;            // <=159 joint-position overrides
constexpr uint32_t kSlotWorldMats    = kSlotBones * 16u;      // 2544 reserved (S1a gather transport)
constexpr uint32_t kSlotPoseScratch  = kSlotBones * 8u;       // 1272 reserved (per-joint rot4+pos3+hasPos1)
constexpr uint32_t kSlotPlaybackHdr  = 16u;                   // reserved playback bookkeeping header
constexpr uint32_t kSlotCapCount     = 512u;                  // LRU departure-miss backstop

struct AvatarSlot {
    bool     present        = false;
    uint32_t distFloatCount = 0;
    uint32_t ovCount        = 0;
    uint32_t paletteId      = 0;   // owner of the borrowed worldMats gather source
    uint64_t lastFed        = 0;   // logical feed-clock value (LRU key + query meta lastFedFrame)
    float    distortions[kSlotDistFloats] = {};
    int32_t  ovIdx[kSlotMaxOverrides]     = {};
    float    ovPos[kSlotMaxOverrides * 3] = {};
    // ---- RESERVED for S1d/S1e (allocated, NEVER read/written in S1b) ----
    float    worldMats[kSlotWorldMats]        = {};  // S1a gather-transport target (solve output)
    float    poseScratch[kSlotPoseScratch]    = {};  // per-joint pose eval scratch
    uint32_t playbackHeader[kSlotPlaybackHdr] = {};  // playback bookkeeping header
};

std::unordered_map<AnimKey, AvatarSlot, AnimKeyHash, AnimKeyEq> g_avatarSlots;
uint64_t g_slotFeedClock = 0;   // monotonic logical clock; ++ on every feed (LRU + lastFed)
uint64_t g_slotFeeds     = 0;   // total feeds
uint64_t g_slotFrees     = 0;   // total explicit frees (departure)
uint64_t g_slotEvictions = 0;   // total LRU evictions

// Evict the least-recently-fed slots until the count cap holds. Rare (only when
// over-cap after a feed); O(n) min-scan is trivial at 512.
void slotEvictLRU() {
    while (g_avatarSlots.size() > kSlotCapCount && !g_avatarSlots.empty()) {
        auto victim = g_avatarSlots.begin();
        for (auto it = g_avatarSlots.begin(); it != g_avatarSlots.end(); ++it) {
            if (it->second.lastFed < victim->second.lastFed) victim = it;
        }
        if (victim->second.paletteId != 0)
            Renderer_PaletteGatherClear(victim->second.paletteId);
        g_avatarSlots.erase(victim);
        g_slotEvictions++;
    }
}

} // namespace

// Feed (create-or-replace) one avatar's appearance slot. Copies the distortions
// (clamped to kSlotDistFloats) and the count-prefixed overrides (clamped to
// kSlotMaxOverrides) engine-side. Render-thread only — Haskell drains an off-
// thread queue and calls this; the feed NEVER runs on the UDP thread. Each feed
// carries the FULL current state (idempotent last-writer-wins).
void Renderer_AvatarSlotFeed(uint64_t uuidHi, uint64_t uuidLo,
                             const float* distortions, uint32_t distFloatCount,
                             const int32_t* ovIdx, const float* ovPos, uint32_t ovCount) {
    const AnimKey key{uuidHi, uuidLo};
    AvatarSlot& s = g_avatarSlots[key];   // insert-or-fetch (default-constructs zeroed)
    uint32_t dn = distFloatCount < kSlotDistFloats ? distFloatCount : kSlotDistFloats;
    if (distortions && dn > 0) std::memcpy(s.distortions, distortions, dn * sizeof(float));
    for (uint32_t i = dn; i < kSlotDistFloats; ++i) s.distortions[i] = 0.0f;  // zero shrink tail
    s.distFloatCount = dn;
    uint32_t on = ovCount < kSlotMaxOverrides ? ovCount : kSlotMaxOverrides;
    if (ovIdx && on > 0) std::memcpy(s.ovIdx, ovIdx, on * sizeof(int32_t));
    if (ovPos && on > 0) std::memcpy(s.ovPos, ovPos, on * 3u * sizeof(float));
    s.ovCount = on;
    s.present = true;
    s.lastFed = ++g_slotFeedClock;
    g_slotFeeds++;
    slotEvictLRU();
}

// Query presence/sizes/last-fed clock without copying. outMeta must hold 4 uint32:
// [present(0/1), distFloatCount, ovCount, lastFedFrame(low 32 of the feed clock)].
// A query is NOT a feed (does not touch lastFed) — keeps the oracle side-effect-free.
void Renderer_AvatarSlotQuery(uint64_t uuidHi, uint64_t uuidLo, uint32_t* outMeta) {
    if (!outMeta) return;
    const AnimKey key{uuidHi, uuidLo};
    auto it = g_avatarSlots.find(key);
    if (it == g_avatarSlots.end()) {
        outMeta[0] = 0u; outMeta[1] = 0u; outMeta[2] = 0u; outMeta[3] = 0u;
        return;
    }
    outMeta[0] = it->second.present ? 1u : 0u;
    outMeta[1] = it->second.distFloatCount;
    outMeta[2] = it->second.ovCount;
    outMeta[3] = static_cast<uint32_t>(it->second.lastFed & 0xffffffffull);
}

// Round-trip oracle: copy the stored distortions (up to distCap) and overrides
// (up to ovCap) back out; returns the number of DISTORTION floats written (0 =
// slot absent). Overrides written = min(ovCount, ovCap) — the caller sizes from
// the query. Byte-for-byte identical to what was fed (pure store/echo, no FP).
uint32_t Renderer_AvatarSlotEcho(uint64_t uuidHi, uint64_t uuidLo,
                                 float* distOut, uint32_t distCap,
                                 int32_t* ovIdxOut, float* ovPosOut, uint32_t ovCap) {
    const AnimKey key{uuidHi, uuidLo};
    auto it = g_avatarSlots.find(key);
    if (it == g_avatarSlots.end()) return 0u;
    const AvatarSlot& s = it->second;
    uint32_t dn = s.distFloatCount < distCap ? s.distFloatCount : distCap;
    if (distOut && dn > 0) std::memcpy(distOut, s.distortions, dn * sizeof(float));
    uint32_t on = s.ovCount < ovCap ? s.ovCount : ovCap;
    if (ovIdxOut && on > 0) std::memcpy(ovIdxOut, s.ovIdx, on * sizeof(int32_t));
    if (ovPosOut && on > 0) std::memcpy(ovPosOut, s.ovPos, on * 3u * sizeof(float));
    return dn;
}

// Free one avatar's slot (avatar departure). No-op if absent. Render-thread only.
void Renderer_AvatarSlotFree(uint64_t uuidHi, uint64_t uuidLo) {
    const AnimKey key{uuidHi, uuidLo};
    auto it = g_avatarSlots.find(key);
    if (it != g_avatarSlots.end()) {
        if (it->second.paletteId != 0)
            Renderer_PaletteGatherClear(it->second.paletteId);
        g_avatarSlots.erase(it);
        g_slotFrees++;
    }
}

// Clear ALL avatar appearance slots — TP mass departure (design
// _PALETTE_S1D_RECON line 715: "extend to clear all avatar slots"). Called
// internally from Renderer_PaletteClear on the render-thread TP path
// (TeleportHandler -> rendererPaletteClear). The anim ASSET registry (S1c)
// deliberately PERSISTS across TP (region-agnostic, mirrors the Haskell anim
// cache being not-TP-cleared) — only the per-avatar appearance slots drop.
// Byte-inert in S1b (no consumer), but hardens the S1e substrate so an avatar
// re-entering the new region can never read a stale old-region slot before its
// re-feed lands (rather than relying on the mod-60 departure prune + LRU cap
// to reclaim old-region slots incrementally). Render-thread only. Counts the
// wipe into g_slotFrees for stats honesty.
void Renderer_AvatarSlotClearAll() {
    g_slotFrees += static_cast<uint64_t>(g_avatarSlots.size());
    g_avatarSlots.clear();
}

// Slot counters. out must hold 4 uint32: [slots(current), feeds, frees, evictions].
void Renderer_AvatarSlotStats(uint32_t* out) {
    if (!out) return;
    out[0] = static_cast<uint32_t>(g_avatarSlots.size());
    out[1] = static_cast<uint32_t>(g_slotFeeds);
    out[2] = static_cast<uint32_t>(g_slotFrees);
    out[3] = static_cast<uint32_t>(g_slotEvictions);
}

// ================================================================
// S1d — anim pose-eval SHADOW (BIT-EXACT port of resolveJointPoses)
// ================================================================
//
// Runs the Haskell pose blend (Viewer.AnimationState.resolveJointPoses +
// Viewer.AnimDecode.evalRotation/evalPosition/nlerp/lerp3 + easeWeight) ENGINE-
// SIDE from the S1c registry blobs, in SHADOW: the caller (app/OpenGirl.hs, opt-in
// OPENGIRL_ANIMUNIT_SHADOW) compares the output BIT-FOR-BIT against the still-live
// Haskell eval and NEVER ships this pose. The eventual ship is the fused S1e flip.
//
// BIT-EXACTNESS: this TU is compiled with -ffp-contract=off (CMakeLists.txt:107),
// so clang emits separate mul+add (no FMA) matching GHC's SSE codegen. Every
// literal is `f`-suffixed; sqrtf is single-precision; NO double anywhere. The port
// reproduces the Haskell op-order EXACTLY (dot/mag left-to-right, u=(t-t0)/(t1-t0),
// c0+u*(c1-c0)) or a last-ULP divergence flips the first-writer tie-break predicate.
//
// ITERATION ORDER is the CONTRACT: the feed arrives in ascending-animID-String
// order (Haskell Map.toAscList == resolveJointPosesFast's Map.elems) and joints in
// each blob are in aaJoints parse order. The engine iterates BOTH in received order
// — NO sorting/hashing engine-side — and applies FIRST-WRITER-WINS with the exact
// predicate keep := (priExisting > pri) || (priExisting == pri && weightExisting >= w).

namespace {

struct EvalQuat { float w, x, y, z; };
struct EvalVec3 { float x, y, z; };

// Aligned little-endian scalar reads from the contiguous blob (memcpy = no strict-
// aliasing UB; all offsets are 4-byte multiples off a 16-aligned vector base).
static inline int32_t animRdI32(const uint8_t* p, size_t off) {
    int32_t v; std::memcpy(&v, p + off, sizeof(int32_t)); return v;
}
static inline float animRdF32(const uint8_t* p, size_t off) {
    float v; std::memcpy(&v, p + off, sizeof(float)); return v;
}

// nlerp — EXACT port of AnimDecode.hs:147-161 (== AnimationState.hs:291-304).
static inline EvalQuat animNlerp(float u, EvalQuat a, EvalQuat b) {
    float dot = a.w*b.w + a.x*b.x + a.y*b.y + a.z*b.z;   // left-to-right, LOAD-BEARING
    float w1 = b.w, x1 = b.x, y1 = b.y, z1 = b.z;
    if (dot < 0.0f) { w1 = -b.w; x1 = -b.x; y1 = -b.y; z1 = -b.z; }   // shortest path
    float w = a.w + u * (w1 - a.w);
    float x = a.x + u * (x1 - a.x);
    float y = a.y + u * (y1 - a.y);
    float z = a.z + u * (z1 - a.z);
    float mag = sqrtf(w*w + x*x + y*y + z*z);            // left-to-right, LOAD-BEARING
    if (mag > 0.0001f) { EvalQuat r{ w/mag, x/mag, y/mag, z/mag }; return r; }
    EvalQuat id{ 1.0f, 0.0f, 0.0f, 0.0f }; return id;
}

// evalRotation — EXACT port of AnimDecode.hs:116-128. `kb` = first rot key; each
// key = 20 bytes [time f32][qw f32][qx f32][qy f32][qz f32]. n = numRotKeys.
static inline EvalQuat animEvalRotation(float t, const uint8_t* kb, uint32_t n) {
    if (n == 0) { EvalQuat id{ 1.0f, 0.0f, 0.0f, 0.0f }; return id; }
    for (uint32_t i = 0; i + 1 < n; ++i) {              // go (k0 : rest@(k1 : _))
        float t0 = animRdF32(kb, (size_t)i * 20);
        float t1 = animRdF32(kb, (size_t)(i + 1) * 20);
        if (t <= t0) { EvalQuat q; std::memcpy(&q, kb + (size_t)i*20 + 4, 16); return q; }
        if (t >= t1) continue;                          // go rest (advance)
        float u = (t - t0) / (t1 - t0);
        EvalQuat q0, q1;
        std::memcpy(&q0, kb + (size_t)i*20 + 4, 16);
        std::memcpy(&q1, kb + (size_t)(i+1)*20 + 4, 16);
        return animNlerp(u, q0, q1);
    }
    EvalQuat q; std::memcpy(&q, kb + (size_t)(n-1)*20 + 4, 16); return q;   // past last key
}

// evalPosition — EXACT port of AnimDecode.hs:132-144 (lerp3, :164-166). `kb` =
// first pos key; each key = 16 bytes [time f32][px f32][py f32][pz f32].
static inline EvalVec3 animEvalPosition(float t, const uint8_t* kb, uint32_t n) {
    if (n == 0) { EvalVec3 z{ 0.0f, 0.0f, 0.0f }; return z; }
    for (uint32_t i = 0; i + 1 < n; ++i) {
        float t0 = animRdF32(kb, (size_t)i * 16);
        float t1 = animRdF32(kb, (size_t)(i + 1) * 16);
        if (t <= t0) { EvalVec3 p; std::memcpy(&p, kb + (size_t)i*16 + 4, 12); return p; }
        if (t >= t1) continue;
        float u = (t - t0) / (t1 - t0);
        EvalVec3 p0, p1;
        std::memcpy(&p0, kb + (size_t)i*16 + 4, 12);
        std::memcpy(&p1, kb + (size_t)(i+1)*16 + 4, 12);
        EvalVec3 r{ p0.x + u*(p1.x - p0.x), p0.y + u*(p1.y - p0.y), p0.z + u*(p1.z - p0.z) };
        return r;
    }
    EvalVec3 p; std::memcpy(&p, kb + (size_t)(n-1)*16 + 4, 12); return p;
}

constexpr uint32_t kEvalBones = 159u;   // canonical avatar skeleton (== skeletonBoneCount)

// One evaluated joint pose (S1e fused path). Mirrors JointPose (AnimationState.hs
// :58-63) EXCEPT it carries the winning `weight` (jpWeight) into the solve — the
// S1d review follow-up (b): jpWeight now crosses the eval->solve boundary (the
// substantial `weight > 0.01` gate, PaletteEngine.hs:775). `defaultJointPose`
// (:262) = identity quat, no position, weight 0.
struct EvalPose {
    float rw, rx, ry, rz;   // rotation quaternion (identity default)
    float px, py, pz;       // position (0 when !hasPos)
    float weight;           // winning jpWeight (0 for unwritten joints)
    bool  hasPos;
};

// BIT-EXACT port of resolveJointPoses (AnimationState.hs:156-235) — the SHARED
// eval used by BOTH the S1d shadow and the S1e fused run/solve. Fills
// poses[kEvalBones] (first-writer-wins over the received-order feed), returns
// missCount, and sets *missMaskOut (bit i = feed[i] missed the registry) +
// *evalJointsOut. Iterates feed in RECEIVED order (ascending-animID contract) and
// joints in blob (parse) order — NO engine-side sort. Op-order is load-bearing;
// this TU is -ffp-contract=off so clang emits separate mul+add matching GHC SSE.
static uint32_t animEvalPoses(const AnimPlaybackFeed* feed, uint32_t feedCount,
                              EvalPose* poses, uint32_t* missMaskOut,
                              uint32_t* evalJointsOut, S2GJointSel* selOut = nullptr) {
    for (uint32_t j = 0; j < kEvalBones; ++j) {
        EvalPose& p = poses[j];
        p.rw = 1.0f; p.rx = 0.0f; p.ry = 0.0f; p.rz = 0.0f;   // identity quat
        p.px = 0.0f; p.py = 0.0f; p.pz = 0.0f;                // zero position
        p.weight = 0.0f; p.hasPos = false;                    // default weight / hasPos
    }
    // [S2G-SHADOW] Layer-1 selection table (default-off; selOut==nullptr on the ship
    // path => this loop + the per-write record below are skipped = byte-inert). Each
    // joint defaults to feedIdx=-1 (the GPU shadow maps that to the default/rest pose).
    if (selOut) {
        for (uint32_t j = 0; j < kEvalBones; ++j) {
            selOut[j].feedIdx = -1; selOut[j].animHi = 0; selOut[j].animLo = 0;
            selOut[j].rotByteOff = 0; selOut[j].numRot = 0;
            selOut[j].posByteOff = 0; selOut[j].numPos = 0;
            selOut[j].t = 0.0f; selOut[j].hasPos = 0u;
        }
    }
    // First-writer-wins bookkeeping (local scratch). posePri parallels poses;
    // the incumbent weight IS poses[ji].weight (persisted on every write).
    bool    written[kEvalBones];
    int32_t posePri[kEvalBones];
    for (uint32_t j = 0; j < kEvalBones; ++j) { written[j] = false; posePri[j] = 0; }

    uint32_t missCount = 0u, missMask = 0u, evaluatedJoints = 0u;

    for (uint32_t fi = 0; fi < feedCount; ++fi) {
        const AnimPlaybackFeed& f = feed[fi];
        const AnimKey key{ f.animUuidHi, f.animUuidLo };
        auto it = g_animRegistry.find(key);
        if (it == g_animRegistry.end()) {                     // registry miss -> skip anim
            missCount++;
            if (fi < 32u) missMask |= (1u << fi);
            continue;
        }
        const AnimAssetEntry& e = it->second;                 // NOT an LRU touch (read-only)
        const uint8_t* p = e.blob.data();
        const size_t blobLen = e.blob.size();
        if (blobLen < 32u) {                                  // malformed header -> miss
            missCount++;
            if (fi < 32u) missMask |= (1u << fi);
            continue;
        }

        const int32_t numJoints = animRdI32(p, 0);
        const int32_t assetPri  = animRdI32(p, 4);
        const float   easeIn    = animRdF32(p, 24);
        const float   easeOut   = animRdF32(p, 28);

        // easeWeight — EXACT port of AnimationState.hs:267-282.
        const float gt = f.globalTime;
        const float wIn = (easeIn > 0.0f && gt < easeIn) ? (gt / easeIn) : 1.0f;
        float wOut;
        if (f.stopping != 0u) {
            const float elapsed = gt - f.stopTime;
            const float eOut = (easeOut > 0.01f) ? easeOut : 0.01f;   // max 0.01 aaEaseOut
            const float v = 1.0f - elapsed / eOut;
            // FIX (S1d review follow-up a): `max 0` bit-match. Haskell `max 0 v`
            // returns v (i.e. -0.0) when v == -0.0 (0<=v true, IEEE 0==-0). The old
            // `(v > 0.0f)` returned +0.0 for v=-0.0 -> a 1-bit divergence that flips
            // the first-writer tie-break. `(0.0f <= v)` matches Haskell exactly.
            wOut = (0.0f <= v) ? v : 0.0f;
        } else {
            wOut = 1.0f;
        }
        const float w = wIn * wOut;
        const float t = f.localTime;

        size_t cur = 32u;   // past the 8-field header
        bool malformed = false;
        for (int32_t jn = 0; jn < numJoints; ++jn) {
            if (cur + 12u > blobLen) { malformed = true; break; }
            const int32_t jointIdx = animRdI32(p, cur + 0);
            const int32_t jaPri    = animRdI32(p, cur + 4);
            const int32_t numRot   = animRdI32(p, cur + 8);
            const uint8_t* rotBlock = p + cur + 12u;
            const size_t afterRot = cur + 12u + (size_t)(numRot < 0 ? 0 : numRot) * 20u;
            if (afterRot + 4u > blobLen) { malformed = true; break; }
            const int32_t numPos = animRdI32(p, afterRot);
            const uint8_t* posBlock = p + afterRot + 4u;
            const size_t afterPos = afterRot + 4u + (size_t)(numPos < 0 ? 0 : numPos) * 16u;
            if (afterPos > blobLen) { malformed = true; break; }
            cur = afterPos;

            if (jointIdx < 0 || jointIdx >= (int32_t)kEvalBones) continue;   // bound (AnimationState.hs:204)

            const int32_t pri = (jaPri == -1) ? assetPri : jaPri;
            const uint32_t ji = (uint32_t)jointIdx;

            // FIRST-WRITER-WINS keep predicate (AnimationState.hs:227-228).
            if (written[ji]) {
                const bool keep = (posePri[ji] > pri)
                                  || (posePri[ji] == pri && poses[ji].weight >= w);
                if (keep) continue;
            }

            const EvalQuat rot = animEvalRotation(t, rotBlock, (uint32_t)(numRot < 0 ? 0 : numRot));
            const bool hasPos = numPos > 0;
            EvalVec3 pos{ 0.0f, 0.0f, 0.0f };
            if (hasPos) pos = animEvalPosition(t, posBlock, (uint32_t)numPos);

            EvalPose& s = poses[ji];
            s.rw = rot.w; s.rx = rot.x; s.ry = rot.y; s.rz = rot.z;
            s.px = pos.x; s.py = pos.y; s.pz = pos.z; s.hasPos = hasPos;
            if (!written[ji]) evaluatedJoints++;
            written[ji]  = true;
            posePri[ji]  = pri;
            s.weight     = w;                                 // follow-up (b): carry winning weight
            // [S2G-SHADOW] Layer-1: record the WINNER's discrete selection for this
            // joint (last write to a joint = the actual first-writer-wins winner).
            // rotByteOff/posByteOff are blob-relative byte offsets (afterRot ==
            // jointStart+12+numRot*20, so rot starts at afterRot-numRot*20 and pos at
            // afterRot+4). Pure integer bookkeeping — no FP, no effect on the pose.
            if (selOut) {
                S2GJointSel& sr = selOut[ji];
                sr.feedIdx    = (int32_t)fi;
                sr.animHi     = f.animUuidHi;
                sr.animLo     = f.animUuidLo;
                sr.rotByteOff = (uint32_t)(afterRot - (size_t)(numRot < 0 ? 0 : numRot) * 20u);
                sr.numRot     = numRot < 0 ? 0 : numRot;
                sr.posByteOff = (uint32_t)(afterRot + 4u);
                sr.numPos     = numPos < 0 ? 0 : numPos;
                sr.t          = t;
                sr.hasPos     = hasPos ? 1u : 0u;
            }
        }
        if (malformed) {                                      // truncated blob -> miss
            missCount++;
            if (fi < 32u) missMask |= (1u << fi);
        }
    }

    if (missMaskOut)  *missMaskOut  = missMask;
    if (evalJointsOut) *evalJointsOut = evaluatedJoints;
    return missCount;
}

// [S2G-ES.0] Layer-1-ONLY selector — the production-feed lighter path.
// (_S2G_PRODUCTION_DESIGN_2026-07-07.md — ES.0). Fills ONLY the discrete per-joint
// winner table (S2GJointSel), running the SAME first-writer-wins bookkeeping as
// animEvalPoses but SKIPPING the curve-sample/nlerp float work (animEvalRotation/
// animEvalPosition) — those are the GPU's Layer-2 job. The tie-break ease weight is
// cheap header math (not a curve sample), so it stays: the winner it computes is
// bit-identical to animEvalPoses's. In v1 shadow-first the full eval still runs
// (CPU authoritative); this lands as the code path ready for the authoritative flip
// and is EXERCISED here by the production feed (S2G_Prod_FeedAvatar). Returns
// missCount (0 = every fed anim registered). Reads the S1c registry only.
// ES.3c: missMaskOut (optional) mirrors animEvalPoses's mask (bit fi = feed[fi] missed the
// registry / malformed / truncated, fi<32) so the mini lane can drive the SAME Haskell
// self-heal path (selfHealMissed) animEvalPoses drives — SelectOnly REPLACES animEvalPoses as
// the miss detector on the mini lane, and both detect the identical miss set.
static uint32_t S2G_ProdSelectOnly(const AnimPlaybackFeed* feed, uint32_t feedCount,
                                   S2GJointSel* selOut, uint32_t* missMaskOut = nullptr) {
    for (uint32_t j = 0; j < kEvalBones; ++j) {
        selOut[j].feedIdx = -1; selOut[j].animHi = 0; selOut[j].animLo = 0;
        selOut[j].rotByteOff = 0; selOut[j].numRot = 0;
        selOut[j].posByteOff = 0; selOut[j].numPos = 0;
        selOut[j].t = 0.0f; selOut[j].hasPos = 0u;
    }
    bool    written[kEvalBones];
    int32_t posePri[kEvalBones];
    float   incWeight[kEvalBones];   // the winning ease weight per joint (tie-break incumbent)
    for (uint32_t j = 0; j < kEvalBones; ++j) { written[j] = false; posePri[j] = 0; incWeight[j] = 0.0f; }

    uint32_t missCount = 0u, missMask = 0u;
    for (uint32_t fi = 0; fi < feedCount; ++fi) {
        const AnimPlaybackFeed& f = feed[fi];
        const AnimKey key{ f.animUuidHi, f.animUuidLo };
        auto it = g_animRegistry.find(key);
        if (it == g_animRegistry.end()) { missCount++; if (fi < 32u) missMask |= (1u << fi); continue; }
        const AnimAssetEntry& e = it->second;
        const uint8_t* p = e.blob.data();
        const size_t blobLen = e.blob.size();
        if (blobLen < 32u) { missCount++; if (fi < 32u) missMask |= (1u << fi); continue; }

        const int32_t numJoints = animRdI32(p, 0);
        const int32_t assetPri  = animRdI32(p, 4);
        const float   easeIn    = animRdF32(p, 24);
        const float   easeOut   = animRdF32(p, 28);

        // easeWeight — identical to animEvalPoses (AnimationState.hs:267-282).
        const float gt = f.globalTime;
        const float wIn = (easeIn > 0.0f && gt < easeIn) ? (gt / easeIn) : 1.0f;
        float wOut;
        if (f.stopping != 0u) {
            const float elapsed = gt - f.stopTime;
            const float eOut = (easeOut > 0.01f) ? easeOut : 0.01f;
            const float v = 1.0f - elapsed / eOut;
            wOut = (0.0f <= v) ? v : 0.0f;
        } else {
            wOut = 1.0f;
        }
        const float w = wIn * wOut;
        const float t = f.localTime;

        size_t cur = 32u;
        bool malformed = false;
        for (int32_t jn = 0; jn < numJoints; ++jn) {
            if (cur + 12u > blobLen) { malformed = true; break; }
            const int32_t jointIdx = animRdI32(p, cur + 0);
            const int32_t jaPri    = animRdI32(p, cur + 4);
            const int32_t numRot   = animRdI32(p, cur + 8);
            const size_t afterRot = cur + 12u + (size_t)(numRot < 0 ? 0 : numRot) * 20u;
            if (afterRot + 4u > blobLen) { malformed = true; break; }
            const int32_t numPos = animRdI32(p, afterRot);
            const size_t afterPos = afterRot + 4u + (size_t)(numPos < 0 ? 0 : numPos) * 16u;
            if (afterPos > blobLen) { malformed = true; break; }
            cur = afterPos;

            if (jointIdx < 0 || jointIdx >= (int32_t)kEvalBones) continue;
            const int32_t pri = (jaPri == -1) ? assetPri : jaPri;
            const uint32_t ji = (uint32_t)jointIdx;

            if (written[ji]) {
                const bool keep = (posePri[ji] > pri)
                                  || (posePri[ji] == pri && incWeight[ji] >= w);
                if (keep) continue;
            }
            // New winner for ji — record ONLY the discrete selection (no float eval).
            written[ji]  = true;
            posePri[ji]  = pri;
            incWeight[ji] = w;
            S2GJointSel& sr = selOut[ji];
            sr.feedIdx    = (int32_t)fi;
            sr.animHi     = f.animUuidHi;
            sr.animLo     = f.animUuidLo;
            sr.rotByteOff = (uint32_t)(afterRot - (size_t)(numRot < 0 ? 0 : numRot) * 20u);
            sr.numRot     = numRot < 0 ? 0 : numRot;
            sr.posByteOff = (uint32_t)(afterRot + 4u);
            sr.numPos     = numPos < 0 ? 0 : numPos;
            sr.t          = t;
            sr.hasPos     = (numPos > 0) ? 1u : 0u;
        }
        if (malformed) { missCount++; if (fi < 32u) missMask |= (1u << fi); }
    }
    if (missMaskOut) *missMaskOut = missMask;
    return missCount;
}

// BIT-EXACT port of PaletteEngine.computeAndPokeWorldMatrices (:732-861) — the S1e
// SOLVE. Single forward pass over the S0 skeleton store (parent index < child index
// DFS invariant). Writes out[kEvalBones*16] row-major; scrPos[kEvalBones*3] +
// scrRot[kEvalBones*4] are caller scratch (parent chain). distScales/distOffsets =
// adScales[159*3] / adOffsets[159*3] (additive). ovHas[i]/ovPos[i*3..] = the
// per-joint override table. Returns `substantial` (any weight > 0.01, :775).
//
// THE SCALE ASYMMETRY (design #9, verified): the DIAGONAL scale sx=bsx+dx draws its
// base from cvBaseScales for CV joints (cvBase-INCLUSIVE, :756-760), while the
// child-offset PARENT scale psx=1+pdx is distortion-ONLY (NO cvBase, :827-828).
// Ported exactly, same op order. Literals `f`-suffixed; contract-off = no FMA.
// ES.3c MINI-SOLVE: solveMask (optional) restricts the forward pass to the closure joints.
// SAFE + bit-exact because the closure is ANCESTOR-CLOSED and parent<child (Skeleton.hs:278):
// every closure joint's parent is a closure joint solved EARLIER in the same ascending pass
// (scrPos/scrRot[parent] populated), and each joint reads only its OWN pose + its parent's
// world scratch — never a non-closure row. The per-joint math (op order, literals) is
// IDENTICAL to the full pass, so closure rows come out EXACT-0 vs the full solve. Non-closure
// `out` rows keep their previous bytes (provably unconsumed: I1 readers touch only the 36
// attachment leaves ⊂ closure; staging never drains under Move C's dirty-erase).
static bool animSolveWorldMats(const EvalPose* poses,
                               const float* distScales,    // 159*3 (adScales)
                               const float* distOffsets,   // 159*3 (adOffsets)
                               const bool* ovHas, const float* ovPos,  // 159 / 159*3
                               float* out, float* scrPos, float* scrRot,
                               const bool* solveMask = nullptr) {
    const SkeletonStore& sk = g_skeletonStore;
    const uint32_t cvStart = sk.cvBaseStart;
    // Fix R (2026-09-15): the 26 collision-volume rest rotations, composed into
    // the CV's world rotation on the RIGHT and BEFORE scale. Hoisted out of the
    // loop; identity under OPENGIRL_CV_REST_ROT=0.
    const float* const cvRestRot = Renderer_CvRestRotTable();
    bool substantial = false;

    for (uint32_t i = 0; i < kEvalBones; ++i) {
        if (solveMask && !solveMask[i]) continue;   // ES.3c mini: closure rows only
        const EvalPose& jp = poses[i];
        const float dx = distScales[i*3+0], dy = distScales[i*3+1], dz = distScales[i*3+2];
        // CV joints (idx >= cvBaseStart=133) draw base scale from cvBaseScales;
        // bones = V3 1 1 1. The `(i-cvStart) < numCv` guard is defensive (always
        // true for a registered 159/26 skeleton) — matches Haskell bit-for-bit.
        float bsx, bsy, bsz;
        if (i >= cvStart && (i - cvStart) < sk.numCv) {
            const uint32_t c = (i - cvStart) * 3u;
            bsx = sk.cvBaseScales[c+0]; bsy = sk.cvBaseScales[c+1]; bsz = sk.cvBaseScales[c+2];
        } else {
            bsx = 1.0f; bsy = 1.0f; bsz = 1.0f;
        }
        const float sx = bsx + dx, sy = bsy + dy, sz = bsz + dz;

        // local position: override -> jpPosition(hasPos) -> jdRestPos + vpOffset
        // (3-level precedence, PaletteEngine.hs:767-771).
        float lpx, lpy, lpz;
        if (ovHas[i]) {
            lpx = ovPos[i*3+0]; lpy = ovPos[i*3+1]; lpz = ovPos[i*3+2];
        } else if (jp.hasPos) {
            lpx = jp.px; lpy = jp.py; lpz = jp.pz;
        } else {
            lpx = sk.restPos[i*3+0] + distOffsets[i*3+0];
            lpy = sk.restPos[i*3+1] + distOffsets[i*3+1];
            lpz = sk.restPos[i*3+2] + distOffsets[i*3+2];
        }
        const float aqw = jp.rw, aqx = jp.rx, aqy = jp.ry, aqz = jp.rz;
        const int32_t parentIdx = sk.parent[i];
        const size_t base = (size_t)i * 16;
        if (jp.weight > 0.01f) substantial = true;

        if (parentIdx < 0) {
            // Root: worldPos = localPos, worldRot = animRot -> scratch.
            scrPos[i*3+0] = lpx; scrPos[i*3+1] = lpy; scrPos[i*3+2] = lpz;
            scrRot[i*4+0] = aqw; scrRot[i*4+1] = aqx; scrRot[i*4+2] = aqy; scrRot[i*4+3] = aqz;
            const float x2 = aqx+aqx, y2 = aqy+aqy, z2 = aqz+aqz;
            const float xx = aqx*x2, xy = aqx*y2, xz = aqx*z2;
            const float yy = aqy*y2, yz = aqy*z2, zz = aqz*z2;
            const float wx = aqw*x2, wy = aqw*y2, wz = aqw*z2;
            out[base+0]=(1.0f-yy-zz)*sx; out[base+1]=(xy-wz)*sy;      out[base+2]=(xz+wy)*sz;      out[base+3]=lpx;
            out[base+4]=(xy+wz)*sx;      out[base+5]=(1.0f-xx-zz)*sy; out[base+6]=(yz-wx)*sz;      out[base+7]=lpy;
            out[base+8]=(xz-wy)*sx;      out[base+9]=(yz+wx)*sy;      out[base+10]=(1.0f-xx-yy)*sz; out[base+11]=lpz;
            out[base+12]=0.0f; out[base+13]=0.0f; out[base+14]=0.0f; out[base+15]=1.0f;
        } else {
            const float ppx = scrPos[parentIdx*3+0], ppy = scrPos[parentIdx*3+1], ppz = scrPos[parentIdx*3+2];
            const float prw = scrRot[parentIdx*4+0], prx = scrRot[parentIdx*4+1],
                        pry = scrRot[parentIdx*4+2], prz = scrRot[parentIdx*4+3];
            // worldRot = quatMul(parentRot, animRot)
            const float wqw = prw*aqw - prx*aqx - pry*aqy - prz*aqz;
            const float wqx = prw*aqx + prx*aqw + pry*aqz - prz*aqy;
            const float wqy = prw*aqy - prx*aqz + pry*aqw + prz*aqx;
            const float wqz = prw*aqz + prx*aqy - pry*aqx + prz*aqw;
            scrRot[i*4+0]=wqw; scrRot[i*4+1]=wqx; scrRot[i*4+2]=wqy; scrRot[i*4+3]=wqz;
            // worldPos = parentPos + quatRotate(parentRot, localPos * parentScale);
            // parentScale = 1 + adScales[parent] (distortion-ONLY, NO cvBase).
            const float pdx = distScales[parentIdx*3+0], pdy = distScales[parentIdx*3+1], pdz = distScales[parentIdx*3+2];
            const float psx = 1.0f+pdx, psy = 1.0f+pdy, psz = 1.0f+pdz;
            const float slpx = lpx*psx, slpy = lpy*psy, slpz = lpz*psz;
            const float tx = 2.0f*(pry*slpz - prz*slpy);
            const float ty = 2.0f*(prz*slpx - prx*slpz);
            const float tz = 2.0f*(prx*slpy - pry*slpx);
            const float wpx = ppx + slpx + prw*tx + (pry*tz - prz*ty);
            const float wpy = ppy + slpy + prw*ty + (prz*tx - prx*tz);
            const float wpz = ppz + slpz + prw*tz + (prx*ty - pry*tx);
            scrPos[i*3+0]=wpx; scrPos[i*3+1]=wpy; scrPos[i*3+2]=wpz;
            // Fix R: collision volumes get their canonical REST rotation composed
            // on the right of the chain rotation, before scale, giving
            //   T(worldPos) * R(chain) * R(rest) * S(scale).
            // The SCRATCH quaternion above keeps the UNcomposed chain value on
            // purpose -- it is the parent-chain carrier and no joint is parented
            // to a collision volume, so nothing reads the composed form. Mirrors
            // PaletteEngine.hs computeAndPokeWorldMatrices op-for-op.
            float mqw = wqw, mqx = wqx, mqy = wqy, mqz = wqz;
            if (i >= cvStart && (i - cvStart) < sk.numCv) {
                const uint32_t r = (i - cvStart) * 4u;
                const float crw = cvRestRot[r+0], crx = cvRestRot[r+1],
                            cry = cvRestRot[r+2], crz = cvRestRot[r+3];
                mqw = wqw*crw - wqx*crx - wqy*cry - wqz*crz;
                mqx = wqw*crx + wqx*crw + wqy*crz - wqz*cry;
                mqy = wqw*cry - wqx*crz + wqy*crw + wqz*crx;
                mqz = wqw*crz + wqx*cry - wqy*crx + wqz*crw;
            }
            const float x2 = mqx+mqx, y2 = mqy+mqy, z2 = mqz+mqz;
            const float xx = mqx*x2, xy = mqx*y2, xz = mqx*z2;
            const float yy = mqy*y2, yz = mqy*z2, zz = mqz*z2;
            const float wx = mqw*x2, wy = mqw*y2, wz = mqw*z2;
            out[base+0]=(1.0f-yy-zz)*sx; out[base+1]=(xy-wz)*sy;      out[base+2]=(xz+wy)*sz;      out[base+3]=wpx;
            out[base+4]=(xy+wz)*sx;      out[base+5]=(1.0f-xx-zz)*sy; out[base+6]=(yz-wx)*sz;      out[base+7]=wpy;
            out[base+8]=(xz-wy)*sx;      out[base+9]=(yz+wx)*sy;      out[base+10]=(1.0f-xx-yy)*sz; out[base+11]=wpz;
            out[base+12]=0.0f; out[base+13]=0.0f; out[base+14]=0.0f; out[base+15]=1.0f;
        }
    }
    return substantial;
}

// ================================================================
// ES.3c MINI-SOLVE closure + eval-from-sel (_ES3_DESIGN_2026-07-09.md §2)
// ================================================================
//
// kMiniClosure = the ancestor-chain closure of the 36 DISTINCT attachment leaf joints (the
// deduped attachmentJointIndices, Skeleton.hs:242 aids [1..30]++[39..55]). The mirror readers
// (snapshotJointLookup PaletteEngine.hs:1412 + packJointMats :1497) read ONLY those 36 leaves;
// solving a leaf needs its full parent chain, so the mini-solve covers the ancestor closure
// (verified 63 joints, recon-1 §B). Red-team F4: the closure is DERIVED at boot from the
// registered skeleton parent table (NOT hand-typed), so a parent-table change can't silently
// desync it; only the 36 LEAVES are a constant (with this derivation comment + a boot assert
// closure ⊇ leaves + the parent<child invariant that makes one ascending pass correct).

// The 36 distinct attachment leaves (recon-1 §B; == deduped attachmentJointIndices). If
// Skeleton.hs's attachmentJointIndices ever change, THIS list must change with them (the
// mini-vs-full oracle cannot catch an omitted leaf — F4). Kept sorted for readability.
constexpr int32_t kAttachLeaves[] = {
    0, 3, 6, 7, 8, 10, 11, 13, 14, 27, 29, 38, 45, 58, 59, 60, 61, 68, 77, 78, 79, 80, 87,
    100, 105, 107, 108, 110, 112, 113, 115, 117, 122, 123, 128, 132
};
constexpr uint32_t kNumAttachLeaves = (uint32_t)(sizeof(kAttachLeaves) / sizeof(kAttachLeaves[0]));

bool     g_miniClosureBuilt = false;
bool     g_miniClosureFailed = false;   // sticky: a boot-assert violation permanently refuses the
                                        // mini lane (keeps the full-solve lane; never retry-spams)
bool     g_miniMask[kEvalBones] = {};   // true = joint is in the closure (eval + solve)
uint32_t g_miniClosureN     = 0;

// Derive the closure once from the registered skeleton parent table. Walk each leaf's parent
// chain to the root, union into g_miniMask. Then RUN the boot asserts (closure ⊇ leaves,
// parent<child, size >= #leaves) LOUD — on any violation refuse the flip (keep the full-solve
// lane), do NOT proceed silently. One-shot; called from the mini lane.
void buildMiniClosure() {
    if (g_miniClosureFailed) return;   // permanently refused (asserts failed) — full lane forever
    const SkeletonStore& sk = g_skeletonStore;
    if (!sk.registered || sk.numBones == 0u) return;   // not ready yet — retry next call
    for (uint32_t j = 0; j < kEvalBones; ++j) g_miniMask[j] = false;
    for (uint32_t li = 0; li < kNumAttachLeaves; ++li) {
        int32_t j = kAttachLeaves[li];
        if (j < 0 || j >= (int32_t)sk.numBones) continue;   // range asserted LOUD below
        // Walk parents to the root, marking. parent<child guarantees termination.
        while (j >= 0 && j < (int32_t)sk.numBones && !g_miniMask[j]) {
            g_miniMask[j] = true;
            j = sk.parent[j];
        }
    }
    // BOOT ASSERTS (design item 2 / red-team F4). The mini-vs-full oracle compares ONLY the rows
    // the mini SOLVED, so it is provably BLIND to (a) a leaf omitted / out-of-range (readers then
    // serve permanently stale bytes for that leaf on every unsampled avatar) and (b) a
    // parent>=child violation (BOTH the mini and the full solve iterate ascending reading parent
    // scratch, so both are equally wrong — the oracle cannot catch it). These asserts are the
    // ONLY guard for those classes. Fail LOUD + refuse the flip (keep the full-solve lane) on any
    // violation — never proceed on a broken closure. Today (36 leaves in range, parent<child holds
    // for the registered skeleton, n==63) this is a no-op; it hardens against a future table drift.
    bool ok = true;
    for (uint32_t li = 0; li < kNumAttachLeaves; ++li) {
        const int32_t leaf = kAttachLeaves[li];
        if (leaf < 0 || leaf >= (int32_t)sk.numBones || !g_miniMask[leaf]) {
            fprintf(stderr, "[S2G-ES3] REFUSED — attach leaf %d out of range [0,%u) OR not in the "
                            "derived closure (closure NOT a superset of leaves)\n", leaf, sk.numBones);
            ok = false;
        }
    }
    for (uint32_t j = 1; j < kEvalBones; ++j) {   // root (j==0, parent -1) excluded
        if (g_miniMask[j] && !(sk.parent[j] < (int32_t)j)) {
            fprintf(stderr, "[S2G-ES3] REFUSED — closure joint %u parent=%d violates parent<child "
                            "(the ascending-pass precondition the subset solve depends on)\n",
                    j, sk.parent[j]);
            ok = false;
        }
    }
    uint32_t n = 0;
    for (uint32_t j = 0; j < kEvalBones; ++j) if (g_miniMask[j]) ++n;
    if (n < kNumAttachLeaves) {
        fprintf(stderr, "[S2G-ES3] REFUSED — closure size %u < %u leaves (a leaf was dropped)\n",
                n, kNumAttachLeaves);
        ok = false;
    }
    if (!ok) {
        // Refuse: keep g_miniClosureBuilt FALSE => miniLane stays false => probe-TRUE avatars run
        // the FULL solve (mirror stays complete, readers correct). Sticky so we neither retry-spam
        // nor ever serve a mini pose from a broken closure.
        g_miniClosureFailed = true;
        fflush(stderr);
        return;
    }
    g_miniClosureN = n;
    g_miniClosureBuilt = true;
    fprintf(stdout, "[S2G-ES3] mini-solve closure built: %u joints (of %u), %u leaves%s\n",
            n, kEvalBones, kNumAttachLeaves, (n == 63u) ? "" : " [WARN: expected 63]");
    fflush(stdout);
}

// MINI EVAL-FROM-SEL (§2). Fill poses[kEvalBones] for the CLOSURE joints only, from the
// SelectOnly winner table `sel`. BIT-EXACT vs animEvalPoses per closure joint: SelectOnly's
// rotByteOff/posByteOff/numRot/numPos/t are recorded IDENTICALLY to animEvalPoses (both fold
// the same first-writer-wins), so blob+rotByteOff == animEvalPoses's rotBlock pointer and the
// animEvalRotation/animEvalPosition calls take IDENTICAL (t, block, n) args => identical bits
// (same -ffp-contract=off TU). Non-closure poses stay default (never read by the subset solve).
// `weight` is left 0 — it feeds ONLY the solve's `substantial` (the mini lane forces
// substantial=1) and never the matrix math, so EXACT-0 on closure rows holds regardless.
void animEvalPosesFromSelMini(const S2GJointSel* sel, EvalPose* poses) {
    for (uint32_t j = 0; j < kEvalBones; ++j) {
        EvalPose& p = poses[j];
        p.rw = 1.0f; p.rx = 0.0f; p.ry = 0.0f; p.rz = 0.0f;
        p.px = 0.0f; p.py = 0.0f; p.pz = 0.0f;
        p.weight = 0.0f; p.hasPos = false;
    }
    for (uint32_t j = 0; j < kEvalBones; ++j) {
        if (!g_miniMask[j]) continue;
        const S2GJointSel& s = sel[j];
        if (s.feedIdx < 0) continue;                 // correctly-rested joint => default pose
        const uint8_t* blob = nullptr; uint32_t blen = 0;
        if (!S2G_FetchAnimBlob(s.animHi, s.animLo, &blob, &blen) || !blob) continue;  // (SelectOnly miss==0 => present)
        const EvalQuat rot = animEvalRotation(s.t, blob + s.rotByteOff, (uint32_t)(s.numRot < 0 ? 0 : s.numRot));
        const bool hasPos = s.hasPos != 0u;
        EvalVec3 pos{ 0.0f, 0.0f, 0.0f };
        if (hasPos) pos = animEvalPosition(s.t, blob + s.posByteOff, (uint32_t)(s.numPos < 0 ? 0 : s.numPos));
        EvalPose& p = poses[j];
        p.rw = rot.w; p.rx = rot.x; p.ry = rot.y; p.rz = rot.z;
        p.px = pos.x; p.py = pos.y; p.pz = pos.z; p.hasPos = hasPos;
    }
}

} // namespace

// ================================================================
// P0 — feed-bytes ENTROPY RULER (morphism-P0, _DEFORMATION_MORPHISM_DESIGN §8)
// ================================================================
//
// "The minimum-entropy-cut measurement made real." Per §1.1: the true new
// information the deformation operator consumes each frame is the playback state
// s(t) ≈ 50–300 B/avatar; LL's factorization instead transports the whole palette
// (159 joints × 64 B/mat4 = 10,176 B/avatar) across the CPU→GPU boundary. The S1e
// feed (Renderer_AnimUnitRun) already crosses at the s(t) cut: feedCount playback
// records of sizeof(AnimPlaybackFeed)==32 B. This ruler accumulates, over a
// 600-frame window, the NEW per-frame feed bytes vs the COUNTERFACTUAL palette
// bytes the old factorization would have transported (fedAvatars × 10,176 B), and
// prints [P0-ENTROPY] with per-frame averages + the feed/palette ratio. §5's
// pre-registered falsifier: if feed bytes are NOT ≪ palette bytes under real anim
// churn (AO storms), S2g's entropy premise is refuted — this is that measurement.
//
// Default-ON: two integer adds per recompute (p0RulerAccumulate) + one frame tick
// (Renderer_AnimUnitFrameBoundary). Self-silencing — a window in which no avatar
// recompute was fed (parked / pre-login, fedAvatars==0) prints nothing.

namespace {
constexpr uint32_t kP0WindowFrames          = 600u;
constexpr uint64_t kP0PaletteBytesPerAvatar = (uint64_t)kEvalBones * 64ull;   // 159*64 = 10,176

uint64_t g_p0FeedBytes  = 0;   // Σ over window of feedCount * sizeof(AnimPlaybackFeed)
uint64_t g_p0FedAvatars = 0;   // Σ over window of AnimUnitRun invocations (one per recompute)
uint64_t g_p0FrameCount = 0;   // frames elapsed in the current window

inline void p0RulerAccumulate(uint32_t feedCount) {
    g_p0FeedBytes  += (uint64_t)feedCount * (uint64_t)sizeof(AnimPlaybackFeed);
    g_p0FedAvatars += 1u;
}

// ================================================================
// E.0 [A-SHARE] — pose-class sharing ruler (specialization tier,
// _SPECIALIZATION_REVIEW_2026-07-09.md firstIncrement; roadmap PHASE E)
// ================================================================
//
// Per frame: how many DISTINCT pose-classes K exist among the N fed
// (recomputed) avatars — shareFraction = 1 − K/N. This one number gates the
// entire Idea-A build (E.3 sel-table dedup / eval-solve split) and rides two
// more consumers for free: C.0's addressable-market fraction (single stable
// clip) and the impostor arc's dedup-key validation. Instrument only.
//
//   classHash   FNV-1a over {animUuidHi, animUuidLo, stopping, phaseBucket}
//               per feed record (+ quantized ease-out phase when stopping).
//               Raw globalTime EXCLUDED for non-stopping records (assumes
//               eased-in — over-counts sharing only during the brief ease-in
//               window; stated in the print).
//   animSetHash the same fold WITHOUT phase — the perfect-phase-sync ceiling;
//               the gap to shareFraction is the phase-desync tax.
//   bucket      OPENGIRL_A_BUCKET_MS (default 33.3; 0 or negative = exact
//               float phase bits). Sweep {0,16,33,66,100} to plot the curve.
//
// NOT the S2g selChecksumCPU (that folds feedIdx + raw t + LRU-dependent
// device offsets — never reuse it as a class key). Cost: two hash folds +
// two set inserts per fed avatar; the window print rides the existing P0
// 600-frame tick and is self-silencing when no avatar was fed.

constexpr uint64_t kFnvOffset64 = 1469598103934665603ull;
constexpr uint64_t kFnvPrime64  = 1099511628211ull;

inline uint64_t fnv1a64(uint64_t h, uint64_t v) {
    for (int i = 0; i < 8; ++i) { h ^= (v >> (i * 8)) & 0xffull; h *= kFnvPrime64; }
    return h;
}

inline float aShareBucketSec() {
    static const float sec = [] {
        const char* e = og_getenv("OPENGIRL_A_BUCKET_MS");
        float ms = 33.3f;
        if (e && *e) ms = (float)atof(e);
        return (ms > 0.0f) ? ms / 1000.0f : 0.0f;
    }();
    return sec;
}

std::unordered_set<uint64_t>           g_aShareFrameClasses;     // classHash, this frame
std::unordered_set<uint64_t>           g_aShareFrameAnimSets;    // animSetHash, this frame
std::unordered_map<uint64_t, uint32_t> g_aShareFrameClassCount;  // classHash -> fed avatars this frame
uint64_t g_aShareClassSum   = 0;  // Σ distinct classes/frame over the window
uint64_t g_aShareAnimSetSum = 0;  // Σ distinct anim-sets/frame over the window
uint64_t g_aShareSingleClip = 0;  // Σ fed avatars playing ONE stable clip (C.0 market numerator)
uint64_t g_aShareHist[6]    = {0, 0, 0, 0, 0, 0};  // class-size bins [1,2,3-4,5-8,9-16,17+]

inline void aShareAccumulate(const AnimPlaybackFeed* feed, uint32_t feedCount) {
    const float bucketSec = aShareBucketSec();
    uint64_t ch = kFnvOffset64, ah = kFnvOffset64;
    for (uint32_t i = 0; i < feedCount; ++i) {
        const AnimPlaybackFeed& r = feed[i];
        ch = fnv1a64(ch, r.animUuidHi); ch = fnv1a64(ch, r.animUuidLo); ch = fnv1a64(ch, r.stopping);
        ah = fnv1a64(ah, r.animUuidHi); ah = fnv1a64(ah, r.animUuidLo); ah = fnv1a64(ah, r.stopping);
        uint32_t phaseBits;
        if (bucketSec > 0.0f) phaseBits = (uint32_t)(int32_t)floorf(r.localTime / bucketSec);
        else                  memcpy(&phaseBits, &r.localTime, 4);
        ch = fnv1a64(ch, phaseBits);
        if (r.stopping != 0u) {
            const float easeOut = r.globalTime - r.stopTime;
            uint32_t eb;
            if (bucketSec > 0.0f) eb = (uint32_t)(int32_t)floorf(easeOut / bucketSec);
            else                  memcpy(&eb, &easeOut, 4);
            ch = fnv1a64(ch, eb);
        }
    }
    g_aShareFrameClasses.insert(ch);
    g_aShareFrameAnimSets.insert(ah);
    g_aShareFrameClassCount[ch] += 1u;
    if (feedCount == 1u && feed[0].stopping == 0u) g_aShareSingleClip += 1u;
}
} // namespace

// [P0-ENTROPY] window tick — call ONCE per rendered frame (renderer_end_frame).
// Advances the 600-frame window; on rollover prints the per-frame averages and
// clears the accumulators. A window with zero fed avatars prints nothing (the
// ruler is quiet whenever no S1e recompute happened — parked scene / login screen).
void Renderer_AnimUnitFrameBoundary() {
    // [S2G-ES.2] per-frame fed-state reset — HERE, not beginFrame: the Haskell frame
    // feeds (Renderer_AnimUnitRun, pokePhase 31) PRECEDE beginFrame (pokePhase 42) in
    // the same iteration, so a begin-frame reset wipes the live feed pre-dispatch
    // (the es2auth1 zero-feed regression). This boundary runs once per frame AFTER
    // endFrame returned — including its early-return paths (swapchain recreate /
    // surface lost / acquire fail) — so a bailed frame cannot leak stale g_fed
    // entries (re-dispatch double-write) or stale fed marks (skipped CPU staging).
    S2G_Prod_ResetFrameFeed();
    Renderer_S2gFedMarksClear();

    // [S2G-SHADOW] per-frame tick (its own 240f window; must run every frame,
    // not just on the P0 window rollover below). No-op when disarmed.
    S2G_Shadow_FrameBoundary();

    // [A-SHARE] per-frame fold: bank this frame's distinct-class counts into the
    // window accumulators + the class-size histogram, clear the frame sets. Must
    // run every frame (before the window-rollover early return below).
    if (!g_aShareFrameClassCount.empty()) {
        g_aShareClassSum   += (uint64_t)g_aShareFrameClasses.size();
        g_aShareAnimSetSum += (uint64_t)g_aShareFrameAnimSets.size();
        for (const auto& kv : g_aShareFrameClassCount) {
            const uint32_t n = kv.second;
            const int bin = (n <= 1u) ? 0 : (n == 2u) ? 1 : (n <= 4u) ? 2
                          : (n <= 8u) ? 3 : (n <= 16u) ? 4 : 5;
            g_aShareHist[bin] += 1u;
        }
        g_aShareFrameClasses.clear();
        g_aShareFrameAnimSets.clear();
        g_aShareFrameClassCount.clear();
    }

    g_p0FrameCount++;
    if (g_p0FrameCount < kP0WindowFrames) return;

    if (g_p0FedAvatars > 0) {
        const double   frames          = (double)g_p0FrameCount;
        const double   feedPerFrame    = (double)g_p0FeedBytes / frames;
        const uint64_t palBytes        = g_p0FedAvatars * kP0PaletteBytesPerAvatar;
        const double   palPerFrame     = (double)palBytes / frames;
        const double   ratio           = (palPerFrame > 0.0) ? (feedPerFrame / palPerFrame) : 0.0;
        const double   avatarsPerFrame = (double)g_p0FedAvatars / frames;
        fprintf(stdout,
            "[P0-ENTROPY] window=%llu frames  fedAvatars/frame=%.1f  "
            "feedBytes/frame=%.0f  paletteBytes/frame(counterfactual)=%.0f  "
            "ratio(feed/palette)=%.5f  (palette is %.0fx the feed)\n",
            (unsigned long long)g_p0FrameCount, avatarsPerFrame,
            feedPerFrame, palPerFrame, ratio, (ratio > 0.0) ? (1.0 / ratio) : 0.0);

        // [A-SHARE] window print (same window, same self-silencing gate).
        // shareFraction = 1 − distinctClasses/fedAvatars (achievable at this
        // bucket); phaseSyncCeiling = the same with phase ignored; the gap is
        // the phase-desync tax. singleClipFraction = C.0's market numerator.
        // Per-frame K is a LOWER bound on a cross-frame (TTL'd) cache hit-rate.
        const double fed          = (double)g_p0FedAvatars;
        const double classesPf    = (double)g_aShareClassSum / frames;
        const double animSetsPf   = (double)g_aShareAnimSetSum / frames;
        const double shareFrac    = 1.0 - (double)g_aShareClassSum   / fed;
        const double syncCeiling  = 1.0 - (double)g_aShareAnimSetSum / fed;
        const double singleFrac   = (double)g_aShareSingleClip / fed;
        fprintf(stdout,
            "[A-SHARE] window=%llu frames  bucket=%.1fms  fedAvatars/frame=%.1f\n"
            "  distinctClasses/frame=%.1f  shareFraction=%.3f\n"
            "  distinctAnimSets/frame=%.1f  phaseSyncCeiling=%.3f  (desyncTax=%.3f)\n"
            "  singleClipFraction=%.3f (C.0)  classSizeHist[1,2,3-4,5-8,9-16,17+]=%llu,%llu,%llu,%llu,%llu,%llu\n"
            "  (globalTime excluded for non-stopping; per-frame = cross-frame lower bound)\n",
            (unsigned long long)g_p0FrameCount, (double)aShareBucketSec() * 1000.0,
            avatarsPerFrame, classesPf, shareFrac, animSetsPf, syncCeiling,
            syncCeiling - shareFrac, singleFrac,
            (unsigned long long)g_aShareHist[0], (unsigned long long)g_aShareHist[1],
            (unsigned long long)g_aShareHist[2], (unsigned long long)g_aShareHist[3],
            (unsigned long long)g_aShareHist[4], (unsigned long long)g_aShareHist[5]);
        fflush(stdout);
    }
    g_p0FeedBytes  = 0;
    g_p0FedAvatars = 0;
    g_p0FrameCount = 0;
    g_aShareClassSum   = 0;
    g_aShareAnimSetSum = 0;
    g_aShareSingleClip = 0;
    for (int i = 0; i < 6; ++i) g_aShareHist[i] = 0;
}

// Run the pose eval ENGINE-SIDE for one avatar's playing-anim feed, in SHADOW.
//
//   feed[feedCount] : ascending-animID-String order (the CONTRACT tie-break order);
//                     iterated in RECEIVED ORDER, no engine-side sort.
//   poseOut[159*8]  : per joint 8 floats — [0..3] qw qx qy qz (rotation),
//                     [4..6] px py pz (position; 0 when hasPos=0), [7] a packed
//                     uint32 (bit0 = hasPos) reinterpreted into the float slot.
//                     Unwritten joints = defaultJointPose (identity quat, hasPos=0).
//   outMeta[4]      : [missCount, missMask(bit i = feed[i] missed registry, i<32),
//                     evaluatedJoints, feedCount].
// Returns missCount (0 = every anim present + evaluated). A registry MISS SKIPS
// that anim (matching nothing) — the Haskell harness self-heals (re-register from
// the playback apAsset) so the next frame compares. A registry HIT is NOT an LRU
// touch (the shadow stays side-effect-free on the registry clock).
uint32_t Renderer_AnimEvalShadow(uint64_t avatarHi, uint64_t avatarLo,
                                 const AnimPlaybackFeed* feed, uint32_t feedCount,
                                 float* poseOut, uint32_t* outMeta) {
    (void)avatarHi; (void)avatarLo;   // avatar key reserved (S1e slot-scratch reuse)
    if (!poseOut) return 0u;

    // Shared eval (with the S1d review follow-ups: -0.0 easeWeight fix + weight
    // carry). Pack the 8-float shadow layout from the EvalPose array (weight is
    // NOT part of the shadow output — the Haskell compare covers rot/pos/hasPos).
    EvalPose poses[kEvalBones];
    uint32_t missMask = 0u, evaluatedJoints = 0u;
    const uint32_t missCount = animEvalPoses(feed, feedCount, poses, &missMask, &evaluatedJoints);
    for (uint32_t j = 0; j < kEvalBones; ++j) {
        const EvalPose& s = poses[j];
        float* o = poseOut + (size_t)j * 8;
        o[0] = s.rw; o[1] = s.rx; o[2] = s.ry; o[3] = s.rz;
        o[4] = s.px; o[5] = s.py; o[6] = s.pz;
        const uint32_t flag = s.hasPos ? 1u : 0u; std::memcpy(&o[7], &flag, 4);
    }
    if (outMeta) {
        outMeta[0] = missCount;
        outMeta[1] = missMask;
        outMeta[2] = evaluatedJoints;
        outMeta[3] = feedCount;
    }
    return missCount;
}

// ================================================================
// S1e — FUSED engine-side eval + solve (the arc PRIZE)
// ================================================================
//
// Renderer_AnimUnitRun replaces the Haskell palette hot path for a FED avatar:
// eval (animEvalPoses, reusing the S1c registry) -> solve (animSolveWorldMats,
// reading the S1b slot's distortions/overrides) -> worldMats into the slot's
// RESERVED block -> reuse the S1a gather transport (Renderer_PaletteUpdateGather:
// setPaletteGatherSrc(getPalettePtr(pid), slot.worldMats) + markPaletteDirty(pid,
// 0, numBones)). A registry MISS (a playing anim not yet registered) yields an
// INCOMPLETE pose, so the run does NOT solve/push — it returns the missMask and the
// Haskell flip site falls back to the full legacy path that frame (its playback
// carries apAsset by-value, so it never misses) + self-heals (re-register).
//
//   feed[feedCount] : ascending-animID-String order (contract). feedCount==0 =>
//                     T-pose / non-animated: all-default poses => the solve reduces
//                     EXACTLY to computeDistortedRestDirect (identity rotation, lp =
//                     override|rest+VP) — bit-identical to the Haskell rest arms.
//   paletteId       : the avatar's split-palette id (dlbSgAvatarPidRef). 0 / unknown
//                     => Renderer_PaletteUpdateGather is a no-op (slot still solved).
//   mirrorOut       : OPTIONAL (nullable) Haskell worldMatsBuf' — if non-null the
//                     solved slot.worldMats is copied here so legacy CPU-side readers
//                     (attachment-rotation packJointMats, restW refill) stay fresh
//                     until they migrate to read the slot directly. Transitional.
//   outMeta[4]      : [missCount, missMask, substantial(0/1), evaluatedJoints].
// Returns missCount (0 = solved + pushed). Render-thread only.
uint32_t Renderer_AnimUnitRun(uint64_t avatarHi, uint64_t avatarLo,
                              const AnimPlaybackFeed* feed, uint32_t feedCount,
                              uint32_t paletteId, float* mirrorOut, uint32_t* outMeta) {
    Renderer_CallerMutationBarrier("Renderer_AnimUnitRun");
    // [P0-ENTROPY] feed-bytes ruler (morphism-P0, default-ON): this recompute is one
    // FED avatar; it transports feedCount playback records across the CPU->engine cut.
    // Accumulate BEFORE the miss early-return — the feed crossed the boundary
    // regardless of whether the solve completed (the miss just defers the solve to the
    // Haskell fallback). p0RulerAccumulate is a 2-integer add; the window print +
    // reset ride the once-per-frame Renderer_AnimUnitFrameBoundary tick.
    p0RulerAccumulate(feedCount);
    // [A-SHARE] E.0 pose-class ruler: same placement rationale — the feed crossed
    // the boundary, so this recompute belongs to a pose-class this frame.
    aShareAccumulate(feed, feedCount);

    // [S2G-SHADOW] arm gate (cached env read). When off, selPtr stays nullptr so the
    // eval is byte-inert and the MaybeRun below is never reached — ship path unchanged.
    const bool s2gArmed = S2G_Shadow_Armed();
    S2GJointSel s2gSel[kEvalBones];

    // [S2G-ES.3c] PROBE-FIRST (Move A). Decide the lane BEFORE the expensive eval so a
    // refusal (=> full CPU solve) is settled before anything consumes the pose. es3c gates
    // OFF when the S2G_Shadow diagnostic is armed (constraint: shadow forces the full lane).
    // The probe folds every accept check + the latch increment (moved out of FeedAvatar).
    //   probe TRUE  + !sample -> MINI lane: full-159 select (sel + missMask) + eval-from-sel
    //                            of the 63-joint closure only + subset solve.
    //   probe TRUE  +  sample -> FULL solve (the oracle reference) + a mini-into-scratch
    //                            eval-from-sel + closure-row memcmp (mini-vs-full, EXACT-0).
    //   probe FALSE / !es3c    -> today's full lane, unchanged.
    const bool prodArmed = S2G_Prod_Armed();
    // authActive == the frame-global "GPU path is live" gate (ready + slot pool usable),
    // constant across all fed avatars this frame. es3c additionally requires it so warm-up /
    // shadow-lever / demoted-pool frames take the UNCHANGED ES.2 path (incl. the shadow feed).
    const bool authActive = prodArmed && S2G_Prod_AuthActive() && Renderer_S2gAuthUsable();
    const bool es3c       = authActive && S2G_Prod_Es3cActive() && !s2gArmed;
    bool probeTrue = false, oracleSample = false;
    if (es3c) probeTrue = S2G_Prod_ProbeAuth(paletteId, &oracleSample);
    if (probeTrue && !g_miniClosureBuilt) buildMiniClosure();   // derive the closure once
    const bool miniLane = probeTrue && !oracleSample && g_miniClosureBuilt;

    EvalPose poses[kEvalBones];
    uint32_t missMask = 0u, evaluatedJoints = 0u, missCount = 0u;
    S2GJointSel s2gProdSel[kEvalBones];
    bool haveProdSel = false;
    if (probeTrue) {
        // Both probe-TRUE lanes need the sel (FeedAvatar + eval-from-sel). SelectOnly is the
        // cheap full-159 winner table AND the miss detector — it REPLACES animEvalPoses as the
        // gate here (both detect the identical miss set; missMask drives the same self-heal).
        missCount = S2G_ProdSelectOnly(feed, feedCount, s2gProdSel, &missMask);
        haveProdSel = true;
        if (missCount == 0u) {
            if (miniLane) animEvalPosesFromSelMini(s2gProdSel, poses);                       // closure poses
            else          animEvalPoses(feed, feedCount, poses, &missMask, &evaluatedJoints); // sampled => full ref
        }
    } else {
        // probe FALSE / !es3c: today's full lane (fills s2gSel for the shadow diagnostic).
        missCount = animEvalPoses(feed, feedCount, poses, &missMask, &evaluatedJoints,
                                  s2gArmed ? s2gSel : nullptr);
    }
    if (missCount > 0u) {
        // Incomplete pose -> DON'T solve/push. Haskell falls back + self-heals.
        if (outMeta) { outMeta[0]=missCount; outMeta[1]=missMask; outMeta[2]=0u; outMeta[3]=evaluatedJoints; }
        return missCount;
    }

    // Slot (insert-or-fetch, node-stable value => &slot.worldMats[0] is a stable
    // gather source until THIS avatar's slot is explicitly freed). Distortions /
    // overrides come from the S1b on-change feed; an unfed slot is zeroed =
    // emptyDistortions (scale delta 0 -> diagonal cvBase/1, offset 0 = rest basis).
    const AnimKey key{ avatarHi, avatarLo };
    AvatarSlot& slot = g_avatarSlots[key];

    // Per-joint override table from the slot's sparse override list (usually empty).
    bool  ovHas[kEvalBones];
    float ovPosT[kEvalBones * 3];
    for (uint32_t i = 0; i < kEvalBones; ++i) ovHas[i] = false;
    for (uint32_t k = 0; k < slot.ovCount; ++k) {
        const int32_t idx = slot.ovIdx[k];
        if (idx < 0 || idx >= (int32_t)kEvalBones) continue;
        ovHas[idx] = true;
        ovPosT[idx*3+0] = slot.ovPos[k*3+0];
        ovPosT[idx*3+1] = slot.ovPos[k*3+1];
        ovPosT[idx*3+2] = slot.ovPos[k*3+2];
    }
    const float* distScales  = slot.distortions;                    // adScales[159*3]
    const float* distOffsets = slot.distortions + kEvalBones * 3u;  // adOffsets[159*3]

    float scrPos[kEvalBones * 3];
    float scrRot[kEvalBones * 4];
    bool substantial;
    if (miniLane) {
        // MINI (§2): solve the 63 closure rows only into slot.worldMats; substantial=1
        // unconditionally (closure-blind false-negatives are the only risk; True is safe —
        // the frameAnimCache gate keeps a held pose from being stomped). Non-closure rows
        // keep their prior bytes (unconsumed on the steady path).
        animSolveWorldMats(poses, distScales, distOffsets, ovHas, ovPosT,
                           slot.worldMats, scrPos, scrRot, g_miniMask);
        substantial = true;
    } else {
        substantial = animSolveWorldMats(poses, distScales, distOffsets, ovHas, ovPosT,
                                         slot.worldMats, scrPos, scrRot);
    }

    // Mark the slot recently-used so the LRU-by-last-fed backstop never evicts a
    // slot whose worldMats is an active gather source (would dangle the src ptr).
    slot.lastFed = ++g_slotFeedClock;

    // Mirror to the Haskell worldMatsBuf' for the <=36-joint attachment readers. MINI: scatter
    // only the closure rows (the 36 leaves ⊂ closure are covered; non-closure rows unread).
    if (mirrorOut) {
        if (miniLane) {
            for (uint32_t j = 0; j < kEvalBones; ++j)
                if (g_miniMask[j])
                    std::memcpy(mirrorOut + (size_t)j * 16, slot.worldMats + (size_t)j * 16,
                                16u * sizeof(float));
        } else {
            std::memcpy(mirrorOut, slot.worldMats, (size_t)kEvalBones * 16u * sizeof(float));
        }
    }

    // [S2G-ES.3c] MINI-VS-FULL oracle (§5). The sampled subset ran the FULL solve into
    // slot.worldMats above; ALSO run the mini eval-from-sel + subset solve into a scratch and
    // memcmp the closure rows. EXACT-0 target — a divergence means eval-from-sel op order
    // drifted vs animEvalPoses; print maxAbsDiff and fail LOUDLY (do NOT silently band it).
    if (es3c && oracleSample && haveProdSel && g_miniClosureBuilt) {
        EvalPose miniPoses[kEvalBones];
        animEvalPosesFromSelMini(s2gProdSel, miniPoses);
        static float miniScratch[kEvalBones * 16];   // render-thread only; large, keep off-stack
        float scrPos2[kEvalBones * 3];
        float scrRot2[kEvalBones * 4];
        animSolveWorldMats(miniPoses, distScales, distOffsets, ovHas, ovPosT,
                           miniScratch, scrPos2, scrRot2, g_miniMask);
        uint32_t mismRows = 0u, rowsCmp = 0u; float maxAbs = 0.0f;
        for (uint32_t j = 0; j < kEvalBones; ++j) {
            if (!g_miniMask[j]) continue;
            ++rowsCmp;
            if (std::memcmp(miniScratch + (size_t)j * 16, slot.worldMats + (size_t)j * 16,
                            16u * sizeof(float)) != 0) {
                ++mismRows;
                for (uint32_t c = 0; c < 16u; ++c) {
                    float d = miniScratch[j*16+c] - slot.worldMats[j*16+c];
                    if (d < 0.0f) d = -d;
                    if (!std::isnan(d) && d > maxAbs) maxAbs = d;
                }
            }
        }
        S2G_Prod_NoteMiniVsFull(mismRows, rowsCmp, maxAbs);
        if (mismRows > 0u) {
            fprintf(stderr, "[S2G-ES3] MINI-VS-FULL DIVERGENCE avatar=%016llx%016llx mismRows=%u/%u "
                            "maxAbs=%.3e — eval-from-sel op order drift; investigate before shipping\n",
                    (unsigned long long)avatarHi, (unsigned long long)avatarLo, mismRows, rowsCmp, (double)maxAbs);
            fflush(stderr);
        }
    }

    // [S2G-SHADOW] morphism P2 (default-off OPENGIRL_S2G_SHADOW): re-run this fed avatar's
    // eval+solve on the GPU compute unit and compare vs the C++ slot.worldMats. Only reached
    // off the flip (es3c requires !s2gArmed => the full lane ran, slot.worldMats is full-159).
    if (s2gArmed) {
        S2G_Shadow_MaybeRun(avatarHi, avatarLo, s2gSel, slot.worldMats,
                            slot.distortions, kSlotDistFloats,
                            slot.ovIdx, slot.ovPos, slot.ovCount);
    }

    // [S2G-ES] PRODUCTION feed. ES.3c: the PROBE already decided accept/refuse before the
    // solve, so feed ONLY probe-TRUE avatars (the accept is guaranteed — single-threaded, the
    // slot cannot vanish between probe and feed). A probe-FALSE avatar stays CPU-authoritative
    // (the full solve ran; the gather src + both-FIF dirty below converge both FIFs).
    // Off the flip (es3c false): today's ES.2 path (SelectOnly + FeedAvatar's internal checks).
    S2G_Prod_NotePetSolved(avatarHi, avatarLo);   // [S2G-PET] witness: reached the feed decision (no-op w/o pets)
    bool s2gAuthFed = false;
    if (es3c) {
        if (probeTrue && haveProdSel) {
            s2gAuthFed = S2G_Prod_FeedAvatar(avatarHi, avatarLo, paletteId, true, s2gProdSel,
                                             slot.worldMats, slot.distortions, kSlotDistFloats,
                                             slot.ovIdx, slot.ovPos, slot.ovCount);
        }
    } else if (prodArmed) {
        // ES.2 / es3c-off (incl. warm-up + shadow-lever): today's SelectOnly + FeedAvatar with
        // its own internal accept checks; authActive is the hoisted frame-global value.
        S2GJointSel s2gProdSel2[kEvalBones];
        if (S2G_ProdSelectOnly(feed, feedCount, s2gProdSel2) == 0u) {
            const bool accepted =
                S2G_Prod_FeedAvatar(avatarHi, avatarLo, paletteId, authActive, s2gProdSel2,
                                    slot.worldMats, slot.distortions, kSlotDistFloats,
                                    slot.ovIdx, slot.ovPos, slot.ovCount);
            s2gAuthFed = accepted && authActive;
        }
    }
    // ALWAYS register the S1a gather transport: gather src = slot.worldMats + a BOTH-FIF
    // full-range dirty mark (cheap CPU map ops). Under the ES.3c flip the dirty is ERASED by
    // updateJointSSBO's Move C for the s2gFed palette in this SAME frame (so a fed/echoed frame
    // nets NO dirty — the GPU owns both FIFs); on a probe-FALSE / non-fed frame the dirty
    // survives and drains the CPU full solve to the other FIF exactly as today. Off the flip
    // this is the unchanged ES.2 both-FIF convergence path.
    if (slot.paletteId != 0 && slot.paletteId != paletteId)
        Renderer_PaletteGatherClear(slot.paletteId);
    slot.paletteId = paletteId;
    Renderer_PaletteUpdateGather(paletteId, slot.worldMats, 0u, kEvalBones);
    if (s2gAuthFed) {
        // GPU-authoritative this frame: mark the palette so updateJointSSBO SKIPS its
        // same-frame CPU transpose-gather staging write (the batched dispatch writes
        // device[_currentFrame]'s slot col-major). Under the flip this ALSO drives Move C's
        // dirty-erase. Per-frame, never sticky.
        Renderer_S2gMarkFedPalette(paletteId);
    }

    if (outMeta) { outMeta[0]=0u; outMeta[1]=0u; outMeta[2]=substantial?1u:0u; outMeta[3]=evaluatedJoints; }
    return 0u;
}

// Solve-oracle sibling: eval + solve with EXPLICITLY-PASSED distortions/overrides
// (NOT the live slot) into a caller buffer, no push, no slot mutation. The Haskell
// oracle passes the SAME distortions'/overrides' its legacy reference solve uses,
// so a bit-compare of outWorldMats vs the Haskell computeAndPokeWorldMatrices output
// measures PURE eval+solve float-bit-exactness — decoupled from S1b feed lag (that
// is the separate S1b slot oracle's concern). distFloatCount<954 => zero distortions.
//   outWorldMats[159*16] row-major; outMeta[4] = [missCount, missMask, substantial,
//   evaluatedJoints]. Returns missCount.
uint32_t Renderer_AnimUnitSolveOracle(const AnimPlaybackFeed* feed, uint32_t feedCount,
                                      const float* distortions, uint32_t distFloatCount,
                                      const int32_t* ovIdx, const float* ovPos, uint32_t ovCount,
                                      float* outWorldMats, uint32_t* outMeta) {
    if (!outWorldMats) return 0u;
    EvalPose poses[kEvalBones];
    uint32_t missMask = 0u, evaluatedJoints = 0u;
    const uint32_t missCount = animEvalPoses(feed, feedCount, poses, &missMask, &evaluatedJoints);

    static const float zeroDist[kEvalBones * 3] = {};
    const float* distScales;
    const float* distOffsets;
    if (distortions && distFloatCount >= kEvalBones * 3u * 2u) {
        distScales  = distortions;
        distOffsets = distortions + kEvalBones * 3u;
    } else {
        distScales = zeroDist; distOffsets = zeroDist;
    }

    bool  ovHas[kEvalBones];
    float ovPosT[kEvalBones * 3];
    for (uint32_t i = 0; i < kEvalBones; ++i) ovHas[i] = false;
    for (uint32_t k = 0; k < ovCount; ++k) {
        const int32_t idx = ovIdx ? ovIdx[k] : -1;
        if (idx < 0 || idx >= (int32_t)kEvalBones) continue;
        ovHas[idx] = true;
        if (ovPos) {
            ovPosT[idx*3+0] = ovPos[k*3+0];
            ovPosT[idx*3+1] = ovPos[k*3+1];
            ovPosT[idx*3+2] = ovPos[k*3+2];
        }
    }

    float scrPos[kEvalBones * 3];
    float scrRot[kEvalBones * 4];
    const bool substantial =
        animSolveWorldMats(poses, distScales, distOffsets, ovHas, ovPosT,
                           outWorldMats, scrPos, scrRot);
    if (outMeta) { outMeta[0]=missCount; outMeta[1]=missMask; outMeta[2]=substantial?1u:0u; outMeta[3]=evaluatedJoints; }
    return missCount;
}

// ================================================================
// PALSOLVE-MT — per-avatar palette eval+solve island (T1)
// ================================================================
//
// The Phase-C `forM_ skinWork -> Renderer_AnimUnitRun` loop runs the per-avatar CPU
// eval+solve+select ONE avatar at a time on the render thread. This batch driver runs
// the SAME work as the proven PASS-A/B/C job island (draw_builder.cpp skBuildSlot
// template): PASS A serial (probe + slot fetch = any map mutation), PASS B threaded
// (`job_parallel_for` — pure POD select+eval+solve into each avatar's DISJOINT slot),
// barrier, PASS C serial (S2G feed input-copy + gather push + outMeta).
//
// WHY hazard is LOW (vs the skinned build it clones): each avatar writes ONLY its own
// node-stable `slot.worldMats` + its own off-heap `mirrorOut`; there is NO shared output
// vector, NO push_back, NO ordering-dependent consumer. The math is byte-identical
// regardless of thread count N — N tunes throughput only, never correctness (the
// [PALSOLVE-MT] oracle proves it). Registry / skeleton tables are read-only (const)
// during the parallel region (`animEvalPoses`/`S2G_ProdSelectOnly` do a read-only
// registry `find()` — "NOT an LRU touch", :561), so no table mutates under the fan-out.
//
// `Renderer_AnimUnitRun` STAYS INTACT: it is the `OPENGIRL_PALSOLVE_MT=0` opt-out (the
// serial fallback loop below is a byte-identical per-avatar replay of it) AND the
// per-avatar miss-fallback path.

namespace {

// --- flag resolvers (cached env, resolved once + logged) ---

// OPENGIRL_PALSOLVE_MT — DEFAULT-ON opt-out (HARD RULE). "0" => the exact per-avatar
// serial Renderer_AnimUnitRun loop (byte-identical to today).
inline bool palSolveMtEnabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_PALSOLVE_MT");
        return !(e && e[0] == '0' && e[1] == '\0');
    }();
    return on;
}

// OPENGIRL_PALSOLVE_THREADS — fan-out THRESHOLD (opt-OUT tuning knob, not a feature
// gate): the minimum fed-avatar count to fan out. Unset => 24 (design §2.2; the per-
// avatar eval+solve is ~tens of µs, well above the pool dispatch overhead, so a much
// lower threshold than job_system's generic count<64 cutoff is right here). <=0 => never
// fan out (serial). N.B. job_parallel_for's own serial cutoff is passed = this threshold
// so the island actually parallelizes at the target ~50-avatar crowd (below the built-in 64).
inline uint32_t palSolveThreadThreshold() {
    static const uint32_t t = [] {
        const char* e = og_getenv("OPENGIRL_PALSOLVE_THREADS");
        if (e && *e) { long v = atol(e); return v <= 0 ? 0x7fffffffu : (uint32_t)v; }
        return 24u;
    }();
    return t;
}

// OPENGIRL_PALSOLVE_MT_ORACLE — opt-IN diagnostic (default-OFF, delete-when-done class):
// serial-vs-threaded worldMats compare on a sampled subset => N-invariance proof.
inline bool palSolveMtOracle() {
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_PALSOLVE_MT_ORACLE"); return e && e[0] == '1'; }();
    return on;
}

// OPENGIRL_PALSOLVE_MT_NEGCTL — opt-IN throwaway liveness: corrupt the oracle's serial
// recompute by one float pre-compare so the comparator MUST fire (driftN>0). Proves a
// green oracle is a LIVE oracle, not a dead one. Perturbs the ORACLE SCRATCH (not the
// live slot) so it never touches a rendered palette.
inline bool palSolveMtNegctl() {
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_PALSOLVE_MT_NEGCTL"); return e && e[0] == '1'; }();
    return on;
}

// Admission-slice ceiling, below the S2G per-frame 128-feed capacity. PASS A probes
// before PASS C consumes capacity: widening that prefix can ACCEPT a mini solve
// whose feed is then refused, leaving incomplete rows on the CPU-authoritative
// path. PALFRAME bounds each complete slice by remaining capacity. PALSKIN waives
// the ceiling ONLY for a proven saturated, disjoint, full-CPU remainder.
constexpr uint32_t kPalSolveMtSafeCap = 120u;

// C2 is default-on. =0 preserves the exact historical >120 serial fallback.
inline bool palFrameChunkEnabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_PALFRAME_CHUNK");
        return !(e && e[0] == '0' && e[1] == '\0');
    }();
    return on;
}

// Harness-only width reducer. It may exercise complete multi-slice ordering on
// today's <=120 captures, but can never widen the production safety ceiling.
inline uint32_t palFrameChunkRows() {
    static const uint32_t rows = [] {
        const char* e = og_getenv("OPENGIRL_PALFRAME_CHUNK_ROWS");
        if (!e || !*e) return kPalSolveMtSafeCap;
        char* end = nullptr;
        const unsigned long v = std::strtoul(e, &end, 10);
        if (end == e || *end != '\0' || v < 1ul || v > (unsigned long)kPalSolveMtSafeCap)
            return kPalSolveMtSafeCap;
        return (uint32_t)v;
    }();
    return rows;
}

inline bool palFrameRejectNegctl() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_PALFRAME_REJECT_NEGCTL");
        return e && e[0] == '1' && e[1] == '\0';
    }();
    return on;
}

// PALSKIN C2 continuation: the bounded admission prefix stays unchanged. Once
// the feed is full, coalesce its CPU remainder into one FREE dispatch. =0 is the
// exact pre-rung PALFRAME plan; PALFRAME_CHUNK=0 still restores the old cliff.
inline bool palSkinWideEnabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_PALSKIN");
        return !(e && e[0] == '0' && e[1] == '\0');
    }();
    return on;
}

inline bool palSkinNegctl() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_PALSKIN_NEGCTL");
        return e && e[0] == '1' && e[1] == '\0';
    }();
    return on;
}

inline uint64_t palSkinOracleEvery() {
    // Oracle default-OFF (perf arc; diagnostics-default-off law). 0 disables via the
    // `every != 0u` guard at the call site; force >0 at gate time for byte-identity.
    static const uint64_t every = [] {
        const char* e = og_getenv("OPENGIRL_PALSKIN_ORACLE_EVERY");
        if (!e || !*e) return uint64_t{0};
        char* end = nullptr;
        const unsigned long v = std::strtoul(e, &end, 10);
        return end != e && *end == '\0' && e[0] != '-' ? uint64_t{v} : uint64_t{0};
    }();
    return palSkinNegctl() ? 1u : every; // a disarmed cadence cannot hide a negctl
}

// PALSOLVE-C3 (2026-09-04) — PASS C de-serialization. DEFAULT-ON opt-out (HARD RULE):
// OPENGIRL_PALSOLVE_C3=0 runs the exact pre-split serial PASS C loop (kept verbatim below).
// ON: PASS C becomes C1 (serial, ascending i: lastFed clock + mini-vs-full NOTE + feed
// RESERVE + reject recovery) -> C2 (job_parallel_for: payload FILL into disjoint reserved
// fed-table entries) -> C3 (serial, ascending i: gather registration + fed-mark + outMeta).
// The ES.3c mini-vs-full oracle solve for the sampled subset moves into the PASS-B worker
// (per-call stack scratch instead of the render-thread static); its NOTE / print stay
// serial in C1 in the original order.
inline bool palSolveC3Enabled() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_PALSOLVE_C3");
        return !(e && e[0] == '0' && e[1] == '\0');
    }();
    return on;
}

// OPENGIRL_PALSOLVE_C3_ORACLE — opt-IN diagnostic (default-OFF, delete-when-done class,
// same shape as PALSOLVE_MT_ORACLE): on a 1/EVERY cadence, <=4 filled avatars are re-filled
// serially into scratch and byte-compared against the parallel-filled entry.
inline bool palSolveC3Oracle() {
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_PALSOLVE_C3_ORACLE"); return e && e[0] == '1'; }();
    return on;
}

// OPENGIRL_PALSOLVE_C3_NEGCTL — opt-IN throwaway liveness: flip one byte of the oracle's
// SCRATCH re-fill so the comparator MUST fire (driftN>0). Never touches a live entry.
inline bool palSolveC3Negctl() {
    static const bool on = [] { const char* e = og_getenv("OPENGIRL_PALSOLVE_C3_NEGCTL"); return e && e[0] == '1'; }();
    return on;
}

// Per-avatar candidate: inputs snapshotted serially (PASS A), math outputs written by the
// worker (PASS B), consumed serially (PASS C). One entry per fed avatar; disjoint by index.
struct AUnitCand {
    // --- snapshot inputs (PASS A, serial) ---
    uint64_t hi, lo;
    uint32_t paletteId;
    const AnimPlaybackFeed* feed;
    uint32_t feedCount;
    float*   mirrorOut;               // per-avatar off-heap, disjoint, may be null
    AvatarSlot* slot;                 // node-stable pointer (unordered_map: refs survive rehash)
    // lane decision (frozen in PASS A; s2gArmed excluded — batch falls back to serial when armed)
    bool es3c;
    bool probeTrue;
    bool oracleSample;
    bool miniLane;
    bool prodArmed;
    bool authActive;
    // --- worker outputs (PASS B) ---
    uint32_t missCount;
    uint32_t missMask;
    uint32_t evaluatedJoints;
    bool     substantial;
    bool     haveSel;                 // c.sel valid for the PASS-C S2G feed
    S2GJointSel sel[kEvalBones];      // the ES.0 winner table (fed into S2G_Prod_FeedAvatar)
    // --- PALSOLVE-C3: C1 outputs consumed by C2 (fill) / C3 (gather) ---
    int32_t  fedIdx;                  // reserved fed-table index, -1 == not fed this frame
    void*    fedSlot;                 // opaque FedAvatar* resolved on the render thread after C1
    bool     s2gAuthFed;
    // --- PALSOLVE-C3: ES.3c mini-vs-full compare, computed in PASS B (was serial PASS C) ---
    bool     miniCmpValid;
    uint32_t miniMismRows;
    uint32_t miniRowsCmp;
    float    miniMaxAbs;
};

std::vector<AUnitCand> g_aunitCands;  // reused per frame (render-thread only)

// --- Amdahl micro-timers (render-thread only; += per batch, reset on getter read) ---
double g_palSolveMathMs   = 0.0;      // PASS B wall (parallel select+eval+solve)
double g_palSolveCopyMs   = 0.0;      // PASS C S2G FeedAvatar input copy (~10 KB/avatar)
double g_palSolveGatherMs = 0.0;      // PASS C gather-push + fed-mark
uint32_t g_palSolveBatchAvatars = 0;  // last batch's avatar count

inline double aunitMs(std::chrono::steady_clock::time_point a,
                      std::chrono::steady_clock::time_point b) {
    return std::chrono::duration<double, std::milli>(b - a).count();
}

// ===================== [FGPRICE] first-gate movable-prefix price =====================
// DIAGNOSTIC ONLY, default-OFF (opt-in: OPENGIRL_FIRSTGATE_PRICE=1). Arc intervention #3
// W1 PRICE step. Prices, per Renderer_AnimUnitRunBatch call, how much of the anim/skinning
// payload is a MOVABLE PREFIX that could be late-committed (run before the first-gate
// barrier so it overlaps the in-flight engine body) vs work bound to the gate ordering:
//   movable-prefix candidate = PASS A (probe + slot map insert/fetch; anim-local state)
//                            + PASS B (threaded eval/solve into disjoint per-avatar slots)
//   gate-bound commit        = PASS C (S2G feed reserve/fill + palette gather; the engine
//                                      body reads these -> PIN_SEQ ordered publication)
// It co-measures, at the SAME site, the barrier wait actually paid here (the completion
// deficit realized at AnimUnitRunBatch; ~0 when an earlier barrier already joined the
// engine body) and bounds the realizable overlap by min(prefix, deficit) per the review's
// ideal-overlap bound (min(x, max(0,E-P))). Writes a per-call CSV
// (OPENGIRL_FIRSTGATE_PRICE_CSV, default firstgate_price.csv in cwd) + a rolling [FGPRICE]
// summary. NO behavior change: the clock reads mirror the always-on Amdahl timers; only
// accumulation/logging is gated. See _STEADY_STATE_CPU_ULTRA_REVIEW_RESULT_2026-09-06 s162/s204.
static bool fgPriceOn() {
    static const bool on = [] {
        const char* e = og_getenv("OPENGIRL_FIRSTGATE_PRICE");
        return e && e[0] && !(e[0] == '0' && e[1] == '\0');
    }();
    return on;
}
static double   g_fgFrameA = 0.0, g_fgFrameB = 0.0, g_fgFrameC = 0.0;  // per-call accum
static FILE*    g_fgCsv = nullptr;
static bool     g_fgCsvTried = false;
static uint64_t g_fgCalls = 0, g_fgWaitCalls = 0;
static double   g_fgSumWait = 0.0, g_fgSumA = 0.0, g_fgSumB = 0.0, g_fgSumC = 0.0;
static double   g_fgSumOverlapB = 0.0, g_fgSumOverlapAB = 0.0;
static uint64_t g_fgSumAvatars = 0;

static void fgPriceLogRow(uint32_t frameIdx, uint32_t count, double waitMs,
                          double aMs, double bMs, double cMs) {
    const double prefixAB = aMs + bMs;
    const double prefixB  = bMs;
    const double ovAB = (prefixAB < waitMs ? prefixAB : waitMs);
    const double ovB  = (prefixB  < waitMs ? prefixB  : waitMs);
    ++g_fgCalls;
    if (waitMs > 0.05) ++g_fgWaitCalls;   // this site actually paid the first-gate wait
    g_fgSumWait += waitMs; g_fgSumA += aMs; g_fgSumB += bMs; g_fgSumC += cMs;
    g_fgSumOverlapAB += ovAB; g_fgSumOverlapB += ovB; g_fgSumAvatars += count;

    if (!g_fgCsvTried) {
        g_fgCsvTried = true;
        const char* p = og_getenv("OPENGIRL_FIRSTGATE_PRICE_CSV");
        g_fgCsv = fopen(p && p[0] ? p : "firstgate_price.csv", "w");
        if (g_fgCsv) {
            fprintf(g_fgCsv, "frame,avatars,barrierWaitMs,passAMs,passBMs,passCMs,"
                             "prefixABMs,prefixBMs,overlapABMs,overlapBMs\n");
        }
    }
    if (g_fgCsv) {
        fprintf(g_fgCsv, "%u,%u,%.4f,%.4f,%.4f,%.4f,%.4f,%.4f,%.4f,%.4f\n",
                frameIdx, count, waitMs, aMs, bMs, cMs, prefixAB, prefixB, ovAB, ovB);
        if ((g_fgCalls % 120ull) == 0ull) fflush(g_fgCsv);
    }
    if ((g_fgCalls % 120ull) == 0ull) {
        const double n = (double)g_fgCalls;
        fprintf(stdout,
            "[FGPRICE] calls=%llu waitCalls=%llu (%.1f%%) avgAv=%.1f | meanWait=%.3f "
            "meanA=%.3f meanB=%.3f meanC=%.3f | meanPrefixAB=%.3f meanOverlapAB=%.3f "
            "meanOverlapB=%.3f | perAvPrefixAB=%.4f\n",
            (unsigned long long)g_fgCalls, (unsigned long long)g_fgWaitCalls,
            100.0 * (double)g_fgWaitCalls / n, (double)g_fgSumAvatars / n,
            g_fgSumWait / n, g_fgSumA / n, g_fgSumB / n, g_fgSumC / n,
            (g_fgSumA + g_fgSumB) / n, g_fgSumOverlapAB / n, g_fgSumOverlapB / n,
            g_fgSumAvatars ? (g_fgSumA + g_fgSumB) / (double)g_fgSumAvatars : 0.0);
        fflush(stdout);
    }
}

// --- [PALSOLVE-MT] oracle window (mod-120 heartbeat + immediate DRIFT) ---
uint64_t g_palSolveMtCall      = 0;   // batch-driver invocations (== frames on the MT path)
uint64_t g_palSolveMtCmp       = 0;   // avatars compared this window
uint64_t g_palSolveMtDriftN    = 0;   // avatars with any mismatching worldMats float this window
double   g_palSolveMtMaxAbs    = 0.0; // max |Δ| this window
// [S2G-PET] pet coverage, kept apart from cmp/driftN/maxAbsDiff: watched owners compared this
// window (inside the sampled subset or beyond it) and those with any mismatching float.
uint64_t g_palSolveMtPetCmp    = 0;
uint64_t g_palSolveMtPetDriftN = 0;
float    g_aunitOracleScratch[kEvalBones * 16];   // render-thread only; large, off-stack

// --- [PALSOLVE-C3] oracle window (mod-120 heartbeat + immediate DRIFT) ---
uint64_t g_palSolveC3Call   = 0;      // C3-path batch invocations
uint64_t g_palSolveC3Cmp    = 0;      // filled entries compared this window
uint64_t g_palSolveC3DriftN = 0;      // entries with any mismatching payload byte this window
uint64_t g_palSolveC3Fills  = 0;      // parallel fills issued (process-lifetime, for the resolve line)

// C2 telemetry is render-thread-only and process-lifetime monotonic. The direct
// reject/recovery pair is a correctness alarm, not merely performance context.
uint64_t g_palFrameCalls                = 0;
uint64_t g_palFrameCliffFrames          = 0;
uint64_t g_palFrameChunkedFrames        = 0;
uint64_t g_palFrameSubBatches           = 0;
uint64_t g_palFrameCapacityTails        = 0;
uint64_t g_palFrameCapFullCpuAvatars    = 0;
uint64_t g_palFrameLegacySerialOvercap  = 0;
uint64_t g_palFrameProbeFeedRejects     = 0;
uint64_t g_palFrameFullRecoveries       = 0;
uint32_t g_palFrameInputHighWater       = 0;
uint32_t g_palFrameMaxSubBatches        = 0;
bool     g_palFrameRejectNegctlConsumed = false;

// PASS B worker body for ONE candidate i. THREAD-SAFE by construction: reads registry /
// skeleton tables const (frozen for the frame), reads ONLY this avatar's own slot, writes
// ONLY this avatar's disjoint slot.worldMats + its own off-heap mirrorOut + local scratch.
// No map insert, no cache mutation, no Vulkan, no GHC heap. Honors job_system.h:26-33.
void aunitSolveCandidate(AUnitCand& c) {

    // Per-avatar scratch (stack-local => disjoint per worker call; mirrors the serial body).
    S2GJointSel selScratch[kEvalBones];
    EvalPose    poses[kEvalBones];
    uint32_t missMask = 0u, evaluatedJoints = 0u, missCount = 0u;
    bool haveSel = false;

    // EVAL (the miss detector doubles as the select-table producer on the probe-TRUE lane).
    if (c.probeTrue) {
        missCount = S2G_ProdSelectOnly(c.feed, c.feedCount, selScratch, &missMask);
        haveSel = true;
        if (missCount == 0u) {
            if (c.miniLane) animEvalPosesFromSelMini(selScratch, poses);                       // closure poses
            else            animEvalPoses(c.feed, c.feedCount, poses, &missMask, &evaluatedJoints);  // sampled => full ref
        }
    } else {
        // probe-FALSE / !es3c: today's full lane (s2gArmed shadow path excluded here — the
        // batch driver runs the SERIAL Renderer_AnimUnitRun loop whenever S2G_Shadow_Armed()).
        missCount = animEvalPoses(c.feed, c.feedCount, poses, &missMask, &evaluatedJoints, nullptr);
    }

    if (missCount > 0u) {
        // Incomplete pose -> DON'T solve/push. PASS C writes the miss outMeta; Haskell
        // falls back + self-heals (exactly as the serial miss early-return).
        c.missCount = missCount; c.missMask = missMask;
        c.substantial = false; c.evaluatedJoints = evaluatedJoints; c.haveSel = false;
        return;
    }

    // ES.2 feed lane (prodArmed && !es3c) needs its OWN select table (the serial path
    // recomputes SelectOnly at the feed site, :1445). Compute it here so the select work
    // stays off the render thread. es3c && !probeTrue (refused) never feeds -> no sel needed.
    if (!c.es3c && c.prodArmed && !haveSel) {
        uint32_t sm = 0u;
        if (S2G_ProdSelectOnly(c.feed, c.feedCount, selScratch, &sm) == 0u) haveSel = true;
    }

    AvatarSlot& slot = *c.slot;

    // Per-joint override table from this avatar's OWN slot (const read; disjoint).
    bool  ovHas[kEvalBones];
    float ovPosT[kEvalBones * 3];
    for (uint32_t j = 0; j < kEvalBones; ++j) ovHas[j] = false;
    for (uint32_t k = 0; k < slot.ovCount; ++k) {
        const int32_t idx = slot.ovIdx[k];
        if (idx < 0 || idx >= (int32_t)kEvalBones) continue;
        ovHas[idx] = true;
        ovPosT[idx*3+0] = slot.ovPos[k*3+0];
        ovPosT[idx*3+1] = slot.ovPos[k*3+1];
        ovPosT[idx*3+2] = slot.ovPos[k*3+2];
    }
    const float* distScales  = slot.distortions;
    const float* distOffsets = slot.distortions + kEvalBones * 3u;

    float scrPos[kEvalBones * 3];
    float scrRot[kEvalBones * 4];
    bool substantial;
    if (c.miniLane) {
        // MINI: closure rows only into slot.worldMats; substantial=1 unconditionally (as :1362).
        animSolveWorldMats(poses, distScales, distOffsets, ovHas, ovPosT,
                           slot.worldMats, scrPos, scrRot, g_miniMask);
        substantial = true;
    } else {
        substantial = animSolveWorldMats(poses, distScales, distOffsets, ovHas, ovPosT,
                                         slot.worldMats, scrPos, scrRot);
    }

    // Mirror to the Haskell worldMatsBuf' (disjoint per-avatar off-heap). MINI scatters the
    // closure rows only (the <=36 attachment leaves are a closure subset); full copies all.
    if (c.mirrorOut) {
        if (c.miniLane) {
            for (uint32_t j = 0; j < kEvalBones; ++j)
                if (g_miniMask[j])
                    std::memcpy(c.mirrorOut + (size_t)j * 16, slot.worldMats + (size_t)j * 16,
                                16u * sizeof(float));
        } else {
            std::memcpy(c.mirrorOut, slot.worldMats, (size_t)kEvalBones * 16u * sizeof(float));
        }
    }

    // PALSOLVE-C3: the [S2G-ES.3c] MINI-VS-FULL compare for the sampled subset, hoisted
    // from the serial PASS C into this worker. SAME inputs (selScratch == the c.sel PASS C
    // read; the slot's distortions/overrides; slot.worldMats = the FULL solve just written
    // above by THIS call), SAME math, SAME closure-row memcmp — only the scratch moved from
    // the render-thread static onto this call's stack, and only the NOTE/print stay serial
    // (C1, ascending i). Off the flag this block is skipped and the verbatim serial PASS C
    // body runs its own compare (miniCmpValid stays false).
    c.miniCmpValid = false;
    if (palSolveC3Enabled() && c.es3c && c.oracleSample && haveSel && g_miniClosureBuilt) {
        EvalPose miniPoses[kEvalBones];
        animEvalPosesFromSelMini(selScratch, miniPoses);
        float miniScratch[kEvalBones * 16];
        float scrPos2[kEvalBones * 3];
        float scrRot2[kEvalBones * 4];
        animSolveWorldMats(miniPoses, distScales, distOffsets, ovHas, ovPosT,
                           miniScratch, scrPos2, scrRot2, g_miniMask);
        uint32_t mismRows = 0u, rowsCmp = 0u; float maxAbs = 0.0f;
        for (uint32_t j = 0; j < kEvalBones; ++j) {
            if (!g_miniMask[j]) continue;
            ++rowsCmp;
            if (std::memcmp(miniScratch + (size_t)j * 16, slot.worldMats + (size_t)j * 16,
                            16u * sizeof(float)) != 0) {
                ++mismRows;
                for (uint32_t col = 0; col < 16u; ++col) {
                    float d = miniScratch[j*16+col] - slot.worldMats[j*16+col];
                    if (d < 0.0f) d = -d;
                    if (!std::isnan(d) && d > maxAbs) maxAbs = d;
                }
            }
        }
        c.miniCmpValid = true;
        c.miniMismRows = mismRows; c.miniRowsCmp = rowsCmp; c.miniMaxAbs = maxAbs;
    }

    c.missCount = 0u; c.missMask = 0u;
    c.substantial = substantial; c.evaluatedJoints = evaluatedJoints;
    c.haveSel = haveSel;
    if (haveSel) std::memcpy(c.sel, selScratch, sizeof(S2GJointSel) * kEvalBones);
}

void aunitSolveSlot(size_t i) { aunitSolveCandidate(g_aunitCands[i]); }

// PIN_RENDER: validate the wider domain BEFORE rulers, probes, or slot inserts.
// Production inputs are one row per avatar with render-owned mirrors. This guard
// also refuses accidental duplicate avatars / overlapping mirrors at the FFI edge.
bool palSkinDisjoint(const AnimUnitFeed* items, uint32_t count) {
    static std::vector<AnimKey> keys;
    static std::vector<PalSkinWriteRange> ranges;
    keys.clear(); ranges.clear();
    for (uint32_t i = 0; i < count; ++i) {
        const auto& it = items[i];
        keys.push_back({it.avatarHi, it.avatarLo});
        if (!PalSkin_AddRange(ranges, it.mirrorOut, kEvalBones * 16u * sizeof(float)))
            return false;
        const auto slot = g_avatarSlots.find(keys.back());
        if (slot != g_avatarSlots.end()
            && !PalSkin_AddRange(ranges, slot->second.worldMats, sizeof(slot->second.worldMats)))
            return false;
    }
    std::sort(keys.begin(), keys.end(), [](const AnimKey& a, const AnimKey& b) {
        return a.hi < b.hi || (a.hi == b.hi && a.lo < b.lo);
    });
    for (size_t i = 1; i < keys.size(); ++i)
        if (keys[i].hi == keys[i-1].hi && keys[i].lo == keys[i-1].lo) return false;
    return PalSkin_DisjointRanges(ranges);
}

// PIN_RENDER capture/replay/compare. Only a wider full-CPU pass uses this arena.
// Deep-copy every mutable solve destination BEFORE workers run. Immutable feed,
// registry and skeleton bytes remain borrowed until the blocking call returns.
struct PalSkinReference {
    AUnitCand cand;
    AvatarSlot slot;
    float mirror[kEvalBones * 16];
};
static_assert(std::is_trivially_copyable<AUnitCand>::value, "candidate must remain POD");
static_assert(std::is_trivially_copyable<AvatarSlot>::value, "oracle requires a deep value copy");
std::vector<PalSkinReference> g_palSkinReference;
uint64_t g_palSkinPasses = 0, g_palSkinRows = 0, g_palSkinOverCap = 0;
uint64_t g_palSkinChunks = 0, g_palSkinWorkerChunks = 0, g_palSkinRefused = 0;
uint64_t g_palSkinCmp = 0, g_palSkinMism = 0, g_palSkinSolved = 0, g_palSkinMiss = 0;

void palSkinCapture(uint32_t count) {
    g_palSkinReference.resize(count); // all pointer binding happens AFTER resize
    for (uint32_t i = 0; i < count; ++i) {
        const AUnitCand& c = g_aunitCands[i];
        auto& r = g_palSkinReference[i];
        r.cand = c;
        r.slot = *c.slot;
        r.cand.slot = &r.slot;
        if (c.mirrorOut) std::memcpy(r.mirror, c.mirrorOut, sizeof(r.mirror));
        r.cand.mirrorOut = c.mirrorOut ? r.mirror : nullptr;
    }
}

void palSkinCompare(uint32_t count, const uint32_t* outMeta, uint32_t totalMiss) {
    uint64_t mism = 0, matrixBytes = 0, mirrorBytes = 0;
    uint32_t expectedMiss = 0, solved = 0, missed = 0;
    for (uint32_t i = 0; i < count; ++i) {
        auto& r = g_palSkinReference[i];
        // Same production math, a genuinely separate serial scheduling arm;
        // cloned outputs isolate races, mirror offsets, and missed-row retention.
        aunitSolveCandidate(r.cand);
        const auto& c = g_aunitCands[i];
        expectedMiss += r.cand.missCount;
        if (r.cand.missCount) ++missed; else ++solved;
        uint32_t refMeta[4] = {r.cand.missCount, r.cand.missMask,
            r.cand.substantial ? 1u : 0u, r.cand.evaluatedJoints};
        const uint32_t actualMeta[4] = {c.missCount, c.missMask,
            c.substantial ? 1u : 0u, c.evaluatedJoints};
        // Perturb ONLY reference bytes, including all-miss / rest-only inputs.
        // One bit is guaranteed to differ; no float addition can round it away.
        if (palSkinNegctl() && i == 0u) refMeta[0] ^= 1u;
        mism += PalSkin_MismatchBytes(refMeta, actualMeta, sizeof(refMeta));
        if (outMeta)
            mism += PalSkin_MismatchBytes(refMeta, outMeta + size_t{i} * 4u, sizeof(refMeta));
        mism += PalSkin_MismatchBytes(r.slot.worldMats, c.slot->worldMats, sizeof(r.slot.worldMats));
        matrixBytes += sizeof(r.slot.worldMats);
        if (c.mirrorOut) {
            mism += PalSkin_MismatchBytes(r.mirror, c.mirrorOut, sizeof(r.mirror));
            mirrorBytes += sizeof(r.mirror);
        }
    }
    mism += PalSkin_MismatchBytes(&expectedMiss, &totalMiss, sizeof(totalMiss));
    g_palSkinCmp += count; g_palSkinMism += mism;
    g_palSkinSolved += solved; g_palSkinMiss += missed;
    char line[512];
    std::snprintf(line, sizeof(line),
        "[PALSKIN-ORACLE] %s pass=%llu rows=%u solved=%u miss=%u matrixBytes=%llu "
        "mirrorBytes=%llu cmp=%llu mism=%llu negctl=%d EPS=0\n",
        mism ? "DRIFT" : "OK", (unsigned long long)g_palSkinPasses, count, solved, missed,
        (unsigned long long)matrixBytes, (unsigned long long)mirrorBytes,
        (unsigned long long)g_palSkinCmp, (unsigned long long)mism, palSkinNegctl() ? 1 : 0);
    std::fputs(line, stdout); std::fflush(stdout);
    if (mism) { std::fputs(line, stderr); std::fflush(stderr); }
}

// [PALSOLVE-MT] oracle recompute: re-run the SAME eval+solve the worker ran for cand c,
// SERIALLY into scratchWorld, and count worldMats floats that differ from the threaded
// slot output (0 => byte-exact => N-invariant). Because inputs are frozen and the code is
// identical, a non-zero drift means a genuine data race (shared scratch, torn slot pointer,
// registry mutation mid-parallel). Returns mismatching float count; sets *maxAbsOut.
uint32_t aunitOracleRecompute(const AUnitCand& c, float* scratchWorld, double* maxAbsOut) {
    S2GJointSel sel[kEvalBones];
    EvalPose    poses[kEvalBones];
    uint32_t mm = 0u, ej = 0u, mc = 0u;
    if (c.probeTrue) {
        mc = S2G_ProdSelectOnly(c.feed, c.feedCount, sel, &mm);
        if (mc == 0u) {
            if (c.miniLane) animEvalPosesFromSelMini(sel, poses);
            else            animEvalPoses(c.feed, c.feedCount, poses, &mm, &ej);
        }
    } else {
        mc = animEvalPoses(c.feed, c.feedCount, poses, &mm, &ej);
    }
    if (mc > 0u) { if (maxAbsOut) *maxAbsOut = 0.0; return 0u; }   // oracle only samples non-miss

    const AvatarSlot& slot = *c.slot;
    bool  ovHas[kEvalBones];
    float ovPosT[kEvalBones * 3];
    for (uint32_t j = 0; j < kEvalBones; ++j) ovHas[j] = false;
    for (uint32_t k = 0; k < slot.ovCount; ++k) {
        const int32_t idx = slot.ovIdx[k];
        if (idx < 0 || idx >= (int32_t)kEvalBones) continue;
        ovHas[idx] = true;
        ovPosT[idx*3+0] = slot.ovPos[k*3+0];
        ovPosT[idx*3+1] = slot.ovPos[k*3+1];
        ovPosT[idx*3+2] = slot.ovPos[k*3+2];
    }
    const float* ds  = slot.distortions;
    const float* dof = slot.distortions + kEvalBones * 3u;
    float sp[kEvalBones * 3], sr[kEvalBones * 4];
    if (c.miniLane) animSolveWorldMats(poses, ds, dof, ovHas, ovPosT, scratchWorld, sp, sr, g_miniMask);
    else            animSolveWorldMats(poses, ds, dof, ovHas, ovPosT, scratchWorld, sp, sr);

    // NEGCTL: perturb the serial recompute by one float so the compare MUST fire (liveness).
    if (palSolveMtNegctl()) scratchWorld[0] += 1.0f;

    uint32_t mismatch = 0u; double maxAbs = 0.0;
    for (uint32_t j = 0; j < kEvalBones; ++j) {
        if (c.miniLane && !g_miniMask[j]) continue;              // mini wrote only closure rows
        for (uint32_t col = 0; col < 16u; ++col) {
            const float a = scratchWorld[j*16+col];
            const float b = slot.worldMats[j*16+col];
            if (std::memcmp(&a, &b, 4) != 0) {                    // EXACT-0 target (byte compare)
                ++mismatch;
                const double d = std::fabs((double)a - (double)b);
                if (d > maxAbs) maxAbs = d;
            }
        }
    }
    if (maxAbsOut) *maxAbsOut = maxAbs;
    return mismatch;
}

} // namespace

// Batch driver — the PALSOLVE-MT entry point (frozen FFI contract, _THREADING_ARC_DESIGN
// §4). Runs the per-avatar eval+solve+select of `count` fed avatars through the three-pass
// job island (default-ON) or the byte-identical serial Renderer_AnimUnitRun loop (opt-out /
// shadow / below-threshold / over-cap). Writes outMetaFlat[count*4] = [miss,missMask,subst,
// evalJoints] per avatar (same as Renderer_AnimUnitRun's outMeta). Returns Σ missCount.
// Render-thread only. Distortions/overrides are read from each avatar's S1b SLOT (the
// authoritative source Renderer_AnimUnitRun reads) — the AnimUnitFeed.distortions/ovIdx/
// ovPos/ovCount fields are reserved (v1 does not consume them; the slot is authoritative,
// which is what makes the opt-out byte-identical).
static uint32_t animUnitRunBatchCore(const AnimUnitFeed* items, uint32_t count,
                                     uint32_t* outMetaFlat, bool wideCpuRequested = false) {
    if (!items || count == 0u) return 0u;

    const uint32_t threshold = palSolveThreadThreshold();
    const bool     mtOn      = palSolveMtEnabled();
    const bool     s2gArmed  = S2G_Shadow_Armed();   // rare diagnostic => serial (keeps its exact path)

    // PIN_RENDER proof at the actual dispatch boundary, not just in the planner.
    // Saturation is stable until return: the mutation barrier has joined engine
    // work, and this caller alone owns the frame feed and avatar-slot mutation.
    const bool wideCpu = wideCpuRequested && palSkinWideEnabled() && mtOn && !s2gArmed
        && count >= threshold && S2G_Prod_Armed() && S2G_Prod_AuthActive()
        && Renderer_S2gAuthUsable() && S2G_Prod_Es3cActive()
        && S2G_Prod_FeedSlotsRemaining() == 0u && palSkinDisjoint(items, count);
    if (wideCpuRequested && !wideCpu) {
        ++g_palSkinRefused;
        const char* msg = "[PALSKIN] REFUSED wider arena; serial fallback (capacity/gate/alias)\n";
        std::fputs(msg, stdout); std::fflush(stdout);
        std::fputs(msg, stderr); std::fflush(stderr);
    }

    // one-time resolve log
    static bool logged = false;
    if (!logged) {
        logged = true;
        fprintf(stdout, "[PALSOLVE-MT] resolve: enabled=%d fanOutThreshold=%u shadowFallback=%d safeCap=%u\n",
                mtOn ? 1 : 0, threshold, s2gArmed ? 1 : 0, kPalSolveMtSafeCap);
        fflush(stdout);
    }

    // OPT-OUT / fallback: byte-identical per-avatar serial replay of Renderer_AnimUnitRun.
    //   - OPENGIRL_PALSOLVE_MT=0 (feature off)
    //   - S2G_Shadow_Armed() (the shadow diagnostic forces the full lane per-avatar)
    //   - count < fan-out threshold (away/light crowd — dispatch not worth it)
    //   - count > kPalSolveMtSafeCap unless this is the certified full-CPU remainder
    if (!mtOn || s2gArmed || count < threshold
        || (count > kPalSolveMtSafeCap && !wideCpu) || (wideCpuRequested && !wideCpu)) {
        uint32_t totalMiss = 0u;
        for (uint32_t i = 0; i < count; ++i) {
            const AnimUnitFeed& it = items[i];
            uint32_t meta4[4] = { 0u, 0u, 0u, 0u };
            const uint32_t mc = Renderer_AnimUnitRun(it.avatarHi, it.avatarLo, it.feed,
                                                     it.feedCount, it.paletteId, it.mirrorOut, meta4);
            if (outMetaFlat) { uint32_t* om = outMetaFlat + (size_t)i * 4;
                               om[0]=meta4[0]; om[1]=meta4[1]; om[2]=meta4[2]; om[3]=meta4[3]; }
            totalMiss += mc;
        }
        return totalMiss;
    }

    bool wideOracle = false;
    if (wideCpu) {
        (void)palSolveC3Enabled(); // resolve its cached flag before any worker uses it
        ++g_palSkinPasses;
        g_palSkinRows += count;
        if (count > kPalSolveMtSafeCap) ++g_palSkinOverCap;
        const uint64_t every = palSkinOracleEvery();
        wideOracle = every != 0u && g_palSkinPasses % every == 0u;
    }

    // ---------------- PASS A (SERIAL): probe + slot fetch + snapshot ----------------
    // Frame-global lane gates (constant across all fed avatars this frame — s2g_prod.h:64).
    const bool prodArmed  = S2G_Prod_Armed();
    const bool authActive = prodArmed && S2G_Prod_AuthActive() && Renderer_S2gAuthUsable();
    const bool es3c       = authActive && S2G_Prod_Es3cActive();   // s2gArmed==false on this path

    const auto tA0 = std::chrono::steady_clock::now();   // [FGPRICE] PASS A prefix bracket
    g_aunitCands.resize(count);
    for (uint32_t i = 0; i < count; ++i) {
        const AnimUnitFeed& it = items[i];
        AUnitCand& c = g_aunitCands[i];

        // Ruler accumulate (as Renderer_AnimUnitRun's head, :1275-1278) — the feed crossed
        // the boundary regardless of miss. Serial => the shared ruler/set state is race-free.
        p0RulerAccumulate(it.feedCount);
        aShareAccumulate(it.feed, it.feedCount);

        // Lane decision (mirrors :1294-1303). ProbeAuth is render-thread-only (latch ++%8,
        // force-full one-shot, fresh-slot gate) => MUST be here in PASS A. buildMiniClosure
        // (one-time global) runs serially so g_miniMask is frozen-const for the workers.
        bool probeTrue = false, oracleSample = false;
        if (es3c) probeTrue = S2G_Prod_ProbeAuth(it.paletteId, &oracleSample);
        if (probeTrue && !g_miniClosureBuilt) buildMiniClosure();
        const bool miniLane = probeTrue && !oracleSample && g_miniClosureBuilt;

        // Slot fetch (insert-or-fetch — the ONLY map mutation; MUST be serial, :1335). The
        // reference is node-stable (unordered_map keeps element pointers valid across rehash;
        // AnimUnitRun's operator[] does NOT evict, so no eviction invalidates it PASS-B).
        const AnimKey key{ it.avatarHi, it.avatarLo };
        AvatarSlot& slot = g_avatarSlots[key];

        c.hi = it.avatarHi; c.lo = it.avatarLo; c.paletteId = it.paletteId;
        c.feed = it.feed; c.feedCount = it.feedCount; c.mirrorOut = it.mirrorOut;
        c.slot = &slot;
        c.es3c = es3c; c.probeTrue = probeTrue; c.oracleSample = oracleSample;
        c.miniLane = miniLane; c.prodArmed = prodArmed; c.authActive = authActive;
        c.missCount = 0u; c.missMask = 0u; c.evaluatedJoints = 0u;
        c.substantial = false; c.haveSel = false;
        c.fedIdx = -1; c.fedSlot = nullptr; c.s2gAuthFed = false;
        c.miniCmpValid = false; c.miniMismRows = 0u; c.miniRowsCmp = 0u; c.miniMaxAbs = 0.0f;
    }
    if (fgPriceOn()) g_fgFrameA += aunitMs(tA0, std::chrono::steady_clock::now()); // [FGPRICE]

    // ---------------- PASS B (THREADED): eval + solve into disjoint slots ----------------
    // job_parallel_for is fork-join (blocks until every chunk retires). serialCutoff =
    // threshold so the island actually parallelizes at the target crowd (below job_system's
    // built-in 64). mathMs = the parallel-region WALL time (the Amdahl numerator).
    if (wideOracle) palSkinCapture(count);
    const auto tB0 = std::chrono::steady_clock::now();
    if (wideCpu) {
        // FREE: frozen POD feeds/registry/skeleton; distinct avatar slots and
        // mirror ranges; per-invocation stack scratch. No callbacks or locks in
        // this kernel. The existing pool owns dispatch synchronization only.
        std::atomic<uint32_t> chunks{0}, workerChunks{0};
        const auto caller = std::this_thread::get_id();
        job_parallel_for(count, [&](size_t b, size_t e) {
            chunks.fetch_add(1u, std::memory_order_relaxed);
            if (std::this_thread::get_id() != caller)
                workerChunks.fetch_add(1u, std::memory_order_relaxed);
            for (size_t i = b; i < e; ++i) aunitSolveSlot(i);
        }, "palskin-wide", (size_t)threshold);
        g_palSkinChunks += chunks.load(std::memory_order_relaxed);
        g_palSkinWorkerChunks += workerChunks.load(std::memory_order_relaxed);
    } else {
        job_parallel_for(count, [](size_t b, size_t e) {
            for (size_t i = b; i < e; ++i) aunitSolveSlot(i);
        }, "aunit-solve", (size_t)threshold);
    }
    const auto tB1 = std::chrono::steady_clock::now();
    g_palSolveMathMs += aunitMs(tB0, tB1);
    if (fgPriceOn()) g_fgFrameB += aunitMs(tB0, tB1);   // [FGPRICE] PASS B prefix
    g_palSolveBatchAvatars = count;

    // PIN_RENDER + PIN_SEQ: check AFTER the serial metadata emission on both C3
    // arms. No live output is rewritten by the reference or negative control.
    const auto finish = [&](uint32_t misses) {
        if (wideCpu) {
            if (wideOracle) palSkinCompare(count, outMetaFlat, misses);
            if (g_palSkinPasses <= 8u || g_palSkinPasses % 30u == 0u) {
                std::fprintf(stdout,
                    "[PALSKIN] passes=%llu rows=%llu lastRows=%u overCap=%llu chunks=%llu "
                    "workerChunks=%llu refused=%llu cmp=%llu mism=%llu solved=%llu miss=%llu\n",
                    (unsigned long long)g_palSkinPasses, (unsigned long long)g_palSkinRows, count,
                    (unsigned long long)g_palSkinOverCap, (unsigned long long)g_palSkinChunks,
                    (unsigned long long)g_palSkinWorkerChunks, (unsigned long long)g_palSkinRefused,
                    (unsigned long long)g_palSkinCmp, (unsigned long long)g_palSkinMism,
                    (unsigned long long)g_palSkinSolved, (unsigned long long)g_palSkinMiss);
                std::fflush(stdout);
            }
        }
        return misses;
    };

    // -------- [PALSOLVE-MT] oracle (N-invariance): serial recompute vs threaded slot --------
    // 1/N-cadence (OPENGIRL_PALSOLVE_MT_ORACLE_EVERY, default 240), <=4 sampled non-miss
    // avatars. Certification legs crank EVERY down (e.g. 8): at 240 a 900s leg yields only
    // cmp~0-4 — too thin to certify OR to let the negctl fire (pmtn1/pmtn2 2026-07-11).
    ++g_palSolveMtCall;
    static const uint64_t s_orEvery = [] {
        const char* e = og_getenv("OPENGIRL_PALSOLVE_MT_ORACLE_EVERY");
        long v = e ? atol(e) : 240; if (v < 1) v = 1; return (uint64_t)v;
    }();
    if (palSolveMtOracle() && (g_palSolveMtCall % s_orEvery) == 0ull) {
        uint32_t sampled = 0u, driftAvatars = 0u, mismFloats = 0u; double maxAbs = 0.0;
        // [S2G-PET] the sampled subset is the first 4 non-miss avatars in index order, so a pet can
        // go a whole leg uncompared. With a watch set, every watched non-miss owner is compared too.
        const bool petOn = S2G_Prod_PetWatchCount() > 0u;   // no pets => the loop below is unchanged
        uint32_t petDriftNow = 0u, petMismFloats = 0u; double petMaxAbs = 0.0;
        uint32_t i = 0;
        for (; i < count && sampled < 4u; ++i) {
            const AUnitCand& c = g_aunitCands[i];
            if (c.missCount > 0u) continue;
            ++sampled;
            double mAbs = 0.0;
            const uint32_t mism = aunitOracleRecompute(c, g_aunitOracleScratch, &mAbs);
            g_palSolveMtCmp++;
            if (mism > 0u) { ++driftAvatars; mismFloats += mism; if (mAbs > maxAbs) maxAbs = mAbs; }
            if (mAbs > g_palSolveMtMaxAbs) g_palSolveMtMaxAbs = mAbs;
            if (petOn && S2G_Prod_PetWatched(c.hi, c.lo)) {
                ++g_palSolveMtPetCmp;
                if (mism > 0u) { ++petDriftNow; petMismFloats += mism; if (mAbs > petMaxAbs) petMaxAbs = mAbs; }
            }
        }
        // Watched owners beyond the sampled subset: pet counters only (cmp/driftN keep their meaning).
        for (; petOn && i < count; ++i) {
            const AUnitCand& c = g_aunitCands[i];
            if (c.missCount > 0u || !S2G_Prod_PetWatched(c.hi, c.lo)) continue;
            double mAbs = 0.0;
            const uint32_t mism = aunitOracleRecompute(c, g_aunitOracleScratch, &mAbs);
            ++g_palSolveMtPetCmp;
            if (mism > 0u) { ++petDriftNow; petMismFloats += mism; if (mAbs > petMaxAbs) petMaxAbs = mAbs; }
        }
        g_palSolveMtDriftN += driftAvatars;
        g_palSolveMtPetDriftN += petDriftNow;
        if (driftAvatars > 0u || petDriftNow > 0u) {   // immediate LOUD line on ANY divergence (race or negctl)
            fprintf(stderr, "[PALSOLVE-MT] DRIFT avatarsWithDrift=%u mismatchFloats=%u maxAbs=%.3e "
                            "pet=%u petMismatchFloats=%u petMaxAbs=%.3e "
                            "(negctl=%d) — threaded slot != serial recompute; investigate before shipping\n",
                    driftAvatars, mismFloats, maxAbs, petDriftNow, petMismFloats, petMaxAbs,
                    palSolveMtNegctl() ? 1 : 0);
            fflush(stderr);
        }
    }
    // mod-120 heartbeat (green = zeros trusted only after a negctl fire). petCompared = 0 with
    // petWatch > 0 over a whole leg = the pet coverage saw nothing (REFUSE, not a pass).
    if (palSolveMtOracle() && (g_palSolveMtCall % 120ull) == 0ull) {
        fprintf(stdout, "[PALSOLVE-MT] cmp=%llu driftN=%llu maxAbsDiff=%.3e avatars=%u threads<=pool "
                        "petWatch=%u petCompared=%llu petDrift=%llu\n",
                (unsigned long long)g_palSolveMtCmp, (unsigned long long)g_palSolveMtDriftN,
                g_palSolveMtMaxAbs, count, S2G_Prod_PetWatchCount(),
                (unsigned long long)g_palSolveMtPetCmp, (unsigned long long)g_palSolveMtPetDriftN);
        fflush(stdout);
        g_palSolveMtCmp = 0; g_palSolveMtDriftN = 0; g_palSolveMtMaxAbs = 0.0;
        g_palSolveMtPetCmp = 0; g_palSolveMtPetDriftN = 0;
    }

    // ---------------- PASS C (SERIAL, ascending i): feed + gather + outMeta ----------------
    uint32_t totalMiss = 0u;
    if (!palSolveC3Enabled()) {
    const auto tSC0 = std::chrono::steady_clock::now();   // [FGPRICE] serial PASS C bracket
    // OPENGIRL_PALSOLVE_C3=0: the pre-split serial PASS C, kept VERBATIM (indentation
    // deliberately untouched so the diff is the guard and nothing else).
    for (uint32_t i = 0; i < count; ++i) {
        AUnitCand& c = g_aunitCands[i];
        uint32_t* om = outMetaFlat ? (outMetaFlat + (size_t)i * 4) : nullptr;

        if (c.missCount > 0u) {
            if (om) { om[0]=c.missCount; om[1]=c.missMask; om[2]=0u; om[3]=c.evaluatedJoints; }
            totalMiss += c.missCount;
            continue;
        }

        AvatarSlot& slot = *c.slot;
        // Recently-used mark (shared clock ++ => serial). Ascending-i reproduces the serial
        // per-avatar order EXACTLY, so slot.lastFed / g_slotFeedClock match the opt-out path.
        slot.lastFed = ++g_slotFeedClock;

        // [S2G-ES.3c] MINI-VS-FULL oracle for the sampled subset (uses a static scratch =>
        // serial only). The sampled avatars ran the FULL solve above (miniLane=false); ALSO
        // run the mini eval-from-sel + subset solve and memcmp the closure rows (EXACT-0).
        // Port of :1389-1418 into PASS C (identical semantics, just phase-hoisted).
        if (c.es3c && c.oracleSample && c.haveSel && g_miniClosureBuilt) {
            EvalPose miniPoses[kEvalBones];
            animEvalPosesFromSelMini(c.sel, miniPoses);
            static float miniScratch[kEvalBones * 16];   // render-thread only; off-stack
            float scrPos2[kEvalBones * 3];
            float scrRot2[kEvalBones * 4];
            const float* ds  = slot.distortions;
            const float* dof = slot.distortions + kEvalBones * 3u;
            bool  ovHas2[kEvalBones];
            float ovPosT2[kEvalBones * 3];
            for (uint32_t j = 0; j < kEvalBones; ++j) ovHas2[j] = false;
            for (uint32_t k = 0; k < slot.ovCount; ++k) {
                const int32_t idx = slot.ovIdx[k];
                if (idx < 0 || idx >= (int32_t)kEvalBones) continue;
                ovHas2[idx] = true;
                ovPosT2[idx*3+0] = slot.ovPos[k*3+0];
                ovPosT2[idx*3+1] = slot.ovPos[k*3+1];
                ovPosT2[idx*3+2] = slot.ovPos[k*3+2];
            }
            animSolveWorldMats(miniPoses, ds, dof, ovHas2, ovPosT2, miniScratch, scrPos2, scrRot2, g_miniMask);
            uint32_t mismRows = 0u, rowsCmp = 0u; float maxAbs = 0.0f;
            for (uint32_t j = 0; j < kEvalBones; ++j) {
                if (!g_miniMask[j]) continue;
                ++rowsCmp;
                if (std::memcmp(miniScratch + (size_t)j * 16, slot.worldMats + (size_t)j * 16,
                                16u * sizeof(float)) != 0) {
                    ++mismRows;
                    for (uint32_t col = 0; col < 16u; ++col) {
                        float d = miniScratch[j*16+col] - slot.worldMats[j*16+col];
                        if (d < 0.0f) d = -d;
                        if (!std::isnan(d) && d > maxAbs) maxAbs = d;
                    }
                }
            }
            S2G_Prod_NoteMiniVsFull(mismRows, rowsCmp, maxAbs);
            if (mismRows > 0u) {
                fprintf(stderr, "[S2G-ES3] MINI-VS-FULL DIVERGENCE avatar=%016llx%016llx mismRows=%u/%u "
                                "maxAbs=%.3e — eval-from-sel op order drift; investigate before shipping\n",
                        (unsigned long long)c.hi, (unsigned long long)c.lo, mismRows, rowsCmp, (double)maxAbs);
                fflush(stderr);
            }
        }

        // [S2G-ES] PRODUCTION feed — the ~10 KB/avatar input copy into the frame batch
        // (copyMs). Mirrors :1434-1452 exactly (probe-first es3c feed vs ES.2 SelectOnly feed).
        const auto tc0 = std::chrono::steady_clock::now();
        S2G_Prod_NotePetSolved(c.hi, c.lo);   // [S2G-PET] witness (serial apply side; no-op w/o pets)
        bool s2gAuthFed = false;
        if (c.es3c) {
            if (c.probeTrue && c.haveSel) {
                const bool forceReject = palFrameRejectNegctl()
                    && !g_palFrameRejectNegctlConsumed;
                if (forceReject) {
                    g_palFrameRejectNegctlConsumed = true;
                } else {
                    s2gAuthFed = S2G_Prod_FeedAvatar(c.hi, c.lo, c.paletteId, true, c.sel,
                                                     slot.worldMats, slot.distortions, kSlotDistFloats,
                                                     slot.ovIdx, slot.ovPos, slot.ovCount);
                }
            }
        } else if (c.prodArmed) {
            if (c.haveSel) {
                const bool accepted =
                    S2G_Prod_FeedAvatar(c.hi, c.lo, c.paletteId, c.authActive, c.sel,
                                        slot.worldMats, slot.distortions, kSlotDistFloats,
                                        slot.ovIdx, slot.ovPos, slot.ovCount);
                s2gAuthFed = accepted && c.authActive;
            }
        }
        const auto tc1 = std::chrono::steady_clock::now();

        // Capacity-aware planning should make this unreachable. If an accepted
        // probe nevertheless loses its authoritative feed (or the NEGCTL skips
        // one), replace the mini result with the complete CPU solve before any
        // gather/meta consumer sees it. The value direction is safe and loud.
        if (c.es3c && c.probeTrue && c.haveSel && !s2gAuthFed) {
            ++g_palFrameProbeFeedRejects;
            const auto tr0 = std::chrono::steady_clock::now();
            c.probeTrue = false;
            c.oracleSample = false;
            c.miniLane = false;
            aunitSolveSlot(i);
            const auto tr1 = std::chrono::steady_clock::now();
            g_palSolveMathMs += aunitMs(tr0, tr1);
            ++g_palFrameFullRecoveries;
            fprintf(stderr, "[PALFRAME-CHUNK] PROBE-FEED-REJECT recoveredFull=1 "
                            "rejectN=%llu recoveryN=%llu negctl=%d\n",
                    (unsigned long long)g_palFrameProbeFeedRejects,
                    (unsigned long long)g_palFrameFullRecoveries,
                    palFrameRejectNegctl() ? 1 : 0);
            fflush(stderr);
            if (c.missCount > 0u) {
                g_palSolveCopyMs += aunitMs(tc0, tc1);
                if (om) { om[0]=c.missCount; om[1]=c.missMask; om[2]=0u; om[3]=c.evaluatedJoints; }
                totalMiss += c.missCount;
                continue;
            }
        }

        // ALWAYS register the S1a gather transport (gatherMs) — same call/order as :1459-1466.
        if (slot.paletteId != 0 && slot.paletteId != c.paletteId)
            Renderer_PaletteGatherClear(slot.paletteId);
        slot.paletteId = c.paletteId;
        Renderer_PaletteUpdateGather(c.paletteId, slot.worldMats, 0u, kEvalBones);
        if (s2gAuthFed) Renderer_S2gMarkFedPalette(c.paletteId);
        const auto tc2 = std::chrono::steady_clock::now();

        g_palSolveCopyMs   += aunitMs(tc0, tc1);
        g_palSolveGatherMs += aunitMs(tc1, tc2);

        if (om) { om[0]=0u; om[1]=0u; om[2]=c.substantial?1u:0u; om[3]=c.evaluatedJoints; }
    }
    if (fgPriceOn()) g_fgFrameC += aunitMs(tSC0, std::chrono::steady_clock::now()); // [FGPRICE]
    return finish(totalMiss);
    }   // end OPENGIRL_PALSOLVE_C3=0 serial PASS C

    // ============ PALSOLVE-C3: C1 (serial) -> C2 (parallel FILL) -> C3 (serial) ============
    // PIN classes: C1 = PIN_SEQ (lastFed clock order, fed-table index order == the ES.3b
    // round-robin sample cursor, NOTE/print order) + PIN_RENDER (s2g probe/sample state);
    // C2 = FREE (POD memcpy into disjoint reserved entries through pointers resolved on the
    // render thread — no TLS, no map, no Vulkan); C3 = PIN_SEQ + PIN_RENDER (palette gather
    // registration + fed-mark, ascending i as before). Cross-avatar order of RESERVE vs
    // GATHER is independent (disjoint pids; the batch comment above already relies on it).
    static bool c3Logged = false;
    static const uint64_t s_c3Every = [] {
        const char* e = og_getenv("OPENGIRL_PALSOLVE_C3_ORACLE_EVERY");
        long v = e ? atol(e) : 240; if (v < 1) v = 1; return (uint64_t)v;
    }();
    if (!c3Logged) {
        c3Logged = true;
        fprintf(stdout, "[PALSOLVE-C3] resolve: enabled=1 oracle=%d negctl=%d every=%llu fillCutoff=%u\n",
                palSolveC3Oracle() ? 1 : 0, palSolveC3Negctl() ? 1 : 0,
                (unsigned long long)s_c3Every, threshold);
        fflush(stdout);
    }
    ++g_palSolveC3Call;
    const auto tc0 = std::chrono::steady_clock::now();

    // --- C1 (SERIAL, ascending i): lastFed clock, mini-vs-full NOTE, feed RESERVE, recovery ---
    for (uint32_t i = 0; i < count; ++i) {
        AUnitCand& c = g_aunitCands[i];
        uint32_t* om = outMetaFlat ? (outMetaFlat + (size_t)i * 4) : nullptr;

        if (c.missCount > 0u) {
            if (om) { om[0]=c.missCount; om[1]=c.missMask; om[2]=0u; om[3]=c.evaluatedJoints; }
            totalMiss += c.missCount;
            continue;
        }

        AvatarSlot& slot = *c.slot;
        // Recently-used mark (shared clock ++ => serial, ascending i == the serial per-avatar order).
        slot.lastFed = ++g_slotFeedClock;

        // [S2G-ES.3c] MINI-VS-FULL: computed in PASS B; NOTE + print here in the original order.
        if (c.miniCmpValid) {
            S2G_Prod_NoteMiniVsFull(c.miniMismRows, c.miniRowsCmp, c.miniMaxAbs);
            if (c.miniMismRows > 0u) {
                fprintf(stderr, "[S2G-ES3] MINI-VS-FULL DIVERGENCE avatar=%016llx%016llx mismRows=%u/%u "
                                "maxAbs=%.3e — eval-from-sel op order drift; investigate before shipping\n",
                        (unsigned long long)c.hi, (unsigned long long)c.lo, c.miniMismRows,
                        c.miniRowsCmp, (double)c.miniMaxAbs);
                fflush(stderr);
            }
        }

        // [S2G-ES] PRODUCTION feed — RESERVE only (accept gates + entry + header). Mirrors the
        // serial arm's probe-first es3c feed vs ES.2 SelectOnly feed exactly; the payload copy
        // is deferred to C2. Same call order => same fed indices / sample cursor as serial.
        S2G_Prod_NotePetSolved(c.hi, c.lo);   // [S2G-PET] witness (C1 = serial; no-op w/o pets)
        c.fedIdx = -1; c.s2gAuthFed = false;
        if (c.es3c) {
            if (c.probeTrue && c.haveSel) {
                const bool forceReject = palFrameRejectNegctl()
                    && !g_palFrameRejectNegctlConsumed;
                if (forceReject) {
                    g_palFrameRejectNegctlConsumed = true;
                } else {
                    c.fedIdx = S2G_Prod_FeedAvatarReserve(c.hi, c.lo, c.paletteId, true, c.sel,
                                                          slot.worldMats, slot.ovCount);
                    c.s2gAuthFed = c.fedIdx >= 0;
                }
            }
        } else if (c.prodArmed) {
            if (c.haveSel) {
                c.fedIdx = S2G_Prod_FeedAvatarReserve(c.hi, c.lo, c.paletteId, c.authActive, c.sel,
                                                      slot.worldMats, slot.ovCount);
                c.s2gAuthFed = (c.fedIdx >= 0) && c.authActive;
            }
        }

        // Probe-feed-reject recovery (unchanged: serial full re-solve, loud). A rejected
        // candidate has no entry, so the re-solved worldMats are never filled — only gathered.
        if (c.es3c && c.probeTrue && c.haveSel && !c.s2gAuthFed) {
            ++g_palFrameProbeFeedRejects;
            const auto tr0 = std::chrono::steady_clock::now();
            c.probeTrue = false;
            c.oracleSample = false;
            c.miniLane = false;
            aunitSolveSlot(i);
            const auto tr1 = std::chrono::steady_clock::now();
            g_palSolveMathMs += aunitMs(tr0, tr1);
            ++g_palFrameFullRecoveries;
            fprintf(stderr, "[PALFRAME-CHUNK] PROBE-FEED-REJECT recoveredFull=1 "
                            "rejectN=%llu recoveryN=%llu negctl=%d\n",
                    (unsigned long long)g_palFrameProbeFeedRejects,
                    (unsigned long long)g_palFrameFullRecoveries,
                    palFrameRejectNegctl() ? 1 : 0);
            fflush(stderr);
            if (c.missCount > 0u) {
                if (om) { om[0]=c.missCount; om[1]=c.missMask; om[2]=0u; om[3]=c.evaluatedJoints; }
                totalMiss += c.missCount;
                continue;
            }
        }
    }

    // Entry pointers: resolved on the RENDER thread after the frame's last Reserve (the fed
    // vector cannot grow again before C2 completes), never through TLS on a worker.
    uint32_t nFill = 0u;
    for (uint32_t i = 0; i < count; ++i) {
        AUnitCand& c = g_aunitCands[i];
        c.fedSlot = (c.missCount == 0u && c.fedIdx >= 0)
                    ? S2G_Prod_FedSlotPtr((uint32_t)c.fedIdx) : nullptr;
        if (c.fedSlot) ++nFill;
    }

    // --- C2 (THREADED): payload FILL into disjoint entries. Reads only this candidate's
    // cand-local sel + its own slot (frozen since PASS B); writes only its own entry. ---
    job_parallel_for(count, [](size_t b, size_t e) {
        for (size_t i = b; i < e; ++i) {
            AUnitCand& c = g_aunitCands[i];
            if (!c.fedSlot) continue;
            const AvatarSlot& slot = *c.slot;
            S2G_Prod_FeedAvatarFill(c.fedSlot, c.sel, slot.worldMats,
                                    slot.distortions, kSlotDistFloats,
                                    slot.ovIdx, slot.ovPos, slot.ovCount);
        }
    }, "aunit-feedfill", (size_t)threshold);
    g_palSolveC3Fills += nFill;
    const auto tc1 = std::chrono::steady_clock::now();

    // -------- [PALSOLVE-C3] oracle: serial re-fill vs the parallel-filled entry --------
    if (palSolveC3Oracle() && (g_palSolveC3Call % s_c3Every) == 0ull) {
        uint32_t sampled = 0u, driftEntries = 0u, driftBytes = 0u;
        for (uint32_t i = 0; i < count && sampled < 4u; ++i) {
            const AUnitCand& c = g_aunitCands[i];
            if (!c.fedSlot) continue;
            ++sampled;
            const AvatarSlot& slot = *c.slot;
            const uint32_t mb = S2G_Prod_FeedFillOracle(c.fedSlot, c.sel, slot.worldMats,
                                                        slot.distortions, kSlotDistFloats,
                                                        slot.ovIdx, slot.ovPos, slot.ovCount,
                                                        palSolveC3Negctl());
            ++g_palSolveC3Cmp;
            if (mb > 0u) { ++driftEntries; driftBytes += mb; }
        }
        g_palSolveC3DriftN += driftEntries;
        if (driftEntries > 0u) {   // immediate LOUD line on ANY divergence (race or negctl)
            fprintf(stderr, "[PALSOLVE-C3] DRIFT entriesWithDrift=%u mismatchBytes=%u (negctl=%d) "
                            "— parallel fill != serial re-fill; investigate before shipping\n",
                    driftEntries, driftBytes, palSolveC3Negctl() ? 1 : 0);
            fflush(stderr);
        }
    }
    // mod-120 heartbeat (green = zeros trusted only after a negctl fire).
    if (palSolveC3Oracle() && (g_palSolveC3Call % 120ull) == 0ull) {
        fprintf(stdout, "[PALSOLVE-C3] cmp=%llu driftN=%llu fillsCum=%llu fillsNow=%u avatars=%u threads<=pool\n",
                (unsigned long long)g_palSolveC3Cmp, (unsigned long long)g_palSolveC3DriftN,
                (unsigned long long)g_palSolveC3Fills, nFill, count);
        fflush(stdout);
        g_palSolveC3Cmp = 0; g_palSolveC3DriftN = 0;
    }

    // --- C3 (SERIAL, ascending i): gather registration + fed-mark + outMeta (unchanged) ---
    for (uint32_t i = 0; i < count; ++i) {
        AUnitCand& c = g_aunitCands[i];
        if (c.missCount > 0u) continue;            // outMeta already written in C1
        uint32_t* om = outMetaFlat ? (outMetaFlat + (size_t)i * 4) : nullptr;
        AvatarSlot& slot = *c.slot;
        if (slot.paletteId != 0 && slot.paletteId != c.paletteId)
            Renderer_PaletteGatherClear(slot.paletteId);
        slot.paletteId = c.paletteId;
        Renderer_PaletteUpdateGather(c.paletteId, slot.worldMats, 0u, kEvalBones);
        if (c.s2gAuthFed) Renderer_S2gMarkFedPalette(c.paletteId);
        if (om) { om[0]=0u; om[1]=0u; om[2]=c.substantial?1u:0u; om[3]=c.evaluatedJoints; }
    }
    const auto tc2 = std::chrono::steady_clock::now();
    g_palSolveCopyMs   += aunitMs(tc0, tc1);   // C1 reserve + C2 parallel fill (was: serial copy)
    g_palSolveGatherMs += aunitMs(tc1, tc2);   // C3 gather
    if (fgPriceOn()) g_fgFrameC += aunitMs(tc0, tc2);   // [FGPRICE] gate-bound commit (C1+C2+C3)
    return finish(totalMiss);
}

uint32_t Renderer_AnimUnitRunBatch(const AnimUnitFeed* items, uint32_t count,
                                   uint32_t* outMetaFlat) {
    if (!items || count == 0u) return 0u;
    const auto fgTBar0 = std::chrono::steady_clock::now();   // [FGPRICE] deficit realized here
    Renderer_CallerMutationBarrier("Renderer_AnimUnitRunBatch");
    const double fgBarrierWaitMs = aunitMs(fgTBar0, std::chrono::steady_clock::now());
    if (fgPriceOn()) { g_fgFrameA = 0.0; g_fgFrameB = 0.0; g_fgFrameC = 0.0; } // reset per-call accum

    ++g_palFrameCalls;
    if (count > g_palFrameInputHighWater) g_palFrameInputHighWater = count;
    if (count > kPalSolveMtSafeCap) ++g_palFrameCliffFrames;

    const bool chunkOn = palFrameChunkEnabled();
    const uint32_t width = palFrameChunkRows();
    const uint32_t threshold = palSolveThreadThreshold();
    const bool mtOn = palSolveMtEnabled();
    const bool s2gShadowArmed = S2G_Shadow_Armed();
    const bool doChunk = PalFrame_ShouldChunk(count, width, chunkOn, mtOn,
                                               s2gShadowArmed, threshold);

    static bool resolveLogged = false;
    if (!resolveLogged) {
        resolveLogged = true;
        fprintf(stdout, "[PALFRAME-CHUNK] resolve: enabled=%d width=%u safeCap=%u "
                        "rejectNegctl=%d\n",
                chunkOn ? 1 : 0, width, kPalSolveMtSafeCap,
                palFrameRejectNegctl() ? 1 : 0);
        fflush(stdout);
        std::fprintf(stdout, "[PALSKIN] resolve: enabled=%d oracleEvery=%llu negctl=%d safeCap=%u\n",
            palSkinWideEnabled() ? 1 : 0, (unsigned long long)palSkinOracleEvery(),
            palSkinNegctl() ? 1 : 0, kPalSolveMtSafeCap);
        std::fflush(stdout);
    }

    char plan[256] = "single";
    size_t planUsed = 0u;
    uint32_t subBatches = 1u;
    uint32_t totalMiss = 0u;

    if (!doChunk) {
        if (!chunkOn && count > kPalSolveMtSafeCap)
            ++g_palFrameLegacySerialOvercap;
        totalMiss = animUnitRunBatchCore(items, count, outMetaFlat);
    } else {
        ++g_palFrameChunkedFrames;
        subBatches = 0u;
        plan[0] = '\0';

        const bool prodArmed = S2G_Prod_Armed();
        const bool authActive = prodArmed && S2G_Prod_AuthActive()
            && Renderer_S2gAuthUsable();
        const bool es3c = authActive && S2G_Prod_Es3cActive();

        uint32_t offset = 0u;
        while (offset < count) {
            const uint32_t slots = es3c ? S2G_Prod_FeedSlotsRemaining() : 0u;
            const PalFrameChunkDecision d =
                PalFrame_ChooseChunk(count - offset, width, es3c, slots);
            const uint32_t wideRows = PalSkin_WideRows(palSkinWideEnabled(), es3c, slots,
                                                       count - offset, width, threshold);
            const bool wideCpu = wideRows != 0u;
            const uint32_t sliceCount = wideCpu ? wideRows : d.count;
            if (d.count == 0u) {
                // Defensive impossibility: preserve correctness with the old
                // serial body rather than loop or drop rows.
                totalMiss += animUnitRunBatchCore(items + offset, count - offset,
                    outMetaFlat ? outMetaFlat + (size_t)offset * 4u : nullptr);
                ++subBatches;
                break;
            }

            if (d.capacityTail) ++g_palFrameCapacityTails;
            if (d.capacityFull) g_palFrameCapFullCpuAvatars += sliceCount;

            if (subBatches < 16u && planUsed + 16u < sizeof(plan)) {
                const int wrote = snprintf(plan + planUsed, sizeof(plan) - planUsed,
                                           "%s%u", subBatches == 0u ? "" : ",", sliceCount);
                if (wrote > 0) planUsed += (size_t)wrote;
            } else if (subBatches == 16u && planUsed + 5u < sizeof(plan)) {
                const int wrote = snprintf(plan + planUsed, sizeof(plan) - planUsed, ",...");
                if (wrote > 0) planUsed += (size_t)wrote;
            }

            totalMiss += animUnitRunBatchCore(items + offset, sliceCount,
                outMetaFlat ? outMetaFlat + (size_t)offset * 4u : nullptr, wideCpu);
            offset += sliceCount;
            ++subBatches;
        }
    }

    g_palFrameSubBatches += subBatches;
    if (subBatches > g_palFrameMaxSubBatches) g_palFrameMaxSubBatches = subBatches;
    g_palSolveBatchAvatars = count;

    const bool immediate = (doChunk && g_palFrameChunkedFrames <= 8u)
        || (count > kPalSolveMtSafeCap && g_palFrameCliffFrames <= 8u);
    if (immediate || (g_palFrameCalls % 240ull) == 0ull) {
        fprintf(stdout, "[PALFRAME-CHUNK] calls=%llu inputHi=%u cliffN=%llu "
                        "chunkedN=%llu subBatchN=%llu maxSub=%u lastPlan=%s "
                        "capTailN=%llu capFullCpuN=%llu legacySerialOvercapN=%llu "
                        "probeFeedRejectN=%llu fullRecoveryN=%llu\n",
                (unsigned long long)g_palFrameCalls, g_palFrameInputHighWater,
                (unsigned long long)g_palFrameCliffFrames,
                (unsigned long long)g_palFrameChunkedFrames,
                (unsigned long long)g_palFrameSubBatches, g_palFrameMaxSubBatches, plan,
                (unsigned long long)g_palFrameCapacityTails,
                (unsigned long long)g_palFrameCapFullCpuAvatars,
                (unsigned long long)g_palFrameLegacySerialOvercap,
                (unsigned long long)g_palFrameProbeFeedRejects,
                (unsigned long long)g_palFrameFullRecoveries);
        fflush(stdout);
    }
    if (fgPriceOn()) {
        fgPriceLogRow((uint32_t)g_palFrameCalls, count, fgBarrierWaitMs,
                      g_fgFrameA, g_fgFrameB, g_fgFrameC);
    }
    return totalMiss;
}

// [PALSOLVE-MT] Amdahl stats getter (T5 consumes it; the ship-gate falsifier). Returns the
// three per-pass timers accumulated since the last read, in MICROSECONDS, then resets:
//   outMeta[0] = mathUs   (PASS B parallel select+eval+solve wall)
//   outMeta[1] = copyUs   (PASS C S2G FeedAvatar input copy)
//   outMeta[2] = gatherUs (PASS C gather-push + fed-mark)
//   outMeta[3] = last batch avatar count
// Ship the thread iff median mathMs >= 0.5 * median palPushMs (design §2.6). Render-thread only.
void Renderer_PalSolveMtStats(uint32_t* outMeta) {
    if (!outMeta) return;
    outMeta[0] = (uint32_t)(g_palSolveMathMs   * 1000.0 + 0.5);
    outMeta[1] = (uint32_t)(g_palSolveCopyMs   * 1000.0 + 0.5);
    outMeta[2] = (uint32_t)(g_palSolveGatherMs * 1000.0 + 0.5);
    outMeta[3] = g_palSolveBatchAvatars;
    g_palSolveMathMs = 0.0; g_palSolveCopyMs = 0.0; g_palSolveGatherMs = 0.0;
}
