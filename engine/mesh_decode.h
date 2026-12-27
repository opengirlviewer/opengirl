// engine/mesh_decode.h — Stage 7: C++ SL .mesh decoder (vertex data off the GHC heap)
//
// Ports src/Viewer/MeshDecode.hs + the non-rigged merge in src/Viewer/MeshCache.hs
// into the engine so decoded vertex/index data is materialized directly into GPU
// VkBuffers (via Renderer_CreateBuffer + the atlas suballocator) and NEVER allocated
// on the Haskell heap. Spec: memory/project_stage7_cpp_mesh_decode_spec.md.
//
// Handles BOTH non-rigged static meshes and RIGGED (skinned) meshes. Rigged
// requires mesh_decode_set_skeleton_impl() to have been called once at startup
// (joint-name -> skeleton-index table); if the skeleton is unset, or the skin
// block fails to parse, a rigged asset returns nullptr so the Haskell caller
// falls back to its on-heap decode.
#pragma once

#include "mesh_cache.h"      // MeshBuffersC_S, MeshBuffersRange_C (via renderer_c_api.h)
#include "renderer_types.h"  // SkinnedPBRVertex (84B), PBRVertex (52B)
#include <cstdint>
#include <vector>
#include <string>

// Decode a complete SL .mesh asset (binary-LLSD header + zlib LOD blocks + U16
// dequantize) entirely in C++, build the HIGH-LOD GPU buffers, and return a
// refcounted MeshBuffersC_S* (the same handle the Haskell decode path produces).
// For rigged meshes the HIGH-LOD skinned (84B) buffers are built with joint
// indices remapped to skeleton space and the bind-shape matrix baked into vertex
// positions; the skin block (joint_names + inverse-bind matrices) flows back via
// the same skin-info accessors the Haskell rigged promote uses.
//
// Returns nullptr on: any decode/parse/inflate failure, an empty/degenerate mesh,
// a >65536-vertex merge (Word16 index overflow — matches the Haskell guard), OR a
// RIGGED mesh whose skin block fails to parse / whose skeleton table is unset.
// The caller owns nothing passed in; `asset` may be freed immediately after this
// returns.
MeshBuffersC_S* mesh_buffers_create_from_asset_impl(const unsigned char* asset,
                                                    unsigned int len);

// Fused on-demand LOD swap fully off the GHC heap (2026-06-13, ~10GB cold-load
// ARR_WORDS-torrent fix): decode the EXACT targetLevel (0=high,1=medium,2=low,
// 3=lowest; NO fallback) from `asset` off the GHC heap, guard merged submesh count
// == expectedHighCount + no empty range (mirrors Haskell decodeAndSwapLOD), create
// the new GPU VB/IB, and splice into the resident handle's main slot via the existing
// mesh_buffers_swap_active_lod logic (FIF-defers old VB/IB; skin info PRESERVED — not
// re-marshalled). Render thread only. `asset` caller-owned, may be freed after return.
//   0 = swapped; 1 = retry (truncated/unparseable asset OR atlas-capacity);
//   2 = incompatible (target LOD absent/empty / submesh count != HIGH / empty range).
int32_t mesh_buffers_swap_active_lod_from_asset_impl(
    MeshBuffersC_S* h, const unsigned char* asset, unsigned int len,
    int32_t targetLevel, uint32_t expectedHighCount);

// Stage 7 RIGGED: install the skeleton joint-name -> global-index table used to
// remap each rigged vertex's bone joint indices. Call ONCE at startup on the
// render thread, BEFORE any rigged mesh_buffers_create_from_asset_impl call, with
// Viewer.Skeleton defaultSkeleton's joint names in index order. `names` is an
// array of `count` C-strings; the table is rebuilt on each call. A rigged asset
// decoded before this is called returns nullptr (Haskell-decode fallback).
void mesh_decode_set_skeleton_impl(const char* const* names, unsigned int count);

// ============================================================================
// CPU-only decode (no GPU step) — shared by mesh_buffers_create_from_asset_impl
// (the Stage-7 production path) AND the off-thread occlusion worker
// (engine/occlusion.cpp). decode_asset_to_cpu() runs the exact same LLSD-parse,
// dequant, skin-block parse, joint-remap, BSM-bake and submesh-merge as the
// production path, but STOPS before Renderer_CreateBuffer and returns the merged
// CPU arrays. It is THREAD-SAFE: it reads only gSkelMap (installed once at
// startup via mesh_decode_set_skeleton_impl, read-only afterward) and the
// caller-owned `asset` bytes; it touches no engine/GPU/render-thread state, so
// occlusion worker threads may call it concurrently.
// ============================================================================

// LOD selection policy for decode_asset_to_cpu (mirrors the Haskell
// MeshCache.hs occlusion loaders):
//   LOD_FIRST_AVAILABLE : high -> medium -> low -> lowest, first that decodes
//                         (== the production mesh_buffers_create_from_asset_impl
//                         behavior; targetIC ignored).
//   LOD_MATCH_IC        : the LOD whose merged index count == targetIC, scanned
//                         high -> medium -> low -> lowest (mirrors
//                         loadDecodedMeshMatchingIC — the resident body LOD).
//   LOD_COARSE          : medium -> low -> high, first non-empty (mirrors
//                         loadDecodedMeshCoarse — the cheaper garment ray target).
//   LOD_EXACT_LEVEL : decode EXACTLY highFirst[targetIC] (targetIC=level 0..3);
//                     used by the on-demand LOD swap, which needs an exact level,
//                     not a policy. NO fallback to another level.
enum LodSelect {
    LOD_FIRST_AVAILABLE = 0,
    LOD_MATCH_IC        = 1,
    LOD_COARSE          = 2,
    // EXACT-LEVEL (2026-06-13 off-heap LOD-swap): decode EXACTLY the LOD named by
    // highFirst[targetIC] (targetIC overloaded as level index 0=high,1=medium,
    // 2=low,3=lowest). NO fallback — a wrong/absent/empty/guard-fail decode FAILS
    // so the swap never silently ships a different LOD than asked.
    LOD_EXACT_LEVEL     = 3
};
// [SPLIT65536 lane-OP 10-19] OR'd into lodSelect by a caller that reads CpuMesh::rangeBase. Without it a LOD of more than
// 65,536 merged vertices fails the merge guard exactly as before (the next LOD down ships), so a reader that never asks
// can never see a split mesh. With it the LOD is cut into RUNS of whole faces (each <= 65,536 vertices) instead.
constexpr int LOD_ALLOW_RUNS = 0x100;
constexpr uint32_t kMeshMaxRuns = 8;   // more runs than this = the old overflow fallback

// The merged CPU decode result. Exactly one of rigVerts / staticVerts is
// populated (per isRigged); idx is the merged, vertex-offset-adjusted index
// buffer in the file's own winding (a mirrored BSM turns nothing round); ranges is one
// (firstIndex,indexCount) per submesh. For rigged meshes the skin marshalling
// data (RAW, un-remapped joint names + wire-flat inverse-bind matrices) is
// carried for the production wrapper; the occlusion worker ignores it (it needs
// only rigVerts' pos[0..2] + normal[0..2]).
struct CpuMesh {
    bool                             isRigged = false;
    std::vector<SkinnedPBRVertex>    rigVerts;     // rigged (84B; BSM baked into pos, normal, tangent)
    // VQUANT: rigVerts already packed into the skinned GPU record (skin_vertex_gpu.h), when
    // a producer did it off the render thread (the async LOD decode); empty otherwise.
    std::vector<uint8_t>             rigGpu;
    std::vector<PBRVertex>           staticVerts;  // non-rigged (52B)
    std::vector<uint16_t>            idx;
    std::vector<MeshBuffersRange_C>  ranges;
    // [SPLIT65536] per-range VERTEX BASE, one per range, EMPTY for a mesh of <= 65,536 vertices (every base 0, so such a
    // mesh is byte-identical to the unsplit decode). Non-empty only under LOD_ALLOW_RUNS: the vertex arrays stay the plain
    // concatenation, and range r's indices are relative to rangeBase[r] (vertex = rangeBase[r] + idx[i]).
    std::vector<uint32_t>            rangeBase;
    // rigged skin marshalling (empty for non-rigged):
    std::vector<std::string>         jointNames;   // RAW (un-remapped)
    std::vector<float>               invBind;      // 16*nJoints when hasInvBind
    bool                             hasInvBind = false;
    std::vector<float>               altInvBind;   // 16*nJoints when hasAlt
    bool                             hasAlt = false;
};
inline uint32_t cpu_mesh_range_base(const CpuMesh& m, size_t r) { return r < m.rangeBase.size() ? m.rangeBase[r] : 0u; }

// Initial-mesh worker handoff. PIN_SOLE_FORCER(initial-mesh-payload) produces
// this packed, self-describing POD; structural parsing is FREE. Every non-empty
// section starts at an 8-byte-aligned offset from the blob start. Renderer/GPU
// state is deliberately absent from this step-1 format and parser.
constexpr uint32_t MESH_CREATE_BLOB_MAGIC = 0x3142434du; // little-endian "MCB1"
// v2 (VQUANT): MESH_CREATE_BLOB_RIG_GPU -- the rig section may hold packed GPU records.
// v3 [R3]: ladder fields at the end of the header.
// v4 (lane M, 10-02): v3's header + v2's RIG_GPU flag together (the two lines met on master).
// v5 (lane M, 10-02, M6): + per-lane geometric certificates (laneDCert / laneEpsColor).
// v6 [SPLIT65536 lane-OP 10-19]: + rangeBases / rangeBasesOffset (the per-range vertex bases of a split mesh; 0 / 0 for
// every mesh of <= 65,536 vertices, whose sections are then byte-identical to v5).
// In-memory worker -> render-thread handoff only: never persisted, so the bump costs no cache.
constexpr uint16_t MESH_CREATE_BLOB_VERSION = 6u;

enum MeshCreateBlobFlags : uint32_t {
    MESH_CREATE_BLOB_RIGGED       = 1u << 0,
    MESH_CREATE_BLOB_HAS_INV_BIND = 1u << 1,
    MESH_CREATE_BLOB_HAS_ALT      = 1u << 2,
    // VQUANT: the rig section holds rigVerts records of skinnedGpuStride() bytes, packed by
    // packSkinnedVerticesForGpu on the decode worker; absent = decoded 84 B records (the
    // OPENGIRL_SKIN_VQ_PROBE=1 case, which needs the originals for its twins).
    MESH_CREATE_BLOB_RIG_GPU      = 1u << 3
};

#pragma pack(push, 1)
struct MeshCreateBlobHeader {
    uint32_t magic;
    uint16_t version;
    uint16_t headerBytes;
    uint32_t totalBytes;
    uint32_t reason;
    uint32_t flags;

    uint32_t rigVerts;
    uint32_t staticVerts;
    uint32_t indices;
    uint32_t ranges;
    uint32_t joints;
    uint32_t invFloats;
    uint32_t altFloats;
    uint32_t jointNameBytes;

    uint32_t rigVertsOffset;
    uint32_t staticVertsOffset;
    uint32_t indicesOffset;
    uint32_t rangesOffset;
    uint32_t jointOffsetsOffset;
    uint32_t jointNamesOffset;
    uint32_t invBindOffset;
    uint32_t altInvBindOffset;

    // R7.1 generated-LOD band (decimated OFF-THREAD by the worker; zero when absent).
    uint32_t bandRigVerts;
    uint32_t bandIndices;
    uint32_t bandRanges;
    uint32_t bandRigVertsOffset;
    uint32_t bandIndicesOffset;
    uint32_t bandRangesOffset;

    // R7.1 tier 2 (2026-09-17): the SECOND, GENTLER generated band ("near tier"). Same
    // 3 counts + 3 offsets shape as the band above. ALL SIX STAY ZERO unless
    // OPENGIRL_GENLOD_FRAC2 armed tier 2, so a band-1-only blob carries 156 zero-padded
    // header bytes exactly as this struct now describes. Offsets are absolute from the
    // blob base (the packed header is memcpy'd whole, so they need no adjustment).
    uint32_t band2RigVerts;
    uint32_t band2Indices;
    uint32_t band2Ranges;
    uint32_t band2RigVertsOffset;
    uint32_t band2IndicesOffset;
    uint32_t band2RangesOffset;

    // Step 3 audit mode assigns an order-independent identity and 128-bit
    // logical-payload hash. They remain zero when audit mode is disabled.
    uint64_t auditId;
    uint64_t auditHashLo;
    uint64_t auditHashHi;

    // [R3 2026-09-23] CREATED FROM THE LADDER (residency design s8 R3). ladderHash == 0: the main slot is HIGH in
    // the asset's own numbering and every field below is zero. Otherwise the main slot is the ladder's LEVEL 0
    // (the same triangles as HIGH, renumbered) and the two band sections carry coarser levels' INDEX lists only
    // (bandRigVerts == band2RigVerts == 0): identity lanes over the main VB. [0] = medium lane (the COARSEST level),
    // [1] = low lane (a middle level). [SELECTOR 09-23] Each lane carries its level's visible-pixel COST CURVE
    // (ladder format 2: uint16 per ppm sample, 65535 = refuse); curvePoints == 0 = no curves = never selected (HIGH).
    uint64_t ladderHash;
    float    ladderSlackM;      // camera distance minus this = the conservative d_eff (the mesh's own extent)
    float    curvePpm0;
    float    curvePpmStep;
    uint16_t curvePoints;       // <= kLadderLaneCurveMax; 0 = no curves
    uint8_t  ladderLevel[2];    // 0 = lane absent
    uint8_t  ladderK;
    uint8_t  ladderPad;
    uint32_t lanePrefixV[3];    // HIGH, medium, low: vertices each level references
    uint32_t laneIndexCount[3];
    uint16_t laneCurve[2][32];
    uint64_t ladderCacheKey;    // [R4] where the residency worker re-reads this mesh's ladder (trim / grow)
    // [M6 lane M 10-02] per-lane GEOMETRIC certificates from the ladder's LevelRec: the switch distance per tier
    // (FAITHFUL / LOSSY / AGGRESSIVE) at H = 1080 and a 60 deg vfov, +inf = not legal in that tier, and the level's
    // colour error (m). The atlas-pressure policy reads these; it never reads the cost curves.
    float    laneDCert[2][3];
    float    laneEpsColor[2];
    // [SPLIT65536] v6: == ranges when the mesh is split into runs (uint32 per range, CpuMesh::rangeBase), else 0 / 0.
    uint32_t rangeBases;
    uint32_t rangeBasesOffset;
};
#pragma pack(pop)
constexpr uint32_t kLadderLaneCurveMax = 32;

static_assert(sizeof(MeshCreateBlobHeader) == 382,
              "MeshCreateBlobHeader v6 packed ABI drift");

// [R3] what the create path hands pack_cpu_mesh_blob when the mesh is created from its ladder.
struct LadderLanesPack {
    uint64_t ladderHash = 0;
    float    slackM = 0.0f;
    uint8_t  nLevels = 0;
    uint8_t  level[2] = { 0, 0 };
    float    curvePpm0 = 0.0f, curvePpmStep = 0.0f;
    uint16_t curvePoints = 0;
    uint16_t curve[2][32] = {};
    uint32_t prefixV[3] = { 0, 0, 0 }, indexCount[3] = { 0, 0, 0 };
    uint64_t cacheKey = 0;
    float    dCert[2][3] = {};      // [M6] per lane, per tier (see MeshCreateBlobHeader::laneDCert)
    float    epsColor[2] = {};
    float    epsPosed[2] = {};      // [CHG2] per lane: the posed bound (LevelRec::epsPosed), for the posed fidelity witness
    std::vector<uint16_t>           idx[2];
    std::vector<MeshBuffersRange_C> ranges[2];
};
/* [CURVEV 10-10] the lanes a ladder view yields (pure: view -> lanes); exported for the cold-vs-warm selection test. */
void ladder_lanes_from_view(const ladder::View& v, LadderLanesPack& lanes);

enum MeshCreateBlobValidation : int32_t {
    MESH_CREATE_BLOB_VALID   = 0,
    MESH_CREATE_BLOB_FAILURE = 1,
    MESH_CREATE_BLOB_CORRUPT = 2
};

// FREE pure data seams. pack returns a new[] allocation owned by the caller.
// Failure blobs are header-only and preserve decoder reason 10..13.
uint8_t* pack_cpu_mesh_blob(const CpuMesh& mesh, uint32_t reason,
                            uint32_t* out_len, const LadderLanesPack* lanes = nullptr) noexcept;
int32_t validate_mesh_create_blob_structure_impl(const uint8_t* blob, uint32_t len,
                                                 uint32_t* out_reason) noexcept;
uint8_t* mesh_create_decode_to_blob_impl(const uint8_t* asset, uint32_t len,
                                         uint32_t* out_len,
                                         int32_t* out_reason) noexcept;
MeshBuffersC_S* mesh_buffers_create_from_blob_impl(const uint8_t* blob,
                                                   uint32_t len) noexcept;
int mesh_decode_last_fail_reason_impl();
void mesh_create_blob_free_impl(uint8_t* blob) noexcept;

// Audit/stat plumbing. The queue note is called only after a queue insertion
// commits; it never retains the supplied pointer. PIN classes: FREE counters,
// with the ownership snapshot remaining in mesh_cache's leaf mutex domain.
void mesh_create_async_note_queued(const uint8_t* payload, uint32_t len,
                                   uint8_t payload_kind) noexcept;
void mesh_create_async_stats_impl(MeshCreateAsyncStats* out) noexcept;

// Async LOD-swap pipeline (2026-06-24): the two halves of the fused on-demand LOD
// swap (mesh_buffers_swap_active_lod_from_asset_impl above), split so the heavy decode
// runs on a forkIO worker and ONLY the GPU upload+splice runs on the render thread.
// Declared AFTER struct CpuMesh (they take/return CpuMesh*).
//
// lod_decode_to_cpu_impl: OFF-THREAD-SAFE. Decodes EXACTLY targetLevel (0=high..3=lowest)
// from `asset` into a freshly `new`'d CpuMesh and returns the pointer; *out_status is
// set to 0=ok / 1=retry (truncated/inflate-fail asset) / 2=incompatible (target LOD
// absent/empty/structurally bad). Touches NO handle/GPU/render-thread state — only the
// caller-owned `asset` bytes + the read-only skeleton table + the thread_local decode
// fail-stage (so the retry/incompat split is captured IN the worker). Returns nullptr
// on any failure (with *out_status set); the CALLER owns the returned CpuMesh and MUST
// hand it to lod_upload_and_swap (which deletes it) or delete it directly. NOTE: the
// structural guards (range count vs expectedHighCount, empty-range, empty-index) are
// NOT applied here — they are re-validated on the render thread against the LIVE handle
// in lod_upload_and_swap (GAP6), since the handle may have been re-promoted since.
CpuMesh* lod_decode_to_cpu_impl(const unsigned char* asset, unsigned int len,
                                int32_t targetLevel, int32_t* out_status);
// [LOD-CHEAP-MED lane-HP 11-18] counters of the level > 0 decode guard (mesh_decode.cpp cmGuard). note_swap: one applied
// level > 0 swap (mesh_lod_staging.cpp, render thread). counters: out7 = {swaps, areaDecodes, areaRefused, noGainSkipped,
// otherRefused, w1Evals, w1Refused}, relaxed atomic reads. [CM-W1 11-19] out5 -> out7: the ONE caller is draw_builder.cpp.
void lod_cheapmed_note_swap();
void lod_cheapmed_counters(uint64_t* out7);

// [R2] the QEM operator's output version (kBandCacheOperator): a ladder-cache key input.
uint32_t mesh_decode_operator_version();
// [PRIMTAN] the tangent handedness convention of every decoded vertex, its own ladder/band cache-key field (never folded
// into an operator integer): "GRNU" green-up (default), "GRND" the old sign (OPENGIRL_TANGENT_GREEN_UP=0).
uint32_t mesh_decode_tangent_convention();
// [WORNNRM] what a worn vertex's normal and tangent stand for: "WNB1" the bind shape is on them as on the position (default),
// "WNB0" copied raw from the file (OPENGIRL_WORN_NORMALS=0). A ladder key field for the day worn meshes join that cache.
uint32_t mesh_decode_worn_normal_convention();
// [residency review 9.1 -> R3] numbering identity: the occlusion filter may be drawn against a main slot only when
// both were built in the same vertex numbering (the asset's own, or the ladder's level 0).
uint64_t mesh_numbering_hash(const uint16_t* idx, size_t n, size_t nv);  // FNV over nv + n + indices; never 0
bool     occl_numbering_fix_enabled();                   // DEFAULT ON; opt-out OPENGIRL_OCCL_NUMBERING=0

// [LAZYBAND] phase 1b (2026-09-19, dC): attach deferred band-2 lanes to meshes that published without one.
// RENDER THREAD ONLY -- it creates GPU buffers. No-op unless OPENGIRL_LAZYBAND=1.
// `budget` is a HARD COUNT CAP; the loop also stops at a wall-clock budget
// (OPENGIRL_LAZYBAND_DRAIN_MS, default 2.0 ms) so the attach rate does not depend on the frame rate.
// Called per frame from engine_refeed_meshes_own. See the queue's comment block in mesh_decode.cpp for why
// the queue may hold a handle (the refcount), what happens on overflow (drop -> draws HIGH, never a hole)
// and the known gate limitation (HOT, not the band regime).
void r71_lazyband_drain_impl(uint32_t budget);

// lod_upload_and_swap: RENDER-THREAD ONLY. Validates m->ranges against the LIVE handle
// (m->ranges.size() == h->submesh_count — handle-live, BLOCKER GAP6 — NOT just the
// job-captured highCount), no empty range, non-empty index; creates the GPU VB/IB;
// splices via mesh_buffers_swap_active_lod_impl (FIF-defers old buffers; skin PRESERVED);
// destroys the orphan VB/IB on any reject. ALWAYS `delete m` before return (it OWNS m;
// m must be non-null). Returns 0 = swapped, 1 = retry (atlas-capacity), 2 = incompatible
// (range/structure mismatch vs the live handle).
int32_t lod_upload_and_swap(MeshBuffersC_S* h, CpuMesh* m, uint32_t expectedHighCount, int32_t targetLevel = -1);

// Decode a complete SL .mesh asset to merged CPU arrays. Returns false on any
// parse/inflate failure, an empty/degenerate or >65536-vertex mesh (unless
// lodSelect carries LOD_ALLOW_RUNS: then it is split into runs), a rigged
// mesh whose skin block fails / whose skeleton table is unset, or (for
// LOD_MATCH_IC) no LOD matching targetIC. `asset` may be freed after this
// returns. targetIC is used only for LOD_MATCH_IC.
bool decode_asset_to_cpu(const unsigned char* asset, unsigned int len,
                         int lodSelect, int targetIC, CpuMesh& out);
// [SPLIT65536] TOOL ONLY (hyb-lod-census gate): while set, each merge on this thread ALSO writes the plain uint32
// concatenation of its indices (face index + the face's vertex offset, no runs, winding reversed exactly as the u16 path)
// into *out, so a tool can check rangeBase[f] + idx[i] == out[i] for every index. nullptr = off (the default).
void mesh_decode_set_u32_reference(std::vector<uint32_t>* out);

// ---------------------------------------------------------------------------
// F1 FIDELITY GATE (2026-09-20, dC). OFFLINE / TOOL-ONLY -- no engine caller.
//
// The per-build fidelity gate measures the geometry the SHIPPING path would build
// against the full-resolution reference, so it must not re-derive the band builder:
// a copy drifts. These entry points run the SAME operator call, on the SAME rig
// lane, with the SAME SimplifyParams the in-engine makeBand() lambda uses -- the
// rim rule for band 1, exact rims for band 2, the global world ceiling AND the
// projected screen-space (ERRPX) budget derived from this mesh's own input radius.
//
//   bandIndex 1 = distant band: frac = r71_genlod_band_frac(), rim per OPENGIRL_GENLOD_RIM
//   bandIndex 2 = near band:    frac = r71_genlod_band2_frac(), rim OFF (exact rims)
//
// [QEM A2/A6 2026-09-22] *outRadius receives r71_genlod_drawn_radius() -- the radius DRAW SELECTION uses and
// the budget is projected at (it used to be the band input's own bind-space radius, which draw selection never
// used). bandIndex 2 is budgeted at theta2's base, bandIndex 1 at theta*'s.
// So *outRadius is the radius the budget was derived from, and the
// caller can project a measured deviation at the same worst-case distance the budget
// assumes: d = radius / (1.25 * theta_band).
// Returns false when no band would be produced (not rigged, operator off, fraction
// unarmed, or the operator refused).
bool mesh_build_shipping_band_for_gate(const CpuMesh& high, int bandIndex,
                                       std::vector<SkinnedPBRVertex>& outVerts,
                                       std::vector<uint16_t>& outIdx,
                                       float* outRadius);

// Same operator, EXPLICIT fraction/rim and the error ceilings switchable OFF. The
// calibration rows ("what bad looks like" at a creator-LOD-like fraction) need the
// ceilings disarmed, or the operator stops early and the row measures the ceiling
// instead of the fraction.
bool mesh_build_band_with_params_for_gate(const CpuMesh& high, float frac, bool rim,
                                          bool useCeilings,
                                          std::vector<SkinnedPBRVertex>& outVerts,
                                          std::vector<uint16_t>& outIdx,
                                          float* outRadius);

// ---------------------------------------------------------------------------
// FIDELITY GATE v2 (2026-09-22, Opus 5.5 gate worker). OFFLINE / TOOL-ONLY -- no engine caller.
//
// (1) mesh_seam_weld_for_gate: the default-ON R7.4 attribute-identical seam weld, applied to a
//     decoded mesh exactly as mesh_create_decode_to_blob_impl applies it before HIGH and the bands are
//     packed (honours OPENGIRL_MESH_SEAMWELD=0). Returns the welded pair count, or -1 when disabled.
//     Without it the gate measured a band built from an input the engine never uses (review A9a).
//
// (2) mesh_build_band_ex_for_gate: the makeBand() decision, not just the operator call. It reports
//     what the operator did (refusal / topology violation / verbatim mismatch) and, like makeBand,
//     FALLS THROUGH to the grid weld when the operator refuses -- so the band the engine would really
//     ship on a refusal is returned and can be measured (review A8). The GPU weld cannot run in a
//     tool, so the fallback is the CPU weld decimate_grid_weld_to_frac(), which is the GPU loop's own
//     mirror (same cell refinement, same joint-aware key, first-vertex election); the engine's GPU
//     weld differs only by its hash collisions (measured 0.62 % cross-joint cells), stated per row.
//     ceilingMode: 0 = the engine's own ceiling (ERRMM combined with the ERRPX budget derived from
//     bandInputRadius and theta* -- today's makeBand, including review defects A2/A6),
//     1 = explicitMaxErrWorld (the caller derives it, e.g. from the DRAW radius and the band's own
//     theta), 2 = no ceiling.
struct FgBandRequest {
    float  frac = 0.0f;
    bool   rim = false;
    int    ceilingMode = 0;
    double explicitMaxErrWorld = 0.0;
    bool   weldFallback = true;
    int    band = 0;   // [QEM lane] 1 or 2; 0 = infer from frac (r71_genlod_band_frac / band2_frac)
};
// [QEM lane 2026-09-22] On this branch the hook mirrors the A8 engine: ceilingMode 0 = genlodBandSetup(band)
// (the current decimator tier, exactly as makeBand), 1/2 = the tier's guards with req.frac/req.rim and an
// explicit / no ceiling; a QEM refusal is NO BAND (kind 0) -- the weld only with OPENGIRL_GENLOD_OP=0.
// refusal 4 = not-worth-it (the band removed < 20 % of the triangles; makeBand refuses it too);
// refusal 5 = oversize (bind radius > r71_genlod_drawn_radius(): makeBand builds no band, the mesh draws HIGH).
struct FgBandResult {
    int      kind = 0;               // 0 = no band (HIGH drawn), 1 = QEM band, 2 = weld-fallback band
    int      refusal = 0;            // 0 none, 1 operator returned < 3 / empty, 2 topology violation,
                                     // 3 operator disabled (OPENGIRL_GENLOD_OP=0)
    uint32_t opn = 0;                // operator's surviving-vertex return
    uint64_t topologyViolation = 0;
    uint64_t collapses = 0;
    uint64_t stoppedOnError = 0;
    bool     stoppedOnTarget = false;
    double   maxErrAccepted = 0.0;   // metres, as the operator reports it
    double   maxErrWorldUsed = 0.0;  // the ceiling actually passed (0 = none)
    float    wrInput = 0.0f;         // bandInputRadius of the band input (the engine budget's radius)
    uint64_t verbatimCollapses = 0, verbatimKeptV = 0, verbatimRecordMismatch = 0;
    uint32_t identityOut = 0;
    bool     survivorVerbatim = false;
    std::vector<SkinnedPBRVertex> verts;
    std::vector<uint16_t> idx;
};
int64_t mesh_seam_weld_for_gate(CpuMesh& mesh);
bool mesh_build_band_ex_for_gate(const CpuMesh& high, const FgBandRequest& req, FgBandResult& res);
