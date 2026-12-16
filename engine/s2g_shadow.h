#pragma once

// ============================================================================
// [S2G-SHADOW] GPU eval+solve SHADOW PROTOTYPE — morphism P2 (S2g-ES)
// (_DEFORMATION_MORPHISM_DESIGN_2026-07-06.md §3 S2g-ES + §4 oracle factorization)
// ============================================================================
//
// Re-lands the S1e fused C++ anim eval+solve unit as a COMPUTE SHADER
// (engine/shaders/anim_unit.comp) and runs it in SHADOW for a bounded set of fed
// avatars (<=4/frame, round-robin), comparing the GPU worldMats against the C++
// unit's output the SAME frame under the s4 factorized oracle:
//   * LAYER-1 selection (discrete): EXACT by construction — the GPU consumes the
//     per-joint winner table the C++ eval produced; a transfer checksum asserts it.
//   * LAYER-2 continuous math (curve-sample/nlerp/hierarchy solve): norm-banded —
//     Frobenius relative error per matrix, PASS band ~1e-5 (env OPENGIRL_S2G_EPS).
//
// DEFAULT-OFF diagnostic harness (OPENGIRL_S2G_SHADOW=1). The ship flip is a LATER
// gate; the s4 oracle-contract evolution nominally wants an A/ red-team before any
// default flip. Lives entirely engine-side inside Renderer_AnimUnitRun when armed —
// ZERO Haskell changes. The whole path is inert when the flag is off (ship path
// byte-identical): anim_solve gates BOTH the Layer-1 selection extraction and the
// MaybeRun call on S2G_Shadow_Armed().

#include <cstdint>

struct VulkanContext;

// LAYER-1 selection record (per joint), produced by the C++ eval in anim_solve.cpp
// (animEvalPoses, optional out-param) and consumed by the GPU compute shadow. The
// first-writer-wins WINNER for the joint: which feed/anim won, WHERE its keyframes
// live in the anim blob (byte offsets), and the sample time. Discrete/EXACT.
struct S2GJointSel {
    int32_t  feedIdx;     // winning feed index; -1 = default pose (identity rot / rest)
    uint64_t animHi;      // winning anim UUID hi (0 when feedIdx<0)
    uint64_t animLo;      // winning anim UUID lo
    uint32_t rotByteOff;  // byte offset WITHIN the anim blob to the winner's rot keys
    int32_t  numRot;
    uint32_t posByteOff;  // byte offset WITHIN the anim blob to the winner's pos keys
    int32_t  numPos;
    float    t;           // localTime the winner is sampled at
    uint32_t hasPos;      // 0/1 (winner's numPos>0)
};

// Store the engine's Vulkan context (called once at init, alongside P0Probe_RunOnce).
// Does NOT create GPU resources — the pipeline/buffers are lazily built on the first
// armed MaybeRun so a flag-off run allocates nothing.
void S2G_Shadow_Init(VulkanContext* ctx);

// True iff OPENGIRL_S2G_SHADOW=1 (cached env read; also reads OPENGIRL_S2G_EPS once).
// anim_solve gates the Layer-1 selection extraction + the MaybeRun call on this, so
// the ship path is byte-identical when the flag is off.
bool S2G_Shadow_Armed();

// Run the GPU eval+solve shadow for ONE fed avatar (bounded <=4/frame, round-robin)
// and compare vs the C++ reference. No-op if disarmed / over the per-frame budget /
// context or skeleton not ready / shader not deployed.
//   sel[159]            : the Layer-1 selection table for this avatar.
//   refWorldMats[159*16]: the C++ slot.worldMats (row-major) computed this frame.
//   distortions[954]    : adScales[159*3] then adOffsets[159*3] (the solve's input).
//   ovIdx/ovPos/ovCount : the sparse per-joint position override list.
void S2G_Shadow_MaybeRun(uint64_t avatarHi, uint64_t avatarLo,
                         const S2GJointSel* sel,
                         const float* refWorldMats,
                         const float* distortions, uint32_t distFloatCount,
                         const int32_t* ovIdx, const float* ovPos, uint32_t ovCount);

// Per-frame boundary (call once/frame): advances the round-robin cursor and the
// 240-frame print window; prints [S2G-SHADOW] counters on rollover. No-op if disarmed.
void S2G_Shadow_FrameBoundary();

// Implemented in anim_solve.cpp — fetch a registered anim's blob bytes by UUID
// (read-only, NOT an LRU touch). Used by the shadow to upload keyframe blobs to the
// GPU. The returned pointer is valid only until the next registry mutation (the
// shadow copies immediately on the same render thread).
bool S2G_FetchAnimBlob(uint64_t hi, uint64_t lo, const uint8_t** outPtr, uint32_t* outLen);
