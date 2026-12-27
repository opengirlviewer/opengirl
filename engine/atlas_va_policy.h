#pragma once
// ===========================================================================
// [ATLAS-VA-SHIPPED] sparse-atlas VA reserve + growth budget test, as pure functions
// (lane-PUMP 2026-10-17). Header-only so engine/tests/atlas_va_policy_test.cpp can drive
// the same arithmetic the engine runs, without a device.
//
// THE BUG IT CLOSES (memory/project-mesh-pump-atlas-pause-starvation-4gb-igpu-2026-10-17.md):
// the sparse atlas reserved VA for only 1.2x its initial commit. On the 4 GB AMD iGPU the
// vramscale derivation gives 896/149 MB, so growth stopped at 1,075/178.75 MB by frame ~80
// with ZERO budget refusals -- the budget had room, the VA did not. At TestVenue the index atlas
// then sat at ~100 %, the mesh pump paused (>= 0.93) and never reopened: every resident was
// on-frustum and protected, so eviction could not drain it either.
//
// THE FIX: an atlas whose size came from the vramscale DERIVATION also reserves VA up to the
// SHIPPED size (2048/341 MB). Growth itself is unchanged: growAtlasIfNeeded still binds only
// at >= 80 % bound pressure and only while bindWithinBudget passes (a quarter of the budget,
// never less than 512 MB, stays free for textures; the governor target is never crossed).
// Cards whose derived size already exceeds the shipped one (6 GB and up) are unaffected:
// max() keeps their 1.2x. An explicit size dial (OPENGIRL_VERTEX_ATLAS_MB / _INDEX_ATLAS_MB)
// or the synthetic OPENGIRL_ATLAS_TEST_MB is not a derivation and keeps 1.2x.
// Opt-out: OPENGIRL_ATLAS_DERIVED_MAX_SHIPPED=0.
// ===========================================================================
#include <algorithm>
#include <cstdint>

namespace atlaspolicy {

// The sparse buffer is addressed with uint32 offsets; keep the historical guard.
inline constexpr uint64_t kVaCapBytes = 0xFFFFFFFFull - 65535ull;

// What the derived-size floor is for one atlas: the shipped size when the atlas size came
// from the vramscale derivation and the feature is on, else 0 (no floor = old 1.2x).
inline uint64_t shippedFloorBytes(bool sizeIsDerived, bool featureOn, uint64_t shippedBytes) {
    return (sizeIsDerived && featureOn) ? shippedBytes : 0ull;
}

// VA reserve (the sparse buffer's maximum) for an atlas whose initial commit is `size`.
inline uint64_t virtualMaxBytes(uint64_t size, uint64_t shippedFloor) {
    return std::min<uint64_t>(kVaCapBytes, std::max<uint64_t>(size + size / 5ull, shippedFloor));
}

// One growth step: the next committed size (page-aligned), or <= old when nothing is left.
// Vertex grows 128 MB per step, index 32 MB (unchanged from growAtlasIfNeeded).
inline uint64_t growNext(uint64_t old, uint64_t maximum, uint64_t pageSize, bool index) {
    constexpr uint64_t MB = 1024ull * 1024ull;
    const uint64_t wanted = std::min<uint64_t>(old + (index ? 32ull : 128ull) * MB, maximum);
    return pageSize ? (wanted / pageSize) * pageSize : wanted;
}

// [ATLAS-GROW]/[ATLAS-SHRINK] the one budget test both directions obey (2026-09-13), moved
// here verbatim from resource_manager.cpp. `delta` is the device bytes about to be bound.
// Refuses when the driver has no budget, when the heap is already over it, when the
// texture headroom would not survive, and -- THE HARD RULE -- when the bind would put the
// heap over the governor target (`targetFrac` of budget).
inline bool bindWithinBudget(uint64_t budget, uint64_t occupied, uint64_t delta, uint64_t headroom,
                             double targetFrac, const char** why) {
    if (!budget) { *why = "no_budget"; return false; }
    if (occupied > budget) { *why = "over_budget"; return false; }
    if (delta + headroom > budget - occupied) { *why = "tex_headroom"; return false; }
    const uint64_t target = static_cast<uint64_t>(static_cast<double>(budget) * targetFrac);
    if (occupied + delta > target) { *why = "gov_target"; return false; }
    *why = "ok";
    return true;
}

// ===========================================================================
// [ATLAS-SMALL] the small-card class and its two growth rules (lane-PUMP 2026-10-19,
// PKT prereg 9DCE340C sec 2). The class, verbatim from the P3 prereg (F2363415 sec 7b.2):
//   SMALL := the atlas sizes come from the vramscale derivation (no OPENGIRL_VERTEX/INDEX_ATLAS_MB
//   dial, no ATLAS_TEST_MB) AND OPENGIRL_ATLAS_DERIVED_MAX_SHIPPED is on AND derived
//   vertexAtlasMB < SHIPPED_VERTEX_ATLAS_MB (2,048).
// That is the condition under which the shipped VA floor above actually raises the reserve.
// 4 GB AMD iGPU: derived 896 -> SMALL. 6 GB (2,304) and 8 GB (3,648) -> not SMALL, so nothing
// below changes there. No vendor or box name.
//
// WHY (P3 + O3 RESULT 40B16564): with the VA floor alone the 4 GB card still stops short of the
// TestVenue working set on two walls -- vertex growth refused at the default 912 MB texture headroom
// (max(512 MB, budget/4)), and the index atlas pinned at its 341 MB shipped VA. On SMALL, both
// move, each DEFAULT-ON with its own opt-out:
//   H  growth texture headroom = vramGovTexFloorMB() (the governor's texture floor, 384 MB by
//      default). An explicit OPENGIRL_ATLAS_GROW_TEX_HEADROOM_MB still wins, read exactly as
//      before. Opt-out OPENGIRL_ATLAS_SMALL_TEX_HEADROOM=0 = max(512 MB, budget/4).
//   V  index VA floor = ceil32(0.3125 x the vertex VA reserve) = 640 MB for the 2,048 MB vertex
//      reserve. Opt-out OPENGIRL_ATLAS_SMALL_INDEX_VA=0 = the shipped 341.
// Every byte bound still passes bindWithinBudget: the governor target (the hard rule) is untouched.
// ===========================================================================
inline bool isSmall(bool sizesDerived, bool vaShippedOn, uint32_t derivedVertexMB, uint32_t shippedVertexMB) {
    return sizesDerived && vaShippedOn && derivedVertexMB < shippedVertexMB;
}

// The H rule. Returns the growth texture headroom in MB; 0 = growAtlasIfNeeded's default
// max(512 MB, budget/4) (master's own sentinel, so an explicit "=0" keeps meaning the default).
// `envSet` / `envMB` = OPENGIRL_ATLAS_GROW_TEX_HEADROOM_MB as master reads it (set and non-empty).
enum class TexRule { Env, GovFloor, Default, OptOut };
inline const char* texRuleName(TexRule r) {
    return r == TexRule::Env ? "env" : r == TexRule::GovFloor ? "govFloor" : r == TexRule::OptOut ? "optout" : "default";
}
// (Parameters are `smallCard`, never `small`: the Windows SDK's rpcndr.h #defines small as char.)
inline uint64_t growTexHeadroomMB(bool envSet, uint64_t envMB, bool smallCard, bool smallTexOn,
                                  uint64_t govFloorMB, TexRule* rule) {
    if (envSet)                  { *rule = TexRule::Env;      return envMB; }
    if (smallCard && smallTexOn) { *rule = TexRule::GovFloor; return govFloorMB; }
    *rule = smallCard ? TexRule::OptOut : TexRule::Default;
    return 0ull;
}
// [F4 lane-GUI 12-20, Muddy's] headroom in BYTES for the STEP-A recommit of a quarantined chunk (capacity the pool already
// owns). A non-zero texHeadroomMB (explicit env, or the small-card govFloor rule) wins unchanged. Otherwise the governor's
// texture floor on every card when on; off = the max(512 MB, budget/4) default, as before.
inline uint64_t recommitHeadroomBytes(uint64_t texHeadroomMB, uint64_t budget, uint64_t govFloorMB, bool govFloorOn) {
    const uint64_t MiBb = 1024ull * 1024ull;
    if (texHeadroomMB) return texHeadroomMB * MiBb;
    if (govFloorOn && govFloorMB) return govFloorMB * MiBb;
    const uint64_t q = budget / 4ull;
    return q > 512ull * MiBb ? q : 512ull * MiBb;
}

// The V rule. ceil32(0.3125 x vertexVa): 0.3125 = 5/16 exactly, rounded up to the index atlas's
// 32 MB growth step (growNext). 2,048 MB -> 640 MB.
inline constexpr uint64_t kIndexStepBytes = 32ull * 1024ull * 1024ull;
inline uint64_t smallIndexVaFloorBytes(uint64_t vertexVaBytes) {
    const uint64_t x = (vertexVaBytes * 5ull + 15ull) / 16ull;
    return ((x + kIndexStepBytes - 1ull) / kIndexStepBytes) * kIndexStepBytes;
}
enum class IndexRule { V3125, Shipped, OptOut };
inline const char* indexRuleName(IndexRule r) {
    return r == IndexRule::V3125 ? "v3125" : r == IndexRule::OptOut ? "optout" : "shipped";
}
// The index atlas's VA floor: not SMALL = `shippedFloor` exactly (shippedFloorBytes above, which
// is 0 under a dial / the test knob / the opt-out); SMALL = the V rule, never below shippedFloor.
inline uint64_t indexVaFloorBytes(bool smallCard, bool smallIndexOn, uint64_t shippedFloor,
                                  uint64_t vertexVaBytes, IndexRule* rule) {
    if (!smallCard)    { *rule = IndexRule::Shipped; return shippedFloor; }
    if (!smallIndexOn) { *rule = IndexRule::OptOut;  return shippedFloor; }
    *rule = IndexRule::V3125;
    return std::max<uint64_t>(shippedFloor, smallIndexVaFloorBytes(vertexVaBytes));
}

}  // namespace atlaspolicy
