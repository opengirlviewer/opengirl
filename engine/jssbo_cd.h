#pragma once
// [JSSBO-CD] lane-LB 2026-10-13 (claude-opus-5-5): the change-driven pieces of VulkanEngine::updateJointSSBO.
// Header-only and Vulkan-free, so tests/jssbo_cd_test.cpp drives it without a device. PURE ASCII.
//
// What is here:
//   * structKeys(): ONE pass over the opaque skinned batches in FEED (pre-sort) order. It produces
//       - sortKey: exactly the per-batch fields of today's [SKSORT-INCR] reuse hash (count, draw-list size,
//         vb, ib, material, index32, firstIndex, headClass, feedIndex) WITHOUT its getBuffer-derived atlas
//         terms. Those terms are covered by ResourceManager::bufferLayoutGen() instead.
//       - grpKey: every field an indirect command or a lane decision reads, so the groups can be reused
//         (adds indexCount, vertexOffset and the two xmat lane flags). firstInstance is excluded on
//         purpose: it is rewritten every frame (it moves with the static/terrain/water/HUD prefix).
//   * laneKey(): the grpKey fields for a list that is grouped in its own order (the skinned shadow subset).
//   * LaneCache: one indirect-group lane's last FULL build (the groups plus one template per command) and
//     replay(), which writes it again at a new arena start with this frame's firstInstance values.
// Every reuse is checked, on oracle frames, against today's full path in the same frame (vk_engine.cpp).
#include <cstddef>
#include <cstdint>
#include <cstring>
#include <vector>

namespace jcd {

constexpr uint64_t kFnvBasis = 1469598103934665603ull;
// FNV-1a over whole 64-bit words, plus a right-shift fold so changes in an input's HIGH bits (handle generations,
// the <<32-packed fields) also reach the low bits (review LOW-1, 2026-10-13).
inline void mix(uint64_t& h, uint64_t v) { h ^= v; h *= 1099511628211ull; h ^= h >> 29; }

// B = VulkanEngine::SkinnedDrawBatch, or a test double with the same field names.
template <class B>
inline void mixGrp(uint64_t& g, const B& b) {
    mix(g, static_cast<uint64_t>(b.vertexBuffer));
    mix(g, static_cast<uint64_t>(b.indexBuffer));
    mix(g, static_cast<uint64_t>(b.material));
    mix(g, (static_cast<uint64_t>(b.firstIndex) << 32) | static_cast<uint64_t>(b.indexCount));
    mix(g, static_cast<uint64_t>(static_cast<uint32_t>(b.vertexOffset)) | (static_cast<uint64_t>(b.feedIndex) << 32));
    mix(g, static_cast<uint64_t>((b.index32 ? 1u : 0u) | (b.headClass ? 2u : 0u) |
                                 (b.xmatNotReady ? 4u : 0u) | (b.xmatOverflow ? 8u : 0u)));
}

template <class B>
inline void structKeys(const std::vector<B>& batches, size_t drawListSize, uint64_t& sortKey, uint64_t& grpKey) {
    uint64_t s = kFnvBasis, g = kFnvBasis;
    mix(s, batches.size()); mix(s, drawListSize);
    mix(g, batches.size()); mix(g, drawListSize);
    for (const B& b : batches) {
        mix(s, static_cast<uint64_t>(b.vertexBuffer)); mix(s, static_cast<uint64_t>(b.indexBuffer));
        mix(s, static_cast<uint64_t>(b.material));
        mix(s, b.index32 ? 1u : 0u); mix(s, b.firstIndex); mix(s, b.headClass ? 1u : 0u);
        mix(s, b.feedIndex);
        mixGrp(g, b);
    }
    sortKey = s; grpKey = g;
}

template <class B>
inline uint64_t laneKey(const std::vector<B>& batches) {
    uint64_t g = kFnvBasis;
    mix(g, batches.size());
    for (const B& b : batches) mixGrp(g, b);
    return g;
}

// One indirect command minus its firstInstance, plus where firstInstance comes from.
struct CmdTpl {
    uint32_t indexCount;
    uint32_t instanceCount;
    uint32_t firstIndex;
    int32_t  vertexOffset;
    uint32_t batchIdx;   // index into the batch list the lane was built from
};

// Cmd = VkDrawIndexedIndirectCommand (indexCount, instanceCount, firstIndex, vertexOffset, firstInstance),
// G = VulkanEngine::IndirectGroup (needs .firstCommand), or test doubles.
template <class G>
struct LaneCache {
    bool     valid = false;
    uint64_t key = 0, layoutGen = 0, cfg = 0;
    uint32_t startCmd = 0;
    std::vector<G>      groups;
    std::vector<CmdTpl> cmds;
    // capture of the full build in progress
    bool capturing = false, capOk = false;

    void invalidate() { valid = false; capturing = false; }
    void beginCapture() { cmds.clear(); groups.clear(); capturing = true; capOk = true; valid = false; }
    void captureCmd(uint32_t indexCount, uint32_t instanceCount, uint32_t firstIndex, int32_t vertexOffset,
                    size_t batchIdx) {
        if (capturing) cmds.push_back(CmdTpl{indexCount, instanceCount, firstIndex, vertexOffset,
                                             static_cast<uint32_t>(batchIdx)});
    }
    void spoil() { if (capturing) capOk = false; }   // a build this cache must never replay
    // Call after the full build returned. Valid only if nothing spoiled it.
    void endCapture(const std::vector<G>& builtGroups, uint32_t start, uint64_t k, uint64_t lg, uint64_t c) {
        if (!capturing) return;
        capturing = false;
        if (!capOk) { valid = false; cmds.clear(); groups.clear(); return; }
        groups = builtGroups; startCmd = start; key = k; layoutGen = lg; cfg = c; valid = true;
    }

    // Replays the last full build as if it started at arena index `start`: writes cmds.size() commands to
    // dst[0..) (dst = &arena[start] live, or a scratch buffer on oracle frames) and fills outGroups. Returns
    // false and writes nothing unless the key, the layout generation and the lane config all match, every
    // template points inside `batches`, and start + n stays below maxCmds (so the full path could not have
    // truncated differently). negRebase != 0 adds that to ONE command's firstInstance (NEG wrong-rebase);
    // negIndexCount != 0 adds that to ONE command's indexCount (NEG stale-groups). The caller arms both
    // only on oracle frames.
    size_t size() const { return cmds.size(); }
    // Would replay() accept these inputs? (NEG layout-bump asks it with the PRE-bump generation.)
    bool wouldReplay(uint64_t k, uint64_t lg, uint64_t c, uint32_t start, uint32_t maxCmds, size_t nBatches) const {
        if (!valid || k != key || lg != layoutGen || c != cfg) return false;
        if (static_cast<uint64_t>(start) + cmds.size() >= static_cast<uint64_t>(maxCmds)) return false;
        for (const CmdTpl& t : cmds) if (t.batchIdx >= nBatches) return false;
        return true;
    }
    template <class Cmd, class B>
    bool replay(uint64_t k, uint64_t lg, uint64_t c, uint32_t start, uint32_t maxCmds,
                const std::vector<B>& batches, Cmd* dst, std::vector<G>& outGroups,
                int32_t negRebase = 0, int32_t negIndexCount = 0) const {
        if (!valid || k != key || lg != layoutGen || c != cfg) return false;
        if (static_cast<uint64_t>(start) + cmds.size() >= static_cast<uint64_t>(maxCmds)) return false;
        for (const CmdTpl& t : cmds) if (t.batchIdx >= batches.size()) return false;
        const size_t n = cmds.size();
        const size_t negAt = n / 2;
        for (size_t j = 0; j < n; ++j) {
            const CmdTpl& t = cmds[j];
            Cmd d;
            d.indexCount    = t.indexCount + ((j == negAt && negIndexCount) ? static_cast<uint32_t>(negIndexCount) : 0u);
            d.instanceCount = t.instanceCount;
            d.firstIndex    = t.firstIndex;
            d.vertexOffset  = t.vertexOffset;
            d.firstInstance = batches[t.batchIdx].firstInstance +
                              ((j == negAt && negRebase) ? static_cast<uint32_t>(negRebase) : 0u);
            dst[j] = d;
        }
        outGroups = groups;
        const int64_t delta = static_cast<int64_t>(start) - static_cast<int64_t>(startCmd);
        for (G& g : outGroups) g.firstCommand = static_cast<uint32_t>(static_cast<int64_t>(g.firstCommand) + delta);
        return true;
    }
};

// NEG kinds (OPENGIRL_JSSBO_CD_NEG; armed only together with the oracle, rotated by frame when "rot").
// v1a kinds (review HIGH-3 / LOW-2 applied):
//   stale-groups : a replayed lane gets ONE command's indexCount +1 (command n/2) -> hit iff the oracle sees exactly
//                  that one command differ (any other difference is a real mismatch)
//   wrong-rebase : the same with ONE command's firstInstance +1
//   stale-perm   : NOT on the rotation schedule: armed on EVERY frame where the structure key or the layout changed
//                  (the fast sort path refuses); it FORCES the fast "reuse" claim, and today's decision (which rules)
//                  must disagree. hit = it did; vacuous = today also reused (e.g. a layout bump that moved no atlas term)
//   layout-bump  : bufferLayoutGen is bumped mid-run; hit iff the sort or a lane WOULD have reused under the pre-bump
//                  generation and nothing reused; vacuous iff nothing would have reused anyway; reuse after it = mismatch
// stale-hit is reserved for the per-draw replay (v1b) and is not used.
enum NegKind : int { kNegNone = 0, kNegStaleGroups = 1, kNegWrongRebase = 2, kNegStalePerm = 3, kNegLayoutBump = 4,
                     kNegStaleHit = 5, kNegCount = 6 };
inline int parseNeg(const char* e) {
    if (!e || !e[0]) return kNegNone;
    if (!std::strcmp(e, "stale-groups")) return kNegStaleGroups;
    if (!std::strcmp(e, "wrong-rebase")) return kNegWrongRebase;
    if (!std::strcmp(e, "stale-perm"))   return kNegStalePerm;
    if (!std::strcmp(e, "layout-bump"))  return kNegLayoutBump;
    if (!std::strcmp(e, "rot"))          return -1;
    return kNegNone;
}
// "rot": every 8th frame one scheduled kind in turn: stale-groups, wrong-rebase, layout-bump. stale-perm is armed
// separately on every eligible frame (stalePermOn), because it needs a frame whose structure really changed.
inline int negForFrame(int neg, uint64_t frame) {
    if (neg >= 0) return neg == kNegStalePerm ? kNegNone : neg;
    if (frame % 8 != 3) return kNegNone;
    static const int kRot[3] = {kNegStaleGroups, kNegWrongRebase, kNegLayoutBump};
    return kRot[(frame / 8) % 3];
}
inline bool stalePermOn(int neg) { return neg == -1 || neg == kNegStalePerm; }

struct Counters {
    uint64_t sortFast = 0, sortFull = 0;
    uint64_t laneReuse[3] = {0, 0, 0}, laneBuild[3] = {0, 0, 0};   // merged, overflow, shadow
    // oracle (v1a): frames, sort-decision compares, lane compares (all / with >= 1 command), mismatches
    uint64_t oracleFrames = 0, oracleChecks = 0, cmpSort = 0, oracleMism = 0, oracleFirstMismFrame = 0;
    uint64_t cmpLane[3] = {0, 0, 0}, cmpLaneNonEmpty[3] = {0, 0, 0};
    // NEG per kind: armed (scheduled / eligible), injected, hits (the oracle saw it), vacuous (nothing to catch)
    uint64_t negArmed[kNegCount] = {0, 0, 0, 0, 0, 0}, negInjected[kNegCount] = {0, 0, 0, 0, 0, 0};
    uint64_t negHits[kNegCount] = {0, 0, 0, 0, 0, 0},  negVacuous[kNegCount] = {0, 0, 0, 0, 0, 0};
    uint64_t layoutBumpsSeen = 0;   // frames whose bufferLayoutGen differed from the previous frame's
    char     firstMism[96] = {0};
};

}  // namespace jcd
