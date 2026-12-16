#pragma once
/* avatar_wait_w2c.h -- lane M 10-03 (Envy ruling 02:5x, prereg M6 "W2c PREREG"): the PRESSURE LOADGATE's texture rule,
 * as a pure function the QC selftest (tests/avatar_wait_w2c_test.cpp) runs exactly as avatar_wait.cpp does.
 * A missing texture that nobody requested is held back BY its mesh's budget decision (a part's textures are only
 * requested once its mesh arrives) only when EVERY part that references it has a MISSING mesh carrying a BUDGET-class
 * reason. A texture of any LOADED mesh, or of a missing mesh with no / a non-budget reason, is not explained: waitingOther. */
#include <cstddef>
#include <vector>

namespace avwait_w2c {
/* onLoadedPart: some part using this texture has its mesh loaded. meshBudgetDeferred: one entry per MISSING-mesh part
 * using it, true when that mesh carries a budget-class reason. */
inline bool inherits_mesh_deferral(bool onLoadedPart, const std::vector<bool>& meshBudgetDeferred) {
    if (onLoadedPart || meshBudgetDeferred.empty()) return false;
    for (bool b : meshBudgetDeferred) if (!b) return false;
    return true;
}
/* [REV3b lane M 10-20] CAPTURE-EXCLUSION INHERITANCE (Envy's Rev 3b ruling, piece 1): the capture path's mirror of the rule
 * above. A missing texture the capture has (not itself capture-limited) is EXCLUDED when every part that references it has
 * a MISSING mesh that IS capture-limited: the replay can never supply that mesh, so the texture is never requested or drawn
 * (G2A1 b4e6f187: 26 cap-excluded meshes, 13 textures tnr=mesh). meshCapExcluded: one entry per MISSING-mesh part using it,
 * true when that mesh is capture-limited. capMiss is replay-only (empty on live circuits): this changes the MEASURING
 * instrument (replay load windows), not live play. */
inline bool inherits_capture_exclusion(bool onLoadedPart, const std::vector<bool>& meshCapExcluded) {
    return inherits_mesh_deferral(onLoadedPart, meshCapExcluded);
}
/* [REV3c lane M 10-20] SHED class (Envy's Rev 3c ruling 03:5x). A missing texture nobody requested that WAS resident and was
 * destroyed (a live destroy-tombstone: evicted and not re-uploaded since) is budget-deferred (kBdTexShed) ONLY when its owner
 * reason is off-frustum (ownerRank 3 = tnr=off): the governor shed it, and the demand-driven publisher rightly does not re-ask
 * while it is off-screen (NEG1 8a10db43 f600-f840). A shed texture whose owner is ON frustum (rank 0 none, 1 mesh, 2 atlas)
 * with no request is the publisher-did-not-re-ask failure: it stays stall-eligible (shed_fp, report only). No tombstone =
 * never resident = unchanged (G2A1 b4e6f187, tnr=mesh). ownerRank: avatar_wait.cpp's texRank (0 none, 1 mesh, 2 atlas, 3 off). */
inline bool shed_budget(bool tombstone, unsigned ownerRank) { return tombstone && ownerRank == 3; }
inline bool shed_fp(bool tombstone, unsigned ownerRank) { return tombstone && ownerRank != 3; }
/* [M6k-W2] (moved here verbatim in REV3c for the QC selftest) an avatar is budget-deferred when it is not complete by
 * exclusion, something the capture can supply is missing, no bake is missing, and EVERY such missing mesh / texture is held
 * by a budget decision: budgetN (the per-asset budget counts, each asset in at most one) == effM + effT. ALL, not ANY: one
 * non-budget asset keeps the avatar out. */
inline bool all_budget(bool capComplete, size_t effM, size_t effT, size_t effB, size_t budgetN) {
    return !capComplete && !(effM == 0 && effT == 0) && effB == 0 && budgetN == effM + effT;
}
/* [M6k-W2b] complete by exclusion: something is excluded and every missing asset the capture CAN supply is resident.
 * miss*: the avatar's missing meshes / textures / bakes; ex*: how many of them are excluded. */
inline bool cap_complete(size_t missM, size_t missT, size_t missB, size_t exM, size_t exT, size_t exB) {
    return (exM + exT + exB) > 0 && missM == exM && missT == exT && missB == exB;
}
/* [M6p lane M 10-03] LOADGATE notreqProtected (dispatcher 05:3x): the notreq term summed over PROTECTED avatars only.
 * notreq: one entry per waiting avatar; prot: index-aligned, true when the avatar is protected (any part's mesh in the
 * governor's on-frustum-within-DD set). Never exceeds the all-avatar sum. A size mismatch counts nothing (fail closed:
 * the caller's own notreqAll still reports). */
inline unsigned notreq_protected(const std::vector<unsigned>& notreq, const std::vector<bool>& prot) {
    if (notreq.size() != prot.size()) return 0;
    unsigned s = 0;
    for (size_t i = 0; i < notreq.size(); ++i) if (prot[i]) s += notreq[i];
    return s;
}
}  // namespace avwait_w2c
