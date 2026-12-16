#pragma once
/* snap_cull_kernel.h — SNAPCULL-MT (2026-09-04, BoxName, JobSys arc).
 *
 * ONE lock-free chunked decision kernel over a frozen POD snapshot, shared by every
 * consumer that today walks the per-frame nearby snapshot serially to answer a per-object
 * yes/no (frustum membership, the C1 RESYNC pre-cull). The kernel does exactly one thing:
 *
 *     for every index i in [0, count):   decision[i] = decide(i)
 *
 * fanned out over job_parallel_for's contiguous chunks. There is NO per-chunk output list
 * and NO stitch step, because the decision BYTE ARRAY *is* the stitched sequence: chunk k
 * writes decision[b..e) and nothing else (disjoint ranges), so a caller that scans
 * i = 0..count-1 afterwards consumes the decisions in the serial loop's exact order. That
 * scan is the consumer's serial "apply" pass (PIN_SEQ on snapshot order); it is also where
 * anything the kernel could not decide lock-free (code chosen by the consumer, e.g. a parent
 * missing from the snapshot) is settled with the consumer's verbatim legacy code.
 *
 * CONTRACT (job_system.h thread-locality contract applies verbatim):
 *   - decide(i) is a PURE function of POD the calling thread froze BEFORE the dispatch
 *     (the snapshot tiers, the parent index map, the frustum planes, the bound resolve
 *     rows). No scene lock, no TextureManager, no Vulkan, no engine map mutation.
 *     THE SCENE-LOCK RAIL: never hold the scene shared_lock across this call.
 *   - decide(i) writes nothing but its return value. Diagnostic counting is done by the
 *     consumer's scan over the decision codes, never by the workers.
 *   - count < cutoff runs the SAME decide serially on the calling thread (job_parallel_for's
 *     serialCutoff), so the serial and parallel arms cannot disagree by construction — only
 *     the predicate can, and the predicate is one shared lambda.
 *   - Not reentrant: callers dispatch from the render thread outside every other
 *     job_parallel_for (the R4 nesting abort enforces it loudly).
 *
 * PIN classes (CLAUDE.md §PIN TAXONOMY): the chunks are FREE (POD in, POD out, any lane);
 * the caller's scan is PIN_SEQ(snapshot order); no Haskell thunk is forced anywhere, so
 * rule 2 (sole-forcer) is not engaged.
 *
 * Header-only on purpose: the standalone test (engine/tests/snapcull_kernel_test.cpp) links
 * job_system.cpp with stub ledger symbols and drives this template with synthetic
 * predicates across every interesting count, proving coverage (every index decided exactly
 * once) and sequence identity against a serial loop — independent of Vulkan and the engine.
 */

#include <cstddef>
#include <cstdint>
#include <vector>

#include "job_system.h"

/* Default chunk fan-out threshold. The membership walk's due-frame population is ~20-30k
 * objects; below 256 the dispatch overhead (F ≈ 0.10 ms) is not worth paying. */
static constexpr size_t kSnapCullDefaultCutoff = 256;

template <class Decide>
inline void snapCullChunked(size_t count, std::vector<uint8_t>& decision, const Decide& decide,
                            const char* tag, size_t cutoff = kSnapCullDefaultCutoff)
{
    if (decision.size() < count) decision.resize(count);
    if (count == 0) return;
    uint8_t* d = decision.data();
    job_parallel_for(count, [&](size_t b, size_t e) {
        for (size_t i = b; i < e; i++) d[i] = decide(i);
    }, tag, cutoff);
}
