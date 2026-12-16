#pragma once
#include "renderer_c_api.h"
#include <cstdint>

/* AV-ADM (lane-HPSCENE 2026-11-19, spike paper lane-HPSCENE_SPIKE_PAPER_2026-11-19.md sec 5-6).
 *
 * The AVLOAD off-frustum avatar admit pass (Viewer.Frame.AvatarResidency.computeAvatarAdmit, every 8th frame)
 * used to test EVERY part of EVERY delivered avatar against two Haskell Set LLUUID (resolved, fp) plus a
 * distMap lookup, ~15K ByteString-keyed lookups a run. Here the engine keeps a root-lid -> part-mesh-uuid table
 * (pushed by Haskell only when the admit journal's groups change) and returns per requested root the four
 * numbers the pass needs: (nParts, nRes, inFr, allIn). Haskell keeps the rank / select / owed / band decision.
 *
 * PIN CLASS: PIN_RENDER for every entry point. The only caller is the admit pass on hs-render. The table is
 * render-thread-owned and takes no lock; the resolved test takes g_live_mesh_mutex ONCE per call, alone
 * (mesh_resolved_mask_impl); the fp test reads g_fpMids, render-thread-owned (engine_fp_contains). No Haskell
 * thunk is forced here (POD in, POD out), so PIN_SOLE_FORCER is not engaged. No palette, no frees, no
 * texture_manager locks.
 *
 * Row layout (out, 4 x uint32 per requested lid, request order): nParts, nRes, inFr (0/1), allIn (0/1).
 *   nParts = length of the root's part list AS PUSHED (duplicates counted, like Haskell `length`)
 *   nRes   = parts (with multiplicity) whose uuid is a key of g_mesh_by_uuid
 *   inFr   = any part in g_fpMids;  allIn = nParts > 0 && every part in g_fpMids
 *   a lid with no table entry reads (0, 0, 0, 0) == Haskell `Map.findWithDefault []`.
 * flags (diagnostic NEGCTLs, gate legs only):
 *   push  bit 1 (2) = NEGCTL=2: the stored table drops the LAST part of EVERY root that has parts.
 *   stats bit 0 (1) = NEGCTL=1: nRes + 1 on the first requested row with nParts > 0. */
extern "C" {
/* Replace the table. lids strictly ascending; counts[k] parts for lids[k]; parts = sum(counts) x 16 bytes.
 * Returns the number of parts stored, or 0xFFFFFFFF on malformed input (table left EMPTY). */
RENDERER_API uint32_t engine_avadm_push(const uint32_t* lids, uint32_t nRoots, const uint32_t* counts,
                                        const uint8_t* parts, uint32_t nParts, uint32_t flags);
/* Rows for n requested lids into outRows (4n uint32). Returns the number of parts tested. */
RENDERER_API uint32_t engine_avadm_stats(const uint32_t* lids, uint32_t n, uint32_t flags, uint32_t* outRows);
/* Per-uuid bits for the pass's refusal-witness list: bit 0 = resolved, bit 1 = in fp. Returns n. */
RENDERER_API uint32_t engine_avadm_part_bits(const uint8_t* uuids, uint32_t n, uint8_t* outBits);
/* QC fixture: the SAME push parse + gather + tally as production, over a local table and caller-supplied
 * resolved / fp uuid sets (any order, duplicates allowed) instead of the live engine state. Returns parts
 * tested, or 0xFFFFFFFF on malformed table input. */
RENDERER_API uint32_t engine_avadm_fixture(const uint32_t* lids, uint32_t nRoots, const uint32_t* counts,
                                           const uint8_t* parts, uint32_t nParts,
                                           const uint32_t* reqLids, uint32_t nReq,
                                           const uint8_t* resSet, uint32_t nResSet,
                                           const uint8_t* fpSet, uint32_t nFpSet,
                                           uint32_t flags, uint32_t* outRows);
/* Counters: out4 = {pushes, statsCalls, partsTestedCum, tableParts}. Render thread. */
RENDERER_API void engine_avadm_counters(uint64_t* out4);
}
