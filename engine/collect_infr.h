/* COLLECT-INFR (2026-09-05): swap-local effective texture contributions.
 * Only our collect texOf/full-refcount expressions are implemented here.
 * Input: one captured asset batch, plus the caller's material snapshot.
 * No scene read, mutex, GPU access, hash table, or worker dispatch.
 *
 * PIN_RENDER: entry/scratch ownership; call only on hs-render and consume all
 * output before another call. FREE: the transform over these immutable bytes.
 */
#ifndef COLLECT_INFR_H
#define COLLECT_INFR_H
#include "scene_object_manager.h"
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

/* Material rows: 16-byte key followed by ten 16-byte texture UUIDs (176 bytes),
 * strictly ascending unique keys. Missing slots are zero. Nulls are filtered;
 * no other texture-admission filter belongs to this collect lane.
 * Counts == 0xffff mean absent, independently for the two raw pools. Walks are
 * clipped to texN/matN EXACTLY as the existing Haskell asset-row decoder does.
 *
 * Outputs: dictionary[uniqueN][16] ascending unique UUID bytes;
 * refs[uniqueN] counts contributing rows (one count per deduplicated row);
 * offsets[n+1], indices[outN] give each row's ascending dictionary-index list.
 * Pointers remain valid until the next call; no output aliases input storage.
 * stats[4] = uniqueN, outN, scratch-growth events, retained scratch KiB.
 * Return 0 on invalid bounds or allocation failure: caller decodes the SAME
 * captured raw rows through the legacy path. No partial result may be used.
 */
SCENE_API uint32_t collect_infr_abi(void); /* version 2, material stride 176;93 raw textures per object */
SCENE_API uint32_t collect_infr_build(
    const uint8_t* tex, uint32_t texN, const uint16_t* texCounts,
    const uint8_t* mat, uint32_t matN, const uint16_t* matCounts, uint32_t n,
    const uint8_t* materials, uint32_t materialN,
    const uint8_t** dictionary, const uint32_t** refs,
    const uint32_t** offsets, const uint32_t** indices, uint32_t* stats);

#ifdef __cplusplus
}
#endif
#endif
