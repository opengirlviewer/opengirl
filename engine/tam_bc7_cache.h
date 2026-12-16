// ---------------------------------------------------------------------------
// TAM tier T2 — the decoded-form (BC7 block) disk cache for avatar bake textures.
//
// WHY THIS EXISTS. 5-component avatar bakes are the one texture class nvJPEG2000
// cannot take (it caps at 4 components), so they are 100% of the residual CPU
// decode after the GPU decode lane landed 2026-08-03. Each is ~70ms of CPU, and
// it is paid again on every evict -> re-need cycle. The GPU-ready BC7 blocks
// already exist once per texture in ResourceManager::_bc7BlockBuffers[fi] and
// are discarded after the copy-to-image. This tier tees them to disk and reads
// them back on re-need, skipping BOTH the decode and the encode.
//
// SCOPE: bakes only (the CPU-decode class). GPU-lane textures do not need it.
//
// KEYING: bake UUID + discardLevel. A rebake is a new UUID, so invalidation is
// free. discardLevel is in the key because the DECODED RESOLUTION depends on it
// -- the design doc specified UUID-only, which would serve a 2048^2 cached blob
// to a caller that asked for discard 2 (512^2). That is a resolution mismatch
// the refit machine would chase forever. A re-need at a different level is a
// clean miss instead. See _TAM_DESIGN_2026-08-04.md sec 3.2 and this file's
// commit message.
//
// FORMAT VERSION is the second invalidation lever: bumping kFormatVersion
// invalidates the whole tier in one edit, which is the escape hatch if the BC7
// encoder or its shader ever changes.
//
// A MISSING OR MALFORMED .bc7 IS ONLY EVER A MISS -- never an error, never a
// correctness change. That property is what makes a second disk cap safe here
// (sec 3.6), and it must be re-checked before any future tier copies this shape.
// ---------------------------------------------------------------------------
#pragma once

#include <cstdint>
#include <cstddef>
#include <vector>

namespace tam {

// On-disk header. Fixed 32 bytes, little-endian, written and read as raw POD.
struct Bc7Header {
    uint32_t magic;          // kMagic
    uint32_t formatVersion;  // kFormatVersion
    uint32_t width;          // mip0 texel width  (post-discard decoded size)
    uint32_t height;         // mip0 texel height
    uint32_t mipLevels;      // <= ResourceManager::MAX_BC7_MIPS
    uint32_t discardLevel;   // part of the key; stored so a stale name cannot lie
    uint32_t blockBytes;     // payload length following this header
    uint32_t reserved;       // 0
};
static_assert(sizeof(Bc7Header) == 32, "Bc7Header must stay 32 bytes");

constexpr uint32_t kMagic         = 0x424D4154u;  // 'TAMB'
constexpr uint32_t kFormatVersion = 2u;

// ---- policy knobs (opt-OUT / numeric, per the ship-default-ON rule) --------
bool     enabled();        // OPENGIRL_TAM_BC7=0 disables. Default ON. A/B control arm.
bool     oracleEnabled();  // OPENGIRL_TAM_BC7_ORACLE=1. Default OFF (diagnostic).
bool     negctlEnabled();  // OPENGIRL_TAM_BC7_NEGCTL=1. Perturbs the oracle's cached
                           // copy so the memcmp MUST fire. Default OFF.
uint64_t capBytes();       // OPENGIRL_TAM_BC7_CAP_MB, default 1024 MB.

// ---- byte-size helper: total BC7 block bytes for a capped mip chain -------
// Mirrors ResourceManager's per-mip block arithmetic exactly (16 bytes/block,
// blocksX = ceil(mw/4), and mip L extent = max(1, dim >> L)). Any divergence
// between this and the copy pass is a corruption bug, so there is ONE formula.
uint64_t colorBlockBytesForMipChain(uint32_t width, uint32_t height, uint32_t mipLevels);
// Version2 payload: complete color chain then complete linear-data chain.
uint64_t blockBytesForMipChain(uint32_t width, uint32_t height, uint32_t mipLevels);

// ---- read path ------------------------------------------------------------
// Returns true and fills the out-params on a valid hit. Structural validation:
// magic, formatVersion, discardLevel, and blockBytes == blockBytesForMipChain().
// A file that fails any check is deleted and reported as a miss.
//
// ORACLE MODE: when oracleEnabled(), this stashes the cached blocks under the
// key and returns FALSE, so the caller takes the normal decode+encode path. The
// freshly encoded blocks then arrive at store() and are memcmp'd against the
// stash -- which is the property that actually matters ("what the cache would
// have served == what the GPU encodes today"), not merely that the file
// round-trips. See oracleTally().
bool lookup(const uint8_t uuid[16], int32_t discardLevel,
            std::vector<uint8_t>& outBlocks,
            uint32_t& outWidth, uint32_t& outHeight, uint32_t& outMipLevels);

// ---- write path -----------------------------------------------------------
// Hands (key, header, blocks) to the single writer thread. Non-blocking; the
// caller's vector is moved. Bounded queue -- if the writer falls behind, the
// item is DROPPED (and counted), because a dropped write is only a future miss.
void store(const uint8_t uuid[16], int32_t discardLevel,
           uint32_t width, uint32_t height, uint32_t mipLevels,
           std::vector<uint8_t>&& blocks);

// ---- gauge / lifecycle ----------------------------------------------------
// [TAM-BAKE] hits/misses/writes/bytes/evictions + the CPU-decode counter this
// increment exists to move. Cadence-gated internally; force=true always prints.
void reportGauge(bool force);

// [TAM-ORACLE] match/mismatch tallies. Returns mismatch count.
uint64_t oracleTally(uint64_t* outMatches, uint64_t* outMismatches);

// [DISKCAP-SCOPE] the subtree's own byte total, and whether it is seeded yet (false
// until the writer's start-up walk ends; r3: the writer starts at TAM init, see
// startAtInit). Read-only, any thread.
uint64_t diskBytes(bool* outSeeded);

// [DISKCAP-SCOPE r3] TAM init: start the writer so its first act, the subtree seed walk,
// runs on the writer thread at startup instead of at the session's first bc7 write.
// No-op when disabled or once shutdown has begun. Called from
// ResourceManager::initBC7ReadbackBuffers().
void startAtInit();

// [DISKCAP-SCOPE r3] The OS thread id the seed walk ran on (0 = not run). Test witness.
uint32_t seedThreadId();

// Counts a bake CPU decode (the primary metric's denominator). Called from the
// decode lanes when a 5-component decode falls to the CPU.
void noteBakeCpuDecode();

// [TAM-ABANDON lane-HPFEED 2026-11-27] Writes dropped at stop by the stop-drain cap. Test witness.
uint64_t stopDropCount();

// Drain (time-capped, [TAM-ABANDON]) + join the writer thread. Idempotent. A writer stuck in one
// filesystem call past the shutdown timeout is detached ([TAM-BAKE-ABANDON]), not terminated;
// OPENGIRL_TAM_SHUTDOWN_ABANDON=0 = the old drain-all + [TAM-BAKE-FATAL] std::terminate.
void shutdown();

} // namespace tam
