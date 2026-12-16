#pragma once

// PaletteManager — Engine-owned bone palette storage with stable pointers.
//
// Problem: updateJointSSBO() deduplicates palettes by pointer identity.
// Scene graph copies joint data into its own buffers, giving each mesh
// a unique pointer — defeating dedup and causing joint SSBO overflow
// (130 meshes × 159 joints > 16,384 limit).
//
// Solution: Haskell registers each unique palette once via registerPalette(),
// gets a stable paletteId. Multiple meshes sharing the same palette use the
// same paletteId. At commit time, getPalettePtr(id) returns the SAME pointer
// for the same id, so updateJointSSBO's pointer dedup works correctly.

#include <unordered_map>
#include <cstdint>
#include <cstring>

class PaletteManager {
public:
    PaletteManager() = default;
    ~PaletteManager();

    // Non-copyable, non-movable (raw pointers)
    PaletteManager(const PaletteManager&) = delete;
    PaletteManager& operator=(const PaletteManager&) = delete;

    // Register a new palette. Allocates storage, copies data. Returns paletteId (>0).
    // Haskell caches the returned id per (avatarUUID, jointNameHash).
    uint32_t registerPalette(const float* joints, uint32_t jointCount);

    // Update palette data in-place (for animation). Pointer stays stable.
    // jointCount must match the registered count.
    void updatePalette(uint32_t paletteId, const float* joints, uint32_t jointCount);

    // Ranged in-place update (dirty-range push, OPENGIRL_PAL_SPARSE_PUSH). `joints`
    // is the FULL palette base (same buffer as updatePalette); the engine reads
    // joints + firstJoint*16 and writes entry.data + firstJoint*16. Bounds-checked
    // + clamped to the registered jointCount. Pointer stays stable (copy semantics).
    void updatePaletteRange(uint32_t paletteId, const float* joints,
                            uint32_t firstJoint, uint32_t count);

    // Get stable pointer for a paletteId. Used by commit() to set
    // SkinnedDrawCommand.jointMatrices — same id → same pointer → dedup works.
    const float* getPalettePtr(uint32_t paletteId) const;

    // Get joint count for a palette.
    uint32_t getJointCount(uint32_t paletteId) const;

    // Reverse lookup: pointer (returned by getPalettePtr) → paletteId.
    // Used by updateJointSSBO under B1_ENABLE to reverse-map dedup'd palette
    // pointers back to their ids for compute job queueing. O(n) over palette
    // count; n is small (~thousands).
    uint32_t getIdFromPtr(const float* ptr) const;

    // Remove a single palette.
    void removePalette(uint32_t paletteId);

    // Clear all palettes (call on TP).
    void clear();

    uint32_t count() const { return static_cast<uint32_t>(_palettes.size()); }

private:
    struct PaletteEntry {
        float* data = nullptr;       // heap-allocated, stable pointer
        uint32_t jointCount = 0;
    };

    std::unordered_map<uint32_t, PaletteEntry> _palettes;
    uint32_t _nextId = 1;  // 0 reserved for "no palette"
};
