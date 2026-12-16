#include "palette_manager.h"
#include <cstdio>

PaletteManager::~PaletteManager() {
    clear();
}

uint32_t PaletteManager::registerPalette(const float* joints, uint32_t jointCount) {
    if (!joints || jointCount == 0) return 0;

    uint32_t id = _nextId++;
    PaletteEntry entry;
    entry.jointCount = jointCount;
    entry.data = new float[static_cast<size_t>(jointCount) * 16];
    memcpy(entry.data, joints, static_cast<size_t>(jointCount) * 16 * sizeof(float));

    _palettes[id] = entry;
    return id;
}

void PaletteManager::updatePalette(uint32_t paletteId, const float* joints, uint32_t jointCount) {
    if (!joints || jointCount == 0) return;

    auto it = _palettes.find(paletteId);
    if (it == _palettes.end()) return;

    auto& entry = it->second;
    // Only copy up to the registered size (don't overflow)
    uint32_t copyCount = (jointCount < entry.jointCount) ? jointCount : entry.jointCount;
    memcpy(entry.data, joints, static_cast<size_t>(copyCount) * 16 * sizeof(float));
}

void PaletteManager::updatePaletteRange(uint32_t paletteId, const float* joints,
                                        uint32_t firstJoint, uint32_t count) {
    if (!joints || count == 0) return;

    auto it = _palettes.find(paletteId);
    if (it == _palettes.end()) return;

    auto& entry = it->second;
    if (firstJoint >= entry.jointCount) return;
    // Clamp so [firstJoint, firstJoint+count) never overruns the registered size.
    if (firstJoint + count > entry.jointCount) count = entry.jointCount - firstJoint;
    // `joints` is full-buffer base — apply firstJoint*16 to BOTH src and dst so the
    // dirty indices map 1:1 to the CPU write and the GPU push (symmetric with the
    // engine markPaletteDirty range).
    memcpy(entry.data + static_cast<size_t>(firstJoint) * 16,
           joints      + static_cast<size_t>(firstJoint) * 16,
           static_cast<size_t>(count) * 16 * sizeof(float));
}

const float* PaletteManager::getPalettePtr(uint32_t paletteId) const {
    auto it = _palettes.find(paletteId);
    if (it == _palettes.end()) return nullptr;
    return it->second.data;
}

uint32_t PaletteManager::getJointCount(uint32_t paletteId) const {
    auto it = _palettes.find(paletteId);
    if (it == _palettes.end()) return 0;
    return it->second.jointCount;
}

uint32_t PaletteManager::getIdFromPtr(const float* ptr) const {
    if (!ptr) return 0;
    for (const auto& [id, entry] : _palettes) {
        if (entry.data == ptr) return id;
    }
    return 0;
}

void PaletteManager::removePalette(uint32_t paletteId) {
    auto it = _palettes.find(paletteId);
    if (it != _palettes.end()) {
        delete[] it->second.data;
        _palettes.erase(it);
    }
}

void PaletteManager::clear() {
    for (auto& [id, entry] : _palettes) {
        delete[] entry.data;
    }
    _palettes.clear();
    _nextId = 1;
}
