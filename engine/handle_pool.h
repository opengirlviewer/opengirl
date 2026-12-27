#pragma once

#include <cstdint>
#include <vector>
#include <functional>
#include "renderer_types.h"

// ======================================================================
// Handle Pool — Milestone 6
//
// Generic generation-validated handle pool. O(1) alloc/get/free via free list.
// Freed slots increment generation; stale handles are rejected.
// ======================================================================

template <typename T, HandleType TAG>
class HandlePool {
public:
    // Allocate a slot, return a handle. The slot's data is default-constructed.
    uint64_t allocate() {
        uint32_t index;
        if (!_freeList.empty()) {
            index = _freeList.back();
            _freeList.pop_back();
            _slots[index].alive = true;
        } else {
            index = static_cast<uint32_t>(_slots.size());
            Slot slot;
            slot.alive = true;
            slot.generation = 1;
            _slots.push_back(slot);
        }
        return encodeHandle(_slots[index].generation, TAG, index);
    }

    // The handle the next allocate() returns. Nothing is taken.
    uint64_t peekNext() const {
        if (_freeList.empty()) return encodeHandle(1, TAG, static_cast<uint32_t>(_slots.size()));
        return encodeHandle(_slots[_freeList.back()].generation, TAG, _freeList.back());
    }

    // Get a pointer to the stored data, or nullptr if handle is invalid/stale.
    T* get(uint64_t handle) {
        uint16_t gen;
        HandleType type;
        uint32_t index;
        decodeHandle(handle, gen, type, index);
        if (type != TAG || index >= _slots.size()) return nullptr;
        auto& slot = _slots[index];
        if (!slot.alive || slot.generation != gen) return nullptr;
        return &slot.data;
    }

    const T* get(uint64_t handle) const {
        uint16_t gen;
        HandleType type;
        uint32_t index;
        decodeHandle(handle, gen, type, index);
        if (type != TAG || index >= _slots.size()) return nullptr;
        auto& slot = _slots[index];
        if (!slot.alive || slot.generation != gen) return nullptr;
        return &slot.data;
    }

    // Free a slot. Increments generation so stale handles fail validation.
    void free(uint64_t handle) {
        uint16_t gen;
        HandleType type;
        uint32_t index;
        decodeHandle(handle, gen, type, index);
        if (type != TAG || index >= _slots.size()) return;
        auto& slot = _slots[index];
        if (!slot.alive || slot.generation != gen) return;
        slot.alive = false;
        slot.generation++;
        slot.data = T{};
        _freeList.push_back(index);
    }

    // Iterate over all alive slots.
    void forEach(const std::function<void(T&)>& fn) {
        for (auto& slot : _slots) {
            if (slot.alive) {
                fn(slot.data);
            }
        }
    }

    void clear() {
        _slots.clear();
        _freeList.clear();
    }

private:
    struct Slot {
        T data = {};
        uint16_t generation = 1;
        bool alive = false;
    };

    std::vector<Slot> _slots;
    std::vector<uint32_t> _freeList;
};
