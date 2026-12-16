#pragma once
#include <algorithm>
#include <cstdint>
#include <vector>

// PIN_ENGINE. Resolved draw order is preserved; capacity overflow always leaves
// UINT32_MAX so the existing vertex path renders the draw without combined data.
class SkinCombinedPlan {
public:
    static constexpr uint32_t DrawCap = 131072, PairCap = 65535;
    static constexpr uint32_t MatrixCap = 1024 * 1024, TableCap = DrawCap * 2;
    struct Draw { uint32_t instance, joint, inverseBind, count; };
    struct Pair { uint32_t joint, inverseBind, output, count; };
    explicit SkinCombinedPlan(uint32_t capacity = MatrixCap, bool reuse = true) : offsets(DrawCap, UINT32_MAX),
        _table(TableCap), _capacity(std::min(capacity, MatrixCap)), _reuse(reuse) {
        inputs.reserve(DrawCap); pairs.reserve(PairCap);
        if (_reuse) { _previous.reserve(DrawCap); _inputOffsets.reserve(DrawCap); _journal.reserve(DrawCap); }
    }
    void begin() { inputs.clear(); }
    void gather(uint32_t instance, uint32_t joint, uint32_t inverseBind, uint32_t count) {
        if (instance < DrawCap && inverseBind != UINT32_MAX && count)
            inputs.push_back({instance, joint, inverseBind, count});
    }
    void finish() {
        // Only the resolved dispatch/offset plan is reused. GPU matrix products
        // still run every frame over the current palette and inverse-bind data.
        // Dispatch pairs depend on the full ordered (joint, inverseBind, count)
        // keys. Destination transforms follow this frame's static draws and can
        // move independently; scatter to CURRENT destinations even on a hit.
        // No pointer identity, hash-only acceptance or palette lifetime is assumed.
        lastKeyDifference = -1;
        lastKeyDelta = 0;
        size_t prefix = 0;
        if (_reuse && _previousValid) {
            const size_t common = std::min(inputs.size(), _previous.size());
            for (; prefix < common; ++prefix) {
                const Draw& a = inputs[prefix]; const Draw& b = _previous[prefix];
                if (a.joint != b.joint || a.inverseBind != b.inverseBind || a.count != b.count) {
                    lastKeyDelta = (a.joint != b.joint ? 1u : 0u) |
                        (a.inverseBind != b.inverseBind ? 2u : 0u) | (a.count != b.count ? 4u : 0u);
                    lastKeyDifference = static_cast<int32_t>(prefix); break;
                }
            }
        }
        lastPrefix = prefix;
        lastReused = _reuse && _previousValid && prefix == inputs.size() && prefix == _previous.size();
        if (lastReused) { ++reuseHits; scatter(prefix); return; }
        ++rebuilds;
        if (prefix) {
            ++partialHits;
            // Undo a SUFFIX of first insertions, including rejected unique keys.
            // A retained probe chain cannot contain a later insertion: that slot
            // was empty when the retained key was inserted. Removing ALL later
            // entries therefore restores the exact prefix table, without holes
            // in retained probe chains. This is not arbitrary-key deletion.
            while (!_journal.empty() && _journal.back().firstInput >= prefix) {
                Entry& e = _table[_journal.back().slot];
                requested -= e.count; --distinct;
                if (e.offset != UINT32_MAX) { matrices -= e.count; pairs.pop_back(); }
                e.epoch = 0;
                _journal.pop_back();
            }
            _inputOffsets.resize(prefix);
        } else {
            ++fullRebuilds;
            _journal.clear(); _inputOffsets.clear();
            pairs.clear(); matrices = distinct = 0; requested = 0;
            if (++_epoch == 0) { std::fill(_table.begin(), _table.end(), Entry{}); _epoch = 1; }
        }
        fallback = 0;
        if (!_reuse) std::fill(offsets.begin(), offsets.end(), UINT32_MAX);
        for (size_t i = prefix; i < inputs.size(); ++i) {
            const Draw& d = inputs[i];
            uint32_t slot = hash(d) & (TableCap - 1);
            Entry* found = nullptr;
            for (uint32_t probe = 0; probe < TableCap; ++probe, slot = (slot + 1) & (TableCap - 1)) {
                Entry& e = _table[slot];
                if (e.epoch != _epoch) {
                    e = {d.joint, d.inverseBind, d.count, UINT32_MAX, _epoch};
                    if (_reuse) _journal.push_back({slot, i});
                    ++distinct; requested += d.count;
                    if (d.count <= _capacity - matrices && pairs.size() < PairCap) {
                        e.offset = matrices;
                        pairs.push_back({d.joint, d.inverseBind, matrices, d.count});
                        matrices += d.count;
                    }
                    found = &e; break;
                }
                if (e.joint == d.joint && e.inverseBind == d.inverseBind && e.count == d.count) {
                    found = &e; break;
                }
            }
            // Production visits at most DrawCap transforms, so the table is at
            // most half full. This guard also makes malformed excess input safe.
            const uint32_t offset = found ? found->offset : UINT32_MAX;
            // Keep per-INPUT values: duplicate destinations must still follow
            // input order on a later scatter (the last input wins).
            if (_reuse) _inputOffsets.push_back(offset);
            else {
                offsets[d.instance] = offset;
                if (offset == UINT32_MAX) ++fallback;
            }
        }
        if (_reuse) { scatter(prefix); _previous = inputs; _previousValid = true; }
    }
    std::vector<Draw> inputs;
    std::vector<Pair> pairs;
    std::vector<uint32_t> offsets;
    uint32_t matrices = 0, fallback = 0, distinct = 0;
    uint64_t requested = 0;
    uint64_t reuseHits = 0, rebuilds = 0, remapHits = 0, partialHits = 0, fullRebuilds = 0;
    size_t lastPrefix = 0;
    bool lastReused = false;
    int32_t lastKeyDifference = -1;
    uint32_t lastKeyDelta = 0;
private:
    struct Entry { uint32_t joint=0, inverseBind=0, count=0, offset=0, epoch=0; };
    struct Insertion { uint32_t slot; size_t firstInput; };
    void scatter(size_t prefix) {
        std::fill(offsets.begin(), offsets.end(), UINT32_MAX);
        fallback = 0;
        bool remapped = false;
        for (size_t i = 0; i < inputs.size(); ++i) {
            const uint32_t value = _inputOffsets[i];
            offsets[inputs[i].instance] = value;
            if (value == UINT32_MAX) ++fallback;
            if (i < prefix) remapped |= inputs[i].instance != _previous[i].instance;
        }
        if (remapped) ++remapHits;
    }
    static uint64_t hash(const Draw& d) {
        uint64_t x = (uint64_t(d.joint) << 32) | d.inverseBind;
        x ^= uint64_t(d.count) * 0x9e3779b97f4a7c15ull;
        x = (x ^ (x >> 30)) * 0xbf58476d1ce4e5b9ull;
        x = (x ^ (x >> 27)) * 0x94d049bb133111ebull;
        return x ^ (x >> 31);
    }
    std::vector<Entry> _table;
    uint32_t _capacity, _epoch = 0;
    std::vector<Draw> _previous;
    std::vector<uint32_t> _inputOffsets;
    std::vector<Insertion> _journal;
    bool _reuse, _previousValid = false;
    friend struct SkinCombinedPlanTestAccess;
};
