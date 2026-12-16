/* ladder_cancel.h -- [lane-QD 2026-10-17, Envy A2 ruling + lane-OP's convention] the cooperative-cancel poll of the decimator's
 * CPU confirm (ladder_pixcpu) and FINE geo certificate (ladder_geocert).
 *
 * The predicate is lane-OP's: bool (*)(), nullptr = never cancelled; the pool passes simplify_cancel_poll (mesh_simplify.h), which
 * is sticky once true (g_stop, or t_slackCancelled until the next job). Once a poll sees true the work is CANCELLED, and that is
 * sticky here too: the predicate is not called again and every later call of the owning Ctx fails at once. CANCELLED is reported
 * apart from a quality reject (the owner's cancelled() accessor) and nothing partial is ever published to a cache.
 *
 * Work-weighted: tick(w) adds w work units and calls the predicate once per kStride units. Callers tick at batch boundaries with
 * the batch's size (raster samples, compare pixels, vertices, hash items), so the normal path pays one add + compare per batch and
 * the time between two polls is bounded by work (tens of microseconds), not by how a loop happens to be shaped. A poll never
 * touches the arithmetic or its order: with a nullptr or a never-true predicate every output stays byte-identical. */
#pragma once

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <utility>
#include <vector>

namespace ladder_cancel {

using Fn = bool (*)();
constexpr uint32_t kStride = 4096;

struct Poll {
    Fn fn = nullptr;
    bool hit = false;
    uint32_t n = 0;
    uint64_t calls = 0;   /* predicate calls (the unit test's stride check) */
    explicit Poll(Fn f = nullptr) : fn(f) {}
    /* add w units; true = cancelled (now or earlier) */
    bool tick(uint32_t w = 1) {
        if (hit) return true;
        if (!fn) return false;
        n += w;
        if (n < kStride) return false;
        n = 0; ++calls;
        hit = fn();
        return hit;
    }
    /* poll at once (stage boundaries) */
    bool now() {
        if (hit) return true;
        if (!fn) return false;
        ++calls;
        hit = fn();
        return hit;
    }
};

/* v.resize(n, x) in polled 64 K-element pieces (the big per-raster buffers: one unpolled memset of ~60 MB is ~10 ms). Same final
 * content as v.resize(n, x); with no predicate it IS that call. false = cancelled (v is then partial: the caller drops it). */
template <class T> bool polledResize(std::vector<T>& v, size_t n, const T& x, Poll& pl) {
    if (v.size() >= n || !pl.fn) { v.resize(n, x); return !pl.hit; }
    v.reserve(n);
    while (v.size() < n) {
        v.resize(std::min(n, v.size() + (size_t)65536), x);
        if (pl.tick(4096)) return false;
    }
    return true;
}

/* std::sort of integer keys in polled pieces: 8 K-key runs by std::sort, then bottom-up merges that tick every 4096 keys. Keys of
 * one integer type have ONE sorted order whatever the algorithm, so the result equals std::sort's; with no predicate it IS
 * std::sort. false = cancelled (v is then unusable: the caller drops it). */
template <class K> bool polledSort(std::vector<K>& v, Poll& pl) {
    const size_t n = v.size(), run = 8192;
    if (!pl.fn) { std::sort(v.begin(), v.end()); return !pl.hit; }
    for (size_t i = 0; i < n; i += run) {
        std::sort(v.begin() + (std::ptrdiff_t)i, v.begin() + (std::ptrdiff_t)std::min(n, i + run));
        if (pl.tick(4096)) return false;
    }
    if (n <= run) return true;
    std::vector<K> buf;   /* = buf(n): value-initialised in polled pieces (ON1 review 4513 R5) */
    if (!polledResize(buf, n, K(), pl)) return false;
    std::vector<K>* src = &v;
    std::vector<K>* dst = &buf;
    for (size_t w = run; w < n; w *= 2) {
        for (size_t lo = 0; lo < n; lo += 2 * w) {
            const size_t mid = std::min(n, lo + w), hi = std::min(n, lo + 2 * w);
            size_t a = lo, b = mid, o = lo;
            const K* s = src->data();
            K* d = dst->data();
            while (a < mid && b < hi) {
                d[o++] = (s[b] < s[a]) ? s[b++] : s[a++];
                if ((o & 4095) == 0 && pl.tick(4096)) return false;
            }
            /* the merge tails tick too (R5): an already-ordered run copies a whole half here */
            while (a < mid) { d[o++] = s[a++]; if ((o & 4095) == 0 && pl.tick(4096)) return false; }
            while (b < hi) { d[o++] = s[b++]; if ((o & 4095) == 0 && pl.tick(4096)) return false; }
        }
        std::swap(src, dst);
    }
    if (src != &v) v.swap(buf);
    return true;
}

}  // namespace ladder_cancel
