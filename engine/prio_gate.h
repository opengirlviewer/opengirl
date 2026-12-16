/* prio_gate.h -- [P1b lane M 2026-10-11] the ONE admission primitive for the ladder pacers: lane LB's GPU granule_acquire
 * (lanes/lane-LB_ADMIT_SPEC_2026-10-11.md §1, 7b569f34) and lane M's P1b CPU tokens (lanes/lane-M_PACER_PREREG_2026-10-11.md
 * §P1b). Envy 10-11 04:3x: one implementation for both. Header-only, no engine dependency (a selftest compiles it alone).
 *
 * UNITS are the owner's: P1b = one unit per CPU token, capacity k (the render-thread controller sets it); a GPU granule can
 * use microseconds of budget. acquire(key, units, cancel) blocks until granted and returns the units granted, or 0 AT ONCE
 * when the gate is closed or the caller's cancel predicate fires (cancel / close / restore never block a closing pool,
 * ADMIT_SPEC §1 amendment). Every grant is released with release(units), exactly once.
 *
 * GRANT ORDER. Head of line: only the first waiter in this order can be granted, so nothing overtakes it.
 *   1. protected waiters (prioKey bit 62 CLEAR: on-frustum within DD, the owner's rule), lowest prioKey first;
 *   2. RESUMES, only on a gate built with a freshBit (P1b: bit 61): unprotected waiters whose key has that bit CLEAR, lowest
 *      prioKey first. A resume holds work in progress (a decoded mesh), so aging must not put fresh starts ahead of it
 *      (lane LB review F2). A gate without a freshBit (LB's GPU granule: every granule is mid-job) has no such class;
 *   3. unprotected waiters older than kAgeMs (2 s), oldest first (bounded starvation, ADMIT_SPEC §1 amendment);
 *   4. the other unprotected waiters, lowest prioKey first.
 *   Ties go by arrival. The rest of the key is the caller's layout (lane LB's §2 prioKey: protected bit, then the estimate).
 * A new acquire never barges past a queued waiter: it is granted at once only when no UNGRANTED waiter exists and its units
 * fit (a granted waiter that has not woken yet is not ahead of anyone; LB F1).
 * A grant bigger than the whole capacity still runs, alone (in_use 0), so no request can wait forever on its own size.
 * CAPACITY 0 admits nothing (a shut valve; LB F5): the owner raises it, or close()s. P1b never sets it (k_min 2).
 * CLOSED: no grant at all after close(), not even to a waiter still queued (LB F3); grants made before it stay valid.
 * PASS-THROUGH (set_pass_through(true)): grants at once, still counted, so release stays symmetric (the GPU granule outside
 * [LOAD-WINDOW], ADMIT_SPEC §1). P1b never sets it: the CPU controller stays on in play (Envy 03:4x).
 *
 * LOCKS: one leaf mutex. Never call into the gate while holding another lock; the gate takes none inside, and the cancel
 * predicate runs with the gate's lock RELEASED (a throw from it counts as a cancel; LB F4). PIN: FREE (any thread).
 * DIAGNOSTICS: per-class wait histograms (log2 microseconds), queued acquires, a "someone queued" flag the controller takes
 * once per cycle, and protectedFirstViolations: a self-check (a grant to an unprotected waiter while a protected one waits)
 * that must stay 0. */
#pragma once

#include <algorithm>
#include <chrono>
#include <condition_variable>
#include <cstdint>
#include <cstring>
#include <mutex>
#include <vector>

namespace pacer {

constexpr uint64_t kUnprotectedBit = 1ull << 62;
inline bool key_protected(uint64_t key) { return (key & kUnprotectedBit) == 0; }

class PrioGate {
public:
    static constexpr int64_t kAgeMs = 2000;
    static constexpr int kBins = 32;   /* wait histogram: bin b holds waits in [2^b, 2^(b+1)) us; bin 0 also holds 0 */
    struct Stats {
        uint64_t fast = 0;             /* granted at once (nobody queued, units fit) */
        uint64_t queued = 0;           /* had to wait */
        uint64_t cancelled = 0, closedOut = 0;
        uint64_t violations = 0;       /* protected-first self-check: must stay 0 */
        uint64_t hist[2][kBins] = {};  /* [0] protected, [1] unprotected: waits of queued acquires that were granted */
        int maxWaiters = 0;
    };

    /* freshBit: 0 = no resume class; else the key bit a FRESH start sets and a resume clears (grant order class 2) */
    explicit PrioGate(int64_t cap = 1, uint64_t freshBit = 0) : cap_(cap < 0 ? 0 : cap), freshBit_(freshBit) {}
    void set_capacity(int64_t cap) {
        bool any;
        { std::lock_guard<std::mutex> lk(mu_); cap_ = std::max<int64_t>(0, cap); any = grantLocked(); }
        if (any) cv_.notify_all();
    }
    int64_t capacity() const { std::lock_guard<std::mutex> lk(mu_); return cap_; }
    void set_pass_through(bool on) {
        bool any;
        { std::lock_guard<std::mutex> lk(mu_); pass_ = on; any = grantLocked(); }
        if (any) cv_.notify_all();
    }
    /* Every waiter returns 0 now; every later acquire returns 0 at once. Grants already held stay valid (release them). */
    void close() {
        { std::lock_guard<std::mutex> lk(mu_); closed_ = true; }
        cv_.notify_all();
    }

    /* cancel: nullptr = none; else polled every kPollMs with the gate's lock released (true = give up, return 0). */
    int64_t acquire(uint64_t key, int64_t units, bool (*cancel)() = nullptr) {
        if (units <= 0) return 0;
        std::unique_lock<std::mutex> lk(mu_);
        if (closed_) { ++st_.closedOut; return 0; }
        if (pass_ || (ungranted_ == 0 && fitsLocked(units))) { inUse_ += units; ++st_.fast; return units; }
        Waiter w{ key, units, nowMs(), seq_++, false };
        q_.push_back(&w);
        ++ungranted_;
        const bool anyNow = grantLocked();   /* a new head may outrank the queue; usually nothing fits */
        if (w.granted) {   /* granted on arrival: not a wait, so no "someone queued" signal for the controller (LB F1) */
            q_.erase(std::find(q_.begin(), q_.end(), &w));
            ++st_.fast;
            lk.unlock();
            cv_.notify_all();   /* the same grantLocked may have granted others */
            return units;
        }
        if (anyNow) cv_.notify_all();
        st_.maxWaiters = std::max(st_.maxWaiters, ungranted_);
        ++st_.queued;
        waited_ = true;
        const int64_t t0 = nowUs();
        bool gaveUp = false;
        for (;;) {
            if (w.granted || closed_) break;
            if (!cancel) { cv_.wait(lk); continue; }
            cv_.wait_for(lk, std::chrono::milliseconds(kPollMs));
            if (w.granted || closed_) break;
            lk.unlock();
            bool c;
            try { c = cancel(); } catch (...) { c = true; }   /* LB F4: a throw is a cancel; w never dangles in q_ */
            lk.lock();
            if (c && !w.granted) { gaveUp = true; break; }
        }
        q_.erase(std::find(q_.begin(), q_.end(), &w));
        if (w.granted) {   /* granted (before any close) wins over a close / cancel that came after it: the caller releases it */
            const int64_t us = nowUs() - t0;
            int b = 0;
            while (b + 1 < kBins && (int64_t(1) << (b + 1)) <= us) ++b;
            ++st_.hist[key_protected(key) ? 0 : 1][b];
            return units;
        }
        --ungranted_;
        if (gaveUp) ++st_.cancelled; else ++st_.closedOut;
        const bool any = grantLocked();   /* this waiter may have been the head */
        lk.unlock();
        if (any) cv_.notify_all();
        return 0;
    }
    void release(int64_t units) {
        if (units <= 0) return;
        bool any;
        {
            std::lock_guard<std::mutex> lk(mu_);
            inUse_ = std::max<int64_t>(0, inUse_ - units);
            any = grantLocked();
        }
        if (any) cv_.notify_all();
    }

    /* the controller's contention signal: did any acquire queue since the last call? */
    bool take_waited() { std::lock_guard<std::mutex> lk(mu_); const bool w = waited_; waited_ = false; return w; }
    struct Now { int waiters = 0, protWaiters = 0; int64_t inUse = 0, cap = 0; };
    Now now() const {
        std::lock_guard<std::mutex> lk(mu_);
        Now n; n.inUse = inUse_; n.cap = cap_;
        for (const Waiter* w : q_) if (!w->granted) { ++n.waiters; if (key_protected(w->key)) ++n.protWaiters; }
        return n;
    }
    Stats stats() const { std::lock_guard<std::mutex> lk(mu_); return st_; }
    /* a histogram percentile (0..1) of a stats delta, as the bin's upper edge in ms; -1 = no samples */
    static double pct_ms(const uint64_t (&h)[kBins], double p) {
        uint64_t n = 0;
        for (int b = 0; b < kBins; ++b) n += h[b];
        if (n == 0) return -1.0;
        const uint64_t want = (uint64_t)(p * (double)(n - 1)) + 1;
        uint64_t c = 0;
        for (int b = 0; b < kBins; ++b) { c += h[b]; if (c >= want) return (double)(int64_t(1) << (b + 1)) / 1000.0; }
        return (double)(int64_t(1) << kBins) / 1000.0;
    }

private:
    static constexpr int kPollMs = 20;
    struct Waiter { uint64_t key; int64_t units; int64_t t0Ms; uint64_t seq; bool granted; };
    static int64_t nowUs() {
        return std::chrono::duration_cast<std::chrono::microseconds>(std::chrono::steady_clock::now().time_since_epoch()).count();
    }
    static int64_t nowMs() { return nowUs() / 1000; }
    /* 0 protected, 1 resume (freshBit_ gates only), 2 aged unprotected, 3 unprotected */
    int cls(const Waiter& w, int64_t t) const {
        if (key_protected(w.key)) return 0;
        if (freshBit_ && !(w.key & freshBit_)) return 1;
        return t - w.t0Ms >= kAgeMs ? 2 : 3;
    }
    bool before(const Waiter& a, const Waiter& b, int64_t t) const {
        const int ca = cls(a, t), cb = cls(b, t);
        if (ca != cb) return ca < cb;
        if (ca == 2) return a.seq < b.seq;          /* aged: oldest first */
        if (a.key != b.key) return a.key < b.key;
        return a.seq < b.seq;
    }
    /* mu_ held: do `units` fit now? cap 0 admits nothing (F5); a request bigger than cap runs alone (in_use 0) */
    bool fitsLocked(int64_t units) const { return cap_ > 0 && (inUse_ + units <= cap_ || inUse_ == 0); }
    bool grantLocked() {   /* mu_ held: grant heads of line while they fit; true = someone was granted */
        if (closed_) return false;                   /* F3: nothing starts after close() */
        bool any = false;
        const int64_t t = nowMs();
        for (;;) {
            Waiter* best = nullptr;
            for (Waiter* w : q_) if (!w->granted && (!best || before(*w, *best, t))) best = w;
            if (!best) break;
            if (!pass_ && !fitsLocked(best->units)) break;
            if (!key_protected(best->key))
                for (const Waiter* w : q_) if (!w->granted && w != best && key_protected(w->key)) { ++st_.violations; break; }
            best->granted = true;
            --ungranted_;
            inUse_ += best->units;
            any = true;
        }
        return any;
    }

    mutable std::mutex mu_;
    std::condition_variable cv_;
    std::vector<Waiter*> q_;
    int ungranted_ = 0;                              /* waiters in q_ not yet granted (F1: the fast path's test) */
    int64_t cap_, inUse_ = 0;
    const uint64_t freshBit_;
    uint64_t seq_ = 0;
    bool pass_ = false, closed_ = false, waited_ = false;
    Stats st_;
};

}  // namespace pacer
