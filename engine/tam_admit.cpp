// TAM INC-2b — the admission clamp. See tam_admit.h for the full rationale.
#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "tam_admit.h"

#include <atomic>
#include <cstdio>
#include <cstdlib>
#include <algorithm>

namespace tam {
namespace {

// Env is read ONCE, on first use, into a function-local static — the same
// pattern the rest of the engine's opt-outs use. Re-reading getenv per submit
// would put a CRT lock on the decode-submit path for a value that cannot change.
struct Config {
    bool    enabled;
    int32_t headroom;

    Config() {
        const char* a = og_getenv("OPENGIRL_TAM_ADMIT");
        enabled = !(a && a[0] == '0' && a[1] == '\0');   // opt-OUT, default ON

        headroom = 1;                                    // = vramBufferSteps
        if (const char* h = og_getenv("OPENGIRL_TAM_HEADROOM")) {
            char* end = nullptr;
            long v = std::strtol(h, &end, 10);
            if (end != h && v >= 0 && v <= 4) headroom = (int32_t)v;
        }
        // ARM BANNER. Printed once, unconditionally, in BOTH arms. An A/B whose
        // control arm prints nothing cannot prove the control arm ran the same
        // binary with the flag off — which is the whole point of an env-flip.
        std::printf("[TAM-ADMIT] INC-2b admission clamp: %s headroom=%d "
                    "(floor = clamp(screenFloor-headroom, 0, 4); "
                    "screenFloor<0 = no honest floor, never clamped)\n",
                    enabled ? "ON" : "OFF (OPENGIRL_TAM_ADMIT=0)", headroom);
        std::fflush(stdout);
    }
};

const Config& cfg() {
    static Config c;   // thread-safe init (C++11 magic statics)
    return c;
}

std::atomic<uint64_t> s_considered{0};
std::atomic<uint64_t> s_clamped{0};
std::atomic<uint64_t> s_levels{0};
std::atomic<uint64_t> s_skipped{0};
// Every invocation, skipped ones included. The witness cadence hangs off THIS
// and not off the clamp count, because the question the falsifier asks is
// "what fraction of admissions carried an honest floor" — and a run where the
// answer is `almost none` is exactly the run whose clamp counter never reaches
// a clamp-keyed cadence. Keying the print on the thing being measured would
// make the instrument go quiet in the one case it exists to report.
std::atomic<uint64_t> s_calls{0};

void emitWitness(const char* why, int32_t headroom,
                 int32_t requested, int32_t screenFloor, int32_t admitted) {
    uint64_t cons = s_considered.load(std::memory_order_relaxed);
    uint64_t skip = s_skipped.load(std::memory_order_relaxed);
    double   cov  = (cons + skip) > 0 ? (double)cons / (double)(cons + skip) : 0.0;
    std::printf("[TAM-ADMIT] %s calls=%llu considered=%llu clamped=%llu "
                "levelsSaved=%llu skipped=%llu admitCoverage=%.3f headroom=%d "
                "(last: requested=%d screenFloor=%d -> %d)\n",
                why,
                (unsigned long long)s_calls.load(std::memory_order_relaxed),
                (unsigned long long)cons,
                (unsigned long long)s_clamped.load(std::memory_order_relaxed),
                (unsigned long long)s_levels.load(std::memory_order_relaxed),
                (unsigned long long)skip, cov, headroom,
                requested, screenFloor, admitted);
    std::fflush(stdout);
}

// The coarsest level any caller may be pushed to. Matches `screenFloorDiscard`'s
// own cap (TextureCache.hs:2769) and `computeDiscardLevel`'s, so the clamp can
// never request a level the shipping decode path could not already produce —
// i.e. it opens NO new decoder failure surface. (nvJPEG2000 additionally floors
// numResLevels at 1 for discard >= numRes; OpenJPEG's cp_reduce saturates.)
constexpr int32_t kMaxDiscard = 4;

}  // namespace

bool admitEnabled() { return cfg().enabled; }

int32_t admitFloor(int32_t requested, int32_t screenFloorLevel) {
    const Config& c = cfg();
    if (!c.enabled) return requested;

    uint64_t calls = s_calls.fetch_add(1, std::memory_order_relaxed) + 1;

    // No honest floor -> admit exactly what was asked for. This is the arm that
    // protects self-baked and HUD-pinned textures (Haskell sends -1 for them),
    // and every texture whose radius/distance/native-dim inputs were missing.
    if (screenFloorLevel < 0) {
        s_skipped.fetch_add(1, std::memory_order_relaxed);
        if (calls == 1 || (calls % 500) == 0)
            emitWitness("tick", c.headroom, requested, screenFloorLevel, requested);
        return requested;
    }

    s_considered.fetch_add(1, std::memory_order_relaxed);

    int32_t floor = screenFloorLevel - c.headroom;
    if (floor < 0)            floor = 0;
    if (floor > kMaxDiscard)  floor = kMaxDiscard;

    // Larger discard = coarser. The clamp may only ever make a texture COARSER;
    // it must never sharpen one, or it would silently overrule the sticky re-fit
    // hold and the partial-prefix byte cap, both of which raise `requested` for
    // reasons this function knows nothing about.
    if (floor <= requested) {
        if (calls == 1 || (calls % 500) == 0)
            emitWitness("tick", c.headroom, requested, screenFloorLevel, requested);
        return requested;
    }

    uint64_t n = s_clamped.fetch_add(1, std::memory_order_relaxed) + 1;
    s_levels.fetch_add((uint64_t)(floor - requested), std::memory_order_relaxed);

    // Cadence, not per-event: a per-event line would itself be the cost. The
    // FIRST clamp always prints, so "did it ever fire" — the G7 liveness gate —
    // is answerable from the first second of a log rather than from a tally.
    if (n == 1 || calls == 1 || (calls % 500) == 0)
        emitWitness(n == 1 ? "FIRST-CLAMP" : "tick",
                    c.headroom, requested, screenFloorLevel, floor);
    return floor;
}

void admitStats(uint64_t* considered, uint64_t* clamped,
                uint64_t* levelsSaved, uint64_t* skipped) {
    if (considered)  *considered  = s_considered.load(std::memory_order_relaxed);
    if (clamped)     *clamped     = s_clamped.load(std::memory_order_relaxed);
    if (levelsSaved) *levelsSaved = s_levels.load(std::memory_order_relaxed);
    if (skipped)     *skipped     = s_skipped.load(std::memory_order_relaxed);
}

}  // namespace tam
