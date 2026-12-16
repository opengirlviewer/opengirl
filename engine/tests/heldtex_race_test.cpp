// heldtex_race_test.cpp - lane A [HELDTEX] selftest (2026-09-25). Two threads over the REAL functions in draw_builder.cpp,
// in the roles they have in the viewer:
//   producer (engine-frame role): heldtex_selftest_publish == rawfixPublishHeld (failed-set snapshot read + held insert)
//   consumer (hs-render role):    renderer_drain_held_textures (swap + walk), engine_mark_texture_failed and
//                                  engine_clear_failed_textures (failed-set writes)
// PASS: every published UUID is drained exactly once (drained + remaining == published; no duplicates, no strays),
// failed-set suppression never hides a published UUID (the failed UUIDs come from a disjoint range), and the process
// survives. NEGCTL (--negctl): the leaf lock is disabled through the selftest-only hook; the race must be DETECTED
// (count mismatch / duplicate / stray) or the process must die of heap corruption (the harness counts a nonzero exit
// as detected). An oracle that saw nothing (0 published) REFUSES.
#include <cstdint>
#include <cstdio>
#include <cstring>
#include <thread>
#include <atomic>
#include <vector>
#include <unordered_set>

extern "C" {
void heldtex_selftest_publish(const uint8_t uuid[16]);
void heldtex_selftest_set_lock(int on);
int renderer_drain_held_textures(uint8_t* outBuf, int maxCount);
void engine_mark_texture_failed(const uint8_t uuid[16]);
void engine_clear_failed_textures(void);
}

static void mkuuid(uint8_t out[16], uint64_t i, uint8_t tag) {
    std::memset(out, 0, 16);
    std::memcpy(out, &i, 8);
    out[8] = 0xC3; out[15] = tag;   // never null, never IMG_WHITE / IMG_DEFAULT_OBJECT
}
static uint64_t keyOf(const uint8_t* u) { uint64_t i; std::memcpy(&i, u, 8); return i; }

int main(int argc, char** argv) {
    const bool negctl = argc > 1 && std::strcmp(argv[1], "--negctl") == 0;
    const bool smallcap = argc > 1 && std::strcmp(argv[1], "--smallcap") == 0;
    const uint64_t N = 400000;
    // default: larger than anything held. --smallcap (BDRY r10 F-a): a cap far below the held set, so the
    // PASS needs the drain to put the excess back (the pre-fix drain discarded it: drained < N, FAIL).
    const int CAP = smallcap ? 64 : (1 << 20);
    heldtex_selftest_set_lock(negctl ? 0 : 1);
    std::atomic<bool> done{false};
    std::vector<uint8_t> buf((size_t)CAP * 16);
    std::unordered_set<uint64_t> seen;
    seen.reserve(N * 2);
    uint64_t drained = 0, dupes = 0, strays = 0, drains = 0;
    auto take = [&](int n) {
        for (int k = 0; k < n; ++k) {
            const uint8_t* u = &buf[(size_t)k * 16];
            if (u[15] != 0x5A || u[8] != 0xC3) { ++strays; continue; }
            const uint64_t key = keyOf(u);
            if (key >= N) { ++strays; continue; }
            if (!seen.insert(key).second) ++dupes;
            ++drained;
        }
    };
    std::thread producer([&] {
        uint8_t u[16];
        for (uint64_t i = 0; i < N; ++i) { mkuuid(u, i, 0x5A); heldtex_selftest_publish(u); }
        done.store(true, std::memory_order_release);
    });
    uint64_t f = 0;
    while (!done.load(std::memory_order_acquire)) {
        uint8_t fu[16]; mkuuid(fu, f++, 0xA5);          // failed-set writes from the consumer (hs-render role)
        engine_mark_texture_failed(fu);
        if ((f % 64) == 0) engine_clear_failed_textures();
        take(renderer_drain_held_textures(buf.data(), CAP));
        ++drains;
    }
    producer.join();
    for (int k; (k = renderer_drain_held_textures(buf.data(), CAP)) > 0; ) take(k);   // drain what remained, until empty
    const bool ok = drained == N && dupes == 0 && strays == 0 && seen.size() == N;
    const char* verdict = N == 0 ? "REFUSE" : (ok ? "PASS" : "FAIL");
    std::printf("[HELDTEX-SELFTEST] mode=%s published=%llu drained=%llu unique=%zu dupes=%llu strays=%llu drains=%llu"
                " failedWrites=%llu verdict=%s\n", negctl ? "NEGCTL(lock off)" : (smallcap ? "lock smallcap" : "lock"), (unsigned long long)N,
                (unsigned long long)drained, seen.size(), (unsigned long long)dupes, (unsigned long long)strays,
                (unsigned long long)drains, (unsigned long long)f, verdict);
    std::fflush(stdout);
    return ok ? 0 : 1;
}
