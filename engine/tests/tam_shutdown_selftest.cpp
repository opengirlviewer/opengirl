// Powered TAM writer lifecycle witness. Uses the production queue/store/drain
// implementation with a test-only short deadline and stuck-IO surrogate.

#include "tam_bc7_cache.h"

#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <filesystem>
#include <string>
#include <fstream>
#include <thread>
#include <vector>

#if defined(_WIN32)
#  ifndef WIN32_LEAN_AND_MEAN
#    define WIN32_LEAN_AND_MEAN
#  endif
#  ifndef NOMINMAX
#    define NOMINMAX
#  endif
#  include <windows.h>
#  include <process.h>
#endif

// tam_bc7_cache.cpp names its worker through the process ledger. The standalone
// witness has no ledger and needs only this side-effect-free link stub.
void ThreadLedger_RegisterThisThread(const char*) {}

namespace {

int fail(const char* message) {
    std::fprintf(stderr, "FAIL tam-shutdown: %s\n", message);
    return 1;
}

void queueOne() {
    const uint8_t uuid[16] = {
        0x10, 0x32, 0x54, 0x76, 0x98, 0xba, 0xdc, 0xfe,
        0x01, 0x23, 0x45, 0x67, 0x89, 0xab, 0xcd, 0xef
    };
    std::vector<uint8_t> blocks(32, 0x5a); // one 4x4 BC7 block
    tam::store(uuid, 0, 4, 4, 1, std::move(blocks));
}

#if defined(_WIN32)
// [DISKCAP-SCOPE r3] seed fixtures. Each runs in its own child process (fresh tam statics)
// with its own scratch cwd, because the tier's root is relative (cache/textures_bc7).
std::filesystem::path makeScratch(const char* tag) {
    const auto token = std::chrono::steady_clock::now().time_since_epoch().count();
    const std::filesystem::path s = std::filesystem::temp_directory_path() /
        (std::string("opengirl-tam-") + tag + "-" + std::to_string(token));
    std::filesystem::create_directories(s / "cache");
    std::filesystem::current_path(s);
    return s;
}

void putBytes(const std::filesystem::path& p, size_t n) {
    std::filesystem::create_directories(p.parent_path());
    std::ofstream f(p, std::ios::binary);
    const std::string b(n, 'x');
    f.write(b.data(), static_cast<std::streamsize>(b.size()));
}

// Polls the seeded flag. No seed child makes a store(): 0 stores by construction.
bool waitSeeded(int ms, uint64_t& bytes) {
    const auto end = std::chrono::steady_clock::now() + std::chrono::milliseconds(ms);
    bool seeded = false;
    while (std::chrono::steady_clock::now() < end) {
        bytes = tam::diskBytes(&seeded);
        if (seeded) return true;
        std::this_thread::sleep_for(std::chrono::milliseconds(5));
    }
    bytes = tam::diskBytes(&seeded);
    return seeded;
}

// seed / absent: startAtInit() with 0 stores must seed, on a thread other than the caller's,
// counting only <sub>/*.bc7 (2 files, 1234 B; a .tmp beside them and a top-level .bc7 do not count).
// [Duet TAM read F3] tmpSweep: the walk deletes a <sub>/*.tmp last written before this process started
// (a/old.tmp, and c/old.tmp in a shard with no .bc7) and keeps one written by this process (a/3.tmp).
// negTmpSweep = the same child with the age filter removed (test-only SABOTAGE): a/3.tmp goes, exit 1.
void ageBeforeThisProcess(const std::filesystem::path& p) {
    std::filesystem::last_write_time(p, std::filesystem::file_time_type::clock::now() - std::chrono::hours(1));
}

int seedChild(bool withFiles) {
    const std::filesystem::path s = makeScratch(withFiles ? "seed" : "absent");
    if (withFiles) {
        putBytes("cache/textures_bc7/a/1.bc7", 1000);
        putBytes("cache/textures_bc7/b/2.bc7", 234);
        putBytes("cache/textures_bc7/a/3.tmp", 77);
        putBytes("cache/textures_bc7/top.bc7", 55);
        putBytes("cache/textures_bc7/a/old.tmp", 88);      // [Duet TAM read F3]
        putBytes("cache/textures_bc7/c/old.tmp", 99);
        ageBeforeThisProcess("cache/textures_bc7/a/old.tmp");
        ageBeforeThisProcess("cache/textures_bc7/c/old.tmp");
    }
    tam::startAtInit();
    // [lane-HPFEED R3] every return after startAtInit goes through tam::shutdown() first. The writer is
    // a global std::thread joined or detached only in shutdown(); a child that returns with it still
    // joinable dies in its destructor (std::terminate, 0xC0000409) instead of exiting 1. That is what
    // --seed-sweep-neg-child did on pin ...-d178b5e0 after its own check had fired. shutdown() with no
    // writer (--seed-neg-child, no start at init) does nothing.
    auto bail = [](const char* m) { tam::shutdown(); return fail(m); };
    uint64_t bytes = 0;
    if (!waitSeeded(2000, bytes)) return bail("not seeded 2 s after startAtInit with 0 stores");
    const uint64_t want = withFiles ? 1234u : 0u;
    if (bytes != want) return bail("seeded total != the <sub>/*.bc7 bytes");
    if (withFiles) {   // [Duet TAM read F3]
        if (std::filesystem::exists("cache/textures_bc7/a/old.tmp") ||
            std::filesystem::exists("cache/textures_bc7/c/old.tmp"))
            return bail("tmpSweep: a .tmp older than this process was not swept");
        if (!std::filesystem::exists("cache/textures_bc7/a/3.tmp"))
            return bail("tmpSweep: a .tmp written by this process was swept");
    }
    const uint32_t wt = tam::seedThreadId();
    if (wt == 0 || wt == static_cast<uint32_t>(GetCurrentThreadId()))
        return bail("the seed walk did not run on a thread other than the caller's");
    tam::shutdown();
    std::filesystem::current_path(s.parent_path());
    std::filesystem::remove_all(s);
    std::printf("[TAM-SEED-SELFTEST] %s OK bytes=%llu\n", withFiles ? "seed" : "absent",
                static_cast<unsigned long long>(bytes));
    return 0;
}

// stall: shutdown() during a slow seed walk must return < 100 ms and leave the total unseeded.
int stallChild() {
    const std::filesystem::path s = makeScratch("stall");
    for (int i = 0; i < 40; ++i)
        putBytes("cache/textures_bc7/a/" + std::to_string(i) + ".bc7", 64);
    _putenv_s("OPENGIRL_TAM_SELFTEST_SEED_STALL_MS", "25");   // the walk takes >= 40 x 25 ms
    tam::startAtInit();
    std::this_thread::sleep_for(std::chrono::milliseconds(150));   // the walk is under way
    const auto t0 = std::chrono::steady_clock::now();
    tam::shutdown();
    const long long ms = static_cast<long long>(std::chrono::duration_cast<std::chrono::milliseconds>(
        std::chrono::steady_clock::now() - t0).count());
    bool seeded = true;
    tam::diskBytes(&seeded);
    std::filesystem::current_path(s.parent_path());
    std::filesystem::remove_all(s);
    if (ms >= 100) return fail("shutdown during the seed walk took >= 100 ms");
    if (seeded) return fail("a walk cut short by shutdown reported seeded");
    std::printf("[TAM-SEED-SELFTEST] stall OK shutdownMs=%lld\n", ms);
    return 0;
}

// [DISKCAP-SCOPE r4] park: under the free-disk reserve a store() must not reach the disk. A huge reserve
// (1e30 GiB: parse_reserve_gb clamps it to UINT64_MAX, ladder_cache_policy.h:112, so disk_low is always true)
// parks the write in writeOne; the stop path drops it, so lookup() (disk only) must miss. negPark = the same
// child with the reserve forced 0 (the guard OFF): the store is written, lookup() hits, and its check fails.
int parkChild(bool neg) {
    const std::filesystem::path s = makeScratch(neg ? "parkneg" : "park");
    _putenv_s("OPENGIRL_CACHE_RESERVE_GB", neg ? "0" : "1e30");   // read once, at the first writeOne
    _putenv_s("OPENGIRL_BC7_PARK_MB", "64");   // the default, pinned: an inherited 0 (park off) would only drop
    queueOne();
    tam::shutdown();   // prints the [TAM-BAKE] gauge: park: parked= / parkDropped=
    const uint8_t uuid[16] = {   // queueOne()'s key
        0x10, 0x32, 0x54, 0x76, 0x98, 0xba, 0xdc, 0xfe,
        0x01, 0x23, 0x45, 0x67, 0x89, 0xab, 0xcd, 0xef
    };
    std::vector<uint8_t> restored;
    uint32_t width = 0, height = 0, levels = 0;
    const bool found = tam::lookup(uuid, 0, restored, width, height, levels);
    std::filesystem::current_path(s.parent_path());
    std::filesystem::remove_all(s);
    if (found) return fail("a store made under the free-disk reserve was readable after shutdown");
    std::printf("[TAM-PARK-SELFTEST] park OK lookup=0\n");
    return 0;
}

// [TAM-ABANDON lane-HPFEED 2026-11-27] The test build's deadlines: shutdown 300 ms
// (TAM_SHUTDOWN_TIMEOUT_MS), stop-drain cap 100 ms (a third). The stuck-IO surrogate stalls each
// writeOne (OPENGIRL_TAM_SELFTEST_STALL_MS) before it touches the disk.
#if defined(TAM_SHUTDOWN_TIMEOUT_MS)
constexpr long long kTestTimeoutMs = TAM_SHUTDOWN_TIMEOUT_MS;   // the same define as the cache's
#else
constexpr long long kTestTimeoutMs = 300;
#endif

void queueN(int n) {
    for (int i = 0; i < n; ++i) {
        uint8_t uuid[16] = {
            0x10, 0x32, 0x54, 0x76, 0x98, 0xba, 0xdc, 0xfe,
            0x01, 0x23, 0x45, 0x67, 0x89, 0xab, 0xcd, 0xef
        };
        uuid[15] = static_cast<uint8_t>(i);   // i == 0xef is never reached (n <= 64)
        tam::store(uuid, 0, 4, 4, 1, std::vector<uint8_t>(32, 0x5a));
    }
}

bool queueOneReadable() {
    const uint8_t uuid[16] = {   // queueOne()'s key
        0x10, 0x32, 0x54, 0x76, 0x98, 0xba, 0xdc, 0xfe,
        0x01, 0x23, 0x45, 0x67, 0x89, 0xab, 0xcd, 0xef
    };
    std::vector<uint8_t> restored;
    uint32_t width = 0, height = 0, levels = 0;
    return tam::lookup(uuid, 0, restored, width, height, levels);
}
const char* const kQueueOneTmp =
    "cache/textures_bc7/1/1032547698badcfe0123456789abcdef_d0.bc7.tmp";

long long msSince(std::chrono::steady_clock::time_point t0) {
    return static_cast<long long>(std::chrono::duration_cast<std::chrono::milliseconds>(
        std::chrono::steady_clock::now() - t0).count());
}

// abandon: a writer stuck in one call (1000 ms) at the 300 ms deadline is DETACHED: shutdown
// returns (no terminate) at >= 300 ms while the writer is still stuck, and the process then exits 0
// with the stuck writer alive. negAbandon = the opt-out (=0): std::terminate, as before.
int abandonChild(bool optOut) {
    const std::filesystem::path s = makeScratch(optOut ? "abandonneg" : "abandon");
    if (optOut) _putenv_s("OPENGIRL_TAM_SHUTDOWN_ABANDON", "0");
    _putenv_s("OPENGIRL_TAM_SELFTEST_STALL_MS", "1000");
    std::printf("[TAM-SHUTDOWN-SELFTEST] timeout-child started optOut=%d\n", optOut ? 1 : 0);
    std::fflush(stdout);
    queueOne();
    const auto t0 = std::chrono::steady_clock::now();
    tam::shutdown();   // the opt-out never returns from here
    const long long ms = msSince(t0);
    std::filesystem::current_path(s.parent_path());
    std::filesystem::remove_all(s);
    if (ms < kTestTimeoutMs) return fail("abandon: shutdown returned before the deadline");
    if (ms >= 1000) return fail("abandon: shutdown waited out the stuck call");
    std::printf("[TAM-SHUTDOWN-SELFTEST] abandon OK shutdownMs=%lld (exit with the writer stuck)\n", ms);
    std::fflush(stdout);
    return 0;
}

// wake: the stuck call returns AFTER the abandon (1000 ms > 300 ms); the writer must then publish
// nothing (no .bc7, no .tmp). negWake = the same child with the writer's abandon check removed
// (test-only SABOTAGE): it publishes, so lookup hits and the check fails.
int wakeChild(bool sabotage) {
    const std::filesystem::path s = makeScratch(sabotage ? "wakeneg" : "wake");
    _putenv_s("OPENGIRL_CACHE_RESERVE_GB", "0");   // a low temp volume must not park the item
    if (sabotage) _putenv_s("OPENGIRL_TAM_SELFTEST_IGNORE_ABANDON", "1");
    _putenv_s("OPENGIRL_TAM_SELFTEST_STALL_MS", "1000");
    queueOne();
    tam::shutdown();
    std::this_thread::sleep_for(std::chrono::milliseconds(1500));   // the stuck call has returned
    const bool published = queueOneReadable();
    const bool tmpLeft = std::filesystem::exists(kQueueOneTmp);
    std::filesystem::current_path(s.parent_path());
    std::filesystem::remove_all(s);
    if (published) return fail("wake: the abandoned writer published its item");
    if (tmpLeft) return fail("wake: the abandoned writer wrote a .tmp");
    std::printf("[TAM-SHUTDOWN-SELFTEST] wake OK published=0 tmp=0\n");
    return 0;
}

// [Duet TAM read F1] wakeOpen: like wake, but the writer is stuck WITH ITS .tmp OPEN (after CreateFileW,
// before the first WriteFile; OPENGIRL_TAM_SELFTEST_STALL_IN_WRITE_MS) and the call returns at 1000 ms,
// after the 300 ms abandon. The abandoned writer must publish nothing (lookup misses), leave its .tmp
// (by design: after the abandon it deletes nothing), and have CLOSED its handle: an open with DELETE
// access and share mode 0 succeeds only when no handle to the file is left. negWakeOpen = the same child
// with the abandon check removed (IGNORE_ABANDON): the woken writer writes and publishes, lookup hits.
// negWakeOpenHandle (review CC9627A3 R1) = the same child with the abandoned writer returning BEFORE
// CloseHandle (SKIP_CLOSE_ON_ABANDON): nothing published, .tmp left, handle still open = fail on
// handleClosed. Its scratch dir stays in %TEMP% (remove_all cannot delete the open .tmp; 0 bytes).
int wakeOpenChild(bool sabotage, bool skipClose = false) {
    const std::filesystem::path s = makeScratch(skipClose ? "wakeopenhandleneg" : sabotage ? "wakeopenneg" : "wakeopen");
    _putenv_s("OPENGIRL_CACHE_RESERVE_GB", "0");   // a low temp volume must not park the item
    if (sabotage) _putenv_s("OPENGIRL_TAM_SELFTEST_IGNORE_ABANDON", "1");
    if (skipClose) _putenv_s("OPENGIRL_TAM_SELFTEST_SKIP_CLOSE_ON_ABANDON", "1");
    _putenv_s("OPENGIRL_TAM_SELFTEST_STALL_IN_WRITE_MS", "1000");
    queueOne();
    tam::shutdown();
    std::this_thread::sleep_for(std::chrono::milliseconds(1500));   // the stuck call has returned
    const bool published = queueOneReadable();
    const bool tmpLeft = std::filesystem::exists(kQueueOneTmp);
    bool handleClosed = false;
    for (int i = 0; tmpLeft && !handleClosed && i < 5; ++i) {   // retries: a scanner may hold it briefly
        HANDLE h = CreateFileA(kQueueOneTmp, DELETE, 0, nullptr, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, nullptr);
        if (h != INVALID_HANDLE_VALUE) { handleClosed = true; CloseHandle(h); }
        else std::this_thread::sleep_for(std::chrono::milliseconds(50));
    }
    std::filesystem::current_path(s.parent_path());
    std::error_code ec;
    std::filesystem::remove_all(s, ec);   // no throw: a handle left open must reach fail(), not terminate
    if (published) return fail("wakeOpen: the abandoned writer published its item");
    if (!tmpLeft) return fail("wakeOpen: no .tmp (the stall did not run with the file open)");
    if (!handleClosed) return fail("wakeOpen: the abandoned writer left its .tmp handle open");
    std::printf("[TAM-SHUTDOWN-SELFTEST] wakeOpen OK published=0 tmp=1 handleClosed=1\n");
    return 0;
}

// slowDrain: 40 queued writes at >= 10 ms each (>= 400 ms) and a 100 ms stop-drain cap: the cap
// drops the rest (stopDropCount > 0), the first write is readable, and shutdown joins before the
// 300 ms deadline. negSlowDrain = the opt-out (=0): no cap, the drain outlasts 300 ms, terminate.
int slowDrainChild(bool optOut) {
    const std::filesystem::path s = makeScratch(optOut ? "slowneg" : "slow");
    _putenv_s("OPENGIRL_CACHE_RESERVE_GB", "0");
    if (optOut) _putenv_s("OPENGIRL_TAM_SHUTDOWN_ABANDON", "0");
    _putenv_s("OPENGIRL_TAM_SELFTEST_STALL_MS", "10");
    queueN(40);
    const auto t0 = std::chrono::steady_clock::now();
    tam::shutdown();   // the opt-out never returns from here
    const long long ms = msSince(t0);
    const uint64_t dropped = tam::stopDropCount();
    uint8_t first[16] = {
        0x10, 0x32, 0x54, 0x76, 0x98, 0xba, 0xdc, 0xfe,
        0x01, 0x23, 0x45, 0x67, 0x89, 0xab, 0xcd, 0x00
    };
    std::vector<uint8_t> restored;
    uint32_t width = 0, height = 0, levels = 0;
    const bool firstReadable = tam::lookup(first, 0, restored, width, height, levels);
    std::filesystem::current_path(s.parent_path());
    std::filesystem::remove_all(s);
    if (dropped == 0) return fail("slowDrain: the stop-drain cap dropped nothing");
    if (!firstReadable) return fail("slowDrain: the first write was not drained");
    if (ms >= kTestTimeoutMs) return fail("slowDrain: shutdown reached the deadline");
    std::printf("[TAM-SHUTDOWN-SELFTEST] slowDrain OK dropAtStop=%llu shutdownMs=%lld\n",
                static_cast<unsigned long long>(dropped), ms);
    return 0;
}

// [Duet TAM read F4] quitClock: the stop-drain cap counts from the quit (shutdown() stores the deadline),
// not from the writer's next look at g_stop. Three queued writes stall 200 ms each at the top of writeOne;
// shutdown() comes 50 ms in, with the writer inside the first stall. When that write returns (~200 ms)
// the 100 ms cap has passed counted from the quit (~150 ms), so the other two are dropped and shutdown
// joins at ~150 ms. A cap armed by the writer at ~200 ms (the pre-F4 code) lets the second write start
// and run past the 300 ms deadline instead (abandon). negQuitClock = the same child with the drain clock
// started 250 ms late (test-only SABOTAGE): the second write runs, shutdown reaches the deadline, exit 1.
int quitClockChild(bool sabotage) {
    const std::filesystem::path s = makeScratch(sabotage ? "quitclockneg" : "quitclock");
    _putenv_s("OPENGIRL_CACHE_RESERVE_GB", "0");
    if (sabotage) _putenv_s("OPENGIRL_TAM_SELFTEST_DRAIN_CLOCK_LATE_MS", "250");
    _putenv_s("OPENGIRL_TAM_SELFTEST_STALL_MS", "200");
    queueN(3);
    std::this_thread::sleep_for(std::chrono::milliseconds(50));   // the writer is inside the first stall
    const auto t0 = std::chrono::steady_clock::now();
    tam::shutdown();
    const long long ms = msSince(t0);
    const uint64_t dropped = tam::stopDropCount();
    uint8_t first[16] = {
        0x10, 0x32, 0x54, 0x76, 0x98, 0xba, 0xdc, 0xfe,
        0x01, 0x23, 0x45, 0x67, 0x89, 0xab, 0xcd, 0x00
    };
    std::vector<uint8_t> restored;
    uint32_t width = 0, height = 0, levels = 0;
    const bool firstReadable = tam::lookup(first, 0, restored, width, height, levels);
    std::this_thread::sleep_for(std::chrono::milliseconds(300));   // NEG: the abandoned stall ends before exit
    std::filesystem::current_path(s.parent_path());
    std::error_code ec;
    std::filesystem::remove_all(s, ec);
    if (ms >= kTestTimeoutMs) return fail("quitClock: shutdown reached the deadline (cap not counted from the quit)");
    if (dropped == 0) return fail("quitClock: the stop-drain cap dropped nothing");
    if (!firstReadable) return fail("quitClock: the write in flight at the quit was not published");
    std::printf("[TAM-SHUTDOWN-SELFTEST] quitClock OK dropAtStop=%llu shutdownMs=%lld\n",
                static_cast<unsigned long long>(dropped), ms);
    return 0;
}

// Returns the exit code of a child mode, or -1 when argv[1] names none.
int runChildMode(const std::string& mode) {
    if (mode != "--seed-child" && mode != "--seed-absent-child" && mode != "--seed-neg-child"
        && mode != "--stall-child" && mode != "--stall-neg-child" && mode != "--park-child"
        && mode != "--park-neg-child" && mode != "--timeout-child" && mode != "--timeout-neg-child"
        && mode != "--wake-child" && mode != "--wake-neg-child" && mode != "--slow-drain-child"
        && mode != "--slow-drain-neg-child" && mode != "--wake-open-child"
        && mode != "--wake-open-neg-child" && mode != "--quit-clock-child"
        && mode != "--quit-clock-neg-child" && mode != "--seed-sweep-neg-child"
        && mode != "--wake-open-handle-neg-child") return -1;
    SetErrorMode(SEM_FAILCRITICALERRORS | SEM_NOGPFAULTERRORBOX);   // a NEG child may abort: no dialog
#if defined(_MSC_VER)
    _set_abort_behavior(0, _WRITE_ABORT_MSG | _CALL_REPORTFAULT);
#endif
    if (mode == "--seed-child") return seedChild(true);
    if (mode == "--seed-absent-child") return seedChild(false);
    if (mode == "--seed-sweep-neg-child") {                               // [Duet TAM read F3]
        _putenv_s("OPENGIRL_TAM_SELFTEST_TMP_SWEEP_ALL", "1");   // SABOTAGE: no age filter
        return seedChild(true);
    }
    if (mode == "--seed-neg-child") {
        _putenv_s("OPENGIRL_TAM_SELFTEST_NO_INIT_START", "1");   // SABOTAGE: r2 (no start at init)
        return seedChild(true);
    }
    if (mode == "--park-child") return parkChild(false);
    if (mode == "--park-neg-child") return parkChild(true);   // SABOTAGE: the reserve forced 0 (guard OFF)
    if (mode == "--timeout-child") return abandonChild(false);          // [TAM-ABANDON]
    if (mode == "--timeout-neg-child") return abandonChild(true);       // NEG: the opt-out terminates
    if (mode == "--wake-child") return wakeChild(false);
    if (mode == "--wake-neg-child") return wakeChild(true);             // SABOTAGE: no abandon check
    if (mode == "--wake-open-child") return wakeOpenChild(false);       // [Duet TAM read F1]
    if (mode == "--wake-open-neg-child") return wakeOpenChild(true);    // SABOTAGE: no abandon check
    if (mode == "--wake-open-handle-neg-child") return wakeOpenChild(false, true);   // SABOTAGE: handle leaks (R1)
    if (mode == "--slow-drain-child") return slowDrainChild(false);
    if (mode == "--slow-drain-neg-child") return slowDrainChild(true);  // NEG: the opt-out, no cap
    if (mode == "--quit-clock-child") return quitClockChild(false);     // [Duet TAM read F4]
    if (mode == "--quit-clock-neg-child") return quitClockChild(true);  // SABOTAGE: drain clock 250 ms late
    if (mode == "--stall-child") return stallChild();
    _putenv_s("OPENGIRL_TAM_SELFTEST_NO_SEED_POLL", "1");          // SABOTAGE: the S5 poll removed
    return stallChild();
}

// Runs every child. A positive must exit 0. negSeed, negTmpSweep, negPark, negWake, negWakeOpen, negWakeOpenHandle
// and negQuitClock must exit 1 (their fail()); negStall must not pass (fail() = 1 after the test build's 300 ms deadline
// abandons the walk); negAbandon and negSlowDrain are the opt-out (OPENGIRL_TAM_SHUTDOWN_ABANDON=0) =
// std::terminate, never 0. A child that did not start (-1) is never counted as a NEG that fired.
bool runSeedChildren() {
    char exe[MAX_PATH] = {0};
    if (GetModuleFileNameA(nullptr, exe, MAX_PATH) == 0) return false;
    const std::string quoted = std::string("\"") + exe + "\"";
    struct Child { const char* mode; int kind; };   // kind 0 = PASS, 1 = exit 1, 2 = not 0 / -1
    const Child cs[] = { {"--seed-child", 0}, {"--seed-absent-child", 0}, {"--stall-child", 0},
                         {"--seed-neg-child", 1}, {"--stall-neg-child", 2},
                         {"--seed-sweep-neg-child", 1},                            // [Duet TAM read F3]
                         {"--park-child", 0}, {"--park-neg-child", 1},
                         {"--timeout-child", 0}, {"--timeout-neg-child", 2},       // [TAM-ABANDON]
                         {"--wake-child", 0}, {"--wake-neg-child", 1},
                         {"--wake-open-child", 0}, {"--wake-open-neg-child", 1},   // [Duet TAM read F1]
                         {"--wake-open-handle-neg-child", 1},                      // review CC9627A3 R1
                         {"--slow-drain-child", 0}, {"--slow-drain-neg-child", 2},
                         {"--quit-clock-child", 0}, {"--quit-clock-neg-child", 1} };   // [Duet TAM read F4]
    bool all = true;
    for (const Child& c : cs) {
        std::fflush(stdout);
        const intptr_t rc = _spawnl(_P_WAIT, exe, quoted.c_str(), c.mode, nullptr);
        const bool ok = c.kind == 0 ? rc == 0 : c.kind == 1 ? rc == 1 : (rc != 0 && rc != -1);
        std::printf("[TAM-SEED-SELFTEST] child=%s rc=%lld want=%s ok=%d\n", c.mode,
                    static_cast<long long>(rc), c.kind == 0 ? "0" : c.kind == 1 ? "1" : "FAIL",
                    ok ? 1 : 0);
        std::fflush(stdout);
        all = all && ok;
    }
    return all;
}
#endif

} // namespace

int main(int argc, char** argv) {
#if defined(_WIN32)
    if (argc == 2) {   // [DISKCAP-SCOPE r3] the seed fixtures, one child process each
        const int c = runChildMode(argv[1]);
        if (c >= 0) return c;
    }
#endif
    // [TAM-ABANDON] --timeout-child (abandon POS) and --timeout-neg-child (the opt-out = terminate)
    // are runChildMode children now (scratch cwd, no fault dialog).
#if defined(_WIN32)
    // [DISKCAP-SCOPE r3] before this process touches tam (its statics stay fresh for the
    // store / drain checks below): the seed children, positives and their NEGs.
    if (!runSeedChildren()) return fail("seed fixtures (see the child= lines)");
#endif
    const std::filesystem::path originalDirectory = std::filesystem::current_path();
    const auto token = std::chrono::steady_clock::now().time_since_epoch().count();
    const std::filesystem::path scratch =
        std::filesystem::temp_directory_path() /
        ("opengirl-tam-shutdown-" + std::to_string(token));
    std::filesystem::create_directories(scratch);
    std::filesystem::current_path(scratch);
    // Production already owns the top-level cache directory; the writer lazily
    // creates only textures_bc7 and its shard below that established root.
    std::filesystem::create_directory("cache");
    // [DISKCAP-SCOPE r4] this process checks the drain, not the free-disk guard (the park children do): the
    // reserve OFF before the first writeOne reads it (env_reserve_override reads it once), so a box whose temp
    // volume is under the reserve cannot park this store (r3b on BoxName: parked=1 parkDropped=1, lookup missed).
#if defined(_WIN32)
    _putenv_s("OPENGIRL_CACHE_RESERVE_GB", "0");
#else
    setenv("OPENGIRL_CACHE_RESERVE_GB", "0", 1);
#endif

    queueOne();
    tam::shutdown();
    tam::shutdown(); // idempotence control

    const uint8_t uuid[16] = {
        0x10, 0x32, 0x54, 0x76, 0x98, 0xba, 0xdc, 0xfe,
        0x01, 0x23, 0x45, 0x67, 0x89, 0xab, 0xcd, 0xef
    };
    std::vector<uint8_t> restored;
    uint32_t width = 0, height = 0, levels = 0;
    if (!tam::lookup(uuid, 0, restored, width, height, levels))
        return fail("drained store was not readable");
    if (restored.size() != 32 || width != 4 || height != 4 || levels != 1)
        return fail("drained store changed payload metadata");

    std::filesystem::current_path(originalDirectory);
    std::filesystem::remove_all(scratch);
#if defined(_WIN32)
    std::printf("PASS tam-shutdown store=1 drain=1 idempotent=1 readable=1 seed=1 absent=1 stall=1"
                " negSeed=1 negStall=1 park=1 negPark=1 abandon=1 negAbandon=1 wake=1 negWake=1"
                " slowDrain=1 negSlowDrain=1 wakeOpen=1 negWakeOpen=1 quitClock=1 negQuitClock=1"
                " tmpSweep=1 negTmpSweep=1 negWakeOpenHandle=1\n");
#else
    std::printf("PASS tam-shutdown store=1 drain=1 idempotent=1 readable=1\n");
#endif
    return 0;
}
