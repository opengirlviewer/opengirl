/* ladder_start_unlocked_selftest.cpp -- [STARTUNLOCKED lane-HPFEED 11-27] the ladder pool's start in two phases (ladder_pool.cpp
 * startLocked / startSpawn): phase A under g_mu is O(1), and phase B (create_directories + the spawns) runs on the claiming
 * decode worker after g_mu is dropped. Every case is its own child process (g_started is once per process), on a cache dir
 * that does NOT exist yet, so the first lookup's mkdir is real.
 *   POS   (OPENGIRL_LADDER_START_UNLOCKED unset, phase B slowed to 3000 ms by the test-only hook): a render-thread stand-in
 *         (print_summary takes g_mu, as printSum / loadFrame do) and a second lookup of the same asset BOTH return in < 1000 ms
 *         while phase B runs; the second lookup is a miss on the missing dir (asserted [F4]: on_create false, key != 0); the
 *         claimer takes >= 2900 ms; g_live == 0 after shutdown.
 *   NEG   (=0, the opt-out: phase B under g_mu, as before): the same render-thread stand-in waits >= 2500 ms. It MUST trip,
 *         or the POS proves nothing.
 *   RACE  x 200 (default ON): the first lookup + a shutdown at three points (at once / while phase B runs / after it), phase B
 *         slowed by 0-40 ms. shutdown() returns in < 5500 ms, g_live reaches 0, and no child runs past its 10 s deadline.
 * [STARTUNLOCKED follow-ups F1-F3, cold review reviews/lanehpfeed-startunlocked-2026-11-27.md]
 *   LONG     [F3] phase B 6500 ms (longer than shutdown's 5 s bound), shutdown 100 ms into it: shutdown returns in [4500, 6000) ms
 *            with phase B still running and g_live > 0 (the reservation); the claimer then spawns NOTHING (spawned 0,
 *            givenBack > 0) and g_live reaches 0.
 *   LONGNEG  the same with =0 (phase B under g_mu): shutdown blocks on g_mu until phase B ends, >= 6000 ms. It MUST trip.
 *   WARM     [F1] a warm cache: an older session's entry (prewarm_one, mtime -1 h) + a 17 MiB pinned filler (mtime +24 h) over a
 *            16 MiB cap. The second lookup HITS during phase B (its touch is before the writer's prepareDir); after the prune
 *            the entry still exists, because the session start was taken in phase A. Seed failure = VOID (rc 3), never PASS.
 *   WARMNEG  the same with test_set_session_start_late (prepareDir takes the start, as before F1): the entry is pruned. MUST trip.
 *   THROW    [F2] a throw inside phase B's guarded mkdir block: the claimer returns normally, mkdirThrew 1, spawned > 0,
 *            givenBack 0, g_live reaches 0.
 *   THROWNEG a throw before the guard (the pre-F2 model, caught by the test as mesh_create_decode_to_blob_impl would): the
 *            reservation never comes back, shutdown waits its full 5 s (>= 4900 ms) and g_live never reaches 0. MUST trip.
 * usage: ladder-start-unlocked-selftest <asset.mesh (a class the pool builds)> <new scratch dir>; exit 0 = PASS. The scratch
 * dir is removed on PASS. */
#include "mesh_decode.h"
#include "ladder_pool.h"
#include "fidelity_skeleton.h"

#include <windows.h>

#include <atomic>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <filesystem>
#include <fstream>
#include <string>
#include <thread>
#include <vector>

/* [STARTUNLOCKED lane-HPFEED 11-27, link fix per Envy] mesh_decode.cpp's Renderer_CreateBuffer refs pull renderer_api.cpp.obj
 * out of sl-engine-lib, and its Renderer_Shutdown calls lod_cheapmed_emit_final (renderer_api.cpp:184/190, [LOD-CHEAP-MED FIX3]),
 * which only draw_builder.cpp defines (sl-engine-dll, not the lib); tests/bridge_stubs.cpp has no stub for it. This test never
 * calls Renderer_Shutdown, so the no-op is exact. Test-side only: no engine source changes. If bridge_stubs.cpp gains this stub
 * (the master-wide fix), delete this one in the same commit, or the link sees a duplicate symbol. */
extern "C" void lod_cheapmed_emit_final() {}

namespace {
using Clock = std::chrono::steady_clock;
double msSince(Clock::time_point t0) { return std::chrono::duration<double, std::milli>(Clock::now() - t0).count(); }

bool waitFor(int timeoutMs, bool (*pred)()) {
    const auto t0 = Clock::now();
    while (!pred()) {
        if (msSince(t0) > timeoutMs) return false;
        std::this_thread::sleep_for(std::chrono::milliseconds(1));
    }
    return true;
}
bool inPhaseB() { return ladder_pool::test_start_state() >= 1; }
bool liveZero() { return ladder_pool::test_live() == 0; }
bool prepared() { return ladder_pool::test_prepared(); }

/* ---- child: one case in its own process ---- */
int child(const char* kase, int idx, const char* assetPath, const char* cacheDir) {
    const auto is = [kase](const char* k) { return std::strcmp(kase, k) == 0; };
    if (std::filesystem::exists(cacheDir)) { std::fprintf(stderr, "[START-UNLOCKED-T] %s#%d cache dir exists: %s\n", kase, idx, cacheDir); return 2; }
    const bool race = is("race");
    const bool lng = is("long") || is("longneg");
    const bool warm = is("warm") || is("warmneg");
    const bool thr = is("throw") || is("throwneg");
    _putenv_s("OPENGIRL_LADDER_CACHE_DIR", cacheDir);
    _putenv_s("OPENGIRL_LADDER_VIS_DUTY", "0");   /* no paced visible build: this test is the start, not a build (no load window, no slack) */
    if (warm) _putenv_s("OPENGIRL_LADDER_CACHE_MB", "16");   /* [F1] the smallest explicit cap: the filler puts the dir over it */
    {
        std::vector<const char*> names;
        for (unsigned i = 0; i < kFgSkeletonCount; ++i) names.push_back(kFgSkeleton[i].name);
        mesh_decode_set_skeleton_impl(names.data(), (unsigned)names.size());
    }
    std::ifstream f(assetPath, std::ios::binary);
    const std::vector<uint8_t> a((std::istreambuf_iterator<char>(f)), std::istreambuf_iterator<char>());
    if (a.empty()) { std::fprintf(stderr, "[START-UNLOCKED-T] empty asset: %s\n", assetPath); return 2; }
    const uint8_t* p = a.data();
    const uint32_t n = (uint32_t)a.size();
    int32_t st = 0;
    CpuMesh* high = lod_decode_to_cpu_impl(p, n, 0, &st);
    if (!high) { std::fprintf(stderr, "[START-UNLOCKED-T] decode failed status=%d: %s\n", st, assetPath); return 2; }

    /* [F1] the warm cache, before the pool starts: prewarm_one writes this asset's entry without starting the pool (no lookup,
     * no touch); its mtime is set an hour back (an older session's), and a filler .ldr dated a day ahead (pinned in both arms)
     * puts the dir over the cap, so prepareDir's prune must evict down the LRU order and reaches the entry unless it is pinned. */
    std::filesystem::path ldr;
    if (warm) {
        const int pw = ladder_pool::prewarm_one(p, n);
        std::error_code ec;
        for (std::filesystem::directory_iterator it(cacheDir, ec), end; !ec && it != end; it.increment(ec))
            if (it->path().extension() == ".ldr") ldr = it->path();
        if (pw != 0 || ldr.empty() || !ladder_pool::test_disk(p, n).entry) {
            std::fprintf(stderr, "[START-UNLOCKED-T] case=%s idx=%d VOID seed prewarm=%d ldr=%d\n", kase, idx, pw, ldr.empty() ? 0 : 1);
            delete high;
            return 3;
        }
        const auto now = std::filesystem::file_time_type::clock::now();
        std::filesystem::last_write_time(ldr, now - std::chrono::hours(1), ec);
        const std::filesystem::path filler = std::filesystem::path(cacheDir) / "zz_filler.ldr";
        {
            std::ofstream o(filler, std::ios::binary);
            const std::vector<char> z(1 << 20, 0);
            for (int i = 0; i < 17; ++i) o.write(z.data(), (std::streamsize)z.size());
        }
        std::filesystem::last_write_time(filler, now + std::chrono::hours(24), ec);
        if (is("warmneg")) ladder_pool::test_set_session_start_late(true);
    }
    if (thr) ladder_pool::test_set_start_fault(is("throw") ? 1 : 2);

    const int mode = race ? idx % 3 : -1;                       /* 0 at once, 1 in phase B, 2 after */
    const int delayMs = race ? ((idx % 5 == 0) ? 0 : (idx * 7) % 41) : lng ? 6500 : thr ? 0 : 3000;
    ladder_pool::test_set_start_delay_ms(delayMs);

    double xMs = -1.0;
    bool xThrew = false;
    const auto x0 = Clock::now();
    std::thread X([&] {
        try { (void)ladder_pool::on_create(p, n, *high); } catch (...) { xThrew = true; }   /* THROWNEG: as the create path's try */
        xMs = msSince(x0);
    });
    double rtMs = -1.0, yMs = -1.0, shutMs = -1.0;
    bool phaseB = true, yHit = false, prep = true, ldrKept = false, inBAtShut = false;
    uint64_t yKey = 0;
    int liveAtShut = -1;
    if (is("pos") || is("neg") || warm) {
        phaseB = waitFor(5000, inPhaseB);
        std::this_thread::sleep_for(std::chrono::milliseconds(100));
        const auto y0 = Clock::now();
        std::thread Y([&] { yHit = ladder_pool::on_create(p, n, *high, nullptr, &yKey); yMs = msSince(y0); });
        const auto r0 = Clock::now();
        ladder_pool::print_summary("start-unlocked-selftest");   /* takes g_mu: the render thread's printSum / loadFrame */
        rtMs = msSince(r0);
        Y.join();
        X.join();
        if (warm) {
            prep = waitFor(5000, prepared);
            ldrKept = std::filesystem::exists(ldr);
        }
        const auto s0 = Clock::now();
        ladder_pool::shutdown();
        shutMs = msSince(s0);
    } else if (lng) {
        phaseB = waitFor(5000, inPhaseB);
        std::this_thread::sleep_for(std::chrono::milliseconds(100));
        const auto s0 = Clock::now();
        ladder_pool::shutdown();
        shutMs = msSince(s0);
        inBAtShut = ladder_pool::test_start_state() == 1;
        liveAtShut = ladder_pool::test_live();
        X.join();
    } else if (thr) {
        X.join();
        const auto s0 = Clock::now();
        ladder_pool::shutdown();
        shutMs = msSince(s0);
    } else {
        if (mode == 1) phaseB = waitFor(5000, inPhaseB);
        if (mode == 2) X.join();
        const auto s0 = Clock::now();
        ladder_pool::shutdown();
        shutMs = msSince(s0);
        if (X.joinable()) X.join();
    }
    const bool live0 = waitFor(3000, liveZero);
    const int live = ladder_pool::test_live();
    int spawned = -1, givenBack = -1;
    bool mkThrew = false;
    const bool res = ladder_pool::test_start_result(&spawned, &givenBack, &mkThrew);
    delete high;

    bool ok = false;   /* for a NEG case, ok = TRIPPED */
    if (is("pos")) ok = phaseB && rtMs >= 0.0 && rtMs < 1000.0 && yMs < 1000.0 && !yHit && yKey != 0 && xMs >= 2900.0 && live0 && shutMs < 5500.0;
    else if (is("neg")) ok = phaseB && rtMs >= 2500.0 && live0 && shutMs < 5500.0;
    else if (is("long")) ok = phaseB && shutMs >= 4500.0 && shutMs < 6000.0 && inBAtShut && liveAtShut > 0 && res && spawned == 0 &&
                              givenBack > 0 && xMs >= 6400.0 && live0;
    else if (is("longneg")) ok = phaseB && shutMs >= 6000.0 && live0;
    else if (is("warm")) ok = phaseB && yHit && prep && ldrKept && live0 && shutMs < 5500.0;
    else if (is("warmneg")) ok = phaseB && yHit && prep && !ldrKept && live0 && shutMs < 5500.0;
    else if (is("throw")) ok = !xThrew && res && mkThrew && spawned > 0 && givenBack == 0 && live0 && shutMs < 5500.0;
    else if (is("throwneg")) ok = xThrew && !res && !live0 && shutMs >= 4900.0;
    else ok = phaseB && live0 && shutMs < 5500.0;
    const bool neg = is("neg") || is("longneg") || is("warmneg") || is("throwneg");
    std::fprintf(stderr, "[START-UNLOCKED-T] case=%s idx=%d mode=%d delayMs=%d phaseB=%d rtWaitMs=%.1f secondLookupMs=%.1f claimerMs=%.1f"
                         " shutdownMs=%.1f live=%d yHit=%d yKey0=%d prepared=%d ldrKept=%d inBAtShut=%d liveAtShut=%d res=%d spawned=%d"
                         " givenBack=%d mkdirThrew=%d xThrew=%d %s\n",
                 kase, idx, mode, delayMs, phaseB ? 1 : 0, rtMs, yMs, xMs, shutMs, live, yHit ? 1 : 0, yKey == 0 ? 1 : 0, prep ? 1 : 0,
                 ldrKept ? 1 : 0, inBAtShut ? 1 : 0, liveAtShut, res ? 1 : 0, spawned, givenBack, mkThrew ? 1 : 0, xThrew ? 1 : 0,
                 ok ? (neg ? "TRIPPED" : "ok") : "FAIL");
    std::fflush(stderr);
    return ok ? 0 : 1;
}

/* ---- parent: every case as a child process, with a hard deadline ---- */
struct Run { bool done = false; DWORD rc = 999; double ms = 0.0; };
Run runChild(const std::string& self, const char* kase, int idx, const std::string& asset, const std::string& cacheDir,
             const char* unlocked, DWORD deadlineMs, bool quietStdout) {
    Run r;
    if (unlocked) SetEnvironmentVariableA("OPENGIRL_LADDER_START_UNLOCKED", unlocked);
    else SetEnvironmentVariableA("OPENGIRL_LADDER_START_UNLOCKED", nullptr);
    std::string cmd = "\"" + self + "\" --child " + kase + " " + std::to_string(idx) + " \"" + asset + "\" \"" + cacheDir + "\"";
    std::vector<char> buf(cmd.begin(), cmd.end());
    buf.push_back('\0');
    SECURITY_ATTRIBUTES sa{sizeof(sa), nullptr, TRUE};
    HANDLE nul = quietStdout ? CreateFileA("NUL", GENERIC_WRITE, FILE_SHARE_READ | FILE_SHARE_WRITE, &sa, OPEN_EXISTING, 0, nullptr)
                             : INVALID_HANDLE_VALUE;
    STARTUPINFOA si{};
    si.cb = sizeof(si);
    si.dwFlags = STARTF_USESTDHANDLES;
    si.hStdInput = GetStdHandle(STD_INPUT_HANDLE);
    si.hStdOutput = (nul != INVALID_HANDLE_VALUE) ? nul : GetStdHandle(STD_OUTPUT_HANDLE);
    si.hStdError = GetStdHandle(STD_ERROR_HANDLE);
    PROCESS_INFORMATION pi{};
    std::fflush(stdout);
    std::fflush(stderr);
    const auto t0 = Clock::now();
    if (!CreateProcessA(self.c_str(), buf.data(), nullptr, nullptr, TRUE, 0, nullptr, nullptr, &si, &pi)) {
        std::fprintf(stderr, "[START-UNLOCKED-SELFTEST] CreateProcess failed err=%lu (%s#%d)\n", GetLastError(), kase, idx);
        if (nul != INVALID_HANDLE_VALUE) CloseHandle(nul);
        return r;
    }
    const DWORD w = WaitForSingleObject(pi.hProcess, deadlineMs);
    r.ms = msSince(t0);
    if (w == WAIT_OBJECT_0) { r.done = true; GetExitCodeProcess(pi.hProcess, &r.rc); }
    else {
        std::fprintf(stderr, "[START-UNLOCKED-SELFTEST] HANG %s#%d past %lu ms: killed\n", kase, idx, (unsigned long)deadlineMs);
        TerminateProcess(pi.hProcess, 98);
        WaitForSingleObject(pi.hProcess, 5000);
    }
    CloseHandle(pi.hThread);
    CloseHandle(pi.hProcess);
    if (nul != INVALID_HANDLE_VALUE) CloseHandle(nul);
    return r;
}
const char* verdict(const Run& r, bool isNeg) {   /* rc 0 = ok (a NEG: TRIPPED), 3 = VOID (the warm seed failed) */
    if (!r.done) return "HANG";
    if (r.rc == 3) return "VOID";
    if (r.rc == 0) return isNeg ? "TRIPPED" : "ok";
    return isNeg ? "NOT-TRIPPED" : "FAIL";
}
bool good(const Run& r) { return r.done && r.rc == 0; }
}  // namespace

int main(int argc, char** argv) {
    if (argc >= 6 && std::strcmp(argv[1], "--child") == 0) return child(argv[2], std::atoi(argv[3]), argv[4], argv[5]);
    if (argc < 3) { std::fprintf(stderr, "usage: ladder-start-unlocked-selftest <asset.mesh> <new scratch dir>\n"); return 2; }
    const std::filesystem::path scratch = argv[2];
    if (std::filesystem::exists(scratch)) { std::fprintf(stderr, "scratch dir exists (give a new one): %s\n", argv[2]); return 2; }
    std::filesystem::create_directories(scratch);
    char selfBuf[MAX_PATH * 4] = {};
    GetModuleFileNameA(nullptr, selfBuf, (DWORD)sizeof(selfBuf));
    const std::string self = selfBuf;
    const std::string asset = std::filesystem::absolute(argv[1]).string();
    const auto dirFor = [&](const char* k, int i) { return (scratch / (std::string(k) + std::to_string(i))).string(); };

    const Run pos = runChild(self, "pos", 0, asset, dirFor("pos", 0), nullptr, 15000, false);
    const Run neg = runChild(self, "neg", 0, asset, dirFor("neg", 0), "0", 15000, false);
    const bool posOk = pos.done && pos.rc == 0;
    const bool negTripped = neg.done && neg.rc == 0;
    const Run lng = runChild(self, "long", 0, asset, dirFor("long", 0), nullptr, 20000, false);
    const Run lngN = runChild(self, "longneg", 0, asset, dirFor("longneg", 0), "0", 20000, false);
    const Run warm = runChild(self, "warm", 0, asset, dirFor("warm", 0), nullptr, 20000, false);
    const Run warmN = runChild(self, "warmneg", 0, asset, dirFor("warmneg", 0), nullptr, 20000, false);
    const Run thr = runChild(self, "throw", 0, asset, dirFor("throw", 0), nullptr, 15000, false);
    const Run thrN = runChild(self, "throwneg", 0, asset, dirFor("throwneg", 0), nullptr, 20000, false);
    int raceOk = 0, raceHang = 0;
    double raceMaxMs = 0.0;
    const int kRace = 200;
    for (int i = 0; i < kRace; ++i) {
        const Run r = runChild(self, "race", i, asset, dirFor("race", i), nullptr, 10000, true);
        if (!r.done) ++raceHang;
        else if (r.rc == 0) ++raceOk;
        if (r.ms > raceMaxMs) raceMaxMs = r.ms;
    }
    const bool fuOk = good(lng) && good(lngN) && good(warm) && good(warmN) && good(thr) && good(thrN);
    const bool pass = posOk && negTripped && raceOk == kRace && raceHang == 0 && fuOk;
    std::printf("[START-UNLOCKED-SELFTEST] %s pos=%s neg=%s race=%d/%d hangs=%d raceMaxChildMs=%.0f posChildMs=%.0f negChildMs=%.0f"
                " long=%s longneg=%s warm=%s warmneg=%s throw=%s throwneg=%s\n",
                pass ? "PASS" : "FAIL", posOk ? "ok" : "FAIL", negTripped ? "TRIPPED" : "NOT-TRIPPED", raceOk, kRace, raceHang,
                raceMaxMs, pos.ms, neg.ms, verdict(lng, false), verdict(lngN, true), verdict(warm, false), verdict(warmN, true),
                verdict(thr, false), verdict(thrN, true));
    std::fflush(stdout);
    if (pass) { std::error_code ec; std::filesystem::remove_all(scratch, ec); }
    return pass ? 0 : 1;
}
