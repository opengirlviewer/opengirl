/* [RTSLOW-IO lane-HPFEED 2026-11-27] proc-io-selftest: the oracle for proc_io_snap (engine/proc_io.cpp), which feeds the
 * io* fields of [LADDER-RTSLOW] in draw_builder.cpp. Pre-stated (design page lane-HPFEED_DIAG_LABELS_IOCTR_2026-11-27.md sec 4):
 *   P0  proc_io_snap(nullptr) == false (contract); proc_io_snap(&x) == true.
 *   P1  write N = 8 MB (8 x 1 MB WriteFile) to a temp file -> write-bytes delta >= N and write-ops delta >= 8.
 *   P2  read the N bytes back (8 x 1 MB ReadFile) -> read-bytes delta >= N and read-ops delta >= 8.
 *   P3  every counter is monotone across every snap pair.
 *   NEG a no-I/O interval (two snaps, nothing between them, not even a printf) run through the P1 check MUST FAIL.
 * PASS line only if P0-P3 pass and the NEG trips. The temp file lives in the OS temp dir (never the checkout) and is
 * FILE_FLAG_DELETE_ON_CLOSE, so nothing is left behind. Exit 0 = PASS, 1 = FAIL. */
#include "proc_io.h"

#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#ifndef NOMINMAX
#define NOMINMAX
#endif
#include <windows.h>

#include <cstdio>
#include <vector>

static const uint64_t kChunk = 1u << 20;   /* 1 MB */
static const int kChunks = 8;
static const uint64_t kN = kChunk * kChunks;   /* 8 MB */

static bool monotone(const ProcIo& a, const ProcIo& b) {
    return b.rdBytes >= a.rdBytes && b.wrBytes >= a.wrBytes && b.rdOps >= a.rdOps && b.wrOps >= a.wrOps;
}
/* The P1 check, also the NEG's check: did at least N bytes and kChunks write ops happen between a and b? */
static bool wroteN(const ProcIo& a, const ProcIo& b) {
    return monotone(a, b) && b.wrBytes - a.wrBytes >= kN && b.wrOps - a.wrOps >= (uint64_t)kChunks;
}
static bool readN(const ProcIo& a, const ProcIo& b) {
    return monotone(a, b) && b.rdBytes - a.rdBytes >= kN && b.rdOps - a.rdOps >= (uint64_t)kChunks;
}

int main() {
    bool ok = true;

    /* P0 */
    const bool p0null = !proc_io_snap(nullptr);
    ProcIo z{0, 0, 0, 0};
    const bool p0snap = proc_io_snap(&z);
    std::printf("P0 null=%s snap=%s rdB=%llu wrB=%llu rdOps=%llu wrOps=%llu\n", p0null ? "ok" : "FAIL", p0snap ? "ok" : "FAIL",
                (unsigned long long)z.rdBytes, (unsigned long long)z.wrBytes, (unsigned long long)z.rdOps, (unsigned long long)z.wrOps);
    ok = ok && p0null && p0snap;

    /* NEG: two snaps with nothing between them, through the P1 check. */
    ProcIo n0{0, 0, 0, 0}, n1{0, 0, 0, 0};
    const bool nOk0 = proc_io_snap(&n0);
    const bool nOk1 = proc_io_snap(&n1);
    const bool negMono = nOk0 && nOk1 && monotone(n0, n1);
    const bool negTripped = nOk0 && nOk1 && !wroteN(n0, n1);
    std::printf("NEG no-I/O interval: wrB=+%llu wrOps=+%llu -> P1 check %s (must FAIL) => %s; monotone=%s\n",
                (unsigned long long)(n1.wrBytes - n0.wrBytes), (unsigned long long)(n1.wrOps - n0.wrOps),
                negTripped ? "FAIL" : "pass", negTripped ? "TRIPPED" : "NOT TRIPPED", negMono ? "ok" : "FAIL");
    ok = ok && negTripped && negMono;

    /* The temp file: OS temp dir, deleted on close. */
    wchar_t dir[MAX_PATH + 1] = {0}, path[MAX_PATH + 1] = {0};
    if (!GetTempPathW(MAX_PATH, dir) || !GetTempFileNameW(dir, L"pio", 0, path)) {
        std::printf("SETUP FAIL: no temp path (err %lu)\n", (unsigned long)GetLastError());
        std::printf("PROC-IO-SELFTEST FAIL\n");
        return 1;
    }
    HANDLE h = CreateFileW(path, GENERIC_READ | GENERIC_WRITE, 0, nullptr, CREATE_ALWAYS,
                           FILE_ATTRIBUTE_TEMPORARY | FILE_FLAG_DELETE_ON_CLOSE, nullptr);
    if (h == INVALID_HANDLE_VALUE) {
        std::printf("SETUP FAIL: CreateFileW (err %lu)\n", (unsigned long)GetLastError());
        DeleteFileW(path);
        std::printf("PROC-IO-SELFTEST FAIL\n");
        return 1;
    }
    std::vector<char> buf((size_t)kChunk, 'x');

    /* P1: write N. No printf between the snaps. */
    ProcIo w0{0, 0, 0, 0}, w1{0, 0, 0, 0};
    bool ioErr = !proc_io_snap(&w0);
    for (int i = 0; i < kChunks && !ioErr; ++i) {
        DWORD put = 0;
        ioErr = !WriteFile(h, buf.data(), (DWORD)kChunk, &put, nullptr) || put != (DWORD)kChunk;
    }
    ioErr = !proc_io_snap(&w1) || ioErr;
    const bool p1 = !ioErr && wroteN(w0, w1);
    std::printf("P1 write %llu B: wrB=+%llu wrOps=+%llu => %s\n", (unsigned long long)kN,
                (unsigned long long)(w1.wrBytes - w0.wrBytes), (unsigned long long)(w1.wrOps - w0.wrOps), p1 ? "ok" : "FAIL");
    ok = ok && p1;

    /* P2: read N back. */
    LARGE_INTEGER zero; zero.QuadPart = 0;
    ProcIo r0{0, 0, 0, 0}, r1{0, 0, 0, 0};
    ioErr = !SetFilePointerEx(h, zero, nullptr, FILE_BEGIN);
    ioErr = !proc_io_snap(&r0) || ioErr;
    for (int i = 0; i < kChunks && !ioErr; ++i) {
        DWORD got = 0;
        ioErr = !ReadFile(h, buf.data(), (DWORD)kChunk, &got, nullptr) || got != (DWORD)kChunk;
    }
    ioErr = !proc_io_snap(&r1) || ioErr;
    const bool p2 = !ioErr && readN(r0, r1);
    std::printf("P2 read %llu B: rdB=+%llu rdOps=+%llu => %s\n", (unsigned long long)kN,
                (unsigned long long)(r1.rdBytes - r0.rdBytes), (unsigned long long)(r1.rdOps - r0.rdOps), p2 ? "ok" : "FAIL");
    ok = ok && p2;
    CloseHandle(h);   /* DELETE_ON_CLOSE */

    /* P3: monotone across every pair, in snap order. */
    const bool p3 = monotone(z, n0) && monotone(n1, w0) && monotone(w0, w1) && monotone(w1, r0) && monotone(r0, r1);
    std::printf("P3 monotone across all snaps => %s\n", p3 ? "ok" : "FAIL");
    ok = ok && p3;

    const DWORD left = GetFileAttributesW(path);
    std::printf("temp file removed: %s\n", left == INVALID_FILE_ATTRIBUTES ? "yes" : "NO");
    if (left != INVALID_FILE_ATTRIBUTES) DeleteFileW(path);

    std::printf("PROC-IO-SELFTEST %s\n", ok ? "PASS" : "FAIL");
    return ok ? 0 : 1;
}
