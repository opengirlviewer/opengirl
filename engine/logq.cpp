/* logq.cpp -- LOGQ R1: the frame thread never waits on log I/O (lane-MAT, 2026-10-30). See logq.h for the contract.
 *
 * WHY (measured five times on two boxes, design §0): hs-render sat in a synchronous log write -- GHC's c_safe_write ->
 * ucrt _write -> WriteFile, or queued on ucrt's fd-1 lock behind engine-frame's fflush(stdout) -- for 0.6-58 s while
 * the target (a file on a stalled disk, a pipe, a console) did not take the bytes.
 *
 * SHAPE, per channel (fd 2 = err, fd 1 = out):
 *     producers --_write/WriteFile--> 4 MB pipe --DRAIN thread--> 32 MB ring --WRITER thread--> ORIGINAL handle
 * The drain never touches disk, so the pipe stays near empty and producers never block on it. Ring full = the drain
 * drops the chunk and counts it, then writes one "[LOGQ] DROPPED" line when room returns. The ring rewinds to offset 0
 * whenever it empties, so in steady state only its first pages are ever touched.
 *
 * The swap: _dup(fd) keeps the ORIGINAL target on a private fd; _dup2(pipe write end, fd) + SetStdHandle moves fd 1/2.
 * One ucrt fd table is shared by the GHC exe and this DLL (both import ucrtbase), so this covers C++ AND Haskell (POSIX
 * io manager); the Haskell side proves it at runtime with a nonce probe (app/Logq.hs) and says BYPASS loudly if not.
 * The fd's text/binary mode is carried across the swap (GHC sets binary mode when it first builds stdout/stderr).
 *
 * EXIT / CRASH (no path takes the ring lock without a timeout; the crashed thread may hold anything):
 *  - Logq_Shutdown runs from the PROCESS exit table (_crt_atexit). GHC's normal exit and its fatal-exception path
 *    (RTS continue handler -> stg_exit) both call exit(), after hs_exit flushed the Handles and with every thread still
 *    alive. It waits on monotonic counters until everything is out (2 s cap), then restores fd 1/2 so later writes
 *    (ucrt's own exit flush, RTS messages) are synchronous as before. A stalled target leaves the pipes in place: exit
 *    is never held.
 *  - abort() (VK_CHECK, std::terminate) never reaches exit(): a SIGABRT handler runs Logq_EmergencyFlush (2 s cap)
 *    and then ends the process itself ([ABORT-EXIT], exit 0xC0000409; OPENGIRL_ABORTEXIT=0 = return into ucrt's
 *    __fastfail as before). RTS barf goes through stg_exit (covered); a __fastfail without abort loses the tail.
 *  - The first-chance VEH (renderer_c_api.cpp veh_crumb_handler) is NOT a flush point: it also sees AVs that SEH
 *    handles later. Its crumbs go into the stderr pipe like every other line and come out with it.
 *
 * KILL WITNESS (A4): per-channel counters in the named section Local\opengirl_logq_<pid>. A guard opens it BEFORE a
 * kill and reads it after: lost = accepted - written (the exact ring depth; bytes still inside the pipe are not
 * counted -- the drain keeps that near zero).
 */
#include "logq.h"
#include "opengirl_env.h"  /* [NAME-SCRUB] og_env_legacy_name: pre-rename setting names still read */

#if defined(_WIN32)

#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#include <io.h>
#include <fcntl.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <corecrt_startup.h>   // _crt_atexit: the process exit table, run by exit() before ExitProcess
#include <atomic>
#ifndef LOGQ_STANDALONE
#include "hang_watchdog.h"   // [TERMDUMP-2] onAbort: phase + abort dump (DLL only; logq-selftest links the TU alone)
#include "start_fail.h"      // [START-WORDS] g_flushLog
#endif

namespace {

const uint32_t kPipeBytes        = 4u << 20;
const uint64_t kRingBytes        = 32ull << 20;
const DWORD    kChunk            = 64u * 1024u;   // drain read size
const DWORD    kMaxWrite         = 64u * 1024u;   // writer: one WriteFile at most this big
const DWORD    kCapMs            = 2000;          // exit / emergency cap (sealed)
const DWORD    kReportEveryMs    = 60000;

/* The kill witness layout is public (logq.h): the guard and the selftest read it. */
typedef LogqShmChan ShmChan;
typedef LogqShm Shm;
Shm  g_shmLocal;          // used when the named section cannot be created
Shm* g_shm = &g_shmLocal;

struct Chan {
    int         fd = -1;
    DWORD       stdId = 0;
    const char* name = "";
    ShmChan*    shm = nullptr;
    bool        installed = false;
    int         origFd = -1;                   // holds the ORIGINAL target; never closed
    HANDLE      origH = INVALID_HANDLE_VALUE;
    HANDLE      pipeR = nullptr;               // OVERLAPPED read end (see makePipe)
    OVERLAPPED  ov = {};                       // the drain's read
    uint32_t    pipeBytes = 0;
    char*       chunk = nullptr;               // drain read buffer

    char*    ring = nullptr;
    uint64_t cap = 0;
    SRWLOCK  lock = SRWLOCK_INIT;
    CONDITION_VARIABLE cv = CONDITION_VARIABLE_INIT;
    uint64_t rdOff = 0, wrOff = 0, used = 0;   // [lock]
    // LOGQ's own lines (stats, BYPASS) go in only on a line boundary of the producers' stream: the drain may be
    // mid-way through a long producer line that spans two reads. They wait here until a pushed chunk ends in '\n'.
    bool     lastNl = true;                    // [lock] the stream copied so far ends on a line boundary
    char     synth[4096];                      // [lock]
    uint32_t synthLen = 0;                     // [lock]
    bool     dropPending = false;              // [lock]
    uint64_t dropPendBytes = 0, dropPendLines = 0;  // [lock]
    std::atomic<bool> eof{false}, stopReq{false};  // written under the lock (a waiter cannot miss the wake); flushUntil reads eof lock-free

    std::atomic<uint64_t> drained{0};          // pipe bytes read AND pushed (or dropped)
    std::atomic<uint64_t> accBytes{0}, accLines{0}, wrBytes{0}, wrLines{0};
    std::atomic<uint64_t> dropBytes{0}, dropLines{0}, dropEvents{0};
    std::atomic<uint64_t> pipeHw{0}, pipeFull{0}, ringHw{0};
    std::atomic<int64_t>  maxStallQpc{0}, winStallQpc{0};
    std::atomic<uint64_t> writeErrs{0}, writeErrBytes{0};

    HANDLE drainT = nullptr, writerT = nullptr;
    DWORD  drainTid = 0, writerTid = 0;

    std::atomic<int> probeArmed{0}, probeSeen{0};
    char needle[64] = {0};
    int  needleLen = 0;
    char carry[64] = {0};
    int  carryLen = 0;                         // drain only
};
Chan g_ch[2];

std::atomic<int>  g_installedCount{0};
std::atomic<bool> g_initDone{false};
std::atomic<bool> g_shutdownDone{false};
std::atomic<bool> g_restored{false};
LONG64 g_qpcFreq = 1;
LONG64 g_initQpc = 0;
char   g_bypass[160] = {0};
std::atomic<int> g_bypassSet{0};
void (__cdecl* g_prevAbort)(int) = SIG_DFL;
int g_abortExit = 0;  // [ABORT-EXIT] set once by Logq_Init: 1 unless OPENGIRL_ABORTEXIT=0; read in onAbort
wchar_t g_sectionName[64] = {0};
HANDLE  g_section = nullptr;

LONG64 qpcNow() { LARGE_INTEGER q; QueryPerformanceCounter(&q); return q.QuadPart; }
LONG64 msToQpc(DWORD ms) { return (LONG64)ms * g_qpcFreq / 1000; }
double qpcToMs(LONG64 d) { return (double)d * 1000.0 / (double)g_qpcFreq; }

typedef HRESULT (WINAPI* PFN_SetThreadDescription)(HANDLE, PCWSTR);
PFN_SetThreadDescription g_setThreadDescription = nullptr;   // resolved in Logq_Init (no function-local static guard)

void nameThread(const wchar_t* name) {
    if (g_setThreadDescription) g_setThreadDescription(GetCurrentThread(), name);
}

uint64_t countNl(const char* p, uint64_t n) {
    uint64_t k = 0;
    const char* e = p + n;
    while (p < e) {
        const void* q = memchr(p, '\n', (size_t)(e - p));
        if (!q) break;
        ++k;
        p = static_cast<const char*>(q) + 1;
    }
    return k;
}

void maxStore(std::atomic<uint64_t>& a, uint64_t v) {
    uint64_t cur = a.load(std::memory_order_relaxed);
    while (v > cur && !a.compare_exchange_weak(cur, v, std::memory_order_relaxed)) {}
}
void maxStore(std::atomic<int64_t>& a, int64_t v) {
    int64_t cur = a.load(std::memory_order_relaxed);
    while (v > cur && !a.compare_exchange_weak(cur, v, std::memory_order_relaxed)) {}
}

/* [lock held] copy n bytes in at wrOff (wrapping). Caller checked used + n <= cap. */
void copyInLocked(Chan& c, const char* p, uint64_t n) {
    uint64_t first = c.cap - c.wrOff;
    if (first > n) first = n;
    memcpy(c.ring + c.wrOff, p, (size_t)first);
    if (n > first) memcpy(c.ring, p + first, (size_t)(n - first));
    c.wrOff = (c.wrOff + n) % c.cap;
    c.used += n;
}

/* [lock held] LOGQ's own complete lines, copied in as accepted bytes. */
void copySynthLocked(Chan& c, const char* p, uint64_t n) {
    if (c.used + n > c.cap) return;            // ring full: LOGQ's own line is the first thing to go
    copyInLocked(c, p, n);
    c.accBytes.fetch_add(n, std::memory_order_release);
    c.accLines.fetch_add(countNl(p, n), std::memory_order_relaxed);
    c.shm->acceptedBytes = (LONG64)c.accBytes.load(std::memory_order_relaxed);
    c.shm->acceptedLines = (LONG64)c.accLines.load(std::memory_order_relaxed);
}

/* [lock held] push one producer chunk; a pending drop note goes in first once there is room for both; held LOGQ lines
 * follow as soon as the stream sits on a line boundary. */
void pushLocked(Chan& c, const char* p, uint64_t n, uint64_t lines) {
    if (c.dropPending) {
        char note[200];
        int k = snprintf(note, sizeof(note), "\n[LOGQ] DROPPED ch=%s bytes=%llu lines=%llu (ring full)\n", c.name,
                         (unsigned long long)c.dropPendBytes, (unsigned long long)c.dropPendLines);
        if (k > 0 && c.used + (uint64_t)k + n <= c.cap) {
            copyInLocked(c, note, (uint64_t)k);
            c.accBytes.fetch_add((uint64_t)k, std::memory_order_relaxed);
            c.accLines.fetch_add(2, std::memory_order_relaxed);
            c.dropPending = false;
            c.dropPendBytes = c.dropPendLines = 0;
            c.lastNl = true;
        }
    }
    if (c.used + n > c.cap) {
        if (!c.dropPending) c.dropEvents.fetch_add(1, std::memory_order_relaxed);
        c.dropPending = true;
        c.dropPendBytes += n;
        c.dropPendLines += lines;
        c.dropBytes.fetch_add(n, std::memory_order_relaxed);
        c.dropLines.fetch_add(lines, std::memory_order_relaxed);
        c.shm->dropBytes = (LONG64)c.dropBytes.load(std::memory_order_relaxed);
        c.shm->dropLines = (LONG64)c.dropLines.load(std::memory_order_relaxed);
        return;
    }
    copyInLocked(c, p, n);
    c.accBytes.fetch_add(n, std::memory_order_release);
    c.accLines.fetch_add(lines, std::memory_order_relaxed);
    c.shm->acceptedBytes = (LONG64)c.accBytes.load(std::memory_order_relaxed);
    c.shm->acceptedLines = (LONG64)c.accLines.load(std::memory_order_relaxed);
    c.lastNl = p[n - 1] == '\n';
    if (c.lastNl && c.synthLen) {
        copySynthLocked(c, c.synth, c.synthLen);
        c.synthLen = 0;
    }
    maxStore(c.ringHw, c.used);
}

/* [lock held] one of LOGQ's own lines: in at once on a line boundary (or when forced: exit), else held. */
void pushSynthLocked(Chan& c, const char* p, uint64_t n, bool force) {
    if (c.lastNl || force) {
        if (c.synthLen) { copySynthLocked(c, c.synth, c.synthLen); c.synthLen = 0; }
        if (!c.lastNl) copySynthLocked(c, "\n", 1);
        copySynthLocked(c, p, n);
        c.lastNl = true;
        maxStore(c.ringHw, c.used);
    } else if (c.synthLen + n <= sizeof(c.synth)) {
        memcpy(c.synth + c.synthLen, p, (size_t)n);
        c.synthLen += (uint32_t)n;
    }
}

/* Producer bytes (the drain). */
void ringPush(Chan& c, const char* p, uint64_t n) {
    const uint64_t lines = countNl(p, n);
    AcquireSRWLockExclusive(&c.lock);
    pushLocked(c, p, n, lines);
    ReleaseSRWLockExclusive(&c.lock);
    WakeAllConditionVariable(&c.cv);
}

/* LOGQ's own line. timeoutMs != INFINITE (the exit path) never waits on the lock longer than that: the exiting thread
 * may be one that holds it. */
bool synthPush(Chan& c, const char* p, uint64_t n, bool force, DWORD timeoutMs) {
    if (timeoutMs == INFINITE) {
        AcquireSRWLockExclusive(&c.lock);
    } else {
        const LONG64 until = qpcNow() + msToQpc(timeoutMs);
        while (!TryAcquireSRWLockExclusive(&c.lock)) {
            if (qpcNow() >= until) return false;
            Sleep(0);
        }
    }
    pushSynthLocked(c, p, n, force);
    ReleaseSRWLockExclusive(&c.lock);
    WakeAllConditionVariable(&c.cv);
    return true;
}

void probeScan(Chan& c, const char* p, DWORD n) {
    const int L = c.needleLen;
    if (L <= 1) return;
    // the boundary: carry (the previous chunk's last L-1 bytes) + this chunk's first L-1 bytes
    char tmp[128];
    int k = c.carryLen;
    memcpy(tmp, c.carry, (size_t)k);
    const int add = (int)(n < (DWORD)(L - 1) ? n : (DWORD)(L - 1));
    memcpy(tmp + k, p, (size_t)add);
    k += add;
    bool hit = false;
    for (int i = 0; i + L <= k && !hit; ++i) hit = memcmp(tmp + i, c.needle, (size_t)L) == 0;
    for (const char* q = p; !hit && q + L <= p + n;) {
        const void* f = memchr(q, c.needle[0], (size_t)(p + n - q - L + 1));
        if (!f) break;
        q = static_cast<const char*>(f);
        hit = memcmp(q, c.needle, (size_t)L) == 0;
        ++q;
    }
    if (hit) { c.probeSeen.store(1, std::memory_order_release); return; }
    // new carry = the last L-1 bytes of (carry + chunk)
    if (n >= (DWORD)(L - 1)) {
        memcpy(c.carry, p + n - (L - 1), (size_t)(L - 1));
        c.carryLen = L - 1;
    } else {
        int keep = c.carryLen + (int)n - (L - 1);
        if (keep < 0) keep = 0;
        char t2[128];
        memcpy(t2, c.carry + keep, (size_t)(c.carryLen - keep));
        memcpy(t2 + (c.carryLen - keep), p, n);
        c.carryLen = c.carryLen - keep + (int)n;
        memcpy(c.carry, t2, (size_t)c.carryLen);
    }
}

DWORD WINAPI drainMain(LPVOID arg) {
    Chan& c = *static_cast<Chan*>(arg);
    nameThread(c.fd == 1 ? L"logq-drain-out" : L"logq-drain-err");
    for (;;) {
        DWORD avail = 0;
        if (PeekNamedPipe(c.pipeR, nullptr, 0, nullptr, &avail, nullptr)) {
            maxStore(c.pipeHw, (uint64_t)avail);
            if ((uint64_t)avail * 10 >= (uint64_t)c.pipeBytes * 9) c.pipeFull.fetch_add(1, std::memory_order_relaxed);
        }
        DWORD got = 0;
        // ERROR_BROKEN_PIPE = every write end is closed (Logq_Shutdown restored the fd); ERROR_OPERATION_ABORTED =
        // CancelIoEx at the cap.
        ResetEvent(c.ov.hEvent);
        c.ov.Offset = c.ov.OffsetHigh = 0;
        if (!ReadFile(c.pipeR, c.chunk, kChunk, nullptr, &c.ov) && GetLastError() != ERROR_IO_PENDING) break;
        if (!GetOverlappedResult(c.pipeR, &c.ov, &got, TRUE)) break;
        if (!got) continue;
        if (c.probeArmed.load(std::memory_order_acquire) && !c.probeSeen.load(std::memory_order_relaxed))
            probeScan(c, c.chunk, got);
        ringPush(c, c.chunk, got);
        c.drained.fetch_add(got, std::memory_order_release);   // AFTER the push: flush waits rely on it
    }
    AcquireSRWLockExclusive(&c.lock);
    c.eof = true;
    ReleaseSRWLockExclusive(&c.lock);
    WakeAllConditionVariable(&c.cv);
    return 0;
}

void emitStats(bool final, DWORD lockTimeoutMs);

void writeOut(Chan& c, const char* p, DWORD n) {
    const LONG64 t0 = qpcNow();
    c.shm->writerInWriteSinceQpc = t0;
    while (n) {
        DWORD w = 0;
        if (!WriteFile(c.origH, p, n, &w, nullptr) || w == 0) {
            c.writeErrs.fetch_add(1, std::memory_order_relaxed);
            c.writeErrBytes.fetch_add(n, std::memory_order_relaxed);
            break;
        }
        p += w;
        n -= w;
    }
    const LONG64 t1 = qpcNow();
    c.shm->writerInWriteSinceQpc = 0;
    maxStore(c.maxStallQpc, (int64_t)(t1 - t0));
    maxStore(c.winStallQpc, (int64_t)(t1 - t0));
}

DWORD WINAPI writerMain(LPVOID arg) {
    Chan& c = *static_cast<Chan*>(arg);
    nameThread(c.fd == 1 ? L"logq-writer-out" : L"logq-writer-err");
    const bool reporter = (&c == &g_ch[1]) || !g_ch[1].installed;   // ch=out reports for both
    LONG64 nextReport = g_initQpc + msToQpc(kReportEveryMs);
    for (;;) {
        if (reporter && qpcNow() >= nextReport) {
            emitStats(false, INFINITE);
            nextReport = qpcNow() + msToQpc(kReportEveryMs);
        }
        AcquireSRWLockExclusive(&c.lock);
        while (!c.used && !c.stopReq && !c.eof) {
            DWORD waitMs = INFINITE;
            if (reporter) {
                const LONG64 now = qpcNow();
                if (now >= nextReport) break;
                waitMs = (DWORD)(qpcToMs(nextReport - now)) + 1;
            }
            SleepConditionVariableSRW(&c.cv, &c.lock, waitMs, 0);
        }
        if (!c.used) {
            const bool done = c.stopReq || c.eof;
            ReleaseSRWLockExclusive(&c.lock);
            if (done) break;
            continue;
        }
        char* span = c.ring + c.rdOff;
        uint64_t len = c.used;
        if (len > c.cap - c.rdOff) len = c.cap - c.rdOff;
        if (len > kMaxWrite) len = kMaxWrite;
        ReleaseSRWLockExclusive(&c.lock);
        // End the span on a line boundary when it holds one. Other processes append to the same target (the mesh /
        // texture workers' stderr, the next viewer across a TP restart): whole-line writes keep their lines from
        // tearing ours. A span with no newline (a line longer than the span, or at the ring's wrap) goes as it is.
        if (span[len - 1] != '\n') {
            uint64_t i = len;
            while (i > 0 && span[i - 1] != '\n') --i;
            if (i > 0) len = i;
        }

        writeOut(c, span, (DWORD)len);
        const uint64_t lines = countNl(span, len);

        AcquireSRWLockExclusive(&c.lock);
        c.rdOff += len;
        if (c.rdOff == c.cap) c.rdOff = 0;
        c.used -= len;
        if (!c.used) c.rdOff = c.wrOff = 0;   // rewind: steady state touches only the ring's first pages
        ReleaseSRWLockExclusive(&c.lock);
        c.wrBytes.fetch_add(len, std::memory_order_release);
        c.wrLines.fetch_add(lines, std::memory_order_relaxed);
        c.shm->writtenBytes = (LONG64)c.wrBytes.load(std::memory_order_relaxed);
        c.shm->writtenLines = (LONG64)c.wrLines.load(std::memory_order_relaxed);
    }
    return 0;
}

int inheritLeak() {
    int leak = 0;
    for (Chan& c : g_ch) {
        if (!c.installed) continue;
        DWORD f = 0;
        if (GetHandleInformation(c.pipeR, &f) && (f & HANDLE_FLAG_INHERIT)) leak = 1;
        if (!g_restored.load(std::memory_order_acquire)) {
            HANDLE w = (HANDLE)_get_osfhandle(c.fd);
            if (w != INVALID_HANDLE_VALUE && GetHandleInformation(w, &f) && (f & HANDLE_FLAG_INHERIT)) leak = 1;
        }
    }
    return leak;
}

void emitStats(bool final, DWORD lockTimeoutMs) {
    Chan& dst = g_ch[1].installed ? g_ch[1] : g_ch[0];
    if (!dst.installed) return;
    const double t = qpcToMs(qpcNow() - g_initQpc) / 1000.0;
    const int leak = inheritLeak();
    for (int i = 1; i >= 0; --i) {
        Chan& c = g_ch[i];
        if (!c.installed) continue;
        const uint64_t acc = c.accBytes.load(std::memory_order_relaxed);
        const uint64_t wr  = c.wrBytes.load(std::memory_order_relaxed);
        char line[600];
        int k = snprintf(line, sizeof(line),
            "[LOGQ] ch=%s t=%.1f bytes=%llu lines=%llu drops=%llu dropBytes=%llu dropEvents=%llu pipeHwKB=%llu "
            "pipeFullEvents=%llu ringHwKB=%llu pendingKB=%llu writerMaxStallMs=%.1f wMaxStallMs=%.1f writeErrs=%llu "
            "inheritLeak=%d final=%d\n",
            c.name, t, (unsigned long long)acc, (unsigned long long)c.accLines.load(std::memory_order_relaxed),
            (unsigned long long)c.dropLines.load(std::memory_order_relaxed),
            (unsigned long long)c.dropBytes.load(std::memory_order_relaxed),
            (unsigned long long)c.dropEvents.load(std::memory_order_relaxed),
            (unsigned long long)(c.pipeHw.load(std::memory_order_relaxed) / 1024),
            (unsigned long long)c.pipeFull.load(std::memory_order_relaxed),
            (unsigned long long)(c.ringHw.load(std::memory_order_relaxed) / 1024),
            (unsigned long long)((acc > wr ? acc - wr : 0) / 1024),
            qpcToMs(c.maxStallQpc.load(std::memory_order_relaxed)),
            qpcToMs(c.winStallQpc.exchange(0, std::memory_order_relaxed)),
            (unsigned long long)c.writeErrs.load(std::memory_order_relaxed), leak, final ? 1 : 0);
        if (k > 0) synthPush(dst, line, (uint64_t)k, final, lockTimeoutMs);
    }
    if (g_bypassSet.load(std::memory_order_acquire)) {
        Chan& e = g_ch[0].installed ? g_ch[0] : dst;
        char line[220];
        int k = snprintf(line, sizeof(line), "[LOGQ] BYPASS %s\n", g_bypass);
        if (k > 0) synthPush(e, line, (uint64_t)k, final, lockTimeoutMs);
    }
}

bool isLogqThread() {
    const DWORD me = GetCurrentThreadId();
    for (Chan& c : g_ch)
        if (c.installed && (me == c.drainTid || me == c.writerTid)) return true;
    return false;
}

/* Wait until every byte in the pipes at entry has been read AND everything accepted by then is written. Counters
 * only; no lock. */
bool flushUntil(LONG64 deadline) {
    const uint64_t kUnset = ~0ull;
    uint64_t target[2] = {0, 0};
    uint64_t hwm[2] = {kUnset, kUnset};
    for (int i = 0; i < 2; ++i) {
        Chan& c = g_ch[i];
        if (!c.installed) continue;
        DWORD avail = 0;
        if (!PeekNamedPipe(c.pipeR, nullptr, 0, nullptr, &avail, nullptr)) avail = 0;
        target[i] = c.drained.load(std::memory_order_acquire) + avail;
    }
    for (;;) {
        bool all = true;
        for (int i = 0; i < 2; ++i) {
            Chan& c = g_ch[i];
            if (!c.installed) continue;
            if (hwm[i] == kUnset) {
                if (c.drained.load(std::memory_order_acquire) >= target[i] || c.eof)
                    hwm[i] = c.accBytes.load(std::memory_order_acquire);
                else { all = false; continue; }
            }
            if (c.wrBytes.load(std::memory_order_acquire) < hwm[i]) all = false;
        }
        if (all) return true;
        if (qpcNow() >= deadline) return false;
        Sleep(1);
    }
}

void restoreFd(Chan& c) {
    int m = _setmode(c.fd, _O_BINARY);          // read the mode in force on the pipe fd ...
    if (m != -1) _setmode(c.fd, m);
    if (_dup2(c.origFd, c.fd) != 0) return;
    if (m != -1) _setmode(c.fd, m);             // ... and carry it to the restored fd
    SetStdHandle(c.stdId, (HANDLE)_get_osfhandle(c.fd));
}

void __cdecl onExit(void) { Logq_Shutdown(); }

#ifndef LOGQ_STANDALONE
// [TERMDUMP-2] The [ABORT] line: stack buffer + snprintf of integers + WriteFile to both std handles (the logq
// pipes once installed). No stdio and no heap: the aborting thread may hold a stdio lock, or the heap may be what
// failed. tid only: a thread's name (GetThreadDescription) comes back in memory freed with LocalFree, a heap call.
void abortLine(int sig) {
    char phase[32];
    const long long ph = HangWatchdog_PhaseNow();
    if (ph == kHangWatchdogPhaseUnset) snprintf(phase, sizeof(phase), "(unset)");
    else snprintf(phase, sizeof(phase), "%lld", ph);
    char line[128];
    const int n = snprintf(line, sizeof(line), "[ABORT] abort() on tid=%lu phase=%s sig=%d\n",
                           (unsigned long)GetCurrentThreadId(), phase, sig);
    if (n <= 0) return;
    const DWORD len = (DWORD)(n < (int)sizeof(line) ? n : (int)sizeof(line) - 1);
    const DWORD ids[2] = {STD_ERROR_HANDLE, STD_OUTPUT_HANDLE};
    for (DWORD id : ids) {
        HANDLE h = GetStdHandle(id);
        if (h == INVALID_HANDLE_VALUE || h == nullptr) continue;
        DWORD written = 0;
        WriteFile(h, line, len, &written, nullptr);
    }
}
#endif

// [TERMDUMP-2] A bare abort() never reaches the std::terminate handler (renderer_api.cpp), and no exception filter
// saw one in the 11-23 leg (exit 0xC0000409, no line, no dump): this handler is where it can be seen. Order =
// [ABORT] line -> flush -> dump -> flush (the dump's own [TERMDUMP] lines go to the pipe too) -> chain. ONE dump per
// process, shared with the terminate dump (the terminate handler ends in abort(), which lands here): see
// HangWatchdog_WriteAbortDump. DEFAULT ON; the dump honours OPENGIRL_TERMDUMP=0 / OPENGIRL_AUTODUMP=0. LIMIT: with
// OPENGIRL_LOGQ=0, or no channel installed, Logq_Init returns before signal() and none of this runs.
void __cdecl onAbort(int sig) {
#ifndef LOGQ_STANDALONE
    abortLine(sig);
    Logq_EmergencyFlush();
    HangWatchdog_WriteAbortDump();
#endif
    Logq_EmergencyFlush();
    if (g_prevAbort != SIG_DFL && g_prevAbort != SIG_IGN && g_prevAbort != SIG_ERR && g_prevAbort)
        g_prevAbort(sig);
    // [ABORT-EXIT] Line, dump and flush are done. End the process here with the status the abort path exits
    // with today (0xC0000409 in the TD-1 / LT1 legs): in the LT1 leg the window stayed alive and responding
    // ~47 s after the dump, with no output, before that exit. DEFAULT ON; OPENGIRL_ABORTEXIT=0 (read once in
    // Logq_Init) keeps the old path, e.g. on a box that collects WER LocalDumps. Off in LOGQ_STANDALONE.
    if (g_abortExit) TerminateProcess(GetCurrentProcess(), 0xC0000409u);
}

/* The pipe. Not CreatePipe: its ends are SYNCHRONOUS file objects, and Windows serialises every I/O on a synchronous
 * file object, so a PeekNamedPipe from the exit / abort thread queued behind the drain's blocked ReadFile forever (the
 * first selftest hung at exit exactly there). So the read end is an OVERLAPPED server end of a one-instance,
 * local-only byte pipe (what CreatePipe builds internally), and the write end -- the one every producer uses -- is a
 * plain synchronous client end, as before. Neither end is inheritable. */
HANDLE makePipe(int fd, uint32_t bytes, HANDLE* writeEnd) {
    wchar_t name[96];
    _snwprintf(name, 95, L"\\\\.\\pipe\\opengirl_logq_%lu_%d_%llx", (unsigned long)GetCurrentProcessId(), fd,
               (unsigned long long)qpcNow());
    HANDLE r = CreateNamedPipeW(name, PIPE_ACCESS_INBOUND | FILE_FLAG_OVERLAPPED | FILE_FLAG_FIRST_PIPE_INSTANCE,
                                PIPE_TYPE_BYTE | PIPE_READMODE_BYTE | PIPE_WAIT | PIPE_REJECT_REMOTE_CLIENTS,
                                1, 0, bytes, 0, nullptr);
    if (r == INVALID_HANDLE_VALUE) return nullptr;
    HANDLE w = CreateFileW(name, GENERIC_WRITE, 0, nullptr, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, nullptr);
    if (w == INVALID_HANDLE_VALUE) { CloseHandle(r); return nullptr; }
    *writeEnd = w;
    return r;
}

bool installChan(Chan& c, int fd, DWORD stdId, const char* name, uint32_t pipeBytes, ShmChan* shm) {
    c.fd = fd;
    c.stdId = stdId;
    c.name = name;
    c.shm = shm;
    const intptr_t cur = _get_osfhandle(fd);
    if (cur == (intptr_t)INVALID_HANDLE_VALUE || cur == -2 || cur == 0) return false;   // no target: nothing to protect
    int m = _setmode(fd, _O_BINARY);            // the mode in force (no writer runs yet: top of main)
    if (m != -1) _setmode(fd, m);
    const int origFd = _dup(fd);
    if (origFd < 0) return false;
    HANDLE w = nullptr;
    HANDLE r = makePipe(fd, pipeBytes, &w);
    if (!r) { _close(origFd); return false; }
    c.ov.hEvent = CreateEventW(nullptr, TRUE, FALSE, nullptr);
    if (!c.ov.hEvent) { CloseHandle(r); CloseHandle(w); _close(origFd); return false; }
    char* ring = static_cast<char*>(VirtualAlloc(nullptr, (SIZE_T)kRingBytes, MEM_RESERVE | MEM_COMMIT, PAGE_READWRITE));
    char* chunk = static_cast<char*>(VirtualAlloc(nullptr, kChunk, MEM_RESERVE | MEM_COMMIT, PAGE_READWRITE));
    if (!ring || !chunk) {
        if (ring) VirtualFree(ring, 0, MEM_RELEASE);
        if (chunk) VirtualFree(chunk, 0, MEM_RELEASE);
        CloseHandle(c.ov.hEvent); CloseHandle(r); CloseHandle(w); _close(origFd);
        return false;
    }
    const int pfd = _open_osfhandle((intptr_t)w, _O_WRONLY | _O_BINARY);
    if (pfd < 0) {
        VirtualFree(ring, 0, MEM_RELEASE); VirtualFree(chunk, 0, MEM_RELEASE);
        CloseHandle(c.ov.hEvent); CloseHandle(r); CloseHandle(w); _close(origFd);
        return false;
    }
    c.origFd = origFd;
    c.origH = (HANDLE)_get_osfhandle(origFd);
    c.pipeR = r;
    c.pipeBytes = pipeBytes;
    c.ring = ring;
    c.cap = kRingBytes;
    c.chunk = chunk;
    // threads first, so the pipe has a reader before any producer writes into it
    c.drainT = CreateThread(nullptr, 0, drainMain, &c, 0, &c.drainTid);
    c.writerT = CreateThread(nullptr, 0, writerMain, &c, 0, &c.writerTid);
    if (!c.drainT || !c.writerT) {
        // A half-started channel: never swap the fd. A started thread blocks on the pipe forever, harmlessly.
        _close(pfd);
        return false;
    }
    SetThreadPriority(c.drainT, THREAD_PRIORITY_ABOVE_NORMAL);
    if (_dup2(pfd, fd) != 0) { _close(pfd); return false; }
    _close(pfd);                                // fd now holds the only write handle
    if (m != -1) _setmode(fd, m);
    // ucrt's _dup2 always makes an INHERITABLE duplicate: clear it, or every child spawned with inheritance (all of
    // System.Process's) would hold a write end and keep the drain alive past our exit (selftest A5 caught it).
    SetHandleInformation((HANDLE)_get_osfhandle(fd), HANDLE_FLAG_INHERIT, 0);
    SetStdHandle(stdId, (HANDLE)_get_osfhandle(fd));
    c.installed = true;
    return true;
}

}  // namespace

extern "C" {

int Logq_Init(void) {
#ifndef LOGQ_STANDALONE   // logq-selftest builds this file without start_fail.h
    startfail::g_flushLog.store([] { Logq_EmergencyFlush(); });
#endif
    if (g_initDone.exchange(true)) return g_installedCount.load();
    {
        char v[8];
        DWORD n = GetEnvironmentVariableA("OPENGIRL_LOGQ", v, sizeof(v));
        if (n == 0) {   // [NAME-SCRUB] pre-rename name still read (opengirl_env.h)
            char lg[64];
            if (og_env_legacy_name("OPENGIRL_LOGQ", lg, sizeof lg)) n = GetEnvironmentVariableA(lg, v, sizeof(v));
        }
        if (n == 1 && v[0] == '0') {
            fprintf(stdout, "[LOGQ] off (OPENGIRL_LOGQ=0): fd 1 / fd 2 stay synchronous\n");
            fflush(stdout);
            return 0;
        }
    }
    LARGE_INTEGER f; QueryPerformanceFrequency(&f);
    g_qpcFreq = f.QuadPart > 0 ? f.QuadPart : 1;
    g_initQpc = qpcNow();
    g_setThreadDescription = reinterpret_cast<PFN_SetThreadDescription>(reinterpret_cast<void*>(
        GetProcAddress(GetModuleHandleW(L"kernel32.dll"), "SetThreadDescription")));
    const uint32_t pipeBytes = kPipeBytes;

    const DWORD pid = GetCurrentProcessId();
    _snwprintf(g_sectionName, sizeof(g_sectionName) / sizeof(g_sectionName[0]) - 1, L"Local\\opengirl_logq_%lu",
               (unsigned long)pid);
    g_section = CreateFileMappingW(INVALID_HANDLE_VALUE, nullptr, PAGE_READWRITE, 0, (DWORD)sizeof(Shm), g_sectionName);
    if (g_section) {
        void* view = MapViewOfFile(g_section, FILE_MAP_WRITE, 0, 0, sizeof(Shm));
        if (view) g_shm = static_cast<Shm*>(view);
    }
    memset(g_shm, 0, sizeof(Shm));
    g_shm->magic = 0x51474F4Cu;   // 'LOGQ'
    g_shm->version = 1;
    g_shm->pid = pid;
    g_shm->nch = 2;
    g_shm->qpcFreq = g_qpcFreq;
    g_shm->initQpc = g_initQpc;

    int n = 0;
    if (installChan(g_ch[0], 2, STD_ERROR_HANDLE, "err", pipeBytes, &g_shm->ch[0])) ++n;
    if (installChan(g_ch[1], 1, STD_OUTPUT_HANDLE, "out", pipeBytes, &g_shm->ch[1])) ++n;
    g_installedCount.store(n);
    if (!n) return 0;
    g_shm->state = 1;
    const int exitHook = _crt_atexit(onExit) == 0 ? 1 : 0;
    g_prevAbort = signal(SIGABRT, onAbort);
    const int abortHook = g_prevAbort != SIG_ERR ? 1 : 0;
    if (g_prevAbort == SIG_ERR) g_prevAbort = SIG_DFL;
#ifndef LOGQ_STANDALONE
    {   // [ABORT-EXIT] read once here, never inside the handler
        char v[8];
        DWORD n = GetEnvironmentVariableA("OPENGIRL_ABORTEXIT", v, sizeof(v));
        if (n == 0) {   // [NAME-SCRUB] pre-rename name still read (opengirl_env.h)
            char lg[64];
            if (og_env_legacy_name("OPENGIRL_ABORTEXIT", lg, sizeof lg)) n = GetEnvironmentVariableA(lg, v, sizeof(v));
        }
        g_abortExit = (n == 1 && v[0] == '0') ? 0 : 1;
    }
#endif

    fprintf(stdout, "[LOGQ] on ch=err %s ch=out %s pipeKB=%u ringMB=%u qpcFreq=%lld section=%s exitHook=%d abortHook=%d",
            g_ch[0].installed ? "piped" : "sync", g_ch[1].installed ? "piped" : "sync", pipeBytes / 1024u,
            (unsigned)(kRingBytes >> 20), (long long)g_qpcFreq, g_section ? "named" : "local", exitHook, abortHook);
    fprintf(stdout, " abortExit=%d\n", g_abortExit);
    fflush(stdout);
    return n;
}

void Logq_EmergencyFlush(void) {
    if (!g_installedCount.load(std::memory_order_acquire)) return;
    if (isLogqThread()) return;   // cannot wait on itself
    flushUntil(qpcNow() + msToQpc(kCapMs));
}

void Logq_Shutdown(void) {
    if (!g_installedCount.load(std::memory_order_acquire)) return;
    if (g_shutdownDone.exchange(true)) return;
    const LONG64 deadline = qpcNow() + msToQpc(kCapMs);
    const bool self = isLogqThread();
    bool flushed = !self && flushUntil(deadline);
    if (flushed) {
        emitStats(true, 100);
        flushed = flushUntil(deadline);
    }
    if (!flushed) {
        // A stalled target (the writer is inside WriteFile past the cap): the pipes stay in place; later writes land
        // in the 4 MB pipe and die with the process. Exit is never held on a stalled disk.
        g_shm->state = 3;
        return;
    }
    // Everything is out. Put the original targets back (err first): later writes are synchronous, as before LOGQ.
    // The pipes then have no write handle, so each drain reads its residue to EOF and each writer empties and exits.
    for (Chan& c : g_ch) if (c.installed) restoreFd(c);
    g_restored.store(true, std::memory_order_release);
    HANDLE drains[2]; DWORD nd = 0;
    for (Chan& c : g_ch) if (c.installed && c.drainT) drains[nd++] = c.drainT;
    LONG64 now = qpcNow();
    DWORD left = now < deadline ? (DWORD)qpcToMs(deadline - now) + 1 : 1;
    if (nd && WaitForMultipleObjects(nd, drains, TRUE, left) == WAIT_TIMEOUT)
        for (Chan& c : g_ch) if (c.installed) CancelIoEx(c.pipeR, nullptr);   // a write end leaked to a child
    for (Chan& c : g_ch) {
        if (!c.installed) continue;
        AcquireSRWLockExclusive(&c.lock);
        c.stopReq = true;
        ReleaseSRWLockExclusive(&c.lock);
        WakeAllConditionVariable(&c.cv);
    }
    HANDLE writers[2]; DWORD nw = 0;
    for (Chan& c : g_ch) if (c.installed && c.writerT) writers[nw++] = c.writerT;
    now = qpcNow();
    left = now < deadline ? (DWORD)qpcToMs(deadline - now) + 1 : 1;
    if (nw) WaitForMultipleObjects(nw, writers, TRUE, left);
    g_shm->state = 2;
}

int Logq_OriginalFd(int fd) {
    for (Chan& c : g_ch) if (c.installed && c.fd == fd) return c.origFd;
    return -1;
}

void* Logq_OriginalStdHandle(int fd) {
    for (Chan& c : g_ch) if (c.installed && c.fd == fd) return c.origH;
    return nullptr;
}

void Logq_ProbeArm(int fd, uint64_t nonce) {
    for (Chan& c : g_ch) {
        if (!c.installed || c.fd != fd) continue;
        c.probeSeen.store(0, std::memory_order_relaxed);
        c.probeArmed.store(0, std::memory_order_release);
        int k = snprintf(c.needle, sizeof(c.needle), "[LOGQ] probe ch=%s nonce=%016llx", c.name,
                         (unsigned long long)nonce);
        c.needleLen = k > 0 ? k : 0;
        c.probeArmed.store(1, std::memory_order_release);
    }
}

int Logq_ProbeWait(int fd, uint32_t timeoutMs) {
    for (Chan& c : g_ch) {
        if (!c.installed || c.fd != fd) continue;
        const LONG64 until = qpcNow() + msToQpc(timeoutMs);
        for (;;) {
            if (c.probeSeen.load(std::memory_order_acquire)) { c.probeArmed.store(0); return 1; }
            if (qpcNow() >= until) { c.probeArmed.store(0); return 0; }
            Sleep(1);
        }
    }
    return -1;
}

void Logq_ReportBypass(const char* reason) {
    snprintf(g_bypass, sizeof(g_bypass), "%s", reason ? reason : "unknown");
    g_bypassSet.store(1, std::memory_order_release);
    char line[220];
    int k = snprintf(line, sizeof(line), "[LOGQ] BYPASS %s\n", g_bypass);
    if (k <= 0) return;
    HANDLE h = g_ch[0].installed ? g_ch[0].origH : GetStdHandle(STD_ERROR_HANDLE);
    if (h && h != INVALID_HANDLE_VALUE) {
        DWORD w = 0;
        WriteFile(h, line, (DWORD)k, &w, nullptr);   // the ORIGINAL stderr, synchronously: this line must not depend on LOGQ
    }
}

void Logq_ReportStats(void) {
    if (g_installedCount.load(std::memory_order_acquire)) emitStats(false, INFINITE);
}

int Logq_PipeInheritLeak(void) { return inheritLeak(); }

}  // extern "C"

#else  // !_WIN32: LOGQ is a Windows mechanism (one ucrt fd table); elsewhere every call is a no-op.

extern "C" {
int   Logq_Init(void) { return 0; }
void  Logq_Shutdown(void) {}
void  Logq_EmergencyFlush(void) {}
int   Logq_OriginalFd(int) { return -1; }
void* Logq_OriginalStdHandle(int) { return nullptr; }
void  Logq_ProbeArm(int, uint64_t) {}
int   Logq_ProbeWait(int, uint32_t) { return -1; }
void  Logq_ReportBypass(const char*) {}
void  Logq_ReportStats(void) {}
int   Logq_PipeInheritLeak(void) { return 0; }
}

#endif
