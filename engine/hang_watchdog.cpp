// hang_watchdog.cpp — engine-side hang watchdog (freeze-forensics hotfix C, 2026-08-01).
// See hang_watchdog.h for scope + rationale. Windows-only (Toolhelp32 + dbghelp).
//
// Design constraints this file is written against, all of them consequences of the
// failure mode it observes (`_FREEZE_FORENSICS_2026-08-01.md`):
//
//  1. **Touch no engine state.** The monitor thread runs while the rest of the process
//     is wedged. Every engine mutex is a potential permanent block, so this module
//     reads exactly one file-scope atomic and otherwise talks only to Win32.
//
//  2. **Take no CRT stdio lock on the fire path.** A watchdog that logs with `printf`
//     can be silenced by whichever thread was holding the `stdout` lock when the
//     process wedged — the one failure it must never have. All fire-path output goes
//     through `rawLog`, a bare `WriteFile` to the stdout HANDLE, formatted with
//     `snprintf` into a stack buffer. No allocation, no lock, no FILE*.
//
//  3. **Never terminate the process.** The hung process IS the evidence.

#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "hang_watchdog.h"
#include "thread_ledger.h"        // ThreadLedger_RegisterThisThread — names our thread

#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#include <tlhelp32.h>
#include <dbghelp.h>
#include <psapi.h>

#include <atomic>
#include <chrono>
#include <condition_variable>
#include <cstdarg>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <mutex>
#include <thread>
#include <vector>

namespace {

// ---------------------------------------------------------------------------
// Heartbeat + configuration state
// ---------------------------------------------------------------------------

// The heartbeat itself. Written by the render thread once per completed frame,
// read by the monitor thread once per second. Relaxed is correct and sufficient:
// we only ever ask "did this value change", never "what else is visible because it
// changed", and a one-poll-late observation is indistinguishable from a 1 s longer
// stall against a 15 s threshold.
std::atomic<uint64_t> g_beat{0};

// [OODREBUILD] idle beat: bumped per frame deliberately skipped while minimized.
std::atomic<uint64_t> g_idleBeat{0};

// Off-heap Haskell frame-phase cell (see HangWatchdog_SetPhasePtr). Read on the fire
// path only. Never dereferenced without the null check — it stays null in any build
// that does not arm the crash crumbs.
std::atomic<const long long*> g_phasePtr{nullptr};

std::atomic<bool>     g_started{false};
std::once_flag        g_startOnce;

std::mutex              g_stopMx;
std::condition_variable g_stopCv;
bool                    g_stopFlag = false;
std::thread             g_thread;

// ---------------------------------------------------------------------------
// Lock-free emergency logging
// ---------------------------------------------------------------------------

// Bare WriteFile to the stdout handle. Deliberately NOT fprintf: see constraint 2.
void rawLog(const char* s) {
    HANDLE h = GetStdHandle(STD_OUTPUT_HANDLE);
    if (h == INVALID_HANDLE_VALUE || h == nullptr) return;
    DWORD written = 0;
    WriteFile(h, s, static_cast<DWORD>(strlen(s)), &written, nullptr);
}

// snprintf into a stack buffer, then rawLog. Bounded, allocation-free.
void rawLogf(const char* fmt, ...) {
    char buf[1024];
    va_list ap;
    va_start(ap, fmt);
    const int n = vsnprintf(buf, sizeof(buf) - 2, fmt, ap);
    va_end(ap);
    if (n < 0) return;
    size_t len = (static_cast<size_t>(n) < sizeof(buf) - 2) ? static_cast<size_t>(n)
                                                            : sizeof(buf) - 2;
    buf[len] = '\n';
    buf[len + 1] = '\0';
    rawLog(buf);
}

// ---------------------------------------------------------------------------
// Environment
// ---------------------------------------------------------------------------

// Reads an integer env var. Returns `dflt` when unset, empty, or unparseable —
// an operator typo must never silently disarm a default-ON safety net.
long envInt(const char* name, long dflt) {
    const char* v = og_getenv(name);
    if (!v || !*v) return dflt;
    char* end = nullptr;
    const long n = strtol(v, &end, 10);
    if (end == v) return dflt;
    return n;
}

// ---------------------------------------------------------------------------
// Per-thread CPU sampling (Toolhelp32 + GetThreadTimes)
// ---------------------------------------------------------------------------
//
// The forensics run could not answer "which thread is the 100% core" from the dump
// because `MiniDumpWithThreadInfo` had not been set on the capture; every thread's RIP
// had to be resolved by hand against a COFF symbol table. Sampling CPU deltas here puts
// the answer in the LOG, where it survives even a truncated dump.

struct ThreadCpu {
    DWORD              tid;
    unsigned long long busy100ns;   // kernel + user, in 100 ns units
};

// Snapshot kernel+user CPU time for every thread in this process.
void sampleThreads(std::vector<ThreadCpu>& out) {
    out.clear();
    HANDLE snap = CreateToolhelp32Snapshot(TH32CS_SNAPTHREAD, 0);
    if (snap == INVALID_HANDLE_VALUE) return;

    const DWORD self = GetCurrentProcessId();
    THREADENTRY32 te;
    te.dwSize = sizeof(te);
    if (Thread32First(snap, &te)) {
        do {
            if (te.dwSize < FIELD_OFFSET(THREADENTRY32, th32OwnerProcessID) +
                                sizeof(te.th32OwnerProcessID)) continue;
            if (te.th32OwnerProcessID != self) continue;

            HANDLE th = OpenThread(THREAD_QUERY_INFORMATION, FALSE, te.th32ThreadID);
            if (!th) continue;
            FILETIME ftCreate, ftExit, ftKernel, ftUser;
            if (GetThreadTimes(th, &ftCreate, &ftExit, &ftKernel, &ftUser)) {
                ULARGE_INTEGER k, u;
                k.LowPart  = ftKernel.dwLowDateTime;  k.HighPart  = ftKernel.dwHighDateTime;
                u.LowPart  = ftUser.dwLowDateTime;    u.HighPart  = ftUser.dwHighDateTime;
                ThreadCpu tc;
                tc.tid       = te.th32ThreadID;
                tc.busy100ns = k.QuadPart + u.QuadPart;
                out.push_back(tc);
            }
            CloseHandle(th);
        } while (Thread32Next(snap, &te));
    }
    CloseHandle(snap);
}

// ---------------------------------------------------------------------------
// Instruction-pointer capture for the busiest thread
// ---------------------------------------------------------------------------
//
// Resolves to `module.name+0xOFFSET`, i.e. exactly the string the forensics report had
// to reconstruct by hand ("opengirl.exe+0x25FDA90 = updateRemembSetPushStack+0x130").
// With that in the log, the next occurrence is one symbol lookup from a verdict even if
// the dump is unusable.
//
// The thread is suspended only long enough to read its CONTEXT — no logging, no
// allocation, nothing that could take a lock while it is stopped. Suspending a thread
// and then blocking on a lock it holds is the classic way a diagnostic becomes the
// deadlock it was meant to diagnose.
void logThreadRip(DWORD tid) {
    HANDLE th = OpenThread(THREAD_GET_CONTEXT | THREAD_SUSPEND_RESUME | THREAD_QUERY_INFORMATION,
                           FALSE, tid);
    if (!th) {
        rawLogf("[HANGWD]   tid=%lu RIP unavailable (OpenThread failed, err=%lu)",
                static_cast<unsigned long>(tid), GetLastError());
        return;
    }

    alignas(16) CONTEXT ctx;
    memset(&ctx, 0, sizeof(ctx));
    ctx.ContextFlags = CONTEXT_CONTROL;

    DWORD64 rip = 0;
    bool    ok  = false;
    if (SuspendThread(th) != static_cast<DWORD>(-1)) {
        ok  = (GetThreadContext(th, &ctx) != 0);
        rip = ctx.Rip;
        ResumeThread(th);            // resume BEFORE any formatting or logging
    }
    CloseHandle(th);

    if (!ok) {
        rawLogf("[HANGWD]   tid=%lu RIP unavailable (GetThreadContext failed)",
                static_cast<unsigned long>(tid));
        return;
    }

    // Map RIP -> owning module + offset from base.
    HMODULE mod = nullptr;
    char    name[MAX_PATH] = {0};
    if (GetModuleHandleExA(GET_MODULE_HANDLE_EX_FLAG_FROM_ADDRESS |
                               GET_MODULE_HANDLE_EX_FLAG_UNCHANGED_REFCOUNT,
                           reinterpret_cast<LPCSTR>(static_cast<uintptr_t>(rip)), &mod) &&
        mod != nullptr &&
        GetModuleFileNameA(mod, name, sizeof(name)) > 0) {
        const char* base = strrchr(name, '\\');
        base = base ? base + 1 : name;
        rawLogf("[HANGWD]   tid=%lu RIP=0x%llX = %s+0x%llX",
                static_cast<unsigned long>(tid),
                static_cast<unsigned long long>(rip), base,
                static_cast<unsigned long long>(rip - reinterpret_cast<uintptr_t>(mod)));
    } else {
        rawLogf("[HANGWD]   tid=%lu RIP=0x%llX (no owning module — JIT/stack/heap?)",
                static_cast<unsigned long>(tid),
                static_cast<unsigned long long>(rip));
    }
}

// ---------------------------------------------------------------------------
// Minidump
// ---------------------------------------------------------------------------

typedef BOOL(WINAPI* PFN_MiniDumpWriteDump)(HANDLE, DWORD, HANDLE, MINIDUMP_TYPE,
                                            PMINIDUMP_EXCEPTION_INFORMATION,
                                            PMINIDUMP_USER_STREAM_INFORMATION,
                                            PMINIDUMP_CALLBACK_INFORMATION);

// Flags, spelled numerically because the MinGW-w64 dbghelp.h bundled with GHC's
// toolchain does not declare every modern MINIDUMP_TYPE constant.
//
// Chosen against what the 2026-08-01 capture was MISSING. That dump used 0x20006
// (FullMemory | HandleData | IgnoreInaccessibleMemory) and the report records the cost:
//
//   > `!runaway` is unavailable (`MiniDumpWithThreadInfo` was not set — flags are
//   > `0x20006` ... i.e. no per-thread CPU times)
//
// so THREAD_INFO is added here. FULL_MEMORY_INFO costs almost nothing and carries the
// VA-region map, which the hand-written parser had to infer.
constexpr DWORD MDT_WITH_FULL_MEMORY        = 0x00000002;
constexpr DWORD MDT_WITH_HANDLE_DATA        = 0x00000004;
constexpr DWORD MDT_WITH_FULL_MEMORY_INFO   = 0x00000800;
constexpr DWORD MDT_WITH_THREAD_INFO        = 0x00001000;
constexpr DWORD MDT_IGNORE_INACCESSIBLE_MEM = 0x00020000;

// Current process working set, or 0 if unavailable. `K32GetProcessMemoryInfo` lives in
// kernel32, so this needs no psapi link — resolved dynamically to keep the DLL's import
// table unchanged.
unsigned long long workingSetBytes() {
    typedef BOOL(WINAPI * PFN_K32GPMI)(HANDLE, PROCESS_MEMORY_COUNTERS*, DWORD);
    HMODULE k32 = GetModuleHandleA("kernel32.dll");
    if (!k32) return 0;
    PFN_K32GPMI fn = reinterpret_cast<PFN_K32GPMI>(
        reinterpret_cast<void*>(GetProcAddress(k32, "K32GetProcessMemoryInfo")));
    if (!fn) return 0;
    PROCESS_MEMORY_COUNTERS pmc;
    memset(&pmc, 0, sizeof(pmc));
    pmc.cb = sizeof(pmc);
    if (!fn(GetCurrentProcess(), &pmc, sizeof(pmc))) return 0;
    return static_cast<unsigned long long>(pmc.WorkingSetSize);
}

// Directory the dump goes in: OPENGIRL_HANGWD_DIR, else `C:\crash_dump_archive\auto` when
// `C:\crash_dump_archive` already exists, else `logs` beside the exe.
//
// The archive default is NOT arbitrary — it is where this project's in-process auto-dumps have
// always landed (`pageguard_write_full_dump`, branch `test-a82f087c`, which produced
// `opengirl_20240_crash.dmp`). WER LocalDumps are NOT collected on BoxName (no opengirl.exe key, read 11-24);
// a box that configures them sets OPENGIRL_ABORTEXIT=0 to keep them for abort / terminate (logq.cpp onAbort).
// The owner's forensics tooling and habits point at that tree. Writing beside the exe
// instead would scatter hang dumps into the staging dir where nothing looks for them.
// But only our own boxes have that tree, and on anyone else's PC the viewer must not create
// folders at the root of C:. Without it the dump goes to the kit's own `logs` folder.
// Relative on purpose: the viewer makes the exe dir its cwd at startup.
// Created on demand, exactly as the pageguard dumper does.
void dumpDir(char* out, size_t cap) {
    out[0] = '\0';
    const char* env = og_getenv("OPENGIRL_HANGWD_DIR");
    if (env && *env) {
        snprintf(out, cap, "%s", env);
    } else {
        const DWORD archive = GetFileAttributesA("C:\\crash_dump_archive");
        if (archive != INVALID_FILE_ATTRIBUTES && (archive & FILE_ATTRIBUTE_DIRECTORY)) {
            snprintf(out, cap, "C:\\crash_dump_archive\\auto");
        } else {
            snprintf(out, cap, "logs");
        }
    }
    CreateDirectoryA(out, nullptr);   // no-op if it exists
}

// ---------------------------------------------------------------------------
// [DUMP-B] Fault stash (2026-12-01)
// ---------------------------------------------------------------------------
// Filled by HangWatchdog_NoteAv from the first-hook VEH, read by writeDump. Statics only: the VEH can run on
// any thread at any time, including after heap corruption, so nothing here allocates, locks or prints.
// Every AV bumps the count and overwrites the LAST tid / rip / address (relaxed: they are a hint, read once at
// dump time). The FIRST caller wins g_avClaim and copies its record + CONTEXT in full; g_avStashed is the
// release that tells writeDump the copy is complete.
std::atomic<uint32_t> g_avCount{0};
std::atomic<bool>     g_avClaim{false};
std::atomic<bool>     g_avStashed{false};
EXCEPTION_RECORD      g_avRec;
alignas(16) CONTEXT   g_avCtx;
EXCEPTION_POINTERS    g_avPtrs;
DWORD                 g_avTid = 0;
LONGLONG              g_avQpc = 0;
std::atomic<uint32_t> g_avLastTid{0};
std::atomic<uint64_t> g_avLastRip{0};
std::atomic<uint64_t> g_avLastAddr{0};

void noteAv(const EXCEPTION_POINTERS* ep) {
    if (!ep || !ep->ExceptionRecord || !ep->ContextRecord) return;
    const EXCEPTION_RECORD* er = ep->ExceptionRecord;
    const uint64_t addr = er->NumberParameters >= 2 ? static_cast<uint64_t>(er->ExceptionInformation[1]) : 0;
    g_avCount.fetch_add(1, std::memory_order_relaxed);
    g_avLastTid.store(static_cast<uint32_t>(GetCurrentThreadId()), std::memory_order_relaxed);
    g_avLastRip.store(static_cast<uint64_t>(ep->ContextRecord->Rip), std::memory_order_relaxed);
    g_avLastAddr.store(addr, std::memory_order_relaxed);
    bool expected = false;
    if (!g_avClaim.compare_exchange_strong(expected, true)) return;
    memcpy(&g_avRec, er, sizeof(g_avRec));
    g_avRec.ExceptionRecord = nullptr;            // no chained record: it lives on the faulting stack
    memcpy(&g_avCtx, ep->ContextRecord, sizeof(g_avCtx));
    g_avCtx.ContextFlags &= ~static_cast<DWORD>(0x40);   // drop CONTEXT_XSTATE: the extended area is not copied
    g_avTid = GetCurrentThreadId();
    LARGE_INTEGER q;
    q.QuadPart = 0;
    QueryPerformanceCounter(&q);
    g_avQpc = q.QuadPart;
    g_avPtrs.ExceptionRecord = &g_avRec;
    g_avPtrs.ContextRecord = &g_avCtx;
    g_avStashed.store(true, std::memory_order_release);
}

// The pages the stashed registers point at, chosen at dump time. Rax..R15 + Rip = 17 values -> at most
// 17 x 4 KB = 69,632 B. A page is kept only if VirtualQuery says committed and readable (not NOACCESS / GUARD).
struct FaultPages {
    ULONG64 base[17];
    ULONG   n;
    ULONG   next;
};

void collectFaultPages(const CONTEXT& c, FaultPages& fp) {
    fp.n = 0;
    fp.next = 0;
    const DWORD64 regs[17] = {c.Rax, c.Rcx, c.Rdx, c.Rbx, c.Rsp, c.Rbp, c.Rsi, c.Rdi, c.R8,
                              c.R9,  c.R10, c.R11, c.R12, c.R13, c.R14, c.R15, c.Rip};
    for (DWORD64 v : regs) {
        const ULONG64 page = static_cast<ULONG64>(v) & ~static_cast<ULONG64>(0xFFF);
        bool dup = false;
        for (ULONG i = 0; i < fp.n; ++i) dup = dup || fp.base[i] == page;
        if (dup) continue;
        MEMORY_BASIC_INFORMATION mbi;
        if (VirtualQuery(reinterpret_cast<const void*>(static_cast<uintptr_t>(page)), &mbi, sizeof(mbi)) != sizeof(mbi))
            continue;
        if (mbi.State != MEM_COMMIT || mbi.Protect == 0 || (mbi.Protect & (PAGE_NOACCESS | PAGE_GUARD)) != 0) continue;
        fp.base[fp.n++] = page;
    }
}

// MINIDUMP_CALLBACK_ROUTINE for the terminate / abort dumps. Only the fields at offset 0 of the output union are
// written by name (MemoryBase / MemorySize, CheckCancel / Cancel): there the MinGW header and dbghelp agree.
BOOL CALLBACK faultPagesCb(PVOID param, const PMINIDUMP_CALLBACK_INPUT in, PMINIDUMP_CALLBACK_OUTPUT out) {
    if (!param || !in || !out) return TRUE;
    FaultPages* fp = static_cast<FaultPages*>(param);
    switch (in->CallbackType) {
    case MemoryCallback:
        if (fp->next >= fp->n) return FALSE;     // no more pages
        out->MemoryBase = fp->base[fp->next++];
        out->MemorySize = 4096;
        return TRUE;
    case CancelCallback:
        out->CheckCancel = FALSE;
        out->Cancel = FALSE;
        return TRUE;
    case RemoveMemoryCallback:
        return FALSE;                            // remove nothing
    case ReadMemoryFailureCallback: {
        // Skip the unreadable range, as MDT_IGNORE_INACCESSIBLE_MEM does with no callback. dbghelp reads Status
        // at offset 0 of the output union; the MinGW header declares it elsewhere, so write it by offset.
        const HRESULT skip = S_OK;
        memcpy(out, &skip, sizeof(skip));
        return TRUE;
    }
    default:
        return TRUE;                             // dbghelp's defaults stay
    }
}

// Writes one minidump. Returns true on success.
//
// Downgrades to a SMALL dump rather than filling the disk. A full-memory dump of this
// process is working-set sized (7.4 GB at the time of the incident, and the pageguard
// auto-dump lineage produced an 11.8 GB file), so exhausting the volume while
// diagnosing a hang would turn one bad session into a worse one.
//
// The downgrade is far less lossy than it sounds, and the forensics record proves it:
// the entire 2026-08-01 verdict was reached from ThreadListStream + ModuleListStream
// plus the on-disk binary's COFF symbols. `Memory64ListStream` was never even located
// ("not locatable even scanning the first 192 MB"). Every stream that actually settled
// the case survives a small dump — and with THREAD_INFO now set, a small dump is
// strictly better than the 2.5 GB one that was captured.
// [TERMDUMP] `tag` names the file (opengirl_<pid>_<tag>.dmp) and picks the log tag: "hang" keeps its
// [HANGWD] lines byte-for-byte; any other tag speaks [TERMDUMP]. `allowFull` = false never reads
// OPENGIRL_HANGWD_FULL, so that caller's dump is SMALL always.
bool writeDump(const char* tag, bool allowFull) {
    const bool hangTag = strcmp(tag, "hang") == 0;
    const char* lt = hangTag ? "[HANGWD]" : "[TERMDUMP]";
    HMODULE dbg = LoadLibraryA("dbghelp.dll");
    if (!dbg) {
        rawLogf("%s dump SKIPPED — dbghelp.dll not loadable (err=%lu)", lt, GetLastError());
        return false;
    }
    PFN_MiniDumpWriteDump mdwd = reinterpret_cast<PFN_MiniDumpWriteDump>(
        reinterpret_cast<void*>(GetProcAddress(dbg, "MiniDumpWriteDump")));
    if (!mdwd) {
        rawLogf("%s dump SKIPPED — MiniDumpWriteDump not exported by dbghelp.dll", lt);
        return false;
    }

    char dir[MAX_PATH] = {0};
    dumpDir(dir, sizeof(dir));

    // `opengirl_<pid>_<tag>.dmp` — the existing auto-dump naming, tag `hang`. Matches
    // `opengirl_20240_crash.dmp` / `opengirl_<pid>_conviction.dmp`, so a hang dump sorts
    // beside the crash dumps and reads the same way.
    char path[MAX_PATH * 2] = {0};
    snprintf(path, sizeof(path), "%s\\opengirl_%lu_%s.dmp", dir,
             static_cast<unsigned long>(GetCurrentProcessId()), tag);

    // SMALL BY DEFAULT (2026-08-12, atlas-TP rung A1). The full-memory dump is what
    // killed the owner's 08-12 session, and it is what the paragraph above already
    // says we do not need.
    //
    // MiniDumpWriteDump with MiniDumpWithFullMemory SUSPENDS EVERY THREAD IN THE
    // PROCESS for the whole write. At the 7.6 GB working set of that session it
    // produced a 5.5 GB file, so the suspension ran for minutes. Windows flags a
    // window unresponsive after ~5 s; the 16.4 s stall that preceded this one
    // RECOVERED (frames 8300-8302 followed it), so the process was very likely still
    // recoverable when the dump began — and then stayed frozen far past the point of
    // no return. Event 1002 ("stopped interacting with Windows and was closed")
    // followed. The diagnostic caused the outcome it was diagnosing.
    //
    // Fidelity cost is the one the comment above already priced and accepted: the
    // entire 2026-08-01 verdict came from ThreadListStream + ModuleListStream + the
    // on-disk binary's COFF symbols, and Memory64ListStream "was never even located".
    // THREAD_INFO / HANDLE_DATA / FULL_MEMORY_INFO all survive a small dump; only
    // heap CONTENTS are dropped. OPENGIRL_HANGWD_FULL=1 restores the old behaviour
    // for a session that is deliberately hunting heap state (and accepts the freeze).
    DWORD flags = MDT_WITH_HANDLE_DATA | MDT_WITH_FULL_MEMORY_INFO |
                  MDT_WITH_THREAD_INFO | MDT_IGNORE_INACCESSIBLE_MEM;
    const unsigned long long ws = workingSetBytes();
    const bool wantFull = allowFull && envInt("OPENGIRL_HANGWD_FULL", 0) != 0;
    if (wantFull) {
        flags |= MDT_WITH_FULL_MEMORY;
        rawLogf("[HANGWD] FULL-memory dump requested (OPENGIRL_HANGWD_FULL=1, ws=%.1fGB) "
                "— every thread stays SUSPENDED for the whole write; the OS may close "
                "the window before it finishes.", ws / 1073741824.0);
        // Space check applies only to the full path — a small dump is megabytes.
        ULARGE_INTEGER freeBytes;
        freeBytes.QuadPart = 0;
        if (GetDiskFreeSpaceExA(dir, &freeBytes, nullptr, nullptr)) {
            const unsigned long long need = ws + (1ull << 30);   // WS + 1 GB headroom
            if (ws > 0 && freeBytes.QuadPart < need) {
                flags &= ~MDT_WITH_FULL_MEMORY;
                rawLogf("[HANGWD] DOWNGRADING to small dump — free=%.1fGB < needed=%.1fGB "
                        "(ws=%.1fGB). Heap contents will NOT be in this dump.",
                        freeBytes.QuadPart / 1073741824.0, need / 1073741824.0,
                        ws / 1073741824.0);
            }
        }
    }

    rawLogf("%s writing %s dump -> %s (flags=0x%lX, ws=%.1fGB)%s", lt,
            (flags & MDT_WITH_FULL_MEMORY) ? "FULL-memory" : "small",
            path, static_cast<unsigned long>(flags), ws / 1073741824.0,
            (flags & MDT_WITH_FULL_MEMORY)
                ? " — this may take a while, and all threads are suspended for it"
                : " — seconds, not minutes");

    HANDLE f = CreateFileA(path, GENERIC_WRITE, 0, nullptr, CREATE_ALWAYS,
                           FILE_ATTRIBUTE_NORMAL, nullptr);
    if (f == INVALID_HANDLE_VALUE) {
        rawLogf("%s dump FAILED — cannot create %s (err=%lu)", lt, path, GetLastError());
        return false;
    }

    // [DUMP-B] A HANG dump gets no MINIDUMP_EXCEPTION_INFORMATION: it is a live capture of a
    // healthy-but-wedged process, the interesting thread is whichever one is spinning, and a
    // handled AV from earlier must not move `.ecxr` there. A TERMINATE / ABORT dump with a
    // stashed AV (HangWatchdog_NoteAv) gets that FIRST AV as its exception stream, plus the
    // 4 KB pages its 17 general registers point at (<= 69,632 B). Register VALUES are
    // fault-time; the PAGES are read now, after other threads ran on, so they are dump-time
    // bytes. Any dump taken with an AV count above 0 gets one comment stream with the counts.
    const uint32_t avN = g_avCount.load(std::memory_order_relaxed);
    const bool stashed = g_avStashed.load(std::memory_order_acquire);
    const bool faultTag = !hangTag && stashed;
    FaultPages pages;
    pages.n = 0;
    pages.next = 0;
    if (faultTag) collectFaultPages(g_avCtx, pages);
    MINIDUMP_EXCEPTION_INFORMATION mei;
    mei.ThreadId = g_avTid;
    mei.ExceptionPointers = &g_avPtrs;
    mei.ClientPointers = FALSE;
    MINIDUMP_CALLBACK_INFORMATION mci;
    mci.CallbackRoutine = faultPagesCb;
    mci.CallbackParam = &pages;
    char comment[512] = {0};
    MINIDUMP_USER_STREAM us = {};
    MINIDUMP_USER_STREAM_INFORMATION usi = {};
    if (avN > 0) {
        LARGE_INTEGER now, freq;
        now.QuadPart = 0;
        freq.QuadPart = 0;
        QueryPerformanceCounter(&now);
        QueryPerformanceFrequency(&freq);
        const long long ageMs = (stashed && freq.QuadPart > 0)
            ? static_cast<long long>((now.QuadPart - g_avQpc) * 1000 / freq.QuadPart) : -1;
        snprintf(comment, sizeof(comment),
                 "BGVEH avCount=%u firstTid=%lu firstAgeMs=%lld firstRip=0x%llx firstAddr=0x%llx "
                 "lastTid=%u lastRip=0x%llx lastAddr=0x%llx pages=%lu exc=%d "
                 "note=registers fault-time, pages dump-time",
                 avN, stashed ? static_cast<unsigned long>(g_avTid) : 0ul, ageMs,
                 stashed ? static_cast<unsigned long long>(g_avCtx.Rip) : 0ull,
                 (stashed && g_avRec.NumberParameters >= 2)
                     ? static_cast<unsigned long long>(g_avRec.ExceptionInformation[1]) : 0ull,
                 g_avLastTid.load(std::memory_order_relaxed),
                 static_cast<unsigned long long>(g_avLastRip.load(std::memory_order_relaxed)),
                 static_cast<unsigned long long>(g_avLastAddr.load(std::memory_order_relaxed)),
                 static_cast<unsigned long>(pages.n), faultTag ? 1 : 0);
        us.Type = CommentStreamA;
        us.BufferSize = static_cast<ULONG>(strlen(comment) + 1);
        us.Buffer = comment;
        usi.UserStreamCount = 1;
        usi.UserStreamArray = &us;
    }
    const BOOL ok = mdwd(GetCurrentProcess(), GetCurrentProcessId(), f,
                         static_cast<MINIDUMP_TYPE>(flags), faultTag ? &mei : nullptr,
                         avN > 0 ? &usi : nullptr, faultTag ? &mci : nullptr);
    const DWORD err = ok ? 0 : GetLastError();

    LARGE_INTEGER sz;
    sz.QuadPart = 0;
    GetFileSizeEx(f, &sz);
    CloseHandle(f);

    if (ok && hangTag) {
        rawLogf("%s dump WRITTEN %s (%.2f GB)", lt, path, sz.QuadPart / 1073741824.0);
    } else if (ok) {   // a small terminate dump is megabytes: exact bytes, not "0.00 GB"
        rawLogf("%s dump WRITTEN %s %lld bytes", lt, path, static_cast<long long>(sz.QuadPart));
    } else {
        rawLogf("%s dump FAILED err=0x%lX after %.2f GB — partial file kept at %s", lt,
                static_cast<unsigned long>(err), sz.QuadPart / 1073741824.0, path);
    }
    if (ok && avN > 0) {
        rawLogf("%s fault stash: avCount=%u tid=%lu exc=%d pages=%lu (page bytes = dump time, not fault time)",
                lt, avN, stashed ? static_cast<unsigned long>(g_avTid) : 0ul, faultTag ? 1 : 0,
                static_cast<unsigned long>(pages.n));
    }
    return ok != FALSE;
}

// ---------------------------------------------------------------------------
// The stall report
// ---------------------------------------------------------------------------

// Runs once, on the monitor thread, when the stall threshold is crossed.
// Takes ~1 s (the CPU sampling window) before the dump starts.
void reportStall(uint64_t frame, double stallSec, long thresholdSec) {
    rawLogf("[HANGWD] ================================================================");
    rawLogf("[HANGWD] STALL detected — no frame completed for %.1fs (threshold %lds)",
            stallSec, thresholdSec);
    rawLogf("[HANGWD]   lastCompletedFrame=%llu  pid=%lu  watchdogTid=%lu",
            static_cast<unsigned long long>(frame),
            static_cast<unsigned long>(GetCurrentProcessId()),
            static_cast<unsigned long>(GetCurrentThreadId()));
    rawLogf("[HANGWD]   This monitor thread is still being scheduled, so the process is "
            "alive; the FRAME loop is not completing.");

    // Last Haskell frame phase, if the crash crumbs were armed. Cheap and decisive:
    // it says which side of the FFI the render thread was on when it stopped.
    const long long* pp = g_phasePtr.load(std::memory_order_relaxed);
    if (pp) {
        rawLogf("[HANGWD]   lastHaskellPhase=%lld (41=pre-prepareFrame 42=pre-beginFrame "
                "8=pre-endFrame)", *pp);
    }

    // Who is burning CPU? Two samples 1 s apart.
    std::vector<ThreadCpu> a, b;
    sampleThreads(a);
    Sleep(1000);
    sampleThreads(b);

    const DWORD selfTid = GetCurrentThreadId();
    std::vector<ThreadCpu> deltas;
    deltas.reserve(b.size());
    for (size_t i = 0; i < b.size(); ++i) {
        if (b[i].tid == selfTid) continue;
        unsigned long long before = 0;
        bool found = false;
        for (size_t j = 0; j < a.size(); ++j) {
            if (a[j].tid == b[i].tid) { before = a[j].busy100ns; found = true; break; }
        }
        if (!found) continue;                       // thread created inside the window
        if (b[i].busy100ns <= before) continue;     // idle
        ThreadCpu d;
        d.tid       = b[i].tid;
        d.busy100ns = b[i].busy100ns - before;
        deltas.push_back(d);
    }
    // Partial selection sort, top 3 only. In-place, so the ranking itself allocates
    // nothing — the vectors above already did, on the C++ heap, which is unaffected by a
    // wedged GHC RTS. This is the one allocating step on the fire path and it is
    // deliberate: naming the burning thread is the whole point of the report.
    const size_t topN = deltas.size() < 3 ? deltas.size() : 3;
    for (size_t i = 0; i < topN; ++i) {
        size_t best = i;
        for (size_t j = i + 1; j < deltas.size(); ++j)
            if (deltas[j].busy100ns > deltas[best].busy100ns) best = j;
        ThreadCpu t = deltas[i]; deltas[i] = deltas[best]; deltas[best] = t;
    }

    // %llu with an explicit cast, never %zu: MinGW's printf only honours %zu when the
    // ANSI stdio shim is active, and a silently-wrong watchdog line is worse than none.
    rawLogf("[HANGWD]   threads=%llu, %llu burned CPU in a 1.0s window. Top:",
            static_cast<unsigned long long>(b.size()),
            static_cast<unsigned long long>(deltas.size()));
    for (size_t i = 0; i < topN; ++i) {
        // 100 ns units over a 1 s window: 10,000,000 == one full core.
        const double corePct = deltas[i].busy100ns / 100000.0;
        rawLogf("[HANGWD]   #%llu tid=%lu cpu=%.0f%% of one core",
                static_cast<unsigned long long>(i),
                static_cast<unsigned long>(deltas[i].tid), corePct);
        logThreadRip(deltas[i].tid);
    }
    if (topN == 0) {
        rawLogf("[HANGWD]   NO thread burned CPU — every thread is blocked. This is a "
                "deadlock, not a spin.");
    }

    // OPENGIRL_AUTODUMP=0 is honoured as well as our own switch: it is the existing
    // opt-out for the pageguard auto-dump, used by the overnight crash loops to avoid a
    // multi-GB file per event. An operator who set it meant "no giant dumps from this
    // process", and it would be obnoxious to make them learn a second variable.
    if (envInt("OPENGIRL_HANGWD_DUMP", 1) != 0 && envInt("OPENGIRL_AUTODUMP", 1) != 0) {
        writeDump("hang", true);
    } else {
        rawLog("[HANGWD] dump suppressed (OPENGIRL_HANGWD_DUMP=0 or OPENGIRL_AUTODUMP=0)\n");
    }

    rawLogf("[HANGWD] The process is deliberately LEFT RUNNING — it is the evidence. "
            "Close it yourself when done.");
    rawLogf("[HANGWD] ================================================================");
}

// ---------------------------------------------------------------------------
// Monitor thread
// ---------------------------------------------------------------------------

void monitorLoop(long thresholdSec, long armFrames) {
    using clock = std::chrono::steady_clock;

    // Name the thread so it is identifiable in [THREAD-LEDGER] output and, more to the
    // point, in the minidump this thread is about to write — an unnamed thread was part
    // of what made the 2026-08-01 capture expensive to read.
    ThreadLedger_RegisterThisThread("hang-watchdog");

    uint64_t lastSeen   = g_beat.load(std::memory_order_relaxed);
    uint64_t lastIdle   = g_idleBeat.load(std::memory_order_relaxed);
    auto     lastChange = clock::now();
    bool     fired      = false;
    auto     nextNag    = clock::now();

    for (;;) {
        {
            std::unique_lock<std::mutex> lk(g_stopMx);
            g_stopCv.wait_for(lk, std::chrono::seconds(1), [] { return g_stopFlag; });
            if (g_stopFlag) return;
        }

        const uint64_t cur = g_beat.load(std::memory_order_relaxed);
        const auto     now = clock::now();

        // A minimized window skips frames on purpose ([OODREBUILD]): alive, not stalled.
        const uint64_t idle = g_idleBeat.load(std::memory_order_relaxed);
        if (idle != lastIdle && cur == lastSeen) {
            lastIdle   = idle;
            lastChange = now;
            continue;
        }
        lastIdle = idle;

        if (cur != lastSeen) {
            // ANY frame advance resets the clock. This is what makes "the stall
            // persisted the FULL threshold with zero frame advance" true by
            // construction rather than by a separate check — a single completed frame
            // anywhere in the window disarms it.
            if (fired) {
                const double stalled =
                    std::chrono::duration<double>(now - lastChange).count();
                rawLogf("[HANGWD] RECOVERED — frames advanced again after %.1fs "
                        "(f=%llu). It was a stall, NOT a livelock.",
                        stalled, static_cast<unsigned long long>(cur));
                fired = false;
            }
            lastSeen   = cur;
            lastChange = now;
            continue;
        }

        // Arming. Boot shader compilation, device creation and the first cold-load
        // frames are legitimately slow and happen exactly once; the hazard this watches
        // for is a steady-state one, so refusing to fire before the process has proved
        // it can render costs nothing and removes the entire startup false-positive
        // class. TP transitions are covered by the threshold itself, not by arming.
        if (cur < static_cast<uint64_t>(armFrames)) continue;

        const double stallSec = std::chrono::duration<double>(now - lastChange).count();
        if (stallSec < static_cast<double>(thresholdSec)) continue;

        if (!fired) {
            fired = true;
            // ONE dump per process lifetime. A hang that recovers and re-hangs would
            // otherwise write a multi-GB file each time and fill the volume.
            static bool dumpedOnce = false;
            if (!dumpedOnce) {
                dumpedOnce = true;
                reportStall(cur, stallSec, thresholdSec);
            } else {
                rawLogf("[HANGWD] STALL detected again at f=%llu (%.1fs) — dump already "
                        "written this session, logging only.",
                        static_cast<unsigned long long>(cur), stallSec);
            }
            nextNag = clock::now() + std::chrono::seconds(30);
        } else if (now >= nextNag) {
            // Keep narrating. The elapsed number is the evidence that separates
            // "unrecoverable" from "eventually finished": the 2026-08-01 spin never
            // ended, but a merely-slow non-moving GC would show a RECOVERED line above.
            rawLogf("[HANGWD] STILL STALLED — %.0fs with no frame (f=%llu)", stallSec,
                    static_cast<unsigned long long>(cur));
            nextNag = now + std::chrono::seconds(30);
        }
    }
}

void startWatchdog() {
    std::call_once(g_startOnce, [] {
        // 30 s, NOT 15 (2026-08-12, atlas-TP rung A2). The 15 s default fires DURING a
        // normal post-teleport mesh refeed: the owner's 08-12 session had a survivable
        // 16.4 s refeed at f=8299 that recovered three frames later. A watchdog whose
        // threshold sits BELOW the codebase's own known-survivable stall is a
        // false-positive generator, and its false positive is expensive (see writeDump).
        //
        // The trade is one-sided. A genuine deadlock never recovers, so raising the bar
        // costs 15 extra seconds on a session that is already lost; lowering it costs a
        // LIVE session every time a dense region refeeds slowly. Re-tune downward only
        // once the refeed bracket itself is bounded (triage Lane 1).
        const long sec = envInt("OPENGIRL_HANGWD_SEC", 30);
        if (sec <= 0) {
            rawLog("[HANGWD] disabled (OPENGIRL_HANGWD_SEC=0)\n");
            return;                       // g_started stays false; never checked again
        }
        const long armFrames = envInt("OPENGIRL_HANGWD_ARM_FRAMES", 300);
        rawLogf("[HANGWD] armed — threshold=%lds, arming after %ld frames, dump=%s",
                sec, armFrames, envInt("OPENGIRL_HANGWD_DUMP", 1) ? "on" : "off");
        g_thread = std::thread(monitorLoop, sec, armFrames);
    });
    g_started.store(true, std::memory_order_relaxed);
}

// [TERMDUMP] Keeps the newest 2 opengirl_*_<tag>.dmp in `dir` (LastWriteTime) and deletes the rest.
// Own pattern only: hang / crash / other dumps are never touched. Heap-free, because it runs inside
// std::terminate: pass 1 finds the two newest names, pass 2 deletes every other match.
void pruneTermDumps(const char* dir, const char* tag) {
    char pat[MAX_PATH * 2];
    snprintf(pat, sizeof(pat), "%s\\opengirl_*_%s.dmp", dir, tag);
    char keep[2][MAX_PATH] = {{0}, {0}};
    FILETIME kt[2] = {{0, 0}, {0, 0}};
    WIN32_FIND_DATAA fd;
    HANDLE h = FindFirstFileA(pat, &fd);
    if (h == INVALID_HANDLE_VALUE) return;
    do {
        if (fd.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) continue;
        if (CompareFileTime(&fd.ftLastWriteTime, &kt[0]) > 0) {
            kt[1] = kt[0];
            memcpy(keep[1], keep[0], sizeof(keep[1]));
            kt[0] = fd.ftLastWriteTime;
            snprintf(keep[0], sizeof(keep[0]), "%s", fd.cFileName);
        } else if (CompareFileTime(&fd.ftLastWriteTime, &kt[1]) > 0) {
            kt[1] = fd.ftLastWriteTime;
            snprintf(keep[1], sizeof(keep[1]), "%s", fd.cFileName);
        }
    } while (FindNextFileA(h, &fd));
    FindClose(h);
    int deleted = 0, failed = 0;
    h = FindFirstFileA(pat, &fd);
    if (h == INVALID_HANDLE_VALUE) return;
    do {
        if (fd.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) continue;
        if (strcmp(fd.cFileName, keep[0]) == 0 || strcmp(fd.cFileName, keep[1]) == 0) continue;
        char victim[MAX_PATH * 3];
        snprintf(victim, sizeof(victim), "%s\\%s", dir, fd.cFileName);
        if (DeleteFileA(victim)) ++deleted; else ++failed;
    } while (FindNextFileA(h, &fd));
    FindClose(h);
    rawLogf("[TERMDUMP] prune kept=%s%s%s deleted=%d failed=%d", keep[0], keep[1][0] ? "," : "", keep[1],
            deleted, failed);
}

// [TERMDUMP-2] ONE terminate-or-abort dump per process. The std::terminate handler (renderer_api.cpp) ends in
// abort(), which reaches logq.cpp's SIGABRT handler: without this flag a terminate would write a 2nd, abort dump.
// The first writer past the opt-outs takes the flag, written or not, so a failed dump is not retried from the
// dying thread. The hang watchdog's dump (writeDump("hang", true) in reportStall) is NOT under this flag: it
// runs on the monitor thread of a live process, and a hang dump followed by a terminate still writes both.
std::atomic<bool> g_termDumpOnce{false};

// SMALL always; newest 2 kept per tag (own pattern only). Prune runs only after a WRITTEN dump, so a failed
// write never costs an older one.
void writeOnceDump(const char* tag) {
    if (envInt("OPENGIRL_TERMDUMP", 1) == 0 || envInt("OPENGIRL_AUTODUMP", 1) == 0) {
        rawLog("[TERMDUMP] dump SKIPPED — opt-out (OPENGIRL_TERMDUMP=0 or OPENGIRL_AUTODUMP=0)\n");
        return;
    }
    if (g_termDumpOnce.exchange(true)) {
        rawLogf("[TERMDUMP] dump SKIPPED — already written (or tried) once in this process; tag=%s", tag);
        return;
    }
    if (writeDump(tag, false)) {
        char dir[MAX_PATH] = {0};
        dumpDir(dir, sizeof(dir));
        pruneTermDumps(dir, tag);
    }
}

}  // namespace

// ---------------------------------------------------------------------------
// Public API
// ---------------------------------------------------------------------------

void HangWatchdog_FrameTick(uint64_t frameCount) {
    g_beat.store(frameCount, std::memory_order_relaxed);
    if (!g_started.load(std::memory_order_relaxed)) startWatchdog();
}

void HangWatchdog_IdleTick() {
    g_idleBeat.fetch_add(1, std::memory_order_relaxed);
}

void HangWatchdog_SetPhasePtr(const long long* phasePtr) {
    g_phasePtr.store(phasePtr, std::memory_order_relaxed);
}

void HangWatchdog_Shutdown() {
    if (!g_started.load(std::memory_order_relaxed)) return;
    {
        std::lock_guard<std::mutex> lk(g_stopMx);
        g_stopFlag = true;
    }
    g_stopCv.notify_all();
    // If a dump is in flight this join waits for it, which is correct — a half-written
    // dump is worthless — but it can take minutes, so say so rather than look hung.
    rawLog("[HANGWD] stopping (engine cleanup); waiting for monitor thread\n");
    if (g_thread.joinable()) g_thread.join();
    g_started.store(false, std::memory_order_relaxed);
}

// ---------------------------------------------------------------------------
// [TERMDUMP] std::terminate support (called from renderer_api.cpp's terminate handler)
// ---------------------------------------------------------------------------

long long HangWatchdog_PhaseNow() {
    const long long* pp = g_phasePtr.load(std::memory_order_relaxed);
    return pp ? *pp : kHangWatchdogPhaseUnset;
}

// Risk, stated in the spec and accepted (Envy GLANCE 11-23): a terminate after heap corruption can fault in
// here. The caller has already printed and flushed its [TERMINATE] line, so the worst case is today's abort
// plus that line. The dump is written from the dying thread with no exception record; its own frames sit
// under dbghelp's. Prune runs only after a dump was WRITTEN, so a failed write never costs an older dump.
void HangWatchdog_WriteTermDump() {
    writeOnceDump("terminate");
}

// [TERMDUMP-2] Called from logq.cpp's SIGABRT handler after its [ABORT] line and a flush; same risk as above.
// After a terminate this is the once-flag's loser and prints [TERMDUMP] dump SKIPPED instead.
void HangWatchdog_WriteAbortDump() {
    writeOnceDump("abort");
}

// [DUMP-B] Called from the first-hook VEH on every AV; see the header and noteAv above.
void HangWatchdog_NoteAv(const void* exceptionPointers) {
    noteAv(static_cast<const EXCEPTION_POINTERS*>(exceptionPointers));
}
