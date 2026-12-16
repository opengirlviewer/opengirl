/* logq.h -- LOGQ R1: the frame thread never waits on log I/O (lane-MAT, 2026-10-30).
 *
 * Design: LOGQ_MERGED_DESIGN_2026-10-30.md EA35EAE9 (Envy GO 10-30), built on lane-BUG's 10-20 design + PREREG
 * AMENDMENT A (memory/lanes/lane-BUG_ASYNC_LOG_WRITER_DESIGN_2026-10-20.md) and lane M's 10-11 prereg.
 *
 * fd 1 and fd 2 (ONE ucrt fd table, shared by the GHC exe and this DLL) are moved onto in-process anonymous pipes.
 * Every existing writer (printf + fflush, Haskell Handles under the POSIX io manager = _write, raw
 * WriteFile(GetStdHandle)) now writes into a 4 MB pipe and returns. Per channel a DRAIN thread moves pipe bytes into a
 * 32 MB RAM ring and a WRITER thread moves ring bytes to the ORIGINAL target. A slow disk / console / QuickEdit stalls
 * only the writer. Ring full = drop + count.
 *
 * PIN CLASSES (CLAUDE.md PIN TAXONOMY): drain + writer threads = FREE (POD bytes in, bytes out, no Haskell thunks, no
 * engine locks). Producers are unchanged (a _write into an in-memory pipe). No new sole-forcer domain.
 *
 * Opt-OUT: OPENGIRL_LOGQ=0 (default ON). Worker processes (--audio-worker / --texture-worker) never call Logq_Init:
 * their stdout is the parent's handshake pipe.
 */
#ifndef LOGQ_H
#define LOGQ_H

#include <stdint.h>

#ifndef LOGQ_API
#  if defined(LOGQ_STANDALONE)
#    define LOGQ_API
#  elif defined(_WIN32)
#    ifdef RENDERER_DLL_EXPORT
#      define LOGQ_API __declspec(dllexport)
#    else
#      define LOGQ_API __declspec(dllimport)
#    endif
#  else
#    define LOGQ_API __attribute__((visibility("default")))
#  endif
#endif

#ifdef __cplusplus
extern "C" {
#endif

/* The kill witness (PREREG AMENDMENT A4): named section Local\opengirl_logq_<pid>, sizeof(LogqShm) bytes. A guard opens
 * it BEFORE killing the process and reads it after: per channel, lost = accepted - written (bytes and lines).
 * Every field has one writer thread; plain aligned 64-bit stores. */
typedef struct LogqShmChan {
    volatile int64_t acceptedLines, acceptedBytes;  /* into the ring (drain; plus LOGQ's own stats lines) */
    volatile int64_t writtenLines, writtenBytes;    /* out of the ring (writer) */
    volatile int64_t writerInWriteSinceQpc;         /* qpc at the writer's WriteFile entry, 0 when not inside one */
    volatile int64_t dropLines, dropBytes;          /* ring full */
    volatile int64_t reserved;
} LogqShmChan;
typedef struct LogqShm {
    uint32_t magic;          /* 0x51474F4C 'LOGQ' */
    uint32_t version;        /* 1 */
    uint32_t pid;
    uint32_t nch;            /* 2: ch[0] = err (fd 2), ch[1] = out (fd 1) */
    int64_t  qpcFreq;
    int64_t  initQpc;
    volatile int32_t state;  /* 1 running, 2 shut down clean, 3 shut down with the cap expired (stalled target) */
    uint32_t pad;
    LogqShmChan ch[2];
} LogqShm;

/* Install on fd 2 then fd 1. Call FIRST in main, before any output. Idempotent.
 * Returns the number of channels installed (0, 1 or 2); 0 also for OPENGIRL_LOGQ=0 and for a process with no std
 * handles. Never fails the caller: a channel that cannot be set up stays synchronous, as before. */
LOGQ_API int Logq_Init(void);

/* Drain both channels to their original targets, capped at 2 s; then put the original handles back on fd 1 / fd 2 so
 * any later write is synchronous, as before LOGQ. If the cap expires (a stalled target), the pipes stay in place and
 * exit is never held. Idempotent. Also runs from the process exit table (ucrt _crt_atexit): GHC's normal exit and its
 * fatal-exception path (stg_exit) both end in exit(), with every thread still alive. */
LOGQ_API void Logq_Shutdown(void);

/* Wait (lock-free: monotonic counters only, the crashed thread may hold anything) until every byte written before the
 * call is at the original target, capped at 2 s. Runs from the SIGABRT handler (abort: VK_CHECK, std::terminate). */
LOGQ_API void Logq_EmergencyFlush(void);

/* The CRT fd / OS HANDLE that holds the ORIGINAL target of fd 1 or 2 (never closed by LOGQ), or -1 / NULL when that
 * channel is not installed. Children must get these, never the pipes (Viewer.ReplayProcess). */
LOGQ_API int   Logq_OriginalFd(int fd);
LOGQ_API void* Logq_OriginalStdHandle(int fd);

/* WinIO guard, A3 (ii): arm the nonce, write "[LOGQ] probe ch=<out|err> nonce=<16 hex>" on that fd from Haskell, then
 * wait. Returns 1 seen by the drain, 0 not seen within timeoutMs, -1 channel not installed. */
LOGQ_API void Logq_ProbeArm(int fd, uint64_t nonce);
LOGQ_API int  Logq_ProbeWait(int fd, uint32_t timeoutMs);

/* A3 (i)/(ii): a loud "[LOGQ] BYPASS <reason>" on the ORIGINAL stderr now, and again with every 60-s [LOGQ] line. */
LOGQ_API void Logq_ReportBypass(const char* reason);

/* The [LOGQ] stats lines now (also every 60 s and at exit, automatically). */
LOGQ_API void Logq_ReportStats(void);

/* 1 if a pipe end of an installed channel is inheritable (a child could hold it), else 0. Selftest A5 + the exit line. */
LOGQ_API int Logq_PipeInheritLeak(void);

#ifdef __cplusplus
}
#endif

#endif /* LOGQ_H */
