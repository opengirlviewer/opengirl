/* logq_selftest.cpp -- C++ helpers for app/LogqSelftest.hs (LOGQ R1, lane-MAT 2026-10-30). Test-only.
 *
 * Child side: deterministic interleave lines, C++ printf writer threads, a raw WriteFile(GetStdHandle) thread, forced
 * AV / abort / self-terminate, a "done" event, the own-section pending read used for pacing.
 * Parent side: pipes, files, CreateProcess with explicit std handles, a reader thread that collects / discards /
 * verifies interleave lines as they stream, the kill-witness section read.
 */
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "logq.h"

extern "C" {
long long lqt_pending_out(void);
int lqt_make_line(int tag, int seq, char* buf, int cap);
}

namespace {

/* ---- interleave lines: "[IL] t=T s=SSSSSS n=NNNNNN o=OO <n payload bytes>\n", payload = alphabet cycle from o ---- */
const int kHdr = 32;
const int kMaxPayload = 262143;
char g_alpha[kMaxPayload + 64];
volatile LONG g_alphaInit = 0;

void alphaInit() {
    if (InterlockedCompareExchange(&g_alphaInit, 1, 0) == 0) {
        for (int i = 0; i < (int)sizeof(g_alpha); ++i) g_alpha[i] = (char)('a' + i % 26);
        InterlockedExchange(&g_alphaInit, 2);
    }
    while (g_alphaInit != 2) Sleep(0);
}

uint64_t mix(uint64_t x) {
    x ^= x >> 33; x *= 0xff51afd7ed558ccdULL; x ^= x >> 33; x *= 0xc4ceb9fe1a85ec53ULL; x ^= x >> 33;
    return x;
}
void lineShape(int tag, int seq, int* len, int* off) {
    const uint64_t h = mix(((uint64_t)(uint32_t)tag << 32) ^ (uint64_t)(uint32_t)seq ^ 0x9e3779b97f4a7c15ULL);
    const double u = (double)(h >> 11) / 9007199254740992.0;   // [0,1)
    int L = (int)exp(u * log((double)kMaxPayload + 1.0));      // log-uniform 1 .. 262143
    if (L < 1) L = 1;
    if (L > kMaxPayload) L = kMaxPayload;
    *len = L;
    *off = (int)(mix(h) % 26u);
}

LogqShm* ownShm() {
    static LogqShm* s = nullptr;
    if (!s) {
        wchar_t name[64];
        _snwprintf(name, 63, L"Local\\opengirl_logq_%lu", (unsigned long)GetCurrentProcessId());
        HANDLE m = OpenFileMappingW(FILE_MAP_READ, FALSE, name);
        if (m) s = static_cast<LogqShm*>(MapViewOfFile(m, FILE_MAP_READ, 0, 0, sizeof(LogqShm)));
    }
    return s;
}

struct Writer { int tag; int n; int raw; HANDLE th; };
Writer g_writers[16];
int g_nWriters = 0;

DWORD WINAPI writerMain(LPVOID a) {
    Writer* w = static_cast<Writer*>(a);
    char* buf = static_cast<char*>(malloc(kHdr + kMaxPayload + 8));
    HANDLE raw = GetStdHandle(STD_OUTPUT_HANDLE);
    for (int s = 0; s < w->n; ++s) {
        while (lqt_pending_out() > (16ll << 20)) Sleep(1);
        const int len = lqt_make_line(w->tag, s, buf, kHdr + kMaxPayload + 8);
        if (w->raw) {
            DWORD wr = 0;
            WriteFile(raw, buf, (DWORD)len, &wr, nullptr);
        } else {
            printf("%.*s", len, buf);
            fflush(stdout);
        }
    }
    free(buf);
    return 0;
}

/* ---- parent reader ---- */
struct Reader {
    HANDLE h;
    DWORD delayMs;
    int mode;                  // 0 collect, 1 verify interleave, 2 discard
    HANDLE th;
    char* data; long long len, cap;
    long long total;
    // verify
    char* acc; long long accLen;
    long long count[8], seqErr[8], corrupt[8], next[8];
    long long torn, other, overlong;
};

void ilLine(Reader* r, const char* p, long long n) {   // n excludes '\n'
    if (n >= 6 && !memcmp(p, "[LOGQ]", 6)) { r->other++; return; }
    if (n < kHdr || memcmp(p, "[IL] t=", 7) != 0) { r->torn++; return; }
    int t = 0, s = 0, len = 0, off = 0;
    if (sscanf(p, "[IL] t=%1d s=%6d n=%6d o=%2d ", &t, &s, &len, &off) != 4 || t < 0 || t > 7) { r->torn++; return; }
    int eLen = 0, eOff = 0;
    lineShape(t, s, &eLen, &eOff);
    if (len != eLen || off != eOff || n != kHdr + len || memcmp(p + kHdr, g_alpha + off, (size_t)len) != 0)
        r->corrupt[t]++;
    if (s != r->next[t]) r->seqErr[t]++;
    r->next[t] = (long long)s + 1;
    r->count[t]++;
}

void ilFeed(Reader* r, const char* p, long long n) {
    const long long kAcc = 1ll << 20;
    while (n > 0) {
        long long take = kAcc - r->accLen;
        if (take > n) take = n;
        memcpy(r->acc + r->accLen, p, (size_t)take);
        r->accLen += take;
        p += take;
        n -= take;
        long long start = 0;
        for (;;) {
            const void* nl = memchr(r->acc + start, '\n', (size_t)(r->accLen - start));
            if (!nl) break;
            const long long end = static_cast<const char*>(nl) - r->acc;
            ilLine(r, r->acc + start, end - start);
            start = end + 1;
        }
        if (start == 0 && r->accLen == kAcc) { r->overlong++; r->torn++; r->accLen = 0; continue; }
        memmove(r->acc, r->acc + start, (size_t)(r->accLen - start));
        r->accLen -= start;
    }
}

DWORD WINAPI readerMain(LPVOID a) {
    Reader* r = static_cast<Reader*>(a);
    if (r->delayMs) Sleep(r->delayMs);
    const DWORD kBuf = 1u << 20;
    char* buf = static_cast<char*>(malloc(kBuf));
    for (;;) {
        DWORD got = 0;
        if (!ReadFile(r->h, buf, kBuf, &got, nullptr) || !got) break;
        r->total += got;
        if (r->mode == 0) {
            if (r->len + got > r->cap) {
                long long nc = r->cap ? r->cap * 2 : (1ll << 20);
                while (nc < r->len + got) nc *= 2;
                r->data = static_cast<char*>(realloc(r->data, (size_t)nc));
                r->cap = nc;
            }
            memcpy(r->data + r->len, buf, got);
            r->len += got;
        } else if (r->mode == 1) {
            ilFeed(r, buf, got);
        }
    }
    free(buf);
    return 0;
}

}  // namespace

extern "C" {

/* ================= child side ================= */

long long lqt_pending_out(void) {
    LogqShm* s = ownShm();
    if (!s) return 0;
    return (long long)(s->ch[1].acceptedBytes - s->ch[1].writtenBytes);
}

int lqt_make_line(int tag, int seq, char* buf, int cap) {
    alphaInit();
    int len = 0, off = 0;
    lineShape(tag, seq, &len, &off);
    if (kHdr + len + 1 > cap) return 0;
    char hdr[kHdr + 8];
    snprintf(hdr, sizeof(hdr), "[IL] t=%1d s=%06d n=%06d o=%02d ", tag, seq, len, off);
    memcpy(buf, hdr, kHdr);
    memcpy(buf + kHdr, g_alpha + off, (size_t)len);
    buf[kHdr + len] = '\n';
    return kHdr + len + 1;
}

/* nC printf+fflush threads (tags firstTag..), plus one raw WriteFile(GetStdHandle) thread at rawTag (< 0 = none). */
void lqt_writers_start(int firstTag, int nC, int rawTag, int nLines) {
    alphaInit();
    g_nWriters = 0;
    for (int i = 0; i < nC + (rawTag >= 0 ? 1 : 0); ++i) {
        Writer& w = g_writers[g_nWriters++];
        w.raw = i >= nC;
        w.tag = w.raw ? rawTag : firstTag + i;
        w.n = nLines;
        w.th = CreateThread(nullptr, 0, writerMain, &w, 0, nullptr);
    }
}
void lqt_writers_join(void) {
    for (int i = 0; i < g_nWriters; ++i) { WaitForSingleObject(g_writers[i].th, INFINITE); CloseHandle(g_writers[i].th); }
    g_nWriters = 0;
}

/* One stdout FILE buffer big enough for three 256 KB lines: every C++ line is then ONE _write (the test isolates
 * LOGQ's behaviour from the FILE layer's own splitting, which is the same with or without LOGQ). */
void lqt_setvbuf_big(void) { setvbuf(stdout, nullptr, _IOFBF, 2u << 20); }

void lqt_cprint(const char* s) { printf("%s\n", s); fflush(stdout); }
void lqt_cprint_err(const char* s) { fprintf(stderr, "%s\n", s); fflush(stderr); }

void lqt_signal_done(void) {
    wchar_t name[64];
    _snwprintf(name, 63, L"Local\\lqt_done_%lu", (unsigned long)GetCurrentProcessId());
    HANDLE e = CreateEventW(nullptr, TRUE, FALSE, name);
    if (e) SetEvent(e);   // kept open: the parent may open it late
}

void lqt_force_av(void) { *(volatile int*)(uintptr_t)8 = 1; }
void lqt_force_abort(void) { abort(); }
void lqt_self_terminate(void) { TerminateProcess(GetCurrentProcess(), 77); }

long long lqt_qpc(void) { LARGE_INTEGER q; QueryPerformanceCounter(&q); return q.QuadPart; }
long long lqt_qpf(void) { LARGE_INTEGER q; QueryPerformanceFrequency(&q); return q.QuadPart; }

/* ================= parent side ================= */

void* lqt_pipe(unsigned size, void** writeEnd) {
    SECURITY_ATTRIBUTES sa = { sizeof(sa), nullptr, TRUE };
    HANDLE r = nullptr, w = nullptr;
    if (!CreatePipe(&r, &w, &sa, size)) return nullptr;
    SetHandleInformation(r, HANDLE_FLAG_INHERIT, 0);   // only the write end goes to the child
    *writeEnd = w;
    return r;
}

void* lqt_file(const wchar_t* path, int append) {
    SECURITY_ATTRIBUTES sa = { sizeof(sa), nullptr, TRUE };
    HANDLE h = CreateFileW(path, append ? FILE_APPEND_DATA : GENERIC_WRITE,
                           FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, &sa, CREATE_ALWAYS,
                           FILE_ATTRIBUTE_NORMAL, nullptr);
    return h == INVALID_HANDLE_VALUE ? nullptr : h;
}

void lqt_close(void* h) { if (h) CloseHandle(h); }

void* lqt_spawn(const wchar_t* cmdline, void* hOut, void* hErr, unsigned* pid) {
    STARTUPINFOW si;
    memset(&si, 0, sizeof(si));
    si.cb = sizeof(si);
    si.dwFlags = STARTF_USESTDHANDLES;
    si.hStdInput = nullptr;
    si.hStdOutput = hOut;
    si.hStdError = hErr;
    PROCESS_INFORMATION pi;
    memset(&pi, 0, sizeof(pi));
    wchar_t* cl = _wcsdup(cmdline);
    const BOOL ok = CreateProcessW(nullptr, cl, nullptr, nullptr, TRUE, CREATE_NO_WINDOW, nullptr, nullptr, &si, &pi);
    free(cl);
    if (!ok) return nullptr;
    CloseHandle(pi.hThread);
    if (pid) *pid = pi.dwProcessId;
    return pi.hProcess;
}

/* 1 exited (*code set), 0 timeout. */
int lqt_wait(void* proc, unsigned ms, int* code) {
    if (WaitForSingleObject(proc, ms) != WAIT_OBJECT_0) return 0;
    DWORD c = 0;
    GetExitCodeProcess(proc, &c);
    if (code) *code = (int)c;
    return 1;
}

void lqt_kill(void* proc) { TerminateProcess(proc, 9); WaitForSingleObject(proc, 10000); }

void* lqt_reader_start(void* h, unsigned delayMs, int mode) {
    alphaInit();
    Reader* r = static_cast<Reader*>(calloc(1, sizeof(Reader)));
    r->h = h;
    r->delayMs = delayMs;
    r->mode = mode;
    if (mode == 1) r->acc = static_cast<char*>(malloc(1u << 20));
    r->th = CreateThread(nullptr, 0, readerMain, r, 0, nullptr);
    return r;
}
/* 1 joined, 0 timeout. */
int lqt_reader_join(void* rp, unsigned ms) {
    Reader* r = static_cast<Reader*>(rp);
    return WaitForSingleObject(r->th, ms) == WAIT_OBJECT_0 ? 1 : 0;
}
long long lqt_reader_total(void* rp) { return static_cast<Reader*>(rp)->total; }
long long lqt_reader_len(void* rp) { return static_cast<Reader*>(rp)->len; }
const char* lqt_reader_data(void* rp) { return static_cast<Reader*>(rp)->data; }
/* out[0..7] count, [8..15] seqErr, [16..23] corrupt, [24] torn, [25] other, [26] overlong, [27] partial tail bytes */
void lqt_reader_il(void* rp, long long* out) {
    Reader* r = static_cast<Reader*>(rp);
    for (int i = 0; i < 8; ++i) { out[i] = r->count[i]; out[8 + i] = r->seqErr[i]; out[16 + i] = r->corrupt[i]; }
    out[24] = r->torn; out[25] = r->other; out[26] = r->overlong; out[27] = r->accLen;
}

/* The interleave verifier's own controls: a clean stream L0 L1 L2 must verify clean, and the same lines with L1 torn
 * around L2 (L0 L1a L2 L1b) must be flagged. 1 = both hold. */
int lqt_il_negctl(void) {
    alphaInit();
    char* b[3];
    int n[3];
    for (int i = 0; i < 3; ++i) {
        b[i] = static_cast<char*>(malloc(kHdr + kMaxPayload + 8));
        n[i] = lqt_make_line(0, i, b[i], kHdr + kMaxPayload + 8);
    }
    Reader clean, torn;
    memset(&clean, 0, sizeof(clean));
    memset(&torn, 0, sizeof(torn));
    clean.acc = static_cast<char*>(malloc(1u << 20));
    torn.acc = static_cast<char*>(malloc(1u << 20));
    for (int i = 0; i < 3; ++i) ilFeed(&clean, b[i], n[i]);
    const int cut = n[1] > 40 ? 40 : n[1] / 2;
    ilFeed(&torn, b[0], n[0]);
    ilFeed(&torn, b[1], cut);
    ilFeed(&torn, b[2], n[2]);
    ilFeed(&torn, b[1] + cut, n[1] - cut);
    const bool cleanOK = clean.count[0] == 3 && !clean.seqErr[0] && !clean.corrupt[0] && !clean.torn && !clean.accLen;
    const bool tornFlagged = torn.torn > 0 || torn.corrupt[0] > 0 || torn.seqErr[0] > 0;
    for (int i = 0; i < 3; ++i) free(b[i]);
    free(clean.acc);
    free(torn.acc);
    return cleanOK && tornFlagged ? 1 : 0;
}

/* Opens the child's kill-witness section (polls until it exists). NULL on timeout. */
void* lqt_section_open(unsigned pid, unsigned ms) {
    wchar_t name[64];
    _snwprintf(name, 63, L"Local\\opengirl_logq_%lu", (unsigned long)pid);
    const DWORD t0 = GetTickCount();
    for (;;) {
        HANDLE m = OpenFileMappingW(FILE_MAP_READ, FALSE, name);
        if (m) {
            void* v = MapViewOfFile(m, FILE_MAP_READ, 0, 0, sizeof(LogqShm));
            if (v) return v;
            CloseHandle(m);
        }
        if (GetTickCount() - t0 >= ms) return nullptr;
        Sleep(5);
    }
}
/* out: per channel c (0 err, 1 out) at [c*8]: accLines accBytes wrLines wrBytes inWriteSinceQpc dropLines dropBytes;
 * [16] state, [17] qpcFreq, [18] magic. */
void lqt_section_read(void* v, long long* out) {
    const LogqShm* s = static_cast<const LogqShm*>(v);
    for (int c = 0; c < 2; ++c) {
        out[c * 8 + 0] = s->ch[c].acceptedLines;  out[c * 8 + 1] = s->ch[c].acceptedBytes;
        out[c * 8 + 2] = s->ch[c].writtenLines;   out[c * 8 + 3] = s->ch[c].writtenBytes;
        out[c * 8 + 4] = s->ch[c].writerInWriteSinceQpc;
        out[c * 8 + 5] = s->ch[c].dropLines;      out[c * 8 + 6] = s->ch[c].dropBytes;
        out[c * 8 + 7] = 0;
    }
    out[16] = s->state; out[17] = s->qpcFreq; out[18] = s->magic;
}

/* 1 when the child's done event fired within ms. */
int lqt_done_wait(unsigned pid, unsigned ms) {
    wchar_t name[64];
    _snwprintf(name, 63, L"Local\\lqt_done_%lu", (unsigned long)pid);
    const DWORD t0 = GetTickCount();
    HANDLE e = nullptr;
    while (!(e = OpenEventW(SYNCHRONIZE, FALSE, name))) {
        if (GetTickCount() - t0 >= ms) return 0;
        Sleep(5);
    }
    const DWORD left = ms - (GetTickCount() - t0);
    const int ok = WaitForSingleObject(e, left > ms ? 0 : left) == WAIT_OBJECT_0;
    CloseHandle(e);
    return ok;
}

}  // extern "C"
