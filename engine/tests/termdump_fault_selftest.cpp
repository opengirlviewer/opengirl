// [DUMP-B] termdump-fault-selftest (lane-DEVTOOLS, 2026-12-01).
//
// End-to-end proof of the fault stash in hang_watchdog.cpp (HangWatchdog_NoteAv + the terminate dump's
// exception stream, register pages and comment stream). The parent runs four children of this exe, each with
// OPENGIRL_HANGWD_DIR = <out>\<mode>, then parses the dumps they wrote:
//   A  a real AV: a store THROUGH a bad pointer OF a marker page's address (page filled with 0xB6), so the
//      marker address sits in a register at the fault. The child's first-hook VEH calls NoteAv and returns
//      CONTINUE_SEARCH (as veh_crumb_handler does); its unhandled-exception filter calls
//      HangWatchdog_WriteTermDump() and ends the process.
//   B  one synthetic NoteAv first, from a second thread that stays alive (stands in for a handled first-chance
//      AV; its CONTEXT points Rbx at a second marker page filled with 0xB7), then the fault as in A.
//   C  no AV: WriteTermDump only (size control).
//   D  A with OPENGIRL_TERMDUMP=0: no dump.
// Usage:
//   termdump-fault-selftest --out <dir>        run A..D under <dir> (each <dir>\<mode> must hold no .dmp yet)
//   termdump-fault-selftest --check <file.dmp> the stash gate on one dump: rc 0 = exception stream + BGVEH
//                                              comment present, rc 1 = not (a pre-DUMP-B dump must give 1)
//   termdump-fault-selftest --child <A|B|C|D>  internal
// Output: [TDFS] lines, one per gate, then [TDFS] RESULT PASS|FAIL. rc 0 = all gates passed.

#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>

#include <cstdarg>
#include <cstddef>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <string>
#include <vector>

#include "hang_watchdog.h"

#if defined(_MSC_VER)
#define TDFS_NOINLINE __declspec(noinline)
#else
#define TDFS_NOINLINE __attribute__((noinline))
#endif

static_assert(offsetof(CONTEXT, ContextFlags) == 0x30, "x64 CONTEXT layout");
static_assert(offsetof(CONTEXT, Rax) == 0x78, "x64 CONTEXT layout");
static_assert(offsetof(CONTEXT, R15) == 0xF0, "x64 CONTEXT layout");
static_assert(offsetof(CONTEXT, Rip) == 0xF8, "x64 CONTEXT layout");

namespace {

constexpr uint64_t kSynthRip  = 0x0000515151515150ull;
constexpr uint64_t kSynthAddr = 0x00000000dead0000ull;

void outf(const char* fmt, ...) {
    char buf[768];
    va_list ap;
    va_start(ap, fmt);
    const int n = vsnprintf(buf, sizeof(buf), fmt, ap);
    va_end(ap);
    if (n <= 0) return;
    const DWORD len = static_cast<DWORD>(n < static_cast<int>(sizeof(buf)) ? n : static_cast<int>(sizeof(buf)) - 1);
    DWORD w = 0;
    WriteFile(GetStdHandle(STD_OUTPUT_HANDLE), buf, len, &w, nullptr);
}

// ---------------------------------------------------------------------------
// Child
// ---------------------------------------------------------------------------

volatile uintptr_t g_badAddr = 0x10;   // never mapped; volatile so the compiler cannot see the constant
volatile LONG g_vehN = 0;

LONG CALLBACK childVeh(EXCEPTION_POINTERS* ep) {
    if (!ep || !ep->ExceptionRecord || !ep->ContextRecord) return EXCEPTION_CONTINUE_SEARCH;
    const EXCEPTION_RECORD* er = ep->ExceptionRecord;
    if (er->ExceptionCode != 0xC0000005u) return EXCEPTION_CONTINUE_SEARCH;
    HangWatchdog_NoteAv(ep);
    const LONG n = InterlockedIncrement(&g_vehN);
    const unsigned long long addr = er->NumberParameters >= 2 ? static_cast<unsigned long long>(er->ExceptionInformation[1]) : 0;
    outf("VEH n=%ld tid=%lu rip=0x%llx addr=0x%llx flags=0x%lx\n", n, GetCurrentThreadId(),
         static_cast<unsigned long long>(ep->ContextRecord->Rip), addr,
         static_cast<unsigned long>(ep->ContextRecord->ContextFlags));
    return EXCEPTION_CONTINUE_SEARCH;
}

LONG WINAPI childFilter(EXCEPTION_POINTERS*) {
    outf("FILTER enter tid=%lu\n", GetCurrentThreadId());
    HangWatchdog_WriteTermDump();
    outf("FILTER done\n");
    TerminateProcess(GetCurrentProcess(), 0x3A);
    return EXCEPTION_EXECUTE_HANDLER;
}

}  // namespace

// External linkage + noinline: the stored value (the marker address) is in a register at the faulting store.
TDFS_NOINLINE void tdfs_fault_store(volatile uint64_t* bad, uint64_t value) {
    *bad = value;
}

namespace {

void* markerPage(unsigned char fill) {
    void* p = VirtualAlloc(nullptr, 4096, MEM_COMMIT | MEM_RESERVE, PAGE_READWRITE);
    if (p) memset(p, fill, 4096);
    return p;
}

struct SynthArgs {
    uint64_t marker2;
    HANDLE done;
    HANDLE never;
};

DWORD WINAPI synthThread(LPVOID param) {
    SynthArgs* a = static_cast<SynthArgs*>(param);
    static EXCEPTION_RECORD rec;
    static CONTEXT ctx;
    static EXCEPTION_POINTERS ptrs;
    volatile int local = 0;
    memset(&rec, 0, sizeof(rec));
    memset(&ctx, 0, sizeof(ctx));
    rec.ExceptionCode = 0xC0000005u;
    rec.ExceptionAddress = reinterpret_cast<PVOID>(static_cast<uintptr_t>(kSynthRip));
    rec.NumberParameters = 2;
    rec.ExceptionInformation[0] = 0;
    rec.ExceptionInformation[1] = static_cast<ULONG_PTR>(kSynthAddr);
    ctx.ContextFlags = CONTEXT_CONTROL | CONTEXT_INTEGER;
    ctx.Rip = kSynthRip;
    ctx.Rbx = a->marker2;
    ctx.Rsp = static_cast<DWORD64>(reinterpret_cast<uintptr_t>(&local));
    ptrs.ExceptionRecord = &rec;
    ptrs.ContextRecord = &ctx;
    HangWatchdog_NoteAv(&ptrs);
    outf("SYNTH tid=%lu rip=0x%llx addr=0x%llx\n", GetCurrentThreadId(), static_cast<unsigned long long>(kSynthRip),
         static_cast<unsigned long long>(kSynthAddr));
    SetEvent(a->done);
    WaitForSingleObject(a->never, INFINITE);   // stays alive until the process ends
    return 0;
}

int runChild(char mode) {
    void* marker = markerPage(0xB6);
    void* marker2 = markerPage(0xB7);
    if (!marker || !marker2) {
        outf("CHILD mode=%c VirtualAlloc failed\n", mode);
        return 2;
    }
    outf("CHILD mode=%c pid=%lu tid=%lu marker=0x%llx marker2=0x%llx\n", mode, GetCurrentProcessId(),
         GetCurrentThreadId(), static_cast<unsigned long long>(reinterpret_cast<uintptr_t>(marker)),
         static_cast<unsigned long long>(reinterpret_cast<uintptr_t>(marker2)));
    if (mode == 'C') {
        HangWatchdog_WriteTermDump();
        outf("CHILD done\n");
        return 0;
    }
    AddVectoredExceptionHandler(1 /* first-hook */, childVeh);
    SetUnhandledExceptionFilter(childFilter);
    if (mode == 'B') {
        static SynthArgs a;
        a.marker2 = static_cast<uint64_t>(reinterpret_cast<uintptr_t>(marker2));
        a.done = CreateEventA(nullptr, TRUE, FALSE, nullptr);
        a.never = CreateEventA(nullptr, TRUE, FALSE, nullptr);
        HANDLE t = CreateThread(nullptr, 0, synthThread, &a, 0, nullptr);
        if (!t || WaitForSingleObject(a.done, 10000) != WAIT_OBJECT_0) {
            outf("CHILD synth thread failed\n");
            return 2;
        }
    }
    tdfs_fault_store(reinterpret_cast<volatile uint64_t*>(g_badAddr),
                     static_cast<uint64_t>(reinterpret_cast<uintptr_t>(marker)));
    outf("CHILD no fault?\n");
    return 2;
}

// ---------------------------------------------------------------------------
// Minidump parser (only what the gates need)
// ---------------------------------------------------------------------------

struct Range {
    uint64_t start;
    uint32_t size;
    uint32_t rva;
};

struct Dump {
    std::vector<unsigned char> b;
    bool ok = false;
    std::string why;
    uint32_t nThreads = 0, nModules = 0;
    std::vector<uint32_t> tids;
    std::vector<Range> mem;
    bool hasExc = false;
    uint32_t excTid = 0, excCode = 0, ctxFlags = 0;
    uint64_t regs[17] = {0};   // Rax..R15, Rip from the exception stream's context
    bool hasComment = false;
    std::string comment;

    bool in(uint64_t off, uint64_t len) const { return off <= b.size() && len <= b.size() - off; }
    uint32_t u32(uint64_t off) const { uint32_t v = 0; if (in(off, 4)) memcpy(&v, &b[off], 4); return v; }
    uint64_t u64(uint64_t off) const { uint64_t v = 0; if (in(off, 8)) memcpy(&v, &b[off], 8); return v; }

    // true if [va, va+len) lies inside one memory range; copies it out
    bool read(uint64_t va, unsigned char* out, uint32_t len) const {
        for (const Range& r : mem) {
            if (va >= r.start && va + len <= r.start + r.size && in(r.rva + (va - r.start), len)) {
                memcpy(out, &b[r.rva + (va - r.start)], len);
                return true;
            }
        }
        return false;
    }
};

bool loadDump(const std::string& path, Dump& d) {
    FILE* f = fopen(path.c_str(), "rb");
    if (!f) { d.why = "cannot open"; return false; }
    unsigned char chunk[65536];
    size_t n;
    while ((n = fread(chunk, 1, sizeof(chunk), f)) > 0) d.b.insert(d.b.end(), chunk, chunk + n);
    fclose(f);
    if (!d.in(0, 32) || d.u32(0) != 0x504D444Du) { d.why = "not MDMP"; return false; }
    const uint32_t nStreams = d.u32(8), dirRva = d.u32(12);
    if (!d.in(dirRva, static_cast<uint64_t>(nStreams) * 12)) { d.why = "bad directory"; return false; }
    for (uint32_t i = 0; i < nStreams; ++i) {
        const uint64_t e = dirRva + static_cast<uint64_t>(i) * 12;
        const uint32_t type = d.u32(e), size = d.u32(e + 4), rva = d.u32(e + 8);
        if (!d.in(rva, size)) continue;
        if (type == 3 && size >= 4) {   // ThreadListStream
            d.nThreads = d.u32(rva);
            for (uint32_t t = 0; t < d.nThreads && d.in(rva + 4 + static_cast<uint64_t>(t) * 48, 48); ++t)
                d.tids.push_back(d.u32(rva + 4 + static_cast<uint64_t>(t) * 48));
        } else if (type == 4 && size >= 4) {   // ModuleListStream
            d.nModules = d.u32(rva);
        } else if (type == 5 && size >= 4) {   // MemoryListStream
            const uint32_t nr = d.u32(rva);
            for (uint32_t r = 0; r < nr && d.in(rva + 4 + static_cast<uint64_t>(r) * 16, 16); ++r) {
                const uint64_t o = rva + 4 + static_cast<uint64_t>(r) * 16;
                d.mem.push_back(Range{d.u64(o), d.u32(o + 8), d.u32(o + 12)});
            }
        } else if (type == 6 && size >= 168) {   // ExceptionStream
            d.hasExc = true;
            d.excTid = d.u32(rva);
            d.excCode = d.u32(rva + 8);
            const uint32_t ctxSize = d.u32(rva + 160), ctxRva = d.u32(rva + 164);
            if (ctxSize >= 0x100 && d.in(ctxRva, 0x100)) {
                d.ctxFlags = d.u32(ctxRva + 0x30);
                for (int k = 0; k < 17; ++k) d.regs[k] = d.u64(ctxRva + 0x78 + 8 * static_cast<uint64_t>(k));
            }
        } else if (type == 10 && size > 0) {   // CommentStreamA
            d.hasComment = true;
            d.comment.assign(reinterpret_cast<const char*>(&d.b[rva]), size);
            const size_t z = d.comment.find('\0');
            if (z != std::string::npos) d.comment.resize(z);
        }
    }
    d.ok = true;
    return true;
}

// " key=<number>" anywhere after the first line starting with `prefix` (prefix "" = whole text)
bool kv(const std::string& text, const char* prefix, const char* key, uint64_t& v) {
    size_t from = 0;
    if (*prefix) {
        from = std::string::npos;
        for (size_t p = 0; p < text.size();) {
            const size_t e = text.find('\n', p);
            const size_t len = (e == std::string::npos ? text.size() : e) - p;
            if (text.compare(p, strlen(prefix), prefix) == 0 && len >= strlen(prefix)) { from = p; break; }
            if (e == std::string::npos) break;
            p = e + 1;
        }
        if (from == std::string::npos) return false;
    }
    const size_t eol = text.find('\n', from);
    const std::string line = text.substr(from, eol == std::string::npos ? std::string::npos : eol - from);
    const std::string pat = std::string(" ") + key + "=";
    const size_t k = line.find(pat);
    if (k == std::string::npos) return false;
    v = strtoull(line.c_str() + k + pat.size(), nullptr, 0);
    return true;
}

// ---------------------------------------------------------------------------
// Parent
// ---------------------------------------------------------------------------

int g_fail = 0, g_gates = 0;

void gate(bool pass, const char* id, const char* fmt, ...) {
    char buf[512];
    va_list ap;
    va_start(ap, fmt);
    vsnprintf(buf, sizeof(buf), fmt, ap);
    va_end(ap);
    ++g_gates;
    if (!pass) ++g_fail;
    outf("[TDFS] %s %s %s\n", id, pass ? "PASS" : "FAIL", buf);
}

std::vector<std::string> dmpFiles(const std::string& dir) {
    std::vector<std::string> v;
    WIN32_FIND_DATAA fd;
    HANDLE h = FindFirstFileA((dir + "\\*.dmp").c_str(), &fd);
    if (h == INVALID_HANDLE_VALUE) return v;
    do {
        if (!(fd.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY)) v.push_back(dir + "\\" + fd.cFileName);
    } while (FindNextFileA(h, &fd));
    FindClose(h);
    return v;
}

std::string readText(const std::string& path) {
    std::string s;
    FILE* f = fopen(path.c_str(), "rb");
    if (!f) return s;
    char chunk[4096];
    size_t n;
    while ((n = fread(chunk, 1, sizeof(chunk), f)) > 0) s.append(chunk, n);
    fclose(f);
    return s;
}

// Runs one child; returns its stdout text. `dir` must exist and hold no .dmp.
bool runOne(const std::string& exe, const std::string& dir, char mode, std::string& text, DWORD& rc) {
    SetEnvironmentVariableA("OPENGIRL_HANGWD_DIR", dir.c_str());
    SetEnvironmentVariableA("OPENGIRL_AUTODUMP", nullptr);
    SetEnvironmentVariableA("OPENGIRL_TERMDUMP", mode == 'D' ? "0" : nullptr);
    const std::string outPath = dir + "\\child.txt";
    SECURITY_ATTRIBUTES sa = {static_cast<DWORD>(sizeof(SECURITY_ATTRIBUTES)), nullptr, TRUE};
    HANDLE hOut = CreateFileA(outPath.c_str(), GENERIC_WRITE, FILE_SHARE_READ, &sa, CREATE_ALWAYS,
                              FILE_ATTRIBUTE_NORMAL, nullptr);
    if (hOut == INVALID_HANDLE_VALUE) return false;
    STARTUPINFOA si;
    memset(&si, 0, sizeof(si));
    si.cb = sizeof(si);
    si.dwFlags = STARTF_USESTDHANDLES;
    si.hStdInput = GetStdHandle(STD_INPUT_HANDLE);
    si.hStdOutput = hOut;
    si.hStdError = hOut;
    PROCESS_INFORMATION pi;
    memset(&pi, 0, sizeof(pi));
    std::string cmd = "\"" + exe + "\" --child " + std::string(1, mode);
    std::vector<char> cmdBuf(cmd.begin(), cmd.end());
    cmdBuf.push_back('\0');
    const BOOL started = CreateProcessA(exe.c_str(), cmdBuf.data(), nullptr, nullptr, TRUE, 0, nullptr, nullptr, &si, &pi);
    CloseHandle(hOut);
    if (!started) return false;
    if (WaitForSingleObject(pi.hProcess, 60000) != WAIT_OBJECT_0) {
        TerminateProcess(pi.hProcess, 0x7D);
        WaitForSingleObject(pi.hProcess, 5000);
    }
    rc = 0;
    GetExitCodeProcess(pi.hProcess, &rc);
    CloseHandle(pi.hThread);
    CloseHandle(pi.hProcess);
    text = readText(outPath);
    return true;
}

bool hasTid(const Dump& d, uint32_t tid) {
    for (uint32_t t : d.tids) if (t == tid) return true;
    return false;
}

bool pageFilled(const Dump& d, uint64_t va, unsigned char fill) {
    static unsigned char page[4096];
    if (!d.read(va, page, 4096)) return false;
    for (unsigned char c : page) if (c != fill) return false;
    return true;
}

// Distinct register pages (from the exception context) that some memory range covers in full.
uint32_t regPagesCovered(const Dump& d) {
    uint64_t seen[17];
    uint32_t n = 0, covered = 0;
    for (uint64_t v : d.regs) {
        const uint64_t p = v & ~0xFFFull;
        bool dup = false;
        for (uint32_t i = 0; i < n; ++i) dup = dup || seen[i] == p;
        if (dup) continue;
        seen[n++] = p;
        for (const Range& r : d.mem) {
            if (p >= r.start && p + 4096 <= r.start + r.size) { ++covered; break; }
        }
    }
    return covered;
}

// The stash gate on one dump: exception stream + BGVEH comment. Used by --check and on A.
bool stashGate(const Dump& d, std::string& why) {
    why.clear();
    if (!d.ok) why += "unparsed(" + d.why + ") ";
    if (!d.hasExc) why += "no-exception-stream ";
    if (!d.hasComment || d.comment.compare(0, 6, "BGVEH ") != 0) why += "no-BGVEH-comment ";
    return why.empty();
}

int runCheck(const char* path) {
    Dump d;
    loadDump(path, d);
    std::string why;
    const bool pass = stashGate(d, why);
    outf("[TDFS] CHECK %s %s threads=%u modules=%u ranges=%zu exc=%d comment=%d%s%s\n", pass ? "PASS" : "FAIL", path,
         d.nThreads, d.nModules, d.mem.size(), d.hasExc ? 1 : 0, d.hasComment ? 1 : 0, pass ? "" : " why=",
         why.c_str());
    return pass ? 0 : 1;
}

int runParent(const char* outDir) {
    SetErrorMode(SEM_FAILCRITICALERRORS | SEM_NOGPFAULTERRORBOX);   // inherited: no WER box from a child
    char exeBuf[MAX_PATH * 2] = {0};
    GetModuleFileNameA(nullptr, exeBuf, sizeof(exeBuf));
    const std::string exe = exeBuf, out = outDir;
    CreateDirectoryA(out.c_str(), nullptr);
    const char modes[4] = {'A', 'B', 'C', 'D'};
    std::string text[4];
    Dump dump[4];
    uint64_t dmpBytes[4] = {0, 0, 0, 0};
    for (int i = 0; i < 4; ++i) {
        const std::string dir = out + "\\" + std::string(1, modes[i]);
        CreateDirectoryA(dir.c_str(), nullptr);
        if (!dmpFiles(dir).empty()) {
            gate(false, "SETUP", "%s already holds a .dmp: use a fresh --out (this test never deletes)", dir.c_str());
            outf("[TDFS] RESULT FAIL failed=%d gates=%d\n", g_fail, g_gates);
            return 1;
        }
        DWORD rc = 0;
        const bool ran = runOne(exe, dir, modes[i], text[i], rc);
        const std::vector<std::string> dumps = dmpFiles(dir);
        char id[8];
        snprintf(id, sizeof(id), "%c0", modes[i]);
        if (modes[i] == 'D') {
            gate(ran && dumps.empty() && text[i].find("[TERMDUMP] dump SKIPPED") != std::string::npos, id,
                 "ran=%d rc=0x%lx dumps=%zu skippedLine=%d", ran ? 1 : 0, static_cast<unsigned long>(rc), dumps.size(),
                 text[i].find("[TERMDUMP] dump SKIPPED") != std::string::npos ? 1 : 0);
            continue;
        }
        gate(ran && dumps.size() == 1, id, "ran=%d rc=0x%lx dumps=%zu", ran ? 1 : 0, static_cast<unsigned long>(rc),
             dumps.size());
        if (dumps.size() == 1) {
            loadDump(dumps[0], dump[i]);
            dmpBytes[i] = dump[i].b.size();
        }
    }

    // A: the real fault.
    {
        const Dump& d = dump[0];
        const std::string& t = text[0];
        uint64_t tid = 0, marker = 0, vehRip = 0, vehN = 0;
        kv(t, "CHILD mode=A", "tid", tid);
        kv(t, "CHILD mode=A", "marker", marker);
        kv(t, "VEH n=1", "rip", vehRip);
        kv(t, "VEH n=1", "n", vehN);
        gate(d.hasExc && d.excTid == tid && d.excCode == 0xC0000005u, "A1", "exc=%d excTid=%u childTid=%llu code=0x%x",
             d.hasExc ? 1 : 0, d.excTid, static_cast<unsigned long long>(tid), d.excCode);
        gate(d.hasExc && d.regs[16] == vehRip && vehRip != 0 && (d.ctxFlags & 0x40u) == 0, "A2",
             "ctxRip=0x%llx vehRip=0x%llx ctxFlags=0x%x (XSTATE bit 0x40 must be clear)",
             static_cast<unsigned long long>(d.regs[16]), static_cast<unsigned long long>(vehRip), d.ctxFlags);
        gate(marker != 0 && pageFilled(d, marker, 0xB6), "A3", "marker page 0x%llx in the memory list, all 0xB6",
             static_cast<unsigned long long>(marker));
        uint64_t avCount = 0, pages = 0, exc = 0, firstRip = 0;
        kv(d.comment, "", "avCount", avCount);
        kv(d.comment, "", "pages", pages);
        kv(d.comment, "", "exc", exc);
        kv(d.comment, "", "firstRip", firstRip);
        gate(d.hasComment && avCount == 1 && exc == 1 && firstRip == vehRip && pages >= 1 && pages <= 17, "A4",
             "comment avCount=%llu exc=%llu firstRip=0x%llx pages=%llu", static_cast<unsigned long long>(avCount),
             static_cast<unsigned long long>(exc), static_cast<unsigned long long>(firstRip),
             static_cast<unsigned long long>(pages));
        const uint32_t cov = regPagesCovered(d);
        gate(cov >= pages && pages * 4096 <= 69632, "A5", "register pages covered=%u >= comment pages=%llu; page bytes=%llu <= 69632",
             cov, static_cast<unsigned long long>(pages), static_cast<unsigned long long>(pages * 4096));
        gate(hasTid(d, static_cast<uint32_t>(tid)) && d.nModules > 0 && d.nModules == dump[2].nModules, "A6",
             "excTid in thread list=%d; modules A=%u C=%u; threads A=%u C=%u (threads info only)",
             hasTid(d, static_cast<uint32_t>(tid)) ? 1 : 0, d.nModules, dump[2].nModules, d.nThreads, dump[2].nThreads);
        gate(t.find("[TERMDUMP] fault stash: avCount=1 ") != std::string::npos && vehN == 1, "A7",
             "child log has the fault stash line; VEH count=%llu", static_cast<unsigned long long>(vehN));
        std::string why;
        gate(stashGate(d, why), "A8", "--check gate on A's dump %s", why.c_str());
    }

    // B: synthetic AV first (thread S), then the real fault (main thread).
    {
        const Dump& d = dump[1];
        const std::string& t = text[1];
        uint64_t tid = 0, marker = 0, marker2 = 0, sTid = 0, vehRip = 0;
        kv(t, "CHILD mode=B", "tid", tid);
        kv(t, "CHILD mode=B", "marker", marker);
        kv(t, "CHILD mode=B", "marker2", marker2);
        kv(t, "SYNTH", "tid", sTid);
        kv(t, "VEH n=1", "rip", vehRip);
        gate(d.hasExc && d.excTid == sTid && sTid != tid && d.regs[16] == kSynthRip, "B1",
             "excTid=%u synthTid=%llu mainTid=%llu ctxRip=0x%llx (want the synthetic 0x%llx)", d.excTid,
             static_cast<unsigned long long>(sTid), static_cast<unsigned long long>(tid),
             static_cast<unsigned long long>(d.regs[16]), static_cast<unsigned long long>(kSynthRip));
        uint64_t avCount = 0, firstTid = 0, firstRip = 0, lastTid = 0, lastRip = 0;
        kv(d.comment, "", "avCount", avCount);
        kv(d.comment, "", "firstTid", firstTid);
        kv(d.comment, "", "firstRip", firstRip);
        kv(d.comment, "", "lastTid", lastTid);
        kv(d.comment, "", "lastRip", lastRip);
        gate(avCount == 2 && firstTid == sTid && firstRip == kSynthRip && lastTid == tid && lastRip == vehRip && vehRip != 0,
             "B2", "comment avCount=%llu firstTid=%llu firstRip=0x%llx lastTid=%llu lastRip=0x%llx vehRip=0x%llx",
             static_cast<unsigned long long>(avCount), static_cast<unsigned long long>(firstTid),
             static_cast<unsigned long long>(firstRip), static_cast<unsigned long long>(lastTid),
             static_cast<unsigned long long>(lastRip), static_cast<unsigned long long>(vehRip));
        const bool m2 = marker2 != 0 && pageFilled(d, marker2, 0xB7);
        const bool m1 = marker != 0 && pageFilled(d, marker, 0xB6);
        gate(m2 && !m1, "B3", "pages follow the FIRST AV: marker2(0xB7) present=%d, marker(0xB6) present=%d (want 1,0)",
             m2 ? 1 : 0, m1 ? 1 : 0);
    }

    // C: no AV -> no exception stream, no comment.
    {
        const Dump& d = dump[2];
        gate(d.ok && !d.hasExc && !d.hasComment, "C1", "exc=%d comment=%d", d.hasExc ? 1 : 0, d.hasComment ? 1 : 0);
    }

    outf("[TDFS] SIZES A=%llu B=%llu C=%llu bytes (A-C=%lld)\n", static_cast<unsigned long long>(dmpBytes[0]),
         static_cast<unsigned long long>(dmpBytes[1]), static_cast<unsigned long long>(dmpBytes[2]),
         static_cast<long long>(dmpBytes[0]) - static_cast<long long>(dmpBytes[2]));
    outf("[TDFS] RESULT %s failed=%d gates=%d\n", g_fail == 0 ? "PASS" : "FAIL", g_fail, g_gates);
    return g_fail == 0 ? 0 : 1;
}

}  // namespace

int main(int argc, char** argv) {
    if (argc == 3 && strcmp(argv[1], "--child") == 0 && argv[2][0] && !argv[2][1] && strchr("ABCD", argv[2][0]))
        return runChild(argv[2][0]);
    if (argc == 3 && strcmp(argv[1], "--check") == 0) return runCheck(argv[2]);
    if (argc == 3 && strcmp(argv[1], "--out") == 0) return runParent(argv[2]);
    outf("usage: termdump-fault-selftest --out <dir> | --check <file.dmp>\n");
    return 2;
}
