/* ladder_bench.cpp -- ladder_build speed bench + in-process sampling profiler (Opus 5.5 ladder lane, 09-23).
 *   ladder-bench --dir <cpm dir> --list <uuids> --out <rows.tsv> [--prof <samples.bin>] [--max N] [--rep R]
 * Input: ladder-probe --dump-cpu output (<uuid>.cpm = the decoded CpuMesh, ladder_build's exact input). Runs ladder_build
 * single-threaded per mesh and writes one row per mesh: status, sizes, phase times, total wall ms, and the IDENTITY of the
 * result (ladderHash, certHash, FNV-1a of the packed blob) so an optimisation can be checked bit for bit against the
 * baseline. --prof samples the build thread's call stack (~2 kHz, suspend + RtlVirtualUnwind) into a binary file of
 * module-relative return addresses for tools/ladder_prof.py (llvm-symbolizer --inlines). Links only mesh_ladder.cpp,
 * mesh_simplify.cpp, mesh_decimate.cpp: no engine, no GPU. */
#include "mesh_ladder.h"
#include "mesh_decode.h"

#include <windows.h>

#include <algorithm>
#include <atomic>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <string>
#include <thread>
#include <vector>

using namespace ladder;

static bool readFile(const std::string& path, std::vector<uint8_t>& out) {
    std::ifstream f(path.c_str(), std::ios::binary);
    if (!f) return false;
    f.seekg(0, std::ios::end);
    const std::streamoff n = f.tellg();
    f.seekg(0, std::ios::beg);
    if (n <= 0) return false;
    out.resize((size_t)n);
    f.read((char*)out.data(), n);
    return (bool)f;
}
static bool loadCpm(const std::string& path, CpuMesh& cm) {
    std::vector<uint8_t> b;
    if (!readFile(path, b) || b.size() < 16) return false;
    uint32_t h[4];
    std::memcpy(h, b.data(), 16);
    if (h[0] != 0x314D5043u) return false;
    const size_t need = 16 + (size_t)h[1] * sizeof(SkinnedPBRVertex) + (size_t)h[2] * 2 + (size_t)h[3] * sizeof(MeshBuffersRange_C);
    if (b.size() < need) return false;
    const uint8_t* p = b.data() + 16;
    cm = CpuMesh();
    cm.isRigged = true;
    cm.rigVerts.resize(h[1]);
    std::memcpy(cm.rigVerts.data(), p, (size_t)h[1] * sizeof(SkinnedPBRVertex)); p += (size_t)h[1] * sizeof(SkinnedPBRVertex);
    cm.idx.resize(h[2]);
    std::memcpy(cm.idx.data(), p, (size_t)h[2] * 2); p += (size_t)h[2] * 2;
    cm.ranges.resize(h[3]);
    std::memcpy(cm.ranges.data(), p, (size_t)h[3] * sizeof(MeshBuffersRange_C));
    return true;
}
static uint64_t fnv(const std::vector<uint8_t>& b) {
    uint64_t x = 1469598103934665603ull;
    for (uint8_t c : b) { x ^= c; x *= 1099511628211ull; }
    return x;
}

/* ---- sampling profiler: suspend the target thread, capture its context, unwind through .pdata, resume ---- */
struct Prof {
    HANDLE target = nullptr;
    std::atomic<bool> stop{ false }, active{ false };
    std::vector<uint32_t> buf;   /* per sample: depth, then depth module-relative addresses */
    uintptr_t base = 0, end = 0;
    uint64_t samples = 0;
    void run() {
        timeBeginPeriod(1);
        while (!stop) {
            if (active) {
                if (SuspendThread(target) != (DWORD)-1) {
                    CONTEXT c;
                    std::memset(&c, 0, sizeof(c));
                    c.ContextFlags = CONTEXT_FULL;
                    uint32_t fr[24]; int n = 0;
                    if (GetThreadContext(target, &c)) {
                        for (int d = 0; d < 24 && c.Rip; ++d) {
                            if (c.Rip >= base && c.Rip < end) fr[n++] = (uint32_t)(c.Rip - base);
                            DWORD64 ib = 0;
                            PRUNTIME_FUNCTION rf = RtlLookupFunctionEntry(c.Rip, &ib, nullptr);
                            if (!rf) {
                                if (!c.Rsp) break;
                                c.Rip = *(DWORD64*)c.Rsp; c.Rsp += 8;
                            } else {
                                PVOID hd = nullptr; DWORD64 est = 0;
                                RtlVirtualUnwind(UNW_FLAG_NHANDLER, ib, c.Rip, rf, &c, &hd, &est, nullptr);
                            }
                        }
                    }
                    ResumeThread(target);
                    if (n > 0) { buf.push_back((uint32_t)n); buf.insert(buf.end(), fr, fr + n); ++samples; }
                }
            }
            Sleep(0);
            std::this_thread::sleep_for(std::chrono::microseconds(400));
        }
        timeEndPeriod(1);
    }
};

int main(int argc, char** argv) {
    std::string dir, list, out, prof;
    int maxN = 0, rep = 1;
    for (int i = 1; i < argc; ++i) {
        const std::string a = argv[i];
        const char* nx = i + 1 < argc ? argv[i + 1] : nullptr;
        if (a == "--dir" && nx) dir = nx, ++i;
        else if (a == "--list" && nx) list = nx, ++i;
        else if (a == "--out" && nx) out = nx, ++i;
        else if (a == "--prof" && nx) prof = nx, ++i;
        else if (a == "--max" && nx) maxN = std::atoi(nx), ++i;
        else if (a == "--rep" && nx) rep = std::max(1, std::atoi(nx)), ++i;
        else { std::fprintf(stderr, "usage: ladder-bench --dir d --list f --out rows.tsv [--prof samples.bin] [--max N] [--rep R]\n"); return 2; }
    }
    std::vector<std::string> uuids;
    {
        std::ifstream f(list.c_str());
        std::string line;
        while (std::getline(f, line)) {
            while (!line.empty() && (line.back() == '\r' || line.back() == ' ')) line.pop_back();
            if (line.empty() || line[0] == '#') continue;
            const size_t p = line.find_last_of("\\/");
            if (p != std::string::npos) line = line.substr(p + 1);
            const size_t d = line.find('.');
            if (d != std::string::npos) line = line.substr(0, d);
            uuids.push_back(line);
            if (maxN > 0 && (int)uuids.size() >= maxN) break;
        }
    }
    Prof P;
    std::thread pt;
    if (!prof.empty()) {
        DuplicateHandle(GetCurrentProcess(), GetCurrentThread(), GetCurrentProcess(), &P.target, 0, FALSE, DUPLICATE_SAME_ACCESS);
        P.base = (uintptr_t)GetModuleHandleA(nullptr);
        const IMAGE_NT_HEADERS* nt = (const IMAGE_NT_HEADERS*)(P.base + ((const IMAGE_DOS_HEADER*)P.base)->e_lfanew);
        P.end = P.base + nt->OptionalHeader.SizeOfImage;
        pt = std::thread([&] { SetThreadPriority(GetCurrentThread(), THREAD_PRIORITY_TIME_CRITICAL); P.run(); });
    }
    std::FILE* fo = std::fopen(out.c_str(), "wb");
    if (!fo) { std::fprintf(stderr, "cannot write %s\n", out.c_str()); return 2; }
    std::fprintf(fo, "ROW\tuuid\tstatus\tsrcV\tweldV\tsrcT\tsteps\tK\tmsWeld\tmsOp\tmsAsm\tmsTotal\tladderHash\tcertHash\tblobFnv\tdroppedFlip\tlevels\n");
    double sum = 0.0;
    int nOk = 0;
    LadderParams lp;
    for (const std::string& u : uuids) {
        CpuMesh cm;
        if (!loadCpm(dir + "\\" + u + ".cpm", cm)) { std::fprintf(fo, "ROW\t%s\t-100\n", u.c_str()); continue; }
        double best = 1e300;
        Ladder L; BuildInfo bi; int32_t st = 0;
        for (int r = 0; r < rep; ++r) {
            P.active = !prof.empty();
            const auto t0 = std::chrono::steady_clock::now();
            st = ladder_build_v5(cm, lp, L, &bi);
            const double ms = std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - t0).count();
            P.active = false;
            best = std::min(best, ms);
        }
        uint64_t bf = 0;
        if (st == BUILD_OK) { bf = fnv(ladder_pack(L)); sum += best; ++nOk; }
        std::string lv;   /* per level: epsRest, epsPosed, skinL1, flags (a tolerance compare of the certificates) */
        for (const LevelRec& r : L.levels) {
            char b[96];
            std::snprintf(b, sizeof(b), "%s%.9g,%.9g,%.9g,%u", lv.empty() ? "" : ";", (double)r.epsRest, (double)r.epsPosed, (double)r.skinL1, (unsigned)r.flags);
            lv += b;
        }
        std::fprintf(fo, "ROW\t%s\t%d\t%u\t%u\t%u\t%u\t%u\t%.3f\t%.3f\t%.3f\t%.3f\t%016llx\t%016llx\t%016llx\t%u\t%s\n", u.c_str(), (int)st,
                     bi.srcVerts, bi.weldVerts, bi.srcTris, bi.steps, (unsigned)L.levels.size(), bi.msWeld, bi.msOperator, bi.msAssemble, best,
                     (unsigned long long)L.hdr.ladderHash, (unsigned long long)L.hdr.certHash, (unsigned long long)bf, bi.levelsDroppedFlip, lv.c_str());
        std::fflush(fo);
    }
    std::fprintf(fo, "# SUMMARY meshes=%zu ok=%d sumMs=%.1f meanMs=%.2f\n", uuids.size(), nOk, sum, nOk ? sum / nOk : 0.0);
    std::fclose(fo);
    if (!prof.empty()) {
        P.stop = true;
        pt.join();
        std::FILE* pf = std::fopen(prof.c_str(), "wb");
        if (pf) {
            const IMAGE_NT_HEADERS* nt = (const IMAGE_NT_HEADERS*)(P.base + ((const IMAGE_DOS_HEADER*)P.base)->e_lfanew);
            const uint64_t imageBase = nt->OptionalHeader.ImageBase;
            std::fwrite(&imageBase, 8, 1, pf);
            std::fwrite(P.buf.data(), 4, P.buf.size(), pf);
            std::fclose(pf);
        }
        std::fprintf(stderr, "[ladder-bench] %llu samples\n", (unsigned long long)P.samples);
    }
    std::fprintf(stderr, "[ladder-bench] %d ok, sum %.1f ms, mean %.2f ms\n", nOk, sum, nOk ? sum / nOk : 0.0);
    return 0;
}
