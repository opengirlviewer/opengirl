// ui_ini_writer_selftest.cpp -- [UI-INI] I1 writer selftest (lane-HPSCENE 2026-12-13; Envy's I1 test ruling:
// "C++ writer selftest (temp + rename, latest-wins, shutdown join with a pending write)").
//
//   T1 BYTES    the default write = the bytes ImGui's own SaveIniSettingsToDisk wrote (fopen "wt", written here as the
//               reference), via <path>.tmp + rename over an existing file; no .tmp left behind.
//               NEG: the raw LF text differs from the reference (the byte check sees a line-ending change).
//   T2 LATEST   a write blocked 500 ms: 4 posts during it each return in < 100 ms; the file step then sees only the
//               first and the LAST text (superseded = 3).  NEG: a synchronous writer's post waits >= 400 ms.
//   T3 JOIN     a write blocked + a pending text: finish(&final) does not return while the write is held, and returns
//               with the final text written.  NEG: post-only shutdown (no join) returns with the final text NOT written.
//   T4 FAIL     a path in a missing directory: failed = 1, lastErr = ERROR_PATH_NOT_FOUND, no file.  NEG: a valid path
//               in the same run gives failed = 0.
//   T5 AFTER    a post after finish() is ignored (posted unchanged).
// Exit 0 = "ui-ini-writer-selftest: PASS (N checks)". About 2 s. No ImGui, no Vulkan.
#include "ui_ini_writer.h"

#include <algorithm>
#include <atomic>
#include <chrono>
#include <condition_variable>
#include <mutex>
#include <cstdio>
#include <string>
#include <thread>
#include <vector>

namespace {

int g_checks = 0, g_bad = 0;

void check(const char* name, bool ok, const std::string& detail) {
    ++g_checks;
    if (!ok) ++g_bad;
    std::printf("%s %s: %s\n", ok ? "PASS" : "FAIL", name, detail.c_str());
    std::fflush(stdout);
}

double msSince(std::chrono::steady_clock::time_point t0) {
    return std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - t0).count();
}

std::string readAll(const std::string& p) {
    std::string out;
    if (FILE* f = std::fopen(p.c_str(), "rb")) {
        char buf[4096];
        size_t n;
        while ((n = std::fread(buf, 1, sizeof buf, f)) > 0) out.append(buf, n);
        std::fclose(f);
    }
    return out;
}

bool exists(const std::string& p) {
    const DWORD a = GetFileAttributesA(p.c_str());
    return a != INVALID_FILE_ATTRIBUTES;
}

// A gate the injected file step blocks on, plus a log of what it was asked to write.
struct Recorder {
    std::mutex m;
    std::condition_variable cv;
    std::vector<std::string> texts;
    bool entered = false, open = false;
    bool holdFirst = true;

    DWORD write(const std::string&, const std::string& text) {
        std::unique_lock<std::mutex> lk(m);
        entered = true;
        cv.notify_all();
        if (holdFirst) cv.wait(lk, [this] { return open; });
        texts.push_back(text);
        return 0;
    }
    void waitEntered() {
        std::unique_lock<std::mutex> lk(m);
        cv.wait(lk, [this] { return entered; });
    }
    void release() {
        { std::lock_guard<std::mutex> lk(m); open = true; }
        cv.notify_all();
    }
    std::vector<std::string> log() {
        std::lock_guard<std::mutex> lk(m);
        return texts;
    }
};

std::string join(const std::vector<std::string>& v) {
    std::string s;
    for (const std::string& t : v) s += (s.empty() ? "" : ",") + t;
    return "[" + s + "]";
}

}  // namespace

int main() {
    char tmpBase[MAX_PATH];
    GetTempPathA(MAX_PATH, tmpBase);
    const std::string dir = std::string(tmpBase) + "ui-ini-writer-selftest-" + std::to_string(GetCurrentProcessId());
    CreateDirectoryA(dir.c_str(), nullptr);

    // ---- T1 BYTES
    {
        const std::string text = "[Window][Debug##Default]\nPos=60,60\nSize=400,400\n\n[Docking][Data]\nDockSpace ID=0x1 Pos=0,0\n\r\n";
        const std::string ref = dir + "\\ref.ini", dst = dir + "\\panels.ini";
        if (FILE* f = std::fopen(ref.c_str(), "wt")) { std::fwrite(text.data(), 1, text.size(), f); std::fclose(f); }
        if (FILE* f = std::fopen(dst.c_str(), "wb")) { std::fputs("old layout, longer than nothing at all\n", f); std::fclose(f); }
        {
            UiIni::LatestWinsWriter w(dst);
            w.post(text);
            w.finish(nullptr);
            const auto s = w.stats();
            check("T1 written once", s.written == 1 && s.failed == 0,
                  "written=" + std::to_string(s.written) + " failed=" + std::to_string(s.failed));
        }
        const std::string got = readAll(dst), want = readAll(ref);
        check("T1 BYTES = fopen \"wt\" reference", !want.empty() && got == want,
              std::to_string(got.size()) + " bytes vs reference " + std::to_string(want.size()));
        check("T1 no .tmp left", !exists(dst + ".tmp"), dst + ".tmp");
        check("T1 NEG raw LF text differs from the reference", text != want,
              std::to_string(text.size()) + " vs " + std::to_string(want.size()) + " bytes");
    }

    // ---- T2 LATEST (+ NEG synchronous writer)
    {
        Recorder rec;
        UiIni::LatestWinsWriter w(dir + "\\t2.ini", [&rec](const std::string& p, const std::string& t) { return rec.write(p, t); });
        w.post("A");
        rec.waitEntered();
        double maxPost = 0;
        for (const char* t : {"B", "C", "D", "E"}) {
            const auto t0 = std::chrono::steady_clock::now();
            w.post(t);
            const double ms = msSince(t0);
            if (ms > maxPost) maxPost = ms;
        }
        std::this_thread::sleep_for(std::chrono::milliseconds(500));
        rec.release();
        w.finish(nullptr);
        const auto s = w.stats();
        const auto log = rec.log();
        check("T2 posts never wait on the held write", maxPost < 100.0, "max post " + std::to_string(maxPost) + " ms during a 500 ms hold");
        check("T2 latest wins", log == std::vector<std::string>{"A", "E"} && s.superseded == 3 && s.written == 2,
              "wrote " + join(log) + " superseded=" + std::to_string(s.superseded));

        // NEG: the same post made synchronously (the old path: the file step on the posting thread)
        Recorder neg;
        std::thread opener([&neg] { std::this_thread::sleep_for(std::chrono::milliseconds(500)); neg.release(); });
        const auto t0 = std::chrono::steady_clock::now();
        neg.write(dir + "\\t2neg.ini", "A");
        const double negMs = msSince(t0);
        opener.join();
        check("T2 NEG synchronous post waits the hold (the timing oracle discriminates)", negMs >= 400.0,
              "sync post " + std::to_string(negMs) + " ms");
    }

    // ---- T3 JOIN (+ NEG post-only shutdown)
    {
        Recorder rec;
        UiIni::LatestWinsWriter w(dir + "\\t3.ini", [&rec](const std::string& p, const std::string& t) { return rec.write(p, t); });
        w.post("A");
        rec.waitEntered();
        w.post("B");
        std::atomic<bool> done{false};
        const std::string fin = "FINAL";
        std::thread closer([&] { w.finish(&fin); done = true; });
        std::this_thread::sleep_for(std::chrono::milliseconds(300));
        const bool earlyDone = done.load();
        rec.release();
        closer.join();
        const auto log = rec.log();
        check("T3 finish waits for the held write", !earlyDone, "finish returned during the hold=" + std::string(earlyDone ? "yes" : "no"));
        check("T3 final text written before finish returns", done.load() && log == std::vector<std::string>{"A", "FINAL"},
              "wrote " + join(log));

        // NEG: shutdown by post alone (no join) -- returns with the final text not yet written
        Recorder neg;
        UiIni::LatestWinsWriter w2(dir + "\\t3neg.ini", [&neg](const std::string& p, const std::string& t) { return neg.write(p, t); });
        w2.post("A");
        neg.waitEntered();
        w2.post("FINAL");
        const auto atReturn = neg.log();
        check("T3 NEG post-only shutdown returns before the final text is written",
              std::find(atReturn.begin(), atReturn.end(), std::string("FINAL")) == atReturn.end(),
              "written at return " + join(atReturn));
        neg.release();
        w2.finish(nullptr);
    }

    // ---- T4 FAIL (+ NEG valid path)
    {
        const std::string bad = dir + "\\no_such_dir\\x.ini";
        UiIni::LatestWinsWriter w(bad);
        w.post("x\n");
        w.finish(nullptr);
        const auto s = w.stats();
        check("T4 missing dir = failed, no file", s.failed == 1 && s.written == 0 && s.lastErr == ERROR_PATH_NOT_FOUND && !exists(bad),
              "failed=" + std::to_string(s.failed) + " lastErr=" + std::to_string(s.lastErr));
        UiIni::LatestWinsWriter ok(dir + "\\t4ok.ini");
        ok.post("x\n");
        ok.finish(nullptr);
        const auto s2 = ok.stats();
        check("T4 NEG valid path = not failed", s2.failed == 0 && s2.written == 1, "failed=" + std::to_string(s2.failed));
    }

    // ---- T5 AFTER
    {
        UiIni::LatestWinsWriter w(dir + "\\t5.ini");
        w.post("a\n");
        w.finish(nullptr);
        w.post("late\n");
        const auto s = w.stats();
        check("T5 post after finish ignored", s.posted == 1 && readAll(dir + "\\t5.ini") == "a\r\n", "posted=" + std::to_string(s.posted));
    }

    // cleanup: only the files this run made, in the dir this run made
    for (const char* f : {"ref.ini", "panels.ini", "t4ok.ini", "t5.ini"}) DeleteFileA((dir + "\\" + f).c_str());
    RemoveDirectoryA(dir.c_str());

    if (g_bad == 0) {
        std::printf("ui-ini-writer-selftest: PASS (%d checks)\n", g_checks);
        return 0;
    }
    std::printf("ui-ini-writer-selftest: FAIL (%d of %d)\n", g_bad, g_checks);
    return 1;
}
