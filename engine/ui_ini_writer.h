// ui_ini_writer.h -- [UI-INI] the ImGui panel-layout file written OFF the ImGui thread (I1, lane-HPSCENE 2026-12-13).
//
// Before: io.IniFilename = the stable layout path, so ImGui's own timed save (dirty + io.IniSavingRate) opened, wrote
// and closed the file INSIDE ImGui::NewFrame (OverlaySystem::beginFrame) = on the ImGui / render thread. One slow or
// held volume = one held frame, and the shutdown save did the same inside DestroyContext.
//
// PIN classes (Envy's ruling on hudini/PIN_DECL_2026-12-13, I1 ACCEPTED as declared):
//   text build = PIN_RENDER  -- ImGui::SaveIniSettingsToMemory on the ImGui thread, only when io.WantSaveIniSettings.
//   file write = FREE        -- C++ over a std::string copy, ONE writer thread, latest wins, temp + rename. No Haskell.
//
// LatestWinsWriter: post(text) moves the text into a one-slot mailbox and returns. The mutex is held only for that
// move, never across file I/O, so the posting thread never waits on a disk. The writer thread takes the newest text
// and writes it; a text posted while a write is in flight replaces any older pending one (superseded++), so a burst
// of panel drags costs at most two writes. finish(&text) = post the final text, then join: every pending text is
// written before the thread exits (shutdown waits for the last layout, exactly as ImGui's DestroyContext save did).
//
// Bytes on disk = what ImGui's SaveIniSettingsToDisk wrote through fopen "wt" (each LF -> CRLF), so a file written by
// this build reads back exactly like one written by the old path. The path follows ImGui's own ImFileOpen rule for
// this build (UTF-8 -> wide where ImGui converts, the ANSI code page where ImGui falls back to fopen), so the writer
// always replaces the very file ImGui loads at the next start.
//
// Selftest: engine/tests/ui_ini_writer_selftest.cpp (temp + rename bytes vs fopen "wt", latest-wins, shutdown join
// with a pending write, a failing path; each with a NEG control).
#pragma once
#ifndef NOMINMAX
#define NOMINMAX
#endif
#include <windows.h>
#include <chrono>
#include <condition_variable>
#include <cstdint>
#include <functional>
#include <mutex>
#include <string>
#include <thread>
#include <utility>

namespace UiIni {

// Same condition as ImGui's ImFileOpen (vendor/imgui/imgui.cpp): where it converts the UTF-8 name to wide.
#if defined(_WIN32) && !defined(IMGUI_DISABLE_WIN32_FUNCTIONS) && (defined(__MINGW32__) || (!defined(__CYGWIN__) && !defined(__GNUC__)))
#define UI_INI_UTF8_PATHS 1
#else
#define UI_INI_UTF8_PATHS 0
#endif

// fopen "wt" text mode: every LF becomes CRLF (a CR already in the text stays, as the CRT leaves it).
inline std::string toCrlf(const std::string& s) {
    std::string out;
    out.reserve(s.size() + s.size() / 16 + 1);
    for (char c : s) {
        if (c == '\n') out.push_back('\r');
        out.push_back(c);
    }
    return out;
}

#if UI_INI_UTF8_PATHS
inline std::wstring nativePath(const std::string& p) {
    const int n = MultiByteToWideChar(CP_UTF8, 0, p.c_str(), -1, nullptr, 0);
    if (n <= 0) return std::wstring();
    std::wstring w((size_t)n, L'\0');
    MultiByteToWideChar(CP_UTF8, 0, p.c_str(), -1, &w[0], n);
    w.resize((size_t)n - 1);   // drop the terminator MultiByteToWideChar counted
    return w;
}
inline HANDLE createForWrite(const std::wstring& p) {
    return CreateFileW(p.c_str(), GENERIC_WRITE, 0, nullptr, CREATE_ALWAYS, FILE_ATTRIBUTE_NORMAL, nullptr);
}
inline BOOL replaceWith(const std::wstring& tmp, const std::wstring& dst) {
    return MoveFileExW(tmp.c_str(), dst.c_str(), MOVEFILE_REPLACE_EXISTING);
}
inline BOOL deleteOne(const std::wstring& p) { return DeleteFileW(p.c_str()); }
using NativePath = std::wstring;
#else
inline std::string nativePath(const std::string& p) { return p; }
inline HANDLE createForWrite(const std::string& p) {
    return CreateFileA(p.c_str(), GENERIC_WRITE, 0, nullptr, CREATE_ALWAYS, FILE_ATTRIBUTE_NORMAL, nullptr);
}
inline BOOL replaceWith(const std::string& tmp, const std::string& dst) {
    return MoveFileExA(tmp.c_str(), dst.c_str(), MOVEFILE_REPLACE_EXISTING);
}
inline BOOL deleteOne(const std::string& p) { return DeleteFileA(p.c_str()); }
using NativePath = std::string;
#endif

// Write `bytes` to <path>.tmp, then replace <path> with it. 0 = done, else the GetLastError() code (the temp file is
// removed on any failure; <path> is never left half-written).
inline DWORD writeReplace(const std::string& pathUtf8, const std::string& bytes) {
    const NativePath dst = nativePath(pathUtf8);
    if (dst.empty()) return ERROR_INVALID_NAME;
    const NativePath tmp = nativePath(pathUtf8 + ".tmp");
    HANDLE h = createForWrite(tmp);
    if (h == INVALID_HANDLE_VALUE) return GetLastError();
    DWORD err = 0;
    size_t off = 0;
    while (off < bytes.size()) {
        const size_t left = bytes.size() - off;
        const DWORD chunk = (DWORD)(left < (size_t)(1u << 30) ? left : (size_t)(1u << 30));
        DWORD wrote = 0;
        if (!WriteFile(h, bytes.data() + off, chunk, &wrote, nullptr)) { err = GetLastError(); break; }
        if (wrote == 0) { err = ERROR_WRITE_FAULT; break; }
        off += wrote;
    }
    if (!CloseHandle(h) && !err) err = GetLastError();
    if (!err && !replaceWith(tmp, dst)) err = GetLastError();
    if (err) deleteOne(tmp);
    return err;
}

class LatestWinsWriter {
public:
    // The file step; tests inject a slow or failing one. Takes the path (UTF-8 rule above) and the text as ImGui built
    // it (LF); the default converts to CRLF and does temp + rename.
    using WriteFn = std::function<DWORD(const std::string& path, const std::string& text)>;

    struct Stats {
        uint64_t posted = 0, written = 0, superseded = 0, failed = 0;
        DWORD lastErr = 0;
        double maxWriteMs = 0.0;
    };

    explicit LatestWinsWriter(std::string pathUtf8, WriteFn fn = WriteFn())
        : _path(std::move(pathUtf8)),
          _write(fn ? std::move(fn) : WriteFn([](const std::string& p, const std::string& t) { return writeReplace(p, toCrlf(t)); })),
          _thread([this] { run(); }) {}

    ~LatestWinsWriter() { finish(nullptr); }

    LatestWinsWriter(const LatestWinsWriter&) = delete;
    LatestWinsWriter& operator=(const LatestWinsWriter&) = delete;

    // Any thread. Never waits on file I/O. Ignored after finish().
    void post(std::string text) {
        {
            std::lock_guard<std::mutex> lk(_m);
            if (_stopping) return;
            if (_hasPending) ++_stats.superseded;
            _pending = std::move(text);
            _hasPending = true;
            ++_stats.posted;
        }
        _cv.notify_one();
    }

    // Shutdown: post finalText (when given), then join. Returns once everything posted is on disk (or has failed).
    void finish(const std::string* finalText) {
        {
            std::lock_guard<std::mutex> lk(_m);
            if (!_stopping && finalText) {
                if (_hasPending) ++_stats.superseded;
                _pending = *finalText;
                _hasPending = true;
                ++_stats.posted;
            }
            _stopping = true;
        }
        _cv.notify_one();
        if (_thread.joinable()) _thread.join();
    }

    Stats stats() const {
        std::lock_guard<std::mutex> lk(_m);
        return _stats;
    }

private:
    void run() {
        std::unique_lock<std::mutex> lk(_m);
        for (;;) {
            _cv.wait(lk, [this] { return _hasPending || _stopping; });
            if (!_hasPending) return;   // stopping with nothing left to write
            std::string text = std::move(_pending);
            _pending.clear();
            _hasPending = false;
            lk.unlock();
            const auto t0 = std::chrono::steady_clock::now();
            const DWORD err = _write(_path, text);
            const double ms = std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - t0).count();
            lk.lock();
            if (err) { ++_stats.failed; _stats.lastErr = err; } else ++_stats.written;
            if (ms > _stats.maxWriteMs) _stats.maxWriteMs = ms;
            // loop: a newer text may have arrived during the write; when stopping, the loop drains it before exiting
        }
    }

    const std::string _path;
    const WriteFn _write;
    mutable std::mutex _m;
    std::condition_variable _cv;
    std::string _pending;
    bool _hasPending = false;
    bool _stopping = false;
    Stats _stats;
    std::thread _thread;   // LAST: every member above is built before the thread starts
};

}  // namespace UiIni
