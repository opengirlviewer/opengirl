// user_folder_selftest.cpp: the viewer installed under a Windows user name that isn't plain ASCII.
//
// The engine finds its shaders beside the running program and keeps the panel layout in the user's folder, so the test
// copies itself into such a folder and starts the copy. No window, no GPU.
//   shader  the copy loads a shader file that lies beside it. In the viewer a missing one ends the start.
//   layout  the copy finds the layout file, fills it from the packaged one, reads it the way ImGui does, and saves it.
// A plain folder is the control: it passes with the old calls too.
//
// Run: user-folder-selftest.exe (Windows). Exit 0 = PASS.
#include "../ui_ini_writer.h"
#include "../user_paths.h"
#include "../vk_context.h"
#include <imgui.h>
#include <imgui_internal.h>
#include <cstdio>
#include <cstring>
#include <string>

std::string panelIniStablePath();   // overlay_system.cpp
void panelIniSeed(const std::string& dst);

namespace {
const char kSeed[] = "[Window][Seed]\r\n";
const char kSaved[] = "[Window][Saved]\r\n";

int childShader() {
    auto* ctx = new VulkanContext;   // no device, and never destroyed: this process ends here
    const auto code = ctx->loadShaderFile("probe.spv");
    return code.size() == 2 && code[0] == 0x07230203u ? 0 : 1;
}

int childLayout() {
    const std::string ini = panelIniStablePath();
    panelIniSeed(ini);
    ImGui::CreateContext();
    size_t n = 0;
    const char* text = (const char*)ImFileLoadToMemory(ini.c_str(), "rb", &n);   // as LoadIniSettingsFromDisk opens it
    if (!text || n != sizeof kSeed - 1 || memcmp(text, kSeed, n) != 0) return 1;
    return UiIni::writeReplace(ini, kSaved) == 0 ? 0 : 2;
}

bool writeFile(const std::wstring& path, const void* data, DWORD size) {
    HANDLE h = CreateFileW(path.c_str(), GENERIC_WRITE, 0, nullptr, CREATE_ALWAYS, FILE_ATTRIBUTE_NORMAL, nullptr);
    if (h == INVALID_HANDLE_VALUE) return false;
    DWORD wrote = 0;
    const bool ok = WriteFile(h, data, size, &wrote, nullptr) && wrote == size;
    CloseHandle(h);
    return ok;
}

std::string readFile(const std::wstring& path) {
    HANDLE h = CreateFileW(path.c_str(), GENERIC_READ, FILE_SHARE_READ, nullptr, OPEN_EXISTING, 0, nullptr);
    if (h == INVALID_HANDLE_VALUE) return "";
    char buf[256];
    DWORD got = 0;
    ReadFile(h, buf, sizeof buf, &got, nullptr);
    CloseHandle(h);
    return std::string(buf, got);
}

// The exit code of the copy, or -1 when it didn't start or didn't end within 60 s.
int run(const std::wstring& exe, const wchar_t* mode, const std::wstring& cwd) {
    std::wstring line = L"\"" + exe + L"\" " + mode;
    STARTUPINFOW si{};
    si.cb = sizeof si;
    PROCESS_INFORMATION pi{};
    if (!CreateProcessW(exe.c_str(), &line[0], nullptr, nullptr, FALSE, 0, nullptr, cwd.c_str(), &si, &pi)) return -1;
    DWORD code = (DWORD)-1;
    if (WaitForSingleObject(pi.hProcess, 60000) == WAIT_OBJECT_0) GetExitCodeProcess(pi.hProcess, &code);
    else TerminateProcess(pi.hProcess, 99);
    CloseHandle(pi.hThread);
    CloseHandle(pi.hProcess);
    return (int)code;
}

int g_checks = 0, g_failed = 0;
void check(bool ok, const char* folder, const char* what) {
    ++g_checks;
    if (!ok) ++g_failed;
    printf("%s  %s: %s\n", ok ? "ok  " : "FAIL", folder, what);
    fflush(stdout);
}
}   // namespace

int main(int argc, char** argv) {
    if (argc == 2 && strcmp(argv[1], "--shader") == 0) return childShader();
    if (argc == 2 && strcmp(argv[1], "--layout") == 0) return childLayout();
    SetErrorMode(SEM_FAILCRITICALERRORS | SEM_NOGPFAULTERRORBOX);

    wchar_t self[1024], temp[MAX_PATH], path[8192];
    const std::wstring exe(self, GetModuleFileNameW(nullptr, self, 1024));
    const std::wstring base = std::wstring(temp, GetTempPathW(MAX_PATH, temp)) + L"og_folder_test_" +
                              std::to_wstring(GetCurrentProcessId());
    const DWORD pathLen = GetEnvironmentVariableW(L"PATH", path, 8192);
    SetEnvironmentVariableW(L"PATH",   // the copy finds this program's DLLs
                            (exe.substr(0, exe.find_last_of(L'\\')) + L";" + std::wstring(path, pathLen)).c_str());
    CreateDirectoryW(base.c_str(), nullptr);
    printf("code page of this PC: %u\n", GetACP());

    const struct { const char* name; const wchar_t* folder; } folders[] = {
        {"plain name", L"Jose"},
        {"accent", L"José Müller"},
        {"other scripts", L"Łukasz Жук 日本"},
    };
    for (const auto& f : folders) {
        const std::wstring home = base + L"\\" + f.folder, copy = home + L"\\t.exe";
        CreateDirectoryW(home.c_str(), nullptr);
        CreateDirectoryW((home + L"\\config").c_str(), nullptr);
        CreateDirectoryW((home + L"\\Local").c_str(), nullptr);
        SetEnvironmentVariableW(L"LOCALAPPDATA", (home + L"\\Local").c_str());
        const uint32_t spv[2] = {0x07230203u, 7u};
        const std::wstring seed = home + L"\\config\\panel_layout_default.ini", ini = home + L"\\Local\\opengirl\\imgui_panels.ini";
        check(CopyFileW(exe.c_str(), copy.c_str(), FALSE) && writeFile(home + L"\\probe.spv", spv, sizeof spv) &&
              writeFile(seed, kSeed, sizeof kSeed - 1), f.name, "witness: the folder is ready");
        check(run(copy, L"--shader", base) == 0, f.name, "the shaders beside the program are found");
        check(run(copy, L"--layout", base) == 0, f.name, "the packaged panel layout is read, and saving works");
        // writeReplace writes the bytes as given, the CR included.
        check(readFile(ini) == kSaved, f.name, "the saved layout is in the user's own folder");
        for (const std::wstring& p : {ini, seed, home + L"\\probe.spv", copy}) DeleteFileW(p.c_str());
        for (const std::wstring& p : {home + L"\\Local\\opengirl", home + L"\\Local", home + L"\\config", home}) RemoveDirectoryW(p.c_str());
    }
    RemoveDirectoryW(base.c_str());
    printf("USER-FOLDER: %s %d/%d\n", g_failed ? "FAIL" : "PASS", g_checks - g_failed, g_checks);
    return g_failed ? 1 : 0;
}
