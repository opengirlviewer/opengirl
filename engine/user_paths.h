#pragma once
// The engine keeps file names as UTF-8 and opens them with Windows' wide calls. The narrow calls lose every letter
// outside the PC's code page, and ImGui takes a name as UTF-8. The viewer is installed in the user's own folder: with a
// Windows user name in another script no shader was found and it could not start, and with an accent in it the panel
// layout was lost at every start. Test: tests/user_folder_selftest.cpp.
#ifndef NOMINMAX
#define NOMINMAX
#endif
#include <windows.h>
#include <string>

inline constexpr UINT kPathCodePage = CP_UTF8;

inline std::string bgPathFromWide(const std::wstring& w) {
    const int n = WideCharToMultiByte(kPathCodePage, 0, w.data(), (int)w.size(), nullptr, 0, nullptr, nullptr);
    std::string s((size_t)(n > 0 ? n : 0), '\0');
    if (n > 0) WideCharToMultiByte(kPathCodePage, 0, w.data(), (int)w.size(), &s[0], n, nullptr, nullptr);
    return s;
}

inline std::wstring bgWidePath(const std::string& p) {
    const int n = MultiByteToWideChar(kPathCodePage, 0, p.data(), (int)p.size(), nullptr, 0);
    std::wstring w((size_t)(n > 0 ? n : 0), L'\0');
    if (n > 0) MultiByteToWideChar(kPathCodePage, 0, p.data(), (int)p.size(), &w[0], n);
    return w;
}

// A folder Windows names in the environment, or "" when it isn't set.
inline std::string bgEnvFolder(const wchar_t* name) {
    wchar_t buf[1024];
    const DWORD n = GetEnvironmentVariableW(name, buf, 1024);
    return n > 0 && n < 1024 ? bgPathFromWide(std::wstring(buf, n)) : std::string();
}
