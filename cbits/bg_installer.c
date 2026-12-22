/* [BETAGATE] Starting a verified beta installer (item 42, 2026-12-06).
 *
 * int bg_other_instances(void)
 *   How many OTHER running processes have the same image name as this one (opengirl.exe, or whatever the exe is
 *   called). -1 = could not tell. The start step uses it so an installer never runs while another OpenGirl (a live
 *   session in a second window, an alt) is open: "install at the next start, never mid-session".
 *
 * int bg_launch_installer(path, params, dir, &err)
 *   0  started (the installer runs on its own; this process may exit at once)
 *   1  not started; *err = GetLastError() (1223 = the person declined the Windows elevation prompt)
 *   7  not supported on this OS (non-Windows build)
 *   ShellExecuteExW, not CreateProcess: an installer that asks for administrator rights must get the normal UAC
 *   prompt, which CreateProcess cannot show (it fails with ERROR_ELEVATION_REQUIRED). No shell, no command
 *   interpreter: the path and parameters go to Windows as they are. COM is initialised for the call as Windows asks.
 *
 * int bg_open_url(url, &err, &hinst)   (2026-12-20, the "Get it" link that opened nothing)
 *   0  handed to the person's default browser
 *   1  not opened; *err = GetLastError() (0 if Windows set none), *hinst = SHELLEXECUTEINFOW.hInstApp (<= 32 = error)
 *   7  not supported on this OS (non-Windows build)
 *   ShellExecuteExW "open" on the URL itself: no child process of ours, no inherited handles, no C runtime file
 *   descriptors, no command interpreter. The old path (rundll32 through the process library) started no browser
 *   in a real click test and the failure was swallowed. AllowSetForegroundWindow(ASFW_ANY) first: the click came from our window,
 *   so the browser it starts may take the foreground instead of opening behind the viewer.
 */
#include <stdint.h>
#include <wchar.h>

#ifdef _WIN32
#include <windows.h>
#include <objbase.h>
#include <shellapi.h>
#include <tlhelp32.h>

static const wchar_t *base_name(const wchar_t *p)
{
    const wchar_t *b = p;
    for (const wchar_t *q = p; *q; ++q)
        if (*q == L'\\' || *q == L'/') b = q + 1;
    return b;
}

int bg_other_instances(void)
{
    wchar_t self[MAX_PATH * 2];
    DWORD n = GetModuleFileNameW(NULL, self, (DWORD)(sizeof self / sizeof self[0]));
    if (n == 0 || n >= (DWORD)(sizeof self / sizeof self[0])) return -1;
    const wchar_t *mine = base_name(self);
    DWORD me = GetCurrentProcessId();

    HANDLE snap = CreateToolhelp32Snapshot(TH32CS_SNAPPROCESS, 0);
    if (snap == INVALID_HANDLE_VALUE) return -1;
    PROCESSENTRY32W pe;
    ZeroMemory(&pe, sizeof pe);
    pe.dwSize = sizeof pe;
    int count = 0;
    if (Process32FirstW(snap, &pe)) {
        do {
            if (pe.th32ProcessID != me && _wcsicmp(base_name(pe.szExeFile), mine) == 0) ++count;
        } while (Process32NextW(snap, &pe));
    } else {
        count = -1;
    }
    CloseHandle(snap);
    return count;
}

int bg_launch_installer(const wchar_t *path, const wchar_t *params, const wchar_t *dir, uint32_t *err)
{
    *err = 0;
    HRESULT co = CoInitializeEx(NULL, COINIT_APARTMENTTHREADED | COINIT_DISABLE_OLE1DDE);
    SHELLEXECUTEINFOW sei;
    ZeroMemory(&sei, sizeof sei);
    sei.cbSize = sizeof sei;
    sei.fMask = SEE_MASK_NOASYNC | SEE_MASK_FLAG_NO_UI | SEE_MASK_NOCLOSEPROCESS;
    sei.lpVerb = L"open";
    sei.lpFile = path;
    sei.lpParameters = (params && params[0]) ? params : NULL;
    sei.lpDirectory = dir;
    sei.nShow = SW_SHOWNORMAL;
    BOOL ok = ShellExecuteExW(&sei);
    DWORD e = ok ? 0 : GetLastError();
    if (sei.hProcess) CloseHandle(sei.hProcess);
    if (SUCCEEDED(co)) CoUninitialize();
    if (!ok) { *err = (uint32_t)e; return 1; }
    return 0;
}

int bg_open_url(const wchar_t *url, uint32_t *err, uint32_t *hinst)
{
    *err = 0;
    *hinst = 0;
    AllowSetForegroundWindow(ASFW_ANY);
    HRESULT co = CoInitializeEx(NULL, COINIT_APARTMENTTHREADED | COINIT_DISABLE_OLE1DDE);
    SHELLEXECUTEINFOW sei;
    ZeroMemory(&sei, sizeof sei);
    sei.cbSize = sizeof sei;
    sei.fMask = SEE_MASK_NOASYNC | SEE_MASK_FLAG_NO_UI;
    sei.lpVerb = L"open";
    sei.lpFile = url;
    sei.nShow = SW_SHOWNORMAL;
    BOOL ok = ShellExecuteExW(&sei);
    DWORD e = ok ? 0 : GetLastError();
    *hinst = (uint32_t)(uintptr_t)sei.hInstApp;
    if (SUCCEEDED(co)) CoUninitialize();
    if (!ok) { *err = (uint32_t)e; return 1; }
    return 0;
}

#else

int bg_other_instances(void) { return -1; }

int bg_launch_installer(const wchar_t *path, const wchar_t *params, const wchar_t *dir, uint32_t *err)
{
    (void)path; (void)params; (void)dir;
    *err = 0;
    return 7;
}

int bg_open_url(const wchar_t *url, uint32_t *err, uint32_t *hinst)
{
    (void)url;
    *err = 0;
    *hinst = 0;
    return 7;
}

#endif
