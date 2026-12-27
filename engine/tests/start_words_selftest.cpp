// start_words_selftest.cpp: a PC whose graphics can't start. The person must get words, not a window that vanishes.
//
// The test answers the engine's first Vulkan calls itself (the functions below win over the import library), so each
// kind of PC can be planted on any box. It starts a copy of itself for each kind and calls renderer_init there.
//   no driver, no card, no card for a window, driver too old: exit code 223, the reason in the log, no crash
//   two cards: the one with Vulkan 1.2 is taken before the separate one with an old driver; of two good ones the separate one;
//   an old separate card before a software renderer
//   no memory, any other error: the reason in the log, then the crash end as before
//   with the box allowed: the box is there, names the driver pages, and the program goes on when it is closed
// Without renderer_allow_start_error_box there must be no box: the copy would hang, and the test says so.
//
// Run: start-words-selftest.exe (Windows, no GPU used). Exit 0 = PASS.
#ifndef VK_USE_PLATFORM_WIN32_KHR
#define VK_USE_PLATFORM_WIN32_KHR
#endif
#include "../start_fail.h"
#include "../renderer_c_api.h"
#include <vulkan/vulkan.h>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <string>

namespace {
std::string g_pc;   // the planted kind of PC
bool pc(const char* kind) { return g_pc == kind; }
bool twoCards() { return pc("twocards") || pc("twogood") || pc("software"); }
template <class T> T handle(uintptr_t n) { return reinterpret_cast<T>(n); }
}

extern "C" {
VKAPI_ATTR VkResult VKAPI_CALL vkCreateInstance(const VkInstanceCreateInfo*, const VkAllocationCallbacks*, VkInstance* out) {
    if (pc("nodriver")) return VK_ERROR_INCOMPATIBLE_DRIVER;
    if (pc("broken")) return VK_ERROR_INITIALIZATION_FAILED;
    *out = handle<VkInstance>(1);
    return VK_SUCCESS;
}
VKAPI_ATTR VkResult VKAPI_CALL vkCreateWin32SurfaceKHR(VkInstance, const VkWin32SurfaceCreateInfoKHR*, const VkAllocationCallbacks*, VkSurfaceKHR* out) {
    *out = (VkSurfaceKHR)2;
    return VK_SUCCESS;
}
VKAPI_ATTR VkResult VKAPI_CALL vkEnumeratePhysicalDevices(VkInstance, uint32_t* n, VkPhysicalDevice* out) {
    if (pc("nocard")) { *n = 0; return VK_ERROR_INITIALIZATION_FAILED; }
    const uint32_t cards = twoCards() ? 2 : 1;
    for (uint32_t i = 0; out && i < cards && i < *n; ++i) out[i] = handle<VkPhysicalDevice>(3 + i);
    *n = cards;
    return VK_SUCCESS;
}
// "Planted 9000" = the separate card, "Planted 10" = the other one: built into the processor, or a software renderer. It is
// the first in the list, so "the first card wins" and "the last card wins" both fail a row.
VKAPI_ATTR void VKAPI_CALL vkGetPhysicalDeviceProperties(VkPhysicalDevice d, VkPhysicalDeviceProperties* p) {
    const bool other = twoCards() && d == handle<VkPhysicalDevice>(3);
    *p = {};
    p->apiVersion = !other && !pc("twogood") && !pc("lacking") ? VK_API_VERSION_1_1 : VK_API_VERSION_1_3;
    p->deviceType = !other ? VK_PHYSICAL_DEVICE_TYPE_DISCRETE_GPU :
                    pc("software") ? VK_PHYSICAL_DEVICE_TYPE_CPU : VK_PHYSICAL_DEVICE_TYPE_INTEGRATED_GPU;
    snprintf(p->deviceName, sizeof p->deviceName, "%s", other ? "Planted 10" : "Planted 9000");
}
VKAPI_ATTR void VKAPI_CALL vkGetPhysicalDeviceQueueFamilyProperties(VkPhysicalDevice, uint32_t* n, VkQueueFamilyProperties* p) {
    *n = 1;
    if (p) { *p = {}; p->queueFlags = VK_QUEUE_GRAPHICS_BIT | VK_QUEUE_COMPUTE_BIT; p->queueCount = 1; }
}
VKAPI_ATTR VkResult VKAPI_CALL vkGetPhysicalDeviceSurfaceSupportKHR(VkPhysicalDevice, uint32_t, VkSurfaceKHR, VkBool32* ok) {
    *ok = pc("nowindow") ? VK_FALSE : VK_TRUE;
    return VK_SUCCESS;
}
VKAPI_ATTR VkResult VKAPI_CALL vkEnumerateDeviceExtensionProperties(VkPhysicalDevice, const char*, uint32_t* n, VkExtensionProperties* p) {
    *n = 1;
    if (p) { *p = {}; snprintf(p->extensionName, sizeof p->extensionName, "%s", VK_KHR_SWAPCHAIN_EXTENSION_NAME); }
    return VK_SUCCESS;
}
VKAPI_ATTR void VKAPI_CALL vkGetPhysicalDeviceFeatures(VkPhysicalDevice, VkPhysicalDeviceFeatures* f) { *f = {}; }
VKAPI_ATTR void VKAPI_CALL vkGetPhysicalDeviceFeatures2(VkPhysicalDevice, VkPhysicalDeviceFeatures2* f) { f->features = {}; }
VKAPI_ATTR void VKAPI_CALL vkGetPhysicalDeviceFormatProperties(VkPhysicalDevice, VkFormat, VkFormatProperties* f) { *f = {}; }
VKAPI_ATTR VkResult VKAPI_CALL vkCreateDevice(VkPhysicalDevice, const VkDeviceCreateInfo*, const VkAllocationCallbacks*, VkDevice*) {
    return pc("nomemory") ? VK_ERROR_OUT_OF_DEVICE_MEMORY : pc("oldcard") ? VK_ERROR_INITIALIZATION_FAILED : VK_ERROR_FEATURE_NOT_PRESENT;
}
// The engine asks for its debug messenger right after the instance; the real function would read the planted instance and crash.
VKAPI_ATTR PFN_vkVoidFunction VKAPI_CALL vkGetInstanceProcAddr(VkInstance, const char*) { return nullptr; }
}

namespace {
constexpr int kCameBack = 50;

int child(const char* kind, bool box) {
    _set_abort_behavior(0, _WRITE_ABORT_MSG | _CALL_REPORTFAULT);
    SetErrorMode(SEM_FAILCRITICALERRORS | SEM_NOGPFAULTERRORBOX);
    g_pc = kind;
    if (box) renderer_allow_start_error_box(1);
    if (pc("later")) {   // the start fails after the card was chosen
        startfail::g_card = {"Planted 9000", VK_API_VERSION_1_1};
        const startfail::Starting starting;
        startfail::beforeAbort(-3);
        return kCameBack;
    }
    RendererConfig_C config = {};
    config.width = 64;
    config.height = 64;
    renderer_init(&config);
    return kCameBack;   // the engine did not notice
}

struct Found { DWORD pid; HWND box, button; int number; std::wstring text; };
BOOL CALLBACK findParts(HWND h, LPARAM p) {
    auto* f = (Found*)p;
    wchar_t cls[32] = L"", buf[2048];
    GetClassNameW(h, cls, 32);
    if (wcscmp(cls, L"Button") == 0) { f->button = h; f->number = GetDlgCtrlID(h); }
    if (wcscmp(cls, L"Static") == 0 && GetWindowTextW(h, buf, 2048) > 0) f->text += buf;
    return TRUE;
}
BOOL CALLBACK findBox(HWND h, LPARAM p) {
    auto* f = (Found*)p;
    DWORD pid = 0;
    wchar_t title[128] = L"";
    GetWindowThreadProcessId(h, &pid);
    GetWindowTextW(h, title, 128);
    if (pid != f->pid || wcscmp(title, L"OpenGirl - Graphics could not start") != 0) return TRUE;
    f->text.clear();
    EnumChildWindows(h, findParts, p);
    if (f->button) f->box = h;   // not before its parts are there
    return FALSE;
}

struct Result { int code = -1; std::string log; Found box = {}; };

// Starts the copy; code -1 = not started, -2 = still running after 12 s (a box nobody sees) and stopped.
Result run(const wchar_t* kind, bool box) {
    Result r;
    wchar_t self[1024], temp[MAX_PATH];
    const std::wstring exe(self, GetModuleFileNameW(nullptr, self, 1024));
    const std::wstring out = std::wstring(temp, GetTempPathW(MAX_PATH, temp)) + L"og_start_words_" +
                             std::to_wstring(GetCurrentProcessId()) + L".txt";
    SECURITY_ATTRIBUTES sa = {sizeof sa, nullptr, TRUE};
    HANDLE f = CreateFileW(out.c_str(), GENERIC_WRITE, FILE_SHARE_READ, &sa, CREATE_ALWAYS, FILE_ATTRIBUTE_NORMAL, nullptr);
    std::wstring line = L"\"" + exe + L"\" --pc " + kind + (box ? L" box" : L"");
    STARTUPINFOW si = {};
    si.cb = sizeof si;
    si.dwFlags = STARTF_USESTDHANDLES;
    si.hStdOutput = si.hStdError = f;
    PROCESS_INFORMATION pi = {};
    if (!CreateProcessW(exe.c_str(), &line[0], nullptr, nullptr, TRUE, 0, nullptr, nullptr, &si, &pi)) { CloseHandle(f); return r; }
    CloseHandle(f);
    r.code = -2;
    r.box.pid = pi.dwProcessId;
    for (int i = 0; i < 120 && r.code == -2; ++i) {
        if (WaitForSingleObject(pi.hProcess, 100) == WAIT_OBJECT_0) {
            DWORD code = 0;
            GetExitCodeProcess(pi.hProcess, &code);
            r.code = (int)code;
        } else if (box && !r.box.box) {
            EnumWindows(findBox, (LPARAM)&r.box);
            // The person presses OK: the button's own number, because a box with one button does not call it IDOK.
            if (r.box.box) PostMessageW(r.box.box, WM_COMMAND, MAKEWPARAM(r.box.number, BN_CLICKED), (LPARAM)r.box.button);
        }
    }
    if (r.code == -2) { TerminateProcess(pi.hProcess, 99); WaitForSingleObject(pi.hProcess, 5000); }
    CloseHandle(pi.hThread);
    CloseHandle(pi.hProcess);
    if (FILE* in = _wfopen(out.c_str(), L"rb")) {
        char buf[4096];
        size_t n;
        while ((n = fread(buf, 1, sizeof buf, in)) > 0) r.log.append(buf, n);
        fclose(in);
    }
    DeleteFileW(out.c_str());
    return r;
}

int g_checks = 0, g_failed = 0;
void check(bool ok, const char* what, const char* detail = "") {
    ++g_checks;
    if (!ok) ++g_failed;
    printf("%s  %s%s%s\n", ok ? "ok  " : "FAIL", what, *detail ? ": " : "", detail);
    fflush(stdout);
}
bool has(const std::string& s, const char* part) { return s.find(part) != std::string::npos; }
bool has(const std::wstring& s, const wchar_t* part) { return s.find(part) != std::wstring::npos; }
}   // namespace

int main(int argc, char** argv) {
    if (argc >= 3 && strcmp(argv[1], "--pc") == 0) return child(argv[2], argc > 3);

    using namespace startfail;
    const struct { const wchar_t* kind; const char* name; const char* reason; bool ends223; } pcs[] = {
        {L"nodriver", "no driver", "no graphics driver with Vulkan (vk=-9", true},
        {L"nocard", "a driver without a card", "no graphics driver with Vulkan (vk=-3", true},
        {L"nowindow", "a card that can't draw into a window", "no graphics driver with Vulkan (vk=0", true},
        {L"olddriver", "a driver with Vulkan 1.1 that lacks something", "graphics driver too old (vk=-8, Planted 9000, Vulkan 1.1)", true},
        {L"oldcard", "a driver with Vulkan 1.1 that fails", "graphics driver too old (vk=-3, Planted 9000, Vulkan 1.1)", true},
        {L"twocards", "a separate card with an old driver and a good built-in one", "Vulkan error (vk=-8, Planted 10, Vulkan 1.3)", false},
        {L"twogood", "two good cards", "Vulkan error (vk=-8, Planted 9000, Vulkan 1.3)", false},
        {L"software", "a separate card with an old driver and a software renderer", "(vk=-8, Planted 9000, Vulkan 1.1)", true},
        {L"nomemory", "no memory left on the card", "not enough memory (vk=-2", false},
        {L"broken", "any other error", "Vulkan error (vk=-3", false},
        {L"lacking", "a card with Vulkan 1.3 that lacks something", "Vulkan error (vk=-8, Planted 9000, Vulkan 1.3)", false},
    };
    for (const auto& p : pcs) {
        const Result r = run(p.kind, false);
        const std::string code = "exit code " + std::to_string(r.code);
        check(r.code != -1 && r.code != kCameBack && r.code != 0, (std::string("witness, ") + p.name + ": the start fails").c_str(), code.c_str());
        check(r.code != -2, (std::string(p.name) + ": no box when nobody allowed one").c_str());
        check((r.code == (int)kExitCode) == p.ends223, (std::string(p.name) + (p.ends223 ? ": ends with 223" : ": still ends as a crash")).c_str(), code.c_str());
        check(has(r.log, p.reason) && has(r.log, "box=0"), (std::string(p.name) + ": the reason is in the log").c_str());
    }
    for (int i : {0, 9, 10}) {
        const Result r = run(pcs[i].kind, true);
        check(r.box.box != nullptr, (std::string(pcs[i].name) + ": the box comes up").c_str());
        check(has(r.box.text, L"OpenGirl can't start") && has(r.box.text, i == 0 ? L"nvidia.com/drivers" : i == 9 ? L"Vulkan error -3" : L"Vulkan error -8"),
              (std::string(pcs[i].name) + ": it says what to do").c_str());
        check(r.code != -2 && (r.code == (int)kExitCode) == pcs[i].ends223, (std::string(pcs[i].name) + ": OK ends the program").c_str(),
              ("exit code " + std::to_string(r.code) + ", button number " + std::to_string(r.box.number)).c_str());
    }
    // The words themselves, and the engine once it runs.
    check(has(words(Why::OldDriver, -8, "GeForce GT 640", VK_API_VERSION_1_1), L"GeForce GT 640 (Vulkan 1.1)"), "the card and its Vulkan version are named");
    check(has(run(L"later", false).log, "graphics driver too old (vk=-3, Planted 9000, Vulkan 1.1)"),
          "a failure after the card was chosen names the card and its old driver in the log");
    check(whyFor(-3, Step::Later, VK_API_VERSION_1_1) == Why::OldDriver && whyFor(-2, Step::Later, VK_API_VERSION_1_1) == Why::NoMemory,
          "a later failure on a card with Vulkan 1.1 says too old, but no memory stays no memory");
    check(whyFor(-3, Step::Later, VK_API_VERSION_1_3) == Why::Other && whyFor(-8, Step::Later, VK_API_VERSION_1_2) == Why::Other,
          "a later failure on a card with Vulkan 1.2 or newer is an error, not an old driver");
    check(has(words(Why::NoMemory, -2), L"graphics card doesn't have enough") && has(words(Why::NoMemory, -1), L"the PC doesn't have enough"),
          "card memory and PC memory are told apart");
    check(has(words(Why::MissingFile, 0, "shaders/x.spv"), L"shaders/x.spv"), "a missing file is named");
    g_box.store(false);
    g_starting.store(true);
    beforeAbort(-4);
    check(!g_starting.load(), "the words come once");
    { const Starting s; }
    check(!g_starting.load(), "after the start the engine is not \"starting\" any more");
    printf("START-WORDS: %s %d/%d\n", g_failed ? "FAIL" : "PASS", g_checks - g_failed, g_checks);
    return g_failed ? 1 : 0;
}
