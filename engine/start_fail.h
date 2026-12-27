// start_fail.h: [START-WORDS] when the graphics cannot start, the person gets words, not a window that vanishes.
//
// Before: no graphics driver, no usable card or a driver that is too old was a bare abort(). The login window closed, a
// crash dump was written, and the only text ("closed with an error, code -1073740791") stood in a minimized console.
// Now: those are the PC's state and no fault of ours, so a message box says what to do, the log says why, and the
// process ends with code 223, without a dump. Every other failure while the engine starts (a Vulkan error, no memory, a
// missing shader file) shows its words first and then ends as before: same line, same dump, same code.
//
// A driver with Vulkan 1.0 or 1.1 only is not refused: the engine asks for every 1.2 feature before it uses it, so such a
// card may well work. But a card with 1.2 is taken first, and if the start then fails the words say "too old".
//
// The box appears only after renderer_allow_start_error_box(1), which the viewer calls when a person started it
// (Viewer.LaunchDisposition.launchShowsStartErrors). The default is no box: a test or a leg can never hang on one.
// Header only, because vk_context.h is compiled into many stand-alone test programs.
#pragma once
#include "user_paths.h"   // bgWidePath: UTF-8 -> wide
#include <windows.h>
#include <atomic>
#include <cstdint>
#include <cstdio>
#include <string>

namespace startfail {

constexpr unsigned kExitCode = 223;   // 222 = the graphics device was lost; START HERE.cmd has words for both
constexpr uint32_t kVulkan12 = (1u << 22) | (2u << 12);   // VK_API_VERSION_1_2

// The card the engine has chosen (initPhysicalDevice), for the words of a failure after that.
struct Card { std::string name; uint32_t api = 0; };
inline Card g_card;

enum class Why { NoDriver, OldDriver, NoMemory, MissingFile, Other };
enum class Step { Instance, Later };

// VkResult by number, so that this file needs no Vulkan header. "Too old" only for a card below Vulkan 1.2: a newer one that
// lacks something may just as well mean that we ask for too much, so it ends as an error, with a dump.
inline Why whyFor(int vk, Step step, uint32_t api = 0) {
    const bool oldCard = api != 0 && api < kVulkan12;
    switch (vk) {
        case -1: case -2:            // no host memory, no device memory
            return Why::NoMemory;
        case -7: case -8: case -9:   // extension not there, feature not there, driver not compatible
            return step == Step::Instance ? Why::NoDriver : oldCard ? Why::OldDriver : Why::Other;
        default:
            return oldCard ? Why::OldDriver : Why::Other;
    }
}

inline const char* whyName(Why why) {
    switch (why) {
        case Why::NoDriver:    return "no graphics driver with Vulkan";
        case Why::OldDriver:   return "graphics driver too old";
        case Why::NoMemory:    return "not enough memory";
        case Why::MissingFile: return "a file is missing";
        default:               return "Vulkan error";
    }
}

inline std::string version(uint32_t api) { return std::to_string((api >> 22) & 0x7Fu) + "." + std::to_string((api >> 12) & 0x3FFu); }

// What the person reads. `detail` = the card's name (OldDriver) or the file (MissingFile), UTF-8.
inline std::wstring words(Why why, int vk, const std::string& detail = "", uint32_t api = 0) {
    const std::wstring driver =
        L"OpenGirl needs a graphics card with Vulkan 1.2 and a current driver from the card's maker:\n"
        L"    NVIDIA: nvidia.com/drivers\n"
        L"    AMD: amd.com/support\n"
        L"    Intel: intel.com/support\n\n"
        L"Install the newest driver, restart the PC, then start OpenGirl again.\n"
        L"If this already is the newest driver, the card may be too old for OpenGirl.";
    switch (why) {
        case Why::NoDriver:
            return L"OpenGirl can't start: Windows has no graphics driver with Vulkan, or none that works.\n\n" + driver +
                   L"\n\nIf you use this PC over Remote Desktop, start OpenGirl at the PC itself.";
        case Why::OldDriver:
            return L"OpenGirl can't start: the graphics driver is too old for it.\n\nGraphics card: " + bgWidePath(detail) +
                   L" (Vulkan " + bgWidePath(version(api)) + L")\n\n" + driver;
        case Why::NoMemory:
            return vk == -2
                ? L"OpenGirl can't start: the graphics card doesn't have enough free memory.\n\n"
                  L"Close other programs that use the graphics card (another viewer, a game, a video editor), "
                  L"then start OpenGirl again."
                : L"OpenGirl can't start: the PC doesn't have enough free memory.\n\n"
                  L"Close some other programs, then start OpenGirl again.";
        case Why::MissingFile:
            return L"OpenGirl can't start: one of its files is missing or can't be read:\n    " + bgWidePath(detail) +
                   L"\n\nDownload OpenGirl and install it again. If you use the zip, unpack all of it into a new folder "
                   L"first. A virus scanner can also have taken the file away.";
        default:
            return L"OpenGirl can't start: the graphics driver reported an error (Vulkan error " + std::to_wstring(vk) +
                   L").\n\nRestart the PC, then start OpenGirl again. If that doesn't help, install the newest driver for "
                   L"your graphics card.\n\nIf it still happens, close this box first, then double-click \"Send logs\" in the "
                   L"OpenGirl folder and send us the zip.";
    }
}

inline std::atomic<bool> g_box{false};        // renderer_allow_start_error_box
inline std::atomic<bool> g_starting{false};   // true while VulkanEngine::init runs
// Writes out what the DLL's log queue still holds. Logq_Init sets it: the engine library and its test programs link
// without that queue, so the engine core must not name it.
inline std::atomic<void (*)()> g_flushLog{nullptr};

struct Starting {   // first line of VulkanEngine::init
    Starting() { g_starting.store(true); }
    ~Starting() { g_starting.store(false); }
};

// The line in the log, then the box. Returns when the person has closed it.
inline void tell(Why why, int vk, const std::string& missingFile = "") {
    const bool box = g_box.load();
    const std::string detail = why == Why::OldDriver ? g_card.name : missingFile;
    const std::string card = g_card.name.empty() ? "-" : g_card.name + ", Vulkan " + version(g_card.api);
    const std::string shown = missingFile.empty() ? card : missingFile;
    fprintf(stderr, "[START-WORDS] the graphics could not start: %s (vk=%d, %s) box=%d\n", whyName(why), vk, shown.c_str(),
            box ? 1 : 0);
    fflush(stderr);
    if (box)
        MessageBoxW(nullptr, words(why, vk, detail, g_card.api).c_str(), L"OpenGirl - Graphics could not start",
                    MB_OK | MB_ICONERROR | MB_SETFOREGROUND | MB_TOPMOST);
}

// The last stop before abort() in VK_CHECK, in the shader loader and where the card lacks something. Once the engine runs it
// does nothing.
inline void beforeAbort(int vk, const std::string& missingFile = "") {
    if (!g_starting.exchange(false)) return;
    tell(missingFile.empty() ? whyFor(vk, Step::Later, g_card.api) : Why::MissingFile, vk, missingFile);
}

}  // namespace startfail
