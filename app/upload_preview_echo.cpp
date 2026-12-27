// For upload-preview-selftest: what the C++ compiler finds in the structs that Viewer.Upload.Preview has filled, field by
// field and in the order of the header. Every number goes out as a double (an address fits in one).
#include "../engine/upload_preview.h"

#ifdef _WIN32
#define WIN32_LEAN_AND_MEAN
#define NOMINMAX
#define PSAPI_VERSION 2   // the function lives in kernel32 then
#include <windows.h>
#include <psapi.h>
#else
#include <sys/resource.h>
#endif

// The most memory this program has had so far, in bytes; 0 = nobody says so.
extern "C" double upload_preview_peak() {
#ifdef _WIN32
    PROCESS_MEMORY_COUNTERS m = {};
    m.cb = sizeof m;
    return GetProcessMemoryInfo(GetCurrentProcess(), &m, sizeof m) ? double(m.PeakPagefileUsage) : 0.0;
#else
    rusage u = {};
    return getrusage(RUSAGE_SELF, &u) == 0 ? 1024.0 * double(u.ru_maxrss) : 0.0;
#endif
}

// 0 = part, 1 = material, 2 = view: reads the struct. 3 = stats: writes 1, 2, 3 ... into it. Returns its size in bytes.
extern "C" int32_t upload_preview_echo(int32_t what, void* there, double* out) {
    auto address = [](const void* p) { return double(reinterpret_cast<uintptr_t>(p)); };
    if (what == 0) {
        const auto& p = *static_cast<const UploadPreviewPart*>(there);
        *out++ = address(p.positions); *out++ = address(p.normals); *out++ = address(p.uvs); *out++ = address(p.indices);
        *out++ = double(p.vertexCount); *out++ = double(p.triangleCount);
        for (double d : p.world) *out++ = d;
        *out++ = p.material; *out++ = p.overlay;
        return sizeof p;
    }
    if (what == 1) {
        const auto& m = *static_cast<const UploadPreviewMaterial*>(there);
        *out++ = address(m.picture); *out++ = m.pictureWidth; *out++ = m.pictureHeight;
        for (float f : m.baseColour) *out++ = f;
        for (float f : m.emissive) *out++ = f;
        *out++ = m.metallic; *out++ = m.roughness; *out++ = m.alphaCutoff; *out++ = m.alphaMode; *out++ = m.doubleSided;
        return sizeof m;
    }
    if (what == 2) {
        const auto& v = *static_cast<const UploadPreviewView*>(there);
        *out++ = v.yaw; *out++ = v.pitch; *out++ = v.distance;
        for (double d : v.target) *out++ = d;
        *out++ = v.fieldOfView; *out++ = v.focalPixels;
        *out++ = v.width; *out++ = v.height; *out++ = v.samples; *out++ = v.threads; *out++ = v.flags;
        return sizeof v;
    }
    auto& s = *static_cast<UploadPreviewStats*>(there);
    s.totalMs = 1; s.prepareMs = 2; s.lightMs = 3; s.sortMs = 4; s.drawMs = 5;
    s.trianglesSeen = 6; s.trianglesSkipped = 7;
    for (int i = 0; i < 3; ++i) { s.low[i] = 8 + i; s.high[i] = 11 + i; }
    return sizeof s;
}
