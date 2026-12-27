// stb_image implementation unit.
//
// Capped zlib inflate for untrusted payloads. stbi_zlib_decode_malloc grows its
// output buffer by doubling until the stream ends, with no limit short of 4 GiB,
// so a small compressed block can make it allocate gigabytes before the caller
// can check the size. The realloc hook below refuses to grow a buffer past a
// per-thread cap while stbi_zlib_decode_malloc_capped is running, and grows it
// exactly as before otherwise (cap 0 = no cap, which is every other stb call).
// A refused grow makes stb fail the decode ("outofmem") and free its buffer.
#include <algorithm>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <cstring>

static thread_local size_t t_stbiZlibCap = 0;   // 0 = no cap (every call outside the capped helpers)
static thread_local bool t_stbiZeroed = false;  // true = new buffers start as zeros (only inside stbi_load_rgba_untrusted)

// When the reading of a stranger's picture has to end. Null for every other call, which has no limit.
struct StbiEnd {
    std::chrono::steady_clock::time_point until;
    const volatile int32_t* cancel;
};
static thread_local const StbiEnd* t_stbiEnd = nullptr;

static bool stbiTooLate() {
    return t_stbiEnd && ((t_stbiEnd->cancel && *t_stbiEnd->cancel != 0) || std::chrono::steady_clock::now() > t_stbiEnd->until);
}

static void* stbiReallocCapped(void* p, size_t newsz) {
    if (t_stbiZlibCap != 0 && newsz > t_stbiZlibCap) return nullptr;
    return std::realloc(p, newsz);
}

static void* stbiMalloc(size_t sz) { return t_stbiZeroed ? std::calloc(1, sz) : std::malloc(sz); }

#define STBI_MALLOC(sz)                    stbiMalloc(sz)
#define STBI_REALLOC(p, newsz)             std::realloc(p, newsz)
#define STBI_REALLOC_SIZED(p, oldsz, newsz) stbiReallocCapped(p, newsz)
#define STBI_FREE(p)                       std::free(p)
#define STBI_ZLIB_TOO_LATE()               stbiTooLate()  // our own line in stb_image.h asks this before each block
// A damaged picture can reach some of these. Our DLL is built without them, so the tests have to run without them too.
#define STBI_ASSERT(x)                     ((void)0)

#define STB_IMAGE_IMPLEMENTATION
#include "vendor/stb/stb_image.h"

// Same as stbi_zlib_decode_malloc, but never holds an output buffer larger than
// maxOut bytes: a stream that inflates past maxOut fails (returns NULL) instead
// of growing. Output that fits is byte-identical to stbi_zlib_decode_malloc's.
char* stbi_zlib_decode_malloc_capped(const char* buffer, int len, int maxOut, int* outlen) {
    if (maxOut <= 0) return nullptr;
    const size_t prev = t_stbiZlibCap;
    t_stbiZlibCap = (size_t)maxOut;
    char* out = stbi_zlib_decode_malloc(buffer, len, outlen);
    t_stbiZlibCap = prev;
    return out;
}

// ---------------------------------------------------------------------------------------------- pictures from strangers
//
// A PNG or JPEG out of a file that somebody else has made. This is added to what stb_image does by itself:
//   kind:  the first bytes decide, and only the readers of these two kinds are ever called.
//   size:  the header is read first, and it has to say what the caller expects.
//   time:  each scan of a JPEG is one more pass over the whole picture, and a file can hold any number of them. So the
//          bytes come through a callback that gives out none after a certain moment; then the reading soon ends. A PNG is
//          unpacked in one go after its bytes were read, and an empty block costs time as well: so each block asks too.
//          The same two places notice that nobody wants the picture any more.
//   room:  a buffer never grows beyond twice what the picture needs (the cap above).
//   zeros: every buffer starts as zeros, so a damaged picture is the same picture every time.
// When stb_image notices a mistake, the picture counts as unreadable: it would hand over what it has, with holes in it.
namespace {

struct StrangersBytes {
    const unsigned char* at;
    const unsigned char* end;
    bool late;
};

int strangersRead(void* user, char* out, int size) {
    StrangersBytes& b = *static_cast<StrangersBytes*>(user);
    if (stbiTooLate()) b.late = true;
    if (b.late || size <= 0) return 0;
    const size_t n = std::min(size_t(size), size_t(b.end - b.at));
    std::memcpy(out, b.at, n);
    b.at += n;
    return int(n);
}

void strangersSkip(void* user, int n) {
    StrangersBytes& b = *static_cast<StrangersBytes*>(user);
    if (n > 0) b.at += std::min(size_t(n), size_t(b.end - b.at));
}

int strangersEnd(void* user) {
    const StrangersBytes& b = *static_cast<StrangersBytes*>(user);
    return b.late || b.at == b.end;
}

} // namespace

// RGBA, 8 bits each, the top row first; NULL for everything that is not a good PNG or JPEG of width x height pixels, or that
// is not read after so many seconds (the scan that has begun is still finished). It also ends when *cancel is not 0 any
// more; cancel may be null. The caller frees the picture with free().
unsigned char* stbi_load_rgba_untrusted(const unsigned char* bytes, int len, int width, int height, double seconds, const volatile int32_t* cancel) {
    static const unsigned char pngMark[8] = {0x89, 'P', 'N', 'G', '\r', '\n', 0x1A, '\n'};
    const bool png  = len >= 8 && std::memcmp(bytes, pngMark, 8) == 0;
    const bool jpeg = len >= 3 && bytes[0] == 0xFF && bytes[1] == 0xD8 && bytes[2] == 0xFF;
    if ((!png && !jpeg) || width <= 0 || height <= 0) return nullptr;

    const StbiEnd end = {std::chrono::steady_clock::now() + std::chrono::milliseconds((long long)(seconds * 1000.0)), cancel};
    StrangersBytes b = {bytes, bytes + len, false};
    stbi_io_callbacks io = {strangersRead, strangersSkip, strangersEnd};
    stbi__context s;
    int w = 0, h = 0, channels = 0;
    stbi__start_callbacks(&s, &io, &b);
    if (!(png ? stbi__png_info(&s, &w, &h, &channels) : stbi__jpeg_info(&s, &w, &h, &channels)) || w != width || h != height) return nullptr;

    // A pixel of a PNG takes at most 8 bytes, and each row up to 3 more (interlaced, a row comes in several parts). Twice
    // that, because stb_image doubles a buffer that is too small.
    const size_t capBefore = t_stbiZlibCap;
    t_stbiZlibCap = 2 * (8 * size_t(width) + 3) * size_t(height) + 65536;
    t_stbiZeroed = true;
    t_stbiEnd = &end;
    stbi__g_failure_reason = nullptr;
    stbi__result_info info;
    std::memset(&info, 0, sizeof info);
    info.bits_per_channel = 8;
    b.at = bytes;
    stbi__start_callbacks(&s, &io, &b);
    void* found = png ? stbi__png_load(&s, &w, &h, &channels, 4, &info) : stbi__jpeg_load(&s, &w, &h, &channels, 4, &info);
    if (found && info.bits_per_channel == 16) {
        void* deep = found;  // is freed over there, but not when there is no memory for the answer
        found = stbi__convert_16_to_8((stbi__uint16*)deep, w, h, 4);
        if (!found) std::free(deep);
    }
    t_stbiEnd = nullptr;
    t_stbiZeroed = false;
    t_stbiZlibCap = capBefore;

    // A JPEG that ends too early is "read" as well; only the reason of the failure tells.
    if (found && (b.late || stbi__g_failure_reason != nullptr || w != width || h != height)) {
        std::free(found);
        found = nullptr;
    }
    return (unsigned char*)found;
}
