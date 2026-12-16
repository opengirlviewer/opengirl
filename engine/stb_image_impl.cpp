// stb_image implementation unit.
//
// Capped zlib inflate for untrusted payloads. stbi_zlib_decode_malloc grows its
// output buffer by doubling until the stream ends, with no limit short of 4 GiB,
// so a small compressed block can make it allocate gigabytes before the caller
// can check the size. The realloc hook below refuses to grow a buffer past a
// per-thread cap while stbi_zlib_decode_malloc_capped is running, and grows it
// exactly as before otherwise (cap 0 = no cap, which is every other stb call).
// A refused grow makes stb fail the decode ("outofmem") and free its buffer.
#include <cstddef>
#include <cstdlib>

static thread_local size_t t_stbiZlibCap = 0;   // 0 = no cap (every call outside the capped helper)

static void* stbiReallocCapped(void* p, size_t newsz) {
    if (t_stbiZlibCap != 0 && newsz > t_stbiZlibCap) return nullptr;
    return std::realloc(p, newsz);
}

#define STBI_MALLOC(sz)                    std::malloc(sz)
#define STBI_REALLOC(p, newsz)             std::realloc(p, newsz)
#define STBI_REALLOC_SIZED(p, oldsz, newsz) stbiReallocCapped(p, newsz)
#define STBI_FREE(p)                       std::free(p)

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
