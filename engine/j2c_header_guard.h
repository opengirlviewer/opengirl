// j2c_header_guard.h: checks on a JPEG 2000 codestream's own header, run BEFORE OpenJPEG sees it.
//
// Two checks that come before the post-header pixel cap (headerOverPixelCap in j2c_decode.cpp, after
// opj_read_header):
//
//  1. SIZ costs (sizRefusal). Refused here: more than kMaxComponents components, more than
//     kMaxTileComponents tiles x components, or more than kMaxSamples samples over all components at
//     the reduce level asked for (the samples of one 16 MP RGBA image, the largest image
//     extractRGBA returns).
//  2. Tile-part lengths (psotOverrunAt / clampPsot). In our copy of the codestream a Psot that runs past
//     the bytes we hold is rewritten to (bytes held + 1):
//     OpenJPEG then sizes the buffer from what we hold and still takes its cut-short-stream path,
//     which SL's partial (discard-level) fetches rely on. Exactly "bytes held" would read as a whole
//     tile-part and change how a cut stream decodes; 0 would make OpenJPEG drop two data bytes.
//
// Only a well-formed main header is judged: a codestream these functions cannot walk is left to
// OpenJPEG exactly as before. Header-only, no OpenJPEG dependency; the Haskell twin is
// LLImage.J2CHeaderGuard.
#pragma once
#define J2C_GUARD_HAS_PSOT_CLAMP 1
#include <cstddef>
#include <cstdint>

namespace j2c_guard {

constexpr uint32_t kMaxComponents     = 256;                      // SL textures use 1-5
constexpr uint64_t kMaxTileComponents = 16384;                    // e.g. 4096 tiles x 4 components
constexpr uint64_t kMaxSamples        = 4ull * 16u * 1024u * 1024u;  // one 16 MP RGBA image

enum Refusal : int {
    kAccept = 0,
    kTooManyComponents = 1,
    kTooManyTileComponents = 2,
    kTooManySamples = 3,
};

inline uint32_t be16(const uint8_t* p) { return ((uint32_t)p[0] << 8) | p[1]; }
inline uint32_t be32(const uint8_t* p) {
    return ((uint32_t)p[0] << 24) | ((uint32_t)p[1] << 16) | ((uint32_t)p[2] << 8) | p[3];
}

// SOC then SIZ (the SIZ marker must directly follow SOC). Returns kAccept when the header is not
// one this can read (OpenJPEG then decides, as before).
inline int sizRefusal(const uint8_t* b, size_t n, uint32_t reduce) {
    if (!b || n < 2 + 2 + 38 || b[0] != 0xFF || b[1] != 0x4F || b[2] != 0xFF || b[3] != 0x51) return kAccept;
    const uint8_t* s = b + 4;                       // Lsiz
    const uint32_t lsiz = be16(s);
    const uint32_t x1 = be32(s + 4), y1 = be32(s + 8), x0 = be32(s + 12), y0 = be32(s + 16);
    const uint32_t tw = be32(s + 20), th = be32(s + 24), tx0 = be32(s + 28), ty0 = be32(s + 32);
    const uint32_t comps = be16(s + 36);
    if (comps == 0 || lsiz != 38 + 3 * comps || 2 + 2 + (size_t)lsiz > n) return kAccept;
    if (x1 <= x0 || y1 <= y0 || tw == 0 || th == 0 || tx0 > x0 || ty0 > y0) return kAccept;
    if (comps > kMaxComponents) return kTooManyComponents;
    const uint64_t tilesX = ((uint64_t)x1 - tx0 + tw - 1) / tw;
    const uint64_t tilesY = ((uint64_t)y1 - ty0 + th - 1) / th;
    if (tilesX * tilesY * comps > kMaxTileComponents) return kTooManyTileComponents;
    if (reduce >= 32) return kAccept;
    // A LOWER bound on each component's size at this reduce level (as headerOverPixelCap), so this
    // only refuses what decodes to more samples than kMaxSamples.
    uint64_t samples = 0;
    for (uint32_t c = 0; c < comps; ++c) {
        const uint32_t dx = s[38 + 3 * c + 1], dy = s[38 + 3 * c + 2];
        if (dx == 0 || dy == 0) return kAccept;
        samples += ((((uint64_t)x1 - x0) / dx) >> reduce) * ((((uint64_t)y1 - y0) / dy) >> reduce);
    }
    return samples > kMaxSamples ? kTooManySamples : kAccept;
}

// Offset of the SOT marker of the first tile-part whose Psot runs past the n bytes held, or 0 when
// there is none (or the header cannot be walked).
inline size_t psotOverrunAt(const uint8_t* b, size_t n) {
    if (!b || n < 4 || b[0] != 0xFF || b[1] != 0x4F) return 0;
    size_t o = 2;
    while (o + 4 <= n) {                            // main header markers up to the first SOT
        if (b[o] != 0xFF) return 0;
        if (b[o + 1] == 0x90) break;
        if (b[o + 1] == 0xD9) return 0;
        o += 2 + be16(b + o + 2);
    }
    while (o + 12 <= n && b[o] == 0xFF && b[o + 1] == 0x90) {   // SOT: FF90 Lsot Isot Psot TPsot TNsot
        const uint32_t psot = be32(b + o + 6);
        if (psot == 0) return 0;                    // the last tile-part, running to EOC
        if ((uint64_t)o + psot > n) return o;
        if (psot < 14) return 0;                    // malformed; leave it to OpenJPEG
        o += psot;
    }
    return 0;
}

// Rewrite the Psot at @sot (from psotOverrunAt) to the bytes held from there + 1.
inline void clampPsot(uint8_t* b, size_t n, size_t sot) {
    if (!b || sot + 12 > n) return;
    const uint64_t held = (uint64_t)(n - sot) + 1;
    const uint32_t v = held > 0xFFFFFFFFull ? 0xFFFFFFFFu : (uint32_t)held;
    b[sot + 6] = (uint8_t)(v >> 24); b[sot + 7] = (uint8_t)(v >> 16);
    b[sot + 8] = (uint8_t)(v >> 8);  b[sot + 9] = (uint8_t)v;
}

}  // namespace j2c_guard
