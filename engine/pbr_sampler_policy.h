#pragma once

#include <cstdint>

/* glTF 2.0 core sampler state. Code zero is deliberately the renderer's
 * historical linear/trilinear/repeat state so every zero-initialized legacy
 * MaterialParams record remains byte-for-byte behavior compatible. Codes are
 * otherwise a bijection over the 2 x 6 x 3 x 3 legal effective tuples. */
struct PbrSamplerState {
    uint32_t magFilter;
    uint32_t minFilter;
    uint32_t wrapS;
    uint32_t wrapT;
};

static constexpr uint8_t PBR_SAMPLER_CODE_COUNT = 108;
static constexpr PbrSamplerState PBR_SAMPLER_DEFAULT = {
    9729u, 9987u, 10497u, 10497u
};

inline bool pbrSamplerStateEqual(const PbrSamplerState& a,
                                 const PbrSamplerState& b) noexcept {
    return a.magFilter == b.magFilter && a.minFilter == b.minFilter
        && a.wrapS == b.wrapS && a.wrapT == b.wrapT;
}

inline int pbrSamplerMagIndex(uint32_t value) noexcept {
    return value == 9728u ? 0 : value == 9729u ? 1 : -1;
}

inline int pbrSamplerMinIndex(uint32_t value) noexcept {
    switch (value) {
        case 9728u: return 0;
        case 9729u: return 1;
        case 9984u: return 2;
        case 9985u: return 3;
        case 9986u: return 4;
        case 9987u: return 5;
        default: return -1;
    }
}

inline int pbrSamplerWrapIndex(uint32_t value) noexcept {
    return value == 33071u ? 0 : value == 33648u ? 1
         : value == 10497u ? 2 : -1;
}

inline bool pbrSamplerEncode(const PbrSamplerState& state,
                             uint8_t& code) noexcept {
    const int mag = pbrSamplerMagIndex(state.magFilter);
    const int min = pbrSamplerMinIndex(state.minFilter);
    const int ws = pbrSamplerWrapIndex(state.wrapS);
    const int wt = pbrSamplerWrapIndex(state.wrapT);
    if (mag < 0 || min < 0 || ws < 0 || wt < 0) return false;
    const uint8_t lexical = static_cast<uint8_t>(
        (((mag * 6) + min) * 3 + ws) * 3 + wt);
    /* Swap lexical 0 and 107: lexical 107 is the historical default. */
    code = lexical == 107u ? 0u : lexical == 0u ? 107u : lexical;
    return true;
}

inline bool pbrSamplerDecode(uint8_t code,
                             PbrSamplerState& state) noexcept {
    if (code >= PBR_SAMPLER_CODE_COUNT) return false;
    uint8_t lexical = code == 0u ? 107u : code == 107u ? 0u : code;
    const uint8_t wt = lexical % 3u; lexical /= 3u;
    const uint8_t ws = lexical % 3u; lexical /= 3u;
    const uint8_t min = lexical % 6u; lexical /= 6u;
    const uint8_t mag = lexical;
    static constexpr uint32_t mags[2] = {9728u, 9729u};
    static constexpr uint32_t mins[6] = {
        9728u, 9729u, 9984u, 9985u, 9986u, 9987u
    };
    static constexpr uint32_t wraps[3] = {33071u, 33648u, 10497u};
    state = {mags[mag], mins[min], wraps[ws], wraps[wt]};
    return true;
}

inline bool pbrSamplerMinLinear(uint32_t minFilter) noexcept {
    return minFilter == 9729u || minFilter == 9985u || minFilter == 9987u;
}

inline bool pbrSamplerUsesMipmaps(uint32_t minFilter) noexcept {
    return minFilter >= 9984u && minFilter <= 9987u;
}

inline bool pbrSamplerMipLinear(uint32_t minFilter) noexcept {
    return minFilter == 9986u || minFilter == 9987u;
}
