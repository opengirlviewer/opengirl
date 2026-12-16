#include "pbr_sampler_policy.h"

#include <array>
#include <cstdio>

int main() {
    int checks = 0;
    int fails = 0;
    auto check = [&](bool condition, const char* name) {
        ++checks;
        if (!condition) {
            ++fails;
            std::fprintf(stderr, "[FAIL] %s\n", name);
        }
    };

    uint8_t defaultCode = 255;
    check(pbrSamplerEncode(PBR_SAMPLER_DEFAULT, defaultCode)
          && defaultCode == 0, "historical default is code zero");
    PbrSamplerState decodedDefault{};
    check(pbrSamplerDecode(0, decodedDefault)
          && pbrSamplerStateEqual(decodedDefault, PBR_SAMPLER_DEFAULT),
          "code zero decodes to historical default");

    static constexpr uint32_t mags[2] = {9728u, 9729u};
    static constexpr uint32_t mins[6] = {
        9728u, 9729u, 9984u, 9985u, 9986u, 9987u
    };
    static constexpr uint32_t wraps[3] = {33071u, 33648u, 10497u};
    std::array<bool, PBR_SAMPLER_CODE_COUNT> seen{};
    int rows = 0;
    for (uint32_t mag : mags) for (uint32_t min : mins)
    for (uint32_t ws : wraps) for (uint32_t wt : wraps) {
        const PbrSamplerState state{mag, min, ws, wt};
        uint8_t code = 255;
        check(pbrSamplerEncode(state, code), "legal tuple encodes");
        check(code < PBR_SAMPLER_CODE_COUNT && !seen[code],
              "legal tuple has unique code");
        if (code < PBR_SAMPLER_CODE_COUNT) seen[code] = true;
        PbrSamplerState decoded{};
        check(pbrSamplerDecode(code, decoded)
              && pbrSamplerStateEqual(decoded, state),
              "legal tuple round trips");
        ++rows;
    }
    for (bool present : seen) check(present, "all codes populated");

    uint8_t ignored = 0;
    check(!pbrSamplerEncode({12345u, 9987u, 10497u, 10497u}, ignored),
          "invalid mag filter rejects");
    check(!pbrSamplerEncode({9729u, 12345u, 10497u, 10497u}, ignored),
          "invalid min filter rejects");
    check(!pbrSamplerEncode({9729u, 9987u, 12345u, 10497u}, ignored),
          "invalid wrap rejects");
    PbrSamplerState invalidDecoded{};
    check(!pbrSamplerDecode(PBR_SAMPLER_CODE_COUNT, invalidDecoded),
          "out-of-range code rejects");

    /* Powered negative controls: collapsing mip variants or wrap modes cannot
     * preserve the registered 108-state cardinality. */
    std::array<bool, 2 * 2 * 3 * 3> mipAlias{};
    std::array<bool, 2 * 6> wrapAlias{};
    int mipUnique = 0, wrapUnique = 0;
    for (uint32_t mag : mags) for (uint32_t min : mins)
    for (uint32_t ws : wraps) for (uint32_t wt : wraps) {
        const int magI = pbrSamplerMagIndex(mag);
        const int minI = pbrSamplerMinLinear(min) ? 1 : 0;
        const int wsI = pbrSamplerWrapIndex(ws);
        const int wtI = pbrSamplerWrapIndex(wt);
        const int mipBad = (((magI * 2) + minI) * 3 + wsI) * 3 + wtI;
        if (!mipAlias[static_cast<size_t>(mipBad)]) {
            mipAlias[static_cast<size_t>(mipBad)] = true; ++mipUnique;
        }
        const int wrapBad = magI * 6 + pbrSamplerMinIndex(min);
        if (!wrapAlias[static_cast<size_t>(wrapBad)]) {
            wrapAlias[static_cast<size_t>(wrapBad)] = true; ++wrapUnique;
        }
    }
    check(mipUnique < rows, "mip-filter alias negative control fires");
    check(wrapUnique < rows, "wrap-mode alias negative control fires");

    std::printf("[PBR-G4SP] rows=%d checks=%d fails=%d\n", rows, checks, fails);
    return fails == 0 ? 0 : 1;
}
