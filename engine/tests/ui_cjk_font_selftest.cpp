// ninja target ui-cjk-font-cpp-selftest. CPU only (no ImGui, no Vulkan). CJK card, 2026-12-04: the CJK UI-font pick
// and glyph filter in cjk_font_pick.h, which overlay_system.cpp's font setup consumes.
//   pick  : no CJK font present -> empty pick (= today's sources); both -> [msyh, malgun]; one -> that one;
//           OPENGIRL_UI_CJK=0 -> empty even with both present (the NEG arm); unset / "1" / "" -> on.
//   ranges: keep + exclude tables ascending, pairs lo <= hi, zero-ended; exclude fits ImGui's 64-value cap;
//           exclude is the exact complement of keep over U+0001..U+10FFFF (every codepoint walked);
//           served: U+4E00 / U+3042 / U+AC00 yes, U+0041 / U+0416 / U+20AC / U+1F600 no.
//   header: TrueType / 'true' / 'OTTO' face 0 only; 'ttcf' face < numFonts; garbage and short data refused.
//   --sysfonts : also pick from the real %WINDIR%/Fonts and check each picked file's header + face (prints bytes).
#include "../opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "../cjk_font_pick.h"
#include <cstdio>
#include <cstdlib>
#include <set>
#include <string>
#include <vector>

static int g_fail = 0, g_pass = 0;
static void check(const char* name, bool ok) {
    std::printf("%s %s\n", ok ? "PASS" : "FAIL", name);
    if (ok) ++g_pass; else ++g_fail;
}

static std::vector<int> pickFrom(const std::set<std::string>& present, const char* env) {
    return CjkFont::pickIfEnabled(env, [&](const char* f) { return present.count(f) != 0; });
}

static bool tableOk(const uint32_t* r, int countWithZero) {
    if (countWithZero < 1 || r[countWithZero - 1] != 0 || (countWithZero - 1) % 2 != 0) return false;
    uint32_t prevHi = 0;
    for (int i = 0; i + 1 < countWithZero; i += 2) {
        if (r[i] == 0 || r[i] > r[i + 1]) return false;
        if (i > 0 && r[i] <= prevHi) return false;
        prevHi = r[i + 1];
    }
    return true;
}

static std::vector<unsigned char> hdr(uint32_t tag, uint32_t numFonts) {
    std::vector<unsigned char> v(16, 0);
    for (int k = 0; k < 4; ++k) v[k] = (unsigned char)(tag >> (24 - 8 * k));
    for (int k = 0; k < 4; ++k) v[8 + k] = (unsigned char)(numFonts >> (24 - 8 * k));
    return v;
}

int main(int argc, char** argv) {
    using namespace CjkFont;
    const std::vector<int> none, msyhOnly{0}, malgunOnly{1}, both{0, 1};
    check("pick: no CJK font -> empty (today)", pickFrom({}, nullptr) == none);
    check("pick: only unrelated fonts -> empty", pickFrom({"segoeui.ttf", "seguiemj.ttf"}, nullptr) == none);
    check("pick: both -> [msyh, malgun]", pickFrom({"malgun.ttf", "msyh.ttc"}, nullptr) == both);
    check("pick: msyh only -> [msyh]", pickFrom({"msyh.ttc"}, nullptr) == msyhOnly);
    check("pick: malgun only -> [malgun]", pickFrom({"malgun.ttf"}, nullptr) == malgunOnly);
    check("pick: OPENGIRL_UI_CJK=0 + both -> empty (NEG arm)", pickFrom({"msyh.ttc", "malgun.ttf"}, "0") == none);
    check("pick: OPENGIRL_UI_CJK=1 -> on", pickFrom({"msyh.ttc", "malgun.ttf"}, "1") == both);
    check("pick: OPENGIRL_UI_CJK empty -> on", pickFrom({"msyh.ttc", "malgun.ttf"}, "") == both);
    check("candidates: msyh=cjk face 0, malgun=hangul face 0",
          kCandidateCount == 2 && std::string(kCandidates[0].file) == "msyh.ttc" &&
          std::string(kCandidates[0].role) == "cjk" && kCandidates[0].faceIndex == 0 &&
          std::string(kCandidates[1].file) == "malgun.ttf" && std::string(kCandidates[1].role) == "hangul");

    check("keep table: ascending pairs, zero-ended",
          tableOk(kKeepRanges, (int)(sizeof(kKeepRanges) / sizeof(kKeepRanges[0]))));
    check("exclude table: ascending pairs, zero-ended", tableOk(kExcludeRanges, kExcludeCount));
    check("exclude table: <= 64 values (ImGui cap)", kExcludeCount - 1 <= 64);
    unsigned long mismatches = 0, servedCount = 0;
    for (uint32_t c = 1; c <= 0x10FFFFu; ++c) {
        const bool s = served(c);
        if (s != inRanges(kKeepRanges, c)) ++mismatches;
        if (s) ++servedCount;
    }
    std::printf("INFO served codepoints=%lu mismatches=%lu\n", servedCount, mismatches);
    check("exclude == complement of keep over U+0001..U+10FFFF", mismatches == 0);
    check("served U+4E00 (Han)", served(0x4E00));
    check("served U+3042 (Hiragana a)", served(0x3042));
    check("served U+AC00 (Hangul ga)", served(0xAC00));
    check("not served U+0041 (Latin A)", !served(0x41));
    check("not served U+0416 (Cyrillic Zhe)", !served(0x416));
    check("not served U+20AC (euro)", !served(0x20AC));
    check("not served U+1F600 (emoji)", !served(0x1F600));
    check("not served U+10FFFF (last)", !served(0x10FFFF));

    const auto ttf = hdr(0x00010000u, 0), tru = hdr(0x74727565u, 0), otto = hdr(0x4F54544Fu, 0);
    const auto ttc2 = hdr(0x74746366u, 2), junk = hdr(0x12345678u, 0);
    check("header: TrueType face 0 ok, face 1 refused", headerOk(ttf.data(), ttf.size(), 0) && !headerOk(ttf.data(), ttf.size(), 1));
    check("header: 'true' + 'OTTO' face 0 ok", headerOk(tru.data(), tru.size(), 0) && headerOk(otto.data(), otto.size(), 0));
    check("header: ttcf numFonts=2 face 0/1 ok, face 2 refused",
          headerOk(ttc2.data(), ttc2.size(), 0) && headerOk(ttc2.data(), ttc2.size(), 1) && !headerOk(ttc2.data(), ttc2.size(), 2));
    check("header: garbage / short / null refused",
          !headerOk(junk.data(), junk.size(), 0) && !headerOk(ttf.data(), 11, 0) && !headerOk(nullptr, 100, 0));

    if (argc > 1 && std::string(argv[1]) == "--sysfonts") {
        const char* windir = og_getenv("WINDIR");
        const std::string dir = std::string(windir ? windir : "C:/Windows") + "/Fonts/";
        const std::vector<int> real = pick([&](const char* f) {
            FILE* fp = std::fopen((dir + f).c_str(), "rb");
            if (!fp) return false;
            std::fclose(fp);
            return true;
        });
        std::printf("INFO sysfonts dir=%s picked=%zu\n", dir.c_str(), real.size());
        for (int idx : real) {
            const std::string path = dir + kCandidates[idx].file;
            std::vector<unsigned char> bytes;
            if (FILE* fp = std::fopen(path.c_str(), "rb")) {
                unsigned char buf[65536];
                size_t n;
                while ((n = std::fread(buf, 1, sizeof buf, fp)) > 0) bytes.insert(bytes.end(), buf, buf + n);
                std::fclose(fp);
            }
            std::printf("INFO %s=%s bytes=%zu\n", kCandidates[idx].role, path.c_str(), bytes.size());
            check((std::string("sysfonts: header + face ok ") + kCandidates[idx].file).c_str(),
                  headerOk(bytes.data(), bytes.size(), kCandidates[idx].faceIndex));
        }
    }

    std::printf("%s: %d passed, %d failed\n", g_fail ? "FAIL" : "PASS", g_pass, g_fail);
    return g_fail ? 1 : 0;
}
