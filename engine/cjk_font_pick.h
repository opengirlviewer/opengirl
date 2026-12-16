// cjk_font_pick.h - CJK UI-font fallbacks: which system fonts merge, and which codepoints they may serve.
// lane-DEVTOOLS 2026-12-04 (CJK card). Pure: no ImGui, no file I/O. overlay_system.cpp passes a file-exists test
// and the font bytes; the CPU selftest ui-cjk-font-cpp-selftest (tests/ui_cjk_font_selftest.cpp) drives it with
// fake file sets and fake headers.
//
// We ship NO font file: the user's own Windows fonts are read at run time (licensing). Merge order, after emoji and
// symbol (a merged source only supplies codepoints the sources before it lack):
//   msyh.ttc   Microsoft YaHei, face 0: Han ideographs + kana + CJK punctuation. It draws Simplified-Chinese glyph
//              forms, so Japanese text shows Chinese-style kanji (Han unification): a known beta limit; the later fix
//              is to pick the Han font by the system locale.
//   malgun.ttf Malgun Gothic: Hangul.
// An absent file is skipped. No file found (or OPENGIRL_UI_CJK=0) = today's sources exactly.
#pragma once
#include <cstddef>
#include <cstdint>
#include <cstring>
#include <vector>

namespace CjkFont {

struct Candidate {
    const char* file;    // under %WINDIR%/Fonts/
    const char* role;    // the [UI-font] line's key: cjk=..., hangul=...
    unsigned faceIndex;  // face inside a .ttc collection (ImFontConfig::FontNo)
};
static constexpr Candidate kCandidates[] = {
    { "msyh.ttc",   "cjk",    0 },
    { "malgun.ttf", "hangul", 0 },
};
static constexpr int kCandidateCount = (int)(sizeof(kCandidates) / sizeof(kCandidates[0]));

// Default ON; OPENGIRL_UI_CJK=0 (exactly "0") is the opt-out. Unset or any other value = on.
inline bool enabled(const char* envValue) {
    return !(envValue && std::strcmp(envValue, "0") == 0);
}

// Indices into kCandidates of the files that exist, in merge order. exists(file) gets the bare file name.
template <class Exists>
inline std::vector<int> pick(Exists exists) {
    std::vector<int> out;
    for (int i = 0; i < kCandidateCount; ++i)
        if (exists(kCandidates[i].file)) out.push_back(i);
    return out;
}

// pick() behind the opt-out: disabled = empty pick = today's sources.
template <class Exists>
inline std::vector<int> pickIfEnabled(const char* envValue, Exists exists) {
    return enabled(envValue) ? pick(exists) : std::vector<int>();
}

// The codepoints a CJK source SERVES: inclusive pairs, ascending, zero-ended.
static constexpr uint32_t kKeepRanges[] = {
    0x1100, 0x11FF,  // Hangul Jamo
    0x3000, 0x30FF,  // CJK symbols + punctuation, Hiragana, Katakana
    0x3130, 0x318F,  // Hangul Compatibility Jamo
    0x3400, 0x4DBF,  // CJK Unified Ideographs Extension A
    0x4E00, 0x9FFF,  // CJK Unified Ideographs
    0xAC00, 0xD7AF,  // Hangul Syllables
    0xFF00, 0xFFEF,  // Halfwidth + Fullwidth Forms
    0
};

// The same set as ImGui needs it. ImGui 1.92.7 on the dynamic atlas does NOT filter by ImFontConfig::GlyphRanges (only
// the legacy preload reads it); its per-glyph source filter is GlyphExcludeRanges (a codepoint inside any pair is not
// loaded from that source; at most 64 values; copied by AddFont). So a CJK source excludes the COMPLEMENT of
// kKeepRanges over U+0001..U+10FFFF: it never takes over a Latin / Cyrillic / symbol codepoint that the sources before
// it lack today. The first pair starts at 1 because a 0 ends the list.
static constexpr uint32_t kExcludeRanges[] = {
    0x0001, 0x10FF,
    0x1200, 0x2FFF,
    0x3100, 0x312F,
    0x3190, 0x33FF,
    0x4DC0, 0x4DFF,
    0xA000, 0xABFF,
    0xD7B0, 0xFEFF,
    0xFFF0, 0x10FFFF,
    0
};
static constexpr int kExcludeCount = (int)(sizeof(kExcludeRanges) / sizeof(kExcludeRanges[0]));  // with the 0
static_assert(kExcludeCount - 1 <= 64, "ImGui GlyphExcludeRanges holds at most 64 values");
static_assert((kExcludeCount - 1) % 2 == 0, "GlyphExcludeRanges = pairs");

inline bool inRanges(const uint32_t* ranges, uint32_t c) {
    for (; ranges[0] != 0; ranges += 2)
        if (c >= ranges[0] && c <= ranges[1]) return true;
    return false;
}

// Mirrors ImGui's per-source accept test (imgui_draw.cpp ImFontAtlasBuildAcceptCodepointForSource): a CJK source may
// load codepoint c iff c is in no exclude pair.
inline bool served(uint32_t c) { return !inRanges(kExcludeRanges, c); }

static inline uint32_t be32(const unsigned char* p) {
    return ((uint32_t)p[0] << 24) | ((uint32_t)p[1] << 16) | ((uint32_t)p[2] << 8) | (uint32_t)p[3];
}

// A font file ImGui's stb_truetype loader can open at faceIndex: TrueType (00 01 00 00 or 'true') and OpenType
// ('OTTO') hold one face; a collection ('ttcf') holds numFonts (big-endian u32 at byte 8). Checked before AddFont,
// because stb's bad-face path is an assert, not a soft failure.
inline bool headerOk(const unsigned char* d, size_t n, unsigned faceIndex) {
    if (!d || n < 12) return false;
    const uint32_t tag = be32(d);
    if (tag == 0x00010000u || tag == 0x74727565u /*true*/ || tag == 0x4F54544Fu /*OTTO*/) return faceIndex == 0;
    if (tag == 0x74746366u /*ttcf*/) return faceIndex < be32(d + 8);
    return false;
}

}  // namespace CjkFont
