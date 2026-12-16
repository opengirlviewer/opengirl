// ninja target ui-text-cont-cpp-selftest (cabal ui-text-cont-selftest is the Haskell half).
// CPU only (no ImGui, no Vulkan). uiTextFull 127-B fix, 2026-12-04: the UI_TEXT_CONT
// gather in ui_text_gather.h. The dispatch() loop below mirrors the two engine text
// cases (UI_TEXT / UI_COLOR_TEXT call Gather and move i; UI_TEXT_CONT reaching the
// switch is an orphan) with "draw" = record the item's bytes.
//   POS  : head + CONT slices of ASCII / multi-byte text (126..129 B edges, a char
//          straddling byte 127, 2/3/4-byte UTF-8) draw ONE item == the original bytes.
//   NEG  : the same stream on master's dispatch (no gather; CONT has no case) draws a
//          127-B item that is NOT the original; master's chunked rows draw N items.
//   (a)  : orphan CONTs (first command, after a non-text command, after a gap) are
//          ignored and counted; a slot with no NUL is read as 128 B, never past it.
//   (b)  : 600 x 127-B CONTs join to <= 64 KiB ending in "...", all CONTs consumed.
//   --bench : timing only (no checks): gather us/frame over 64 KiB of text per frame,
//          one item and 256 lines, 1000 frames. Default run (no args) is unchanged.
#include "../ui_text_gather.h"
#include <chrono>
#include <cstdio>
#include <cstring>
#include <string>
#include <vector>

static int g_fail = 0, g_pass = 0;
static void check(const char* name, bool ok) {
    std::printf("%s %s\n", ok ? "PASS" : "FAIL", name);
    if (ok) ++g_pass; else ++g_fail;
}

static UICommand_C cmd(uint32_t type, const std::string& bytes, float f0 = 0) {
    UICommand_C c{};
    c.type = type;
    c.f[0] = f0;
    std::memcpy(c.text, bytes.data(), bytes.size() < 127 ? bytes.size() : 127);
    return c;
}

// The Haskell marshaller's split (UITypes.utf8Slices): whole-character slices <= 127 B.
static void marshal(std::vector<UICommand_C>& out, uint32_t op, const std::string& s) {
    if (s.size() <= 127) { out.push_back(cmd(op, s)); return; }
    size_t pos = 0;
    bool head = true;
    while (pos < s.size()) {
        size_t cut = s.size() - pos < 127 ? s.size() - pos : 127;
        while (cut > 0 && pos + cut < s.size()
               && (static_cast<unsigned char>(s[pos + cut]) & 0xC0u) == 0x80u) --cut;
        out.push_back(cmd(head ? op : UI_TEXT_CONT, s.substr(pos, cut)));
        head = false;
        pos += cut;
    }
}

// Master's paragraph chunker, reduced to what matters here: N separate items.
static void marshalMasterRows(std::vector<UICommand_C>& out, uint32_t op, const std::string& s) {
    std::vector<UICommand_C> tmp;
    marshal(tmp, op, s);
    for (auto& c : tmp) { c.type = op; out.push_back(c); }
}

static std::vector<std::string> dispatch(const std::vector<UICommand_C>& v, bool gather,
                                         UiTextGather::Stats& st) {
    std::vector<std::string> items;
    std::string buf;
    const uint32_t n = static_cast<uint32_t>(v.size());
    for (uint32_t i = 0; i < n; i++) {
        const auto& c = v[i];
        switch (c.type) {
        case UI_TEXT:
        case UI_COLOR_TEXT: {
            bool joined = false;
            if (gather) i = UiTextGather::Gather(v.data(), n, i, buf, joined, st);
            items.emplace_back(joined ? buf : std::string(c.text, UiTextGather::SlotLen(c.text)));
            break;
        }
        case UI_TEXT_CONT:
            if (gather) st.orphans++;
            break;
        default:
            break;
        }
    }
    return items;
}

static std::string rep(const std::string& unit, size_t times) {
    std::string s;
    for (size_t k = 0; k < times; ++k) s += unit;
    return s;
}

// --bench (Envy 12-04 kit GLANCE): an upper bound on the gather's CPU cost per frame.
// The frame loop mirrors the engine's text cases: one static join buffer reused across
// frames (renderer_c_api.cpp s_text_join), Gather on every UI_TEXT head, the joined
// bytes consumed. "nogather" = the same stream read slot by slot (no join), so
// gather - nogather is what the join adds. Prints only; never part of the PASS count.
static volatile size_t g_sink = 0;
static double usSince(std::chrono::steady_clock::time_point t0) {
    return std::chrono::duration<double, std::micro>(std::chrono::steady_clock::now() - t0).count();
}
static void benchShape(const char* name, const std::vector<UICommand_C>& v, size_t textBytes, int frames) {
    const uint32_t n = static_cast<uint32_t>(v.size());
    UiTextGather::Stats st;
    std::string join;                                   // persists across frames (engine: static)
    double gSum = 0, gMax = 0, nSum = 0, nMax = 0;
    for (int f = -10; f < frames; ++f) {                // 10 warm-up frames, not counted
        if (f == 0) st = UiTextGather::Stats{};
        auto t0 = std::chrono::steady_clock::now();
        size_t acc = 0;
        for (uint32_t i = 0; i < n; i++) {
            if (v[i].type != UI_TEXT) continue;
            bool joined = false;
            i = UiTextGather::Gather(v.data(), n, i, join, joined, st);
            acc += joined ? join.size() + static_cast<unsigned char>(join[0])
                          : UiTextGather::SlotLen(v[i].text);
        }
        const double g = usSince(t0);
        g_sink = g_sink + acc;
        t0 = std::chrono::steady_clock::now();
        acc = 0;
        for (uint32_t i = 0; i < n; i++) acc += UiTextGather::SlotLen(v[i].text);
        const double ng = usSince(t0);
        g_sink = g_sink + acc;
        if (f < 0) continue;
        gSum += g; nSum += ng;
        if (g > gMax) gMax = g;
        if (ng > nMax) nMax = ng;
    }
    std::printf("UI_TEXT_CONT_BENCH shape=%s textBytes=%llu cmds=%u frames=%d gather_us_mean=%.2f gather_us_max=%.2f"
                " nogather_us_mean=%.2f nogather_us_max=%.2f heads=%llu conts=%llu capHits=%llu\n",
                name, (unsigned long long)textBytes, n, frames, gSum / frames, gMax, nSum / frames, nMax,
                (unsigned long long)st.heads, (unsigned long long)st.conts, (unsigned long long)st.capHits);
}
static int bench() {
    const int frames = 1000;
    const std::string e3 = "\xE6\x97\xA5";              // 3-byte UTF-8
    {   // one 64 KiB item (a long description open): 1 head + 519 CONT (126-B slices), just under the cap
        std::vector<UICommand_C> v;
        const std::string s = rep(e3, 21800);           // 65400 B < kCapBytes - 3
        marshal(v, UI_TEXT, s);
        benchShape("one_item_64KiB", v, s.size(), frames);
    }
    {   // 64 KiB as 256 lines of 255 B (a long chat history): 256 heads x 2 CONT
        std::vector<UICommand_C> v;
        const std::string line = rep(e3, 85);           // 255 B
        for (int k = 0; k < 256; ++k) marshal(v, UI_TEXT, line);
        benchShape("lines256_x_255B", v, line.size() * 256, frames);
    }
    std::printf("UI_TEXT_CONT_BENCH done sink=%llu\n", (unsigned long long)g_sink);
    return 0;
}

int main(int argc, char** argv) {
    if (argc > 1 && std::strcmp(argv[1], "--bench") == 0) return bench();
    // ---- POS: one item, exact bytes, at every edge ----
    const std::string e2 = "\xC3\xA9";              // é
    const std::string e3 = "\xE6\x97\xA5";          // 日
    const std::string e4 = "\xF0\x9F\x98\x80";      // 😀
    struct Case { const char* name; std::string s; };
    std::vector<Case> cases = {
        {"ascii_126", std::string(126, 'a')},
        {"ascii_127", std::string(127, 'b')},
        {"ascii_128", std::string(128, 'c')},
        {"ascii_129", std::string(129, 'd')},
        {"ascii_words_300", rep("word ", 60)},
        {"e2_straddles_127", std::string(126, 'x') + rep(e2, 40)},
        {"e3_straddles_127", std::string(125, 'x') + rep(e3, 40)},
        {"e4_straddles_127", std::string(124, 'x') + rep(e4, 40)},
        {"mixed_1000", rep("Grand charter " + e2 + e3 + e4 + " ", 40)},
        {"disk_notice_like_137", std::string(130, 'n') + "99967 "},
    };
    for (const auto& k : cases) {
        for (uint32_t op : {(uint32_t)UI_TEXT, (uint32_t)UI_COLOR_TEXT}) {
            std::vector<UICommand_C> v;
            v.push_back(cmd(UI_SAME_LINE, ""));
            marshal(v, op, k.s);
            v.push_back(cmd(UI_SEPARATOR, ""));
            UiTextGather::Stats st;
            auto items = dispatch(v, true, st);
            const size_t slices = v.size() - 2;
            const bool ok = items.size() == 1 && items[0] == k.s && st.orphans == 0
                            && st.conts == slices - 1 && st.heads == (slices > 1 ? 1u : 0u);
            char name[96];
            std::snprintf(name, sizeof name, "POS %s op=%u bytes=%zu slices=%zu", k.name, op,
                          k.s.size(), slices);
            check(name, ok);
        }
    }

    // ---- NEG master: no gather -> the CONT stream loses bytes; old rows -> N items ----
    {
        const std::string s = rep("Grand charter " + e3 + " ", 30);
        std::vector<UICommand_C> v;
        marshal(v, UI_TEXT, s);
        UiTextGather::Stats st;
        auto items = dispatch(v, false, st);
        check("NEG master_dispatch_cont_stream_is_lossy",
              items.size() == 1 && items[0] != s && items[0].size() <= 127);
        std::vector<UICommand_C> rows;
        marshalMasterRows(rows, UI_TEXT, s);
        UiTextGather::Stats st2;
        auto rowItems = dispatch(rows, true, st2);
        check("NEG master_rows_draw_N_items", rowItems.size() == rows.size() && rows.size() > 1);
    }

    // ---- (a) orphans: ignored, counted, never drawn ----
    {
        std::vector<UICommand_C> v;
        v.push_back(cmd(UI_TEXT_CONT, "ORPHAN0"));                 // first command
        v.push_back(cmd(UI_BUTTON, "btn"));
        v.push_back(cmd(UI_TEXT_CONT, "ORPHAN1"));                 // after a non-text command
        v.push_back(cmd(UI_TEXT, "head"));
        v.push_back(cmd(UI_TEXT_CONT, "+tail"));
        v.push_back(cmd(UI_SAME_LINE, ""));
        v.push_back(cmd(UI_TEXT_CONT, "ORPHAN2"));                 // after a gap
        UiTextGather::Stats st;
        auto items = dispatch(v, true, st);
        bool noGarbage = true;
        for (auto& it : items) noGarbage = noGarbage && it.find("ORPHAN") == std::string::npos;
        check("ORPHAN ignored_not_drawn",
              items.size() == 1 && items[0] == "head+tail" && noGarbage);
        check("ORPHAN counted", st.orphans == 3 && st.conts == 1 && st.heads == 1);

        UICommand_C full{};                                        // no NUL in the slot
        full.type = UI_TEXT_CONT;
        std::memset(full.text, 'z', sizeof full.text);
        std::vector<UICommand_C> w;
        w.push_back(cmd(UI_TEXT, "h"));
        w.push_back(full);
        UiTextGather::Stats st2;
        auto items2 = dispatch(w, true, st2);
        check("ORPHAN slot_without_nul_reads_128_only",
              items2.size() == 1 && items2[0].size() == 1 + 128);
        check("ORPHAN cont_last_in_buffer", st2.conts == 1 && st2.orphans == 0);
    }

    // ---- (b) cap: 64 KiB with a visible "..." ----
    {
        std::vector<UICommand_C> v;
        v.push_back(cmd(UI_TEXT, std::string(127, 'H')));
        for (int k = 0; k < 600; ++k) v.push_back(cmd(UI_TEXT_CONT, std::string(127, 'c')));
        v.push_back(cmd(UI_TEXT, "after"));
        UiTextGather::Stats st;
        auto items = dispatch(v, true, st);
        const bool ok = items.size() == 2 && items[0].size() <= UiTextGather::kCapBytes
                        && items[0].size() > UiTextGather::kCapBytes - 3 - 127
                        && items[0].compare(items[0].size() - 3, 3, "...") == 0
                        && items[1] == "after";
        check("CAP joined_le_64KiB_ends_with_ellipsis", ok);
        check("CAP all_conts_consumed_one_hit",
              st.conts == 600 && st.capHits == 1 && st.orphans == 0);
        std::string reuse;                                          // buffer reuse
        bool j1 = false, j2 = false;
        UiTextGather::Stats st3;
        UiTextGather::Gather(v.data(), (uint32_t)v.size(), 0, reuse, j1, st3);
        const size_t cap1 = reuse.capacity();
        UiTextGather::Gather(v.data(), (uint32_t)v.size(), 0, reuse, j2, st3);
        check("CAP buffer_reused_no_regrow", j1 && j2 && reuse.capacity() == cap1);
    }

    // ---- hang path step: never splits a multi-byte character ----
    {
        const std::string s = "a" + e2 + e3 + e4;
        const char* b = s.data();
        const char* end = b + s.size();
        const char* p1 = UiTextGather::NextCharEnd(b, end);
        const char* p2 = UiTextGather::NextCharEnd(p1, end);
        const char* p3 = UiTextGather::NextCharEnd(p2, end);
        const char* p4 = UiTextGather::NextCharEnd(p3, end);
        check("NEXTCHAR whole_chars", p1 == b + 1 && p2 == b + 3 && p3 == b + 6 && p4 == b + 10
                                      && UiTextGather::NextCharEnd(end, end) == end);
        const std::string cut = "\xF0\x9F";                        // truncated sequence
        check("NEXTCHAR never_past_end",
              UiTextGather::NextCharEnd(cut.data(), cut.data() + 2) == cut.data() + 2);
    }

    std::printf("UI_TEXT_CONT_SELFTEST %s pass=%d fail=%d\n", g_fail ? "FAIL" : "PASS", g_pass, g_fail);
    return g_fail ? 1 : 0;
}
