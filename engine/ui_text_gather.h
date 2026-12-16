#pragma once
/* UI_TEXT_CONT gather (uiTextFull 127-B fix, 2026-12-04).
 *
 * UICommand_C.text is char[128]: 127 bytes + NUL is all one command carries. The
 * Haskell marshaller (UITypes.cmdsToRaws) sends any UI_TEXT / UI_COLOR_TEXT whose text
 * is over 127 bytes as a HEAD command (same opcode, same floats) followed by
 * UI_TEXT_CONT commands. Every slice is whole UTF-8 characters, so head + CONTs
 * concatenated = the original bytes. The UI_TEXT and UI_COLOR_TEXT cases call
 * UiTextGather::Gather, which joins them into one reused buffer, and draw ONE item.
 *
 * ORPHAN RULE: a UI_TEXT_CONT that no head consumed (nothing right before it, or it
 * follows any other command) is IGNORED -- never drawn, never read past its own slot.
 * It is only counted (orphans).
 *
 * CAP: one joined item is at most kCapBytes including the visible "..." marker. The
 * cut is on a slice edge, so it is on a whole character. Excess CONTs are consumed and
 * dropped (capHits counts the items that hit the cap). The marshaller already cuts at
 * the same cap, so from our own producer this fires only on a foreign stream.
 *
 * PIN_RENDER: runs inside the ImGui command loop on hs-render. The buffer is the
 * caller's (one function-static std::string): no per-frame allocation after warmup,
 * and frames with no CONT never touch it.
 *
 * Pure C++ (no ImGui): engine/tests/ui_text_cont_selftest.cpp runs it on the CPU.
 */
#include <cstddef>
#include <cstdint>
#include <cstring>
#include <string>
#include "renderer_c_api.h"

namespace UiTextGather {

constexpr size_t kCapBytes  = 65536;   /* = UITypes.uiTextGatherCap */
constexpr size_t kSlotBytes = sizeof(UICommand_C{}.text);

/* Counters for the kept [UITEXT-CONT] shutdown line (Envy 12-04: KEPT witness, no
 * per-frame print). Written only on hs-render. */
struct Stats {
    uint64_t heads    = 0;   /* text commands that had >= 1 CONT */
    uint64_t conts    = 0;   /* CONT commands consumed by a head */
    uint64_t orphans  = 0;   /* CONT commands with no head (ignored) */
    uint64_t capHits  = 0;   /* joined items cut at kCapBytes */
};
inline Stats& stats() { static Stats s; return s; }

/* Bytes in one slot: up to the NUL, never past the char[128]. */
inline size_t SlotLen(const char* t) {
    const void* z = std::memchr(t, 0, kSlotBytes);
    return z ? static_cast<size_t>(static_cast<const char*>(z) - t) : kSlotBytes;
}

/* Join cmds[head] and the UI_TEXT_CONT commands right after it into `out`.
 * Returns the index of the LAST command consumed: `head` itself when no CONT follows
 * (then `joined` = false, `out` is untouched, and the caller draws c.text as before).
 * The caller sets its loop index to the return value so the CONTs are not revisited. */
inline uint32_t Gather(const UICommand_C* cmds, uint32_t count, uint32_t head,
                       std::string& out, bool& joined, Stats& st = stats()) {
    uint32_t j = head + 1;
    if (j >= count || cmds[j].type != UI_TEXT_CONT) { joined = false; return head; }
    joined = true;
    st.heads++;
    out.clear();
    out.append(cmds[head].text, SlotLen(cmds[head].text));
    bool capped = false;
    for (; j < count && cmds[j].type == UI_TEXT_CONT; ++j) {
        st.conts++;
        if (capped) continue;
        const size_t n = SlotLen(cmds[j].text);
        if (out.size() + n > kCapBytes - 3) {
            capped = true;
            st.capHits++;
            out.append("...");
            continue;
        }
        out.append(cmds[j].text, n);
    }
    return j - 1;
}

/* One whole UTF-8 character forward from s (never past end). The hanging-outdent
 * path's "never stall on a too-narrow column" step uses it so a column narrower than
 * one glyph never splits a multi-byte character. */
inline const char* NextCharEnd(const char* s, const char* end) {
    if (s >= end) return end;
    const char* p = s + 1;
    while (p < end && (static_cast<unsigned char>(*p) & 0xC0u) == 0x80u) ++p;
    return p;
}

} /* namespace UiTextGather */
