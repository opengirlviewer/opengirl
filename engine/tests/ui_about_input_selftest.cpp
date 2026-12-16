// Profile About input buffer (lane-ALPHA 2026-10-26): FREE, CPU-only, no ImGui.
// Until 10-26 every input field, the About box (widget 4219) included, was 256 bytes, so an About
// over 255 bytes could not be put in the box and stayed read-only (shots9 10-26: the server stored
// and returned a 300-byte About whole). cap = kAboutBytes - 1 = the server's About cap (measured 10-26).
//   A1  an About of 300 bytes, of 400, and of exactly cap goes into the box (renderer_set_input_buf)
//       and reads back whole;
//   A2  Enter's copy (g_last_input_text, kLastTextBytes) keeps all of it;
//   A3  the capacity handed to ImGui is cap + 1 (typing: ui_about_typing_selftest);
//   A4  anything longer is cut at cap bytes and NUL-terminated, never past the buffer;
//   P   PER-WIDGET: every other widget id keeps 256 bytes, none aliases the About, and every id
//       without its own storage keeps legacy[id % 16] (restated 12-06; must FAIL on OldBuffers).
// NEGCTL: the layout until 10-26 (About in a shared 256-byte slot, strncpy 255, 256-byte Enter
// copy) must FAIL A1-A3.
#include "../ui_input_buffers.h"
#include <cstdio>
#include <cstring>
#include <string>

static constexpr size_t kCap = UiInputs::kAboutBytes - 1;

// The input buffers until 10-26, as they were (ui_input_buffers.h + renderer_set_input_buf).
struct OldBuffers {
 char legacy[16][256]{};
 char people[256]{};
 char broadcast[8][256]{};
 char* get(uint32_t widget){if(widget>=35540&&widget<=35547)return broadcast[widget-35540];return widget==31011?people:legacy[widget%16];}
 static uint32_t capacity(uint32_t){return 256;}
 void set(uint32_t widget,const char* text){std::strncpy(get(widget),text,255);get(widget)[255]='\0';}
};
struct NewModel { using B = UiInputs::Buffers; static constexpr uint32_t lastBytes = UiInputs::kLastTextBytes; };
struct OldModel { using B = OldBuffers; static constexpr uint32_t lastBytes = 256; };

static bool quiet = false;
static int check(bool ok, const char* what) {
 if (!ok && !quiet) std::fprintf(stderr, "  FAIL %s\n", what);
 return ok ? 0 : 1;
}

// UTF-8 About of exactly n bytes: words, a newline, 2/3/4-byte characters, ASCII to fill.
static std::string about(size_t n) {
 const std::string piece = "Blues all night \xC3\xA9\xE2\x82\xAC\xF0\x9F\x8E\xB5\n";
 std::string s;
 while (s.size() + piece.size() <= n) s += piece;
 while (s.size() < n) s += 'x';
 return s;
}

template <class M> static int aboutChecks() {
 typename M::B b;
 int f = 0;
 for (size_t n : {size_t(300), size_t(400), kCap}) {       // 300 = the shots9 measured About
  const std::string a = about(n);
  b.set(4219, a.c_str());
  f += check(std::string(b.get(4219)) == a, "A1 About in the box whole");
  char last[M::lastBytes];
  std::strncpy(last, b.get(4219), sizeof(last) - 1); last[sizeof(last) - 1] = '\0';   // Enter's copy
  f += check(std::string(last) == a, "A2 Enter copy keeps the About whole");
 }
 f += check(M::B::capacity(4219) == kCap + 1, "A3 the box is handed cap + 1 bytes");
 return f;
}

// Ids with their own storage in ui_input_buffers.h; every other id keeps legacy[id % 16].
static bool ownStorage(uint32_t id) {
 return id == 4219 || (id >= 35540 && id <= 35547) || (id >= 1100 && id < 1200) || id == 18010 || id == 31011
     || id == 32002 || UiInputs::filterBoxIndex(id) >= 0 || UiInputs::sendBoxIndex(id) >= 0;
}
static int pOldFails = 0;
template <class B> static int perWidget() {
 B* b = new B();
 int bad = 0;
 for (uint32_t id = 0; id < 70000; ++id) {
  if (id == 4219) continue;
  if (B::capacity(id) != 256) ++bad;
  if (b->get(id) == b->get(4219)) ++bad;
  if (!ownStorage(id) && b->get(id) != b->legacy[id % 16]) ++bad;
 }
 delete b;
 return bad;
}

int main() {
 int f = aboutChecks<NewModel>();
 f += check(UiInputs::kLastTextBytes >= UiInputs::kAboutBytes, "A2 Enter copy at least as large as the About box");
 // A4: longer input is cut at the box, NUL-terminated, and never writes past it.
 {
  struct Guarded { UiInputs::Buffers b; unsigned char canary[64]; } g;
  std::memset(g.canary, 0x5A, sizeof(g.canary));
  const std::string big = about(2000);
  g.b.set(4219, big.c_str());
  f += check(std::strlen(g.b.get(4219)) == kCap && big.compare(0, kCap, g.b.get(4219)) == 0, "A4 cut at cap bytes");
  bool canary = true;
  for (unsigned char c : g.canary) canary = canary && c == 0x5A;
  f += check(canary && g.b.get(31011)[0] == 0 && g.b.get(11)[0] == 0, "A4 nothing written past the About");
 }
 // P: per-widget, not every widget. Restated 12-06 (INVSEARCH, lane-DEVFIX): the 10-26 form compared
 // every id with the frozen 10-26 layout and the struct size, which went stale when IM (A1), outfit (F2),
 // map (A2) and the search boxes got their own storage. P now: every other id holds 256 bytes and does not
 // alias the About; every id without its own storage keeps legacy[id % 16]. P must FAIL on OldBuffers,
 // where the About sits in legacy[11].
 {
  const int bad = perWidget<UiInputs::Buffers>();
  f += check(bad == 0, "P other widgets: 256 bytes, legacy storage unless their own, no alias of the About");
  pOldFails = perWidget<OldBuffers>();
  f += check(pOldFails > 0, "P NEGCTL the About in a shared slot must fail P");
  UiInputs::Buffers b;
  const std::string chat = about(300);
  b.set(1107, chat.c_str());
  f += check(std::strlen(b.get(1107)) == 255, "P a 256-byte field still holds 255");
  f += check(b.get(4219)[0] == 0, "P a chat set leaves the About alone");
 }
 // NEGCTL: the old 256-byte buffer must fail A1-A3.
 quiet = true;
 const int oldFails = aboutChecks<OldModel>();
 quiet = false;
 f += check(oldFails > 0, "NEGCTL the old 256-byte buffer must fail");
 if (f) { std::fprintf(stderr, "ABOUT_INPUT_FAIL failures=%d\n", f); return 1; }
 std::printf("ABOUT_INPUT_PASS about=%zu bytes whole (set, Enter copy), box %u bytes, others 256, no alias; "
             "NEGCTL old256 failures=%d, P on the About-aliased layout failures=%d\n",
             kCap, UiInputs::kAboutBytes, oldFails, pOldFails);
 return 0;
}
