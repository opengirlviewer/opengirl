// Profile About box TYPING (lane-ALPHA 2026-10-26): CPU-only, the real ImGui InputTextMultiline (no Vulkan,
// no window). The About box is UI_INPUT_TEXT's auto-grow multiline on Buffers::get(4219), given
// Buffers::capacity(4219) = kAboutBytes = the server's About cap + the NUL. cap = kAboutBytes - 1.
//   T1  cap-2 bytes in the box: a typed 3-byte char (U+20AC) that would cross the cap is refused (nothing
//       inserted, never half a char); a 2-byte char (U+00E9) fills it to exactly the cap; one more ASCII
//       byte is refused.
//   T2  cap-1 bytes: a 2-byte char is refused; one ASCII byte fills it to the cap.
//   U   every state is valid UTF-8, NUL-terminated inside the buffer, and the box was active for each key.
// NEGCTL: the same typing on the 256-byte box until 10-26 must fail T1/T2 (it never holds cap bytes).
#include "../ui_input_buffers.h"
#include "imgui.h"
#include <cstdio>
#include <cstring>
#include <vector>

static bool validUtf8(const unsigned char* s, size_t n) {
 for (size_t i = 0; i < n;) {
  const unsigned char c = s[i];
  const size_t len = c < 0x80 ? 1 : (c >> 5) == 6 ? 2 : (c >> 4) == 14 ? 3 : (c >> 3) == 30 ? 4 : 0;
  if (len == 0 || i + len > n) return false;
  for (size_t k = 1; k < len; ++k) if ((s[i + k] & 0xC0) != 0x80) return false;
  i += len;
 }
 return true;
}

// Prefill `prefill` ASCII bytes (clamped to what the box holds), focus the box, type `keys` one per frame;
// returns the byte length after each key. `ok` stays true only if every state is valid + terminated + active.
static std::vector<size_t> typeInto(char* buf, unsigned capacity, size_t prefill, const std::vector<unsigned>& keys, bool& ok) {
 ImGui::CreateContext();
 ImGuiIO& io = ImGui::GetIO();
 io.DisplaySize = ImVec2(1280, 800); io.DeltaTime = 1.f / 60;
 io.IniFilename = nullptr; io.LogFilename = nullptr; io.BackendFlags |= ImGuiBackendFlags_RendererHasTextures;
 io.Fonts->AddFontDefault();
 std::memset(buf, 0, capacity);
 std::memset(buf, 'a', prefill < capacity ? prefill : capacity - 1);
 const ImGuiInputTextFlags flags = ImGuiInputTextFlags_EnterReturnsTrue | ImGuiInputTextFlags_CtrlEnterForNewLine
                                 | ImGuiInputTextFlags_WordWrap;   // the production About box's flags
 std::vector<size_t> lens;
 const int first = 4;
 for (int f = 0; f < first + int(keys.size()) * 2 + 1; ++f) {
  const bool keyFrame = f >= first && (f - first) % 2 == 0 && size_t((f - first) / 2) < keys.size();
  if (keyFrame) io.AddInputCharacter(keys[(f - first) / 2]);
  ImGui::NewFrame();
  ImGui::SetNextWindowPos(ImVec2(0, 0)); ImGui::SetNextWindowSize(ImVec2(900, 600));
  ImGui::Begin("##about-typing", nullptr, ImGuiWindowFlags_NoSavedSettings);
  if (f == 1) ImGui::SetKeyboardFocusHere();
  ImGui::InputTextMultiline("##input_4219", buf, capacity, ImVec2(800, 400), flags);
  const bool active = ImGui::IsItemActive();
  ImGui::End();
  ImGui::Render();
  if (keyFrame) {
   const unsigned char* u = reinterpret_cast<const unsigned char*>(buf);
   const void* nul = std::memchr(buf, 0, capacity);
   const size_t n = nul ? size_t(static_cast<const char*>(nul) - buf) : capacity;
   ok = ok && active && nul && validUtf8(u, n);
   lens.push_back(n);
  }
 }
 ImGui::DestroyContext();
 return lens;
}

static int run(char* buf, unsigned capacity, unsigned cap, bool quiet) {
 int f = 0; bool ok = true;
 const std::vector<size_t> t1 = typeInto(buf, capacity, cap - 2, {0x20AC, 0x00E9, 'x'}, ok);
 const std::vector<size_t> t2 = typeInto(buf, capacity, cap - 1, {0x00E9, 'x'}, ok);
 auto fail = [&](bool bad, const char* what) { if (bad) { ++f; if (!quiet) std::fprintf(stderr, "  FAIL %s\n", what); } };
 fail(t1 != std::vector<size_t>{cap - 2, cap, cap}, "T1 3-byte char refused at cap-2, 2-byte fills to cap, then full");
 fail(t2 != std::vector<size_t>{cap - 1, cap}, "T2 2-byte char refused at cap-1, ASCII fills to cap");
 fail(!ok, "U valid UTF-8, NUL inside the buffer, box active for every key");
 if (!quiet) std::fprintf(stderr, "  lens T1=%zu,%zu,%zu T2=%zu,%zu (capacity %u)\n", t1[0], t1[1], t1[2], t2[0], t2[1], capacity);
 return f;
}

int main() {
 const unsigned cap = UiInputs::kAboutBytes - 1;
 UiInputs::Buffers b;
 int f = 0;
 if (UiInputs::Buffers::capacity(4219) != UiInputs::kAboutBytes) { std::fprintf(stderr, "  FAIL capacity(4219)\n"); ++f; }
 f += run(b.get(4219), UiInputs::Buffers::capacity(4219), cap, false);
 static char old256[256];   // the box until 10-26
 const int negFails = run(old256, 256, cap, true);
 if (negFails == 0) { std::fprintf(stderr, "  FAIL NEGCTL the old 256-byte box must fail\n"); ++f; }
 if (f) { std::fprintf(stderr, "ABOUT_TYPING_FAIL failures=%d\n", f); return 1; }
 std::printf("ABOUT_TYPING_PASS cap=%u: a 3-byte char that would cross the cap is refused, a 2-byte one fills it, "
             "then nothing more; NEGCTL old256 failures=%d\n", cap, negFails);
 return 0;
}
