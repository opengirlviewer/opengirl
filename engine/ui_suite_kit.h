#pragma once
/* [SUITE] OpenSuite window ops (2026-12-13, lane-GUI; MENU_SPEC_r1 rules 1-21).
 *
 * Haskell (Viewer.Suite.Render) decides every rect, word, greyed / pressed / live state and the theme;
 * this file only DRAWS them in the theme's colours. Colour table = our own design table
 * (lanesuite mockup/make_mockup_theme.py + the r16 mockup pages). Payload contract: the KitSuite*
 * comment in Viewer.UITypes. Op order = UiKit::Op from KitSuiteBegin (static_assert in ui_components.h).
 *
 * PIN_RENDER: called from UiKit::Context::dispatch inside the ImGui command loop on hs-render.
 * Draw-list + ImGui items only; no allocation per frame.
 */
#include "vendor/imgui/imgui.h"
#include "vendor/imgui/imgui_internal.h"
#include "renderer_c_api.h"
#include "ui_pick_theme.h"
#include <cfloat>
#include <cmath>
#include <cstdint>
#include <cstring>

namespace UiSuite {

// The number of a picture (rendererTextureToImGuiId) is its texture handle, not a descriptor set (ui_pictures.h): this turns
// it into the set to draw with, 0 = draw no picture this frame. renderer_c_api.cpp sets it; the small tests have no engine.
inline uint64_t (*PictureSet)(uint64_t) = nullptr;

enum SuiteOp { Begin, End, Plate, Ink, InkPop, Button, Tile, CardIcon, Switch, Mark, ThemePicker, Persona,
               Caption, Toast, More, OpCount };

struct Theme {
 unsigned text, muted, section, title, card, cardline, bigline, grey, greyline, pillbg, pilltx, icbg, ictx,
          liveicbg, liveictx;
 unsigned hdr; float hdrA; unsigned line;
 unsigned btn, top, bot, edge, btntx, trim, hover; float hl;
 unsigned on, ontop, onedge, off, offedge, knob, chiptx, dot, swring; float swringA;
 unsigned bgTop, bgBot, glyph, spark, mark;
 unsigned shadow; float shadowA; unsigned shadow2; float shadow2A;
 unsigned tsbg, tstx, tsol; float tsolA;
};
// Indexed by the engine theme (UiPick::theme): 0 pastel, 1 cottage, 2 goth.
inline constexpr Theme themes[3] = {
 {0x3B2340,0x6E5472,0x6E5472,0xB83D7E,0xFFFFFF,0xF0DCEB,0xF5C9DF,0xFCF8FD,0xE6D3E8,0xFCE7F2,0x7A3A66,0xF6EEF9,0x8C6A90,
  0xFCE1EE,0xB83D7E,
  0xFFFFFF,.72f,0xEBD3EA,
  0xF6DCE8,0xFBECF3,0xEDC8DA,0xCF9AB4,0x8A2353,0xD690AF,0xF1CFE0,.60f,   // buttons: blush, rose titles (pick B, 12-14)
  0xB83D7E,0xC95A92,0x8E2C60,0xD9CBDD,0xBFAEC4,0xFFFFFF,0xFFFFFF,0xB83D7E,0xFFFFFF,.75f,
  0xEFE3FA,0xFCE7F2,0x8A2353,0xD05C9B,0xD05C9B,
  0xD05C9B,.28f,0x965A8C,.07f,
  0xCBD5E5,0x212023,0xD690AF,1.f},
 {0x3E3222,0x6B5A40,0x5F7048,0xA5532F,0xFFFBF2,0xE6D7B8,0xCCBD9E,0xFBF5E8,0xDCCBA8,0xEEF1E6,0x4F5E3A,0xF3EBDA,0x8A7552,
  0xF4E2CF,0xA5532F,
  0xFFFAF0,.85f,0xE3D3B3,
  0xE48628,0xF2A555,0xCB7017,0x9A3D31,0x3B2416,0x9A3D31,0xF9AE4D,.45f,
  0xA5532F,0xBD6B45,0x7E3D20,0xDCCBA8,0xC4B08A,0xFFFBF2,0xFFFFFF,0x3B2416,0xFFFBF2,.55f,
  0xFBF1DE,0xEEF1E2,0x3B2416,0xE0A24A,0x3B2416,
  0xA89170,.35f,0x786446,.08f,
  0xE48628,0x3B2416,0xF9AE4D,1.f},
 {0xECE6F0,0xB8AFC4,0xA87FC5,0xE6B34D,0x2B2B31,0x3A3340,0x5F2444,0x1F1F24,0x3A3340,0x3A2D45,0xD9C8EA,0x232328,0xB8AFC4,
  0x3A2D45,0xE6B34D,
  0x161618,.92f,0x3A3340,
  0x2B2B31,0x3C3C45,0x1D1D22,0x08080A,0xE8E8ED,0xE6B34D,0x37373F,.13f,
  0xE6B34D,0xF0C66C,0xA97F2C,0x3A3340,0x4A4252,0x161618,0x161618,0xE6B34D,0xE6B34D,.30f,
  0x0C0314,0x1E1530,0xE6B34D,0xC8C8D2,0xE6B34D,
  0x5F2444,.55f,0x000000,.35f,
  0x2B2B31,0xE8E8ED,0x000000,0.f}
};
inline int ThemeIndex() { return UiPick::theme >= 0 && UiPick::theme < 3 ? UiPick::theme : 0; }
inline const Theme& T() { return themes[ThemeIndex()]; }
// Button sublines + the note. Pastel: deep plum at full alpha, so every enabled text on the blush buttons
// stays >= 4.5:1 on rendered pixels (min 5.85:1 measured; Yeuph picked this, B, 12-14). Cottage + goth: the
// button text colour at the old alphas, unchanged.
inline constexpr unsigned kPastelSmallTx = 0x5A1F4E;
inline unsigned SmallTx(const Theme& t) { return ThemeIndex() == 0 ? kPastelSmallTx : t.btntx; }
inline float SmallA(float a) { return ThemeIndex() == 0 ? 1.f : a; }
inline ImU32 Col(unsigned h, float a = 1) {
 return IM_COL32(h >> 16 & 255, h >> 8 & 255, h & 255, int(ImSaturate(a) * 255 + .5f));
}
inline ImVec4 Vec(unsigned h, float a = 1) { ImVec4 v = UiPick::Hex(h); v.w = a; return v; }
inline unsigned Mix(unsigned a, unsigned b, float t) {
 t = ImSaturate(t);
 auto ch = [&](int sh) { return unsigned(float(a >> sh & 255) + (float(b >> sh & 255) - float(a >> sh & 255)) * t + .5f) << sh; };
 return ch(16) | ch(8) | ch(0);
}

/* Bytes in one char[128] slot: up to the NUL, never past it. */
inline const char* SlotEnd(const char* t, size_t cap) {
 const void* z = std::memchr(t, 0, cap);
 return z ? static_cast<const char*>(z) : t + cap;
}

/* Text fields split on U+001F. */
struct Span { const char* b = ""; const char* e = nullptr; bool empty() const { return !e || b == e; } };
inline int Fields(const char* b, const char* e, Span* out, int max) {
 int n = 0; const char* s = b;
 for (const char* p = b;; ++p) {
  const bool end = p >= e;
  if (end || *p == '\x1f') { if (n < max) out[n++] = Span{s, p}; if (end) break; s = p + 1; }
 }
 for (int i = n; i < max; ++i) out[i] = Span{};
 return n;
}

inline ImVec2 Measure(ImFont* f, float px, const char* b, const char* e, float wrap = 0) {
 if (!f || b == e) return ImVec2(0, 0);
 return f->CalcTextSizeA(px, FLT_MAX, wrap, b, e);
}
/* One line cut to maxW with "..."; the cut is on a whole character. */
inline void TextFit(ImDrawList* dl, ImFont* f, float px, ImVec2 at, ImU32 col, const char* b, const char* e, float maxW) {
 if (!f || maxW <= 1 || !e || b >= e) return;
 if (Measure(f, px, b, e).x <= maxW) { dl->AddText(f, px, at, col, b, e); return; }
 const float dots = Measure(f, px, "...", nullptr).x;
 const char* rest = b;
 f->CalcTextSizeA(px, ImMax(0.f, maxW - dots), 0, b, e, &rest);
 if (rest > b) dl->AddText(f, px, at, col, b, rest);
 dl->AddText(f, px, ImVec2(at.x + Measure(f, px, b, rest).x, at.y), col, "...");
}

/* Soft drop shadow: layered rounded rects (CSS box-shadow 0 dy blur). */
inline void Shadow(ImDrawList* dl, ImVec2 a, ImVec2 b, float r, float dy, float blur, unsigned col, float alpha) {
 if (alpha <= 0 || blur <= 0) return;
 const int k = 5;
 for (int i = k; i >= 1; --i) {
  const float e = blur * float(i) / k * .5f;
  dl->AddRectFilled(ImVec2(a.x - e, a.y - e + dy), ImVec2(b.x + e, b.y + e + dy), Col(col, alpha / k), r + e);
 }
}
/* Vertical 3-stop colour (top, mid at m, bottom) over vertices v0.. of dl; alpha kept. */
inline void ShadeY(ImDrawList* dl, int v0, float y0, float y1, unsigned top, unsigned mid, unsigned bot, float m) {
 for (int i = v0; i < dl->VtxBuffer.Size; ++i) {
  ImDrawVert& v = dl->VtxBuffer[i];
  const float t = ImSaturate((v.pos.y - y0) / ImMax(1.f, y1 - y0));
  const unsigned rgb = t < m ? Mix(top, mid, t / m) : Mix(mid, bot, (t - m) / ImMax(.001f, 1 - m));
  v.col = (v.col & IM_COL32_A_MASK) | (Col(rgb) & ~IM_COL32_A_MASK);
 }
}
/* Vertical alpha ramp a0 -> a1 over vertices v0.. of dl (multiplies the drawn alpha). */
inline void AlphaY(ImDrawList* dl, int v0, float y0, float y1, float a0, float a1) {
 for (int i = v0; i < dl->VtxBuffer.Size; ++i) {
  ImDrawVert& v = dl->VtxBuffer[i];
  const float t = ImSaturate((v.pos.y - y0) / ImMax(1.f, y1 - y0));
  const float a = float(v.col >> IM_COL32_A_SHIFT & 255) * (a0 + (a1 - a0) * t);
  v.col = (v.col & ~IM_COL32_A_MASK) | (ImU32(ImClamp(int(a + .5f), 0, 255)) << IM_COL32_A_SHIFT);
 }
}
/* The raised button face (gradient top -> btn at 55% -> bot, an edge under it, trim, inset highlight). */
inline void Raised(ImDrawList* dl, ImVec2 a, ImVec2 b, float r, float edge, float border, unsigned borderCol,
                   float shadowDy, float shadowBlur, bool hover, bool down, float alpha, float s) {
 const Theme& t = T();
 if (down) { a.y += edge; b.y += edge; }
 else {
  Shadow(dl, a, ImVec2(b.x, b.y + edge), r, shadowDy, shadowBlur, t.shadow, t.shadowA * alpha);
  if (edge > 0) dl->AddRectFilled(ImVec2(a.x, a.y + edge), ImVec2(b.x, b.y + edge), Col(t.edge, alpha), r);
 }
 unsigned top = t.top, mid = t.btn, bot = t.bot;
 if (hover) { top = Mix(top, t.hover, .35f); mid = Mix(mid, t.hover, .6f); bot = Mix(bot, t.hover, .35f); }
 const int v0 = dl->VtxBuffer.Size;
 dl->AddRectFilled(a, b, Col(0xFFFFFF, alpha), r);
 ShadeY(dl, v0, a.y, b.y, top, mid, bot, .55f);
 if (border > 0)
  dl->AddRect(ImVec2(a.x + border * .5f, a.y + border * .5f), ImVec2(b.x - border * .5f, b.y - border * .5f),
              Col(borderCol, alpha), ImMax(0.f, r - border * .5f), 0, border);
 const float y = a.y + border + ImMax(1.f, s) * .5f;
 dl->AddLine(ImVec2(a.x + r * .8f, y), ImVec2(b.x - r * .8f, y), Col(0xFFFFFF, t.hl * alpha), ImMax(1.f, s));
}

// A greyed button: the viewer's rule (UiPick::GreyedLook) on the Suite's own colours. Flat, solid, no shadow.
// Moved toward t.grey, what a greyed tile stands on: in Goth a button and a card have the same colour.
inline UiPick::Greyed GreyedLook() {
 const Theme& t = T();
 return UiPick::GreyedLook(UiPick::Hex(t.btn), UiPick::Hex(t.grey), UiPick::Hex(t.muted));
}
inline void Flat(ImDrawList* dl, ImVec2 a, ImVec2 b, float r, const UiPick::Greyed& g) {
 dl->AddRectFilled(a, b, ImGui::GetColorU32(g.plate), r);
 dl->AddRect(a, b, ImGui::GetColorU32(g.edge), r, 0, 1);
}

/* ---- the theme motifs (rule 19): pastel heart, goth bat, cottage flower ---- */
inline void ClosePath(ImDrawList* dl) {
 ImVector<ImVec2>& p = dl->_Path;
 if (p.Size > 2 && std::fabs(p[p.Size - 1].x - p[0].x) < .01f && std::fabs(p[p.Size - 1].y - p[0].y) < .01f) p.pop_back();
}
inline void Heart(ImDrawList* dl, ImVec2 c, float size, ImU32 col) {
 const float k = size / 16.f;                       // viewBox 21 21 16 14.6, centre (29, 28.3)
 auto P = [&](float x, float y) { return ImVec2(c.x + (x - 29.f) * k, c.y + (y - 28.3f) * k); };
 dl->PathLineTo(P(29, 35));
 dl->PathBezierCubicCurveTo(P(27, 33), P(21.5f, 29.8f), P(21.5f, 25.8f));
 dl->PathBezierCubicCurveTo(P(21.5f, 23.2f), P(23.5f, 21.5f), P(25.8f, 21.5f));
 dl->PathBezierCubicCurveTo(P(27.3f, 21.5f), P(28.5f, 22.4f), P(29, 23.5f));
 dl->PathBezierCubicCurveTo(P(29.5f, 22.4f), P(30.7f, 21.5f), P(32.2f, 21.5f));
 dl->PathBezierCubicCurveTo(P(34.5f, 21.5f), P(36.5f, 23.2f), P(36.5f, 25.8f));
 dl->PathBezierCubicCurveTo(P(36.5f, 29.8f), P(31, 33), P(29, 35));
 ClosePath(dl); dl->PathFillConcave(col);
}
inline void Bat(ImDrawList* dl, ImVec2 c, float size, ImU32 col) {
 const float k = size / 20.8f;                      // viewBox -10.4 -5 20.8 10.2, centre (0, 0.1)
 // x is MIRRORED (c.x - x): the outline below runs counter-clockwise on screen, and PathFillConcave's ear
 // clipper takes clockwise turns as convex, so the unmirrored bat filled as a bowl (leg 5, B2). The bat is
 // symmetric, so the mirror is the same shape traced clockwise, the winding the Heart already uses.
 auto P = [&](float x, float y) { return ImVec2(c.x - x * k, c.y + (y - .1f) * k); };
 dl->PathLineTo(P(0, -2)); dl->PathLineTo(P(-1.6f, -4.6f)); dl->PathLineTo(P(-2.4f, -1.9f));
 dl->PathBezierCubicCurveTo(P(-4.4f, -3.6f), P(-7.4f, -4.6f), P(-10, -3));
 dl->PathBezierQuadraticCurveTo(P(-7.7f, -1.6f), P(-7.3f, .9f));
 dl->PathBezierQuadraticCurveTo(P(-6, -.6f), P(-4.7f, .7f));
 dl->PathBezierQuadraticCurveTo(P(-3, .3f), P(-2.1f, 2));
 dl->PathLineTo(P(-1, 3.6f)); dl->PathLineTo(P(0, 4.8f)); dl->PathLineTo(P(1, 3.6f)); dl->PathLineTo(P(2.1f, 2));
 dl->PathBezierQuadraticCurveTo(P(3, .3f), P(4.7f, .7f));
 dl->PathBezierQuadraticCurveTo(P(6, -.6f), P(7.3f, .9f));
 dl->PathBezierQuadraticCurveTo(P(7.7f, -1.6f), P(10, -3));
 dl->PathBezierCubicCurveTo(P(7.4f, -4.6f), P(4.4f, -3.6f), P(2.4f, -1.9f));
 dl->PathLineTo(P(1.6f, -4.6f));
 ClosePath(dl); dl->PathFillConcave(col);
}
// ink != 0: greyed, the same shape in one ink with a hole (paper) for the middle.
inline void Flower(ImDrawList* dl, ImVec2 c, float size, ImU32 ink = 0, ImU32 paper = 0) {
 const float k = size / 14.4f;
 const float stroke = ImMax(1.f, .45f * k);
 for (int i = 0; i < 8; ++i) {
  const float a = float(i) * IM_PI / 4;
  const ImVec2 pc(c.x + 3.6f * k * std::sin(a), c.y - 3.6f * k * std::cos(a));
  dl->AddEllipseFilled(pc, ImVec2(1.75f * k, 3.3f * k), ink ? ink : Col(0xFFFFFF), a);
  if (!ink) dl->AddEllipse(pc, ImVec2(1.75f * k, 3.3f * k), Col(0x3B2416, .5f), a, 0, stroke);
 }
 dl->AddCircleFilled(c, 2.3f * k, ink ? paper : Col(0xF2B53C));
 if (!ink) dl->AddCircle(c, 2.3f * k, Col(0x8A5A12), 0, stroke);
}
/* The current theme's motif centred on c. col colours the heart / bat; the flower keeps its own. */
inline void Motif(ImDrawList* dl, ImVec2 c, float size, ImU32 col) {
 switch (ThemeIndex()) {
  case 1: Flower(dl, c, size); break;
  case 2: Bat(dl, c, size, col); break;
  default: Heart(dl, c, size, col); break;
 }
}
/* Rules 2b + 17: OUR glyph = a prompt chevron whose cursor is the theme's motif, on the big "Open Claude Code"
   button (52 px) and "New here? Ask Claude" (30 px). Ported 1:1 from mockup/glyph_<theme>.svg: 44x44 units, chevron =
   polyline 8,13 17,22 8,31, stroke 3.4, round caps + join, in the glyph colour; the motif placed by the svg's one
   translate + scale. c = the glyph's centre, box = its size in px. The chevron is filled as ONE outline (not a
   polyline plus cap dots), so a greyed alpha does not double up where pieces would overlap. */
inline void PromptGlyph(ImDrawList* dl, ImVec2 c, float box, ImU32 col, bool greyed = false, ImU32 paper = 0) {
 const float k = box / 44.f, r = 1.7f * k, q = IM_PI * .25f;
 auto P = [&](float x, float y) { return ImVec2(c.x + (x - 22.f) * k, c.y + (y - 22.f) * k); };
 const ImVec2 A = P(8, 13), B = P(17, 22), C = P(8, 31);
 // Clockwise on screen (the winding PathFillConcave takes as convex, see Bat): the outer edge A->B, the round apex
 // at B, the outer edge B->C, the round cap at C, the inner corner, the round cap at A.
 dl->PathLineTo(ImVec2(A.x + r * std::cos(-q), A.y + r * std::sin(-q)));
 dl->PathArcTo(B, r, -q, q);
 dl->PathArcTo(C, r, q, q + IM_PI);
 dl->PathLineTo(ImVec2(B.x - r * std::sqrt(2.f), B.y));   // the two inner edges meet here (a right angle)
 dl->PathArcTo(A, r, 3 * q, 7 * q);
 ClosePath(dl); dl->PathFillConcave(col);
 switch (ThemeIndex()) {
  case 1: Flower(dl, P(30.4f, 26.6f), 14.4f * 1.3f * k, greyed ? col : 0, paper); break;   // translate(30.4 26.6) scale(1.3)
  case 2: Bat(dl, P(31.5f, 24.3f), 20.8f * k, col); break;        // translate(31.5 24.2) scale(1); Bat's centre y .1
  default: Heart(dl, P(29, 28.3f), 16 * k, col); break;           // the heart path is drawn in glyph units
 }
}

/* ---- row icons (rule 21 Q5): own vectors for the hero / live shapes, else the font glyph, else a dot ---- */
inline void Icon(ImDrawList* dl, ImFont* font, float px, ImVec2 c, float box, unsigned cp, ImU32 col) {
 const float w = ImMax(1.f, box * .085f);
 auto P = [&](float x, float y) { return ImVec2(c.x + x * box, c.y + y * box); };
 switch (cp) {
  case 0x25CF: dl->AddCircleFilled(c, box * .2f, col); return;
  case 0x25B6: dl->AddTriangleFilled(P(-.17f, -.23f), P(-.17f, .23f), P(.24f, 0), col); return;
  case 0x2713: { const ImVec2 pts[3] = {P(-.25f, .01f), P(-.07f, .19f), P(.26f, -.2f)};
                 dl->AddPolyline(pts, 3, col, 0, w); return; }
  case 0x276F: { const ImVec2 pts[3] = {P(-.09f, -.22f), P(.13f, 0), P(-.09f, .22f)};
                 dl->AddPolyline(pts, 3, col, 0, w); return; }
  case 0x21BB: {
   const float r = box * .21f, a0 = -IM_PI * .5f + .55f, a1 = IM_PI * 1.5f - .35f;
   dl->PathArcTo(c, r, a0, a1); dl->PathStroke(col, 0, w);
   const ImVec2 e(c.x + r * std::cos(a1), c.y + r * std::sin(a1));
   const ImVec2 tg(-std::sin(a1), std::cos(a1)), nm(std::cos(a1), std::sin(a1));
   const float h = box * .13f;
   dl->AddTriangleFilled(ImVec2(e.x + tg.x * h, e.y + tg.y * h), ImVec2(e.x + nm.x * h * .75f, e.y + nm.y * h * .75f),
                         ImVec2(e.x - nm.x * h * .75f, e.y - nm.y * h * .75f), col);
   return; }
  default: break;
 }
 if (font && cp > 0 && cp < 0x10000 && font->IsGlyphInFont(ImWchar(cp))) {
  char buf[5] = {0, 0, 0, 0, 0};
  ImTextCharToUtf8(buf, cp);
  const ImVec2 sz = Measure(font, px, buf, buf + std::strlen(buf));
  dl->AddText(font, px, ImVec2(c.x - sz.x * .5f, c.y - sz.y * .5f), col, buf);
  return;
 }
 dl->AddCircleFilled(c, box * .2f, col);
}
inline unsigned FirstChar(const char* b, const char* e) {
 if (!e || b >= e) return 0x25CF;
 unsigned cp = 0;
 ImTextCharFromUtf8(&cp, b, e);
 return cp ? cp : 0x25CF;
}

struct Kit {
 float s = 1, bodyEm = 1, boldEm = 1;
 float bgY0 = 0, bgY1 = 0;                        // the window gradient's span (Begin), for More's fade colour
 int inks = 0, base = 0;
 bool active = false;

 float Px(float css, bool boldFace) const { return css * s * (boldFace ? boldEm : bodyEm); }
 // One layout item at the cursor; returns pressed. id 0 = layout only (no click).
 static bool Item(uint32_t id, ImVec2 sz, bool& hover, bool& held) {
  sz.x = ImMax(1.f, sz.x); sz.y = ImMax(1.f, sz.y); hover = held = false;
  if (!id) { ImGui::Dummy(sz); return false; }
  ImGui::PushID(int(id));
  const bool hit = ImGui::InvisibleButton("##suite", sz);
  hover = ImGui::IsItemHovered(); held = ImGui::IsItemActive();
  ImGui::PopID();
  return hit;
 }

 void dispatch(int op, const UICommand_C& c, const char* tb, const char* te, ImFont* body, ImFont* bold,
               UIEvent_C* out, uint32_t& n, uint32_t cap) {
  auto click = [&](uint32_t id) { if (id && n < cap) { out[n] = {}; out[n].type = EVT_BUTTON_CLICKED; out[n++].id = id; } };
  const Theme& t = T();
  switch (op) {
   case Begin: {
    s = ImClamp(c.f[1] > 0 ? c.f[1] : 1.f, .5f, 3.f); active = true; inks = 0;
    ImGui::PushStyleColor(ImGuiCol_ChildBg, ImVec4(0, 0, 0, 0));
    ImGui::PushStyleColor(ImGuiCol_Text, Vec(t.text));
    ImGui::PushStyleColor(ImGuiCol_ScrollbarBg, ImVec4(0, 0, 0, 0));
    // Stock frames in the body (rule 7's option checkbox) sit on a card: a tinted fill plus a muted 1 px border,
    // never the card fill alone (leg 5, B1: the box was card-on-card, invisible). Children here are borderless,
    // so Border only reaches frames.
    ImGui::PushStyleColor(ImGuiCol_CheckMark, Vec(t.on));
    ImGui::PushStyleColor(ImGuiCol_FrameBg, Vec(t.icbg));
    ImGui::PushStyleColor(ImGuiCol_FrameBgHovered, Vec(t.cardline));
    ImGui::PushStyleColor(ImGuiCol_FrameBgActive, Vec(t.bigline));
    ImGui::PushStyleColor(ImGuiCol_Border, Vec(t.muted));
    ImGui::PushStyleColor(ImGuiCol_BorderShadow, ImVec4(0, 0, 0, 0));
    ImGui::PushStyleVar(ImGuiStyleVar_FrameBorderSize, 1.f);
    base = 9;
    ImGuiWindow* w = ImGui::GetCurrentWindow();
    const ImVec2 lo = w->Pos, hi(w->Pos.x + w->Size.x, w->Pos.y + w->Size.y);
    w->DrawList->PushClipRect(lo, hi, false);
    w->DrawList->AddRectFilledMultiColor(lo, hi, Col(t.bgTop), Col(t.bgTop), Col(t.bgBot), Col(t.bgBot));
    w->DrawList->PopClipRect();
    bgY0 = lo.y; bgY1 = hi.y;
    break; }
   case End:
    if (base > 0) ImGui::PopStyleVar();             // FrameBorderSize, pushed with the base colours
    if (base + inks > 0) ImGui::PopStyleColor(base + inks);
    base = inks = 0; active = false; break;
   case Plate: {
    ImDrawList* dl = ImGui::GetWindowDrawList();
    const ImVec2 a = ImGui::GetCursorScreenPos(), b(a.x + ImMax(0.f, c.f[1]), a.y + ImMax(0.f, c.f[2]));
    const int kind = int(c.f[3]);
    if (kind == 2) {
     dl->AddRectFilled(a, b, Col(t.hdr, t.hdrA));
     dl->AddLine(ImVec2(a.x, b.y - .5f), ImVec2(b.x, b.y - .5f), Col(t.line), 1);
    } else if (kind == 1) {
     const float r = 10 * s;
     dl->AddRectFilled(a, b, Col(t.card), r);
     dl->AddRect(a, b, Col(t.line), r, 0, 1);
     dl->AddRectFilled(a, ImVec2(a.x + 4 * s, b.y), Col(t.spark), r, ImDrawFlags_RoundCornersLeft);
    } else {
     const float r = 12 * s;
     Shadow(dl, a, b, r, 1 * s, 4 * s, t.shadow2, t.shadow2A * 1.5f);
     dl->AddRectFilled(a, b, Col(t.card), r);
     dl->AddRect(a, b, Col(t.bigline), r, 0, 1);
    }
    break; }
   case Ink: {
    const int role = int(c.f[1]);
    const ImVec4 ink = role == 1 ? Vec(t.muted) : role == 2 ? Vec(t.title) : role == 3 ? Vec(t.section)
                     : role == 4 ? Vec(t.muted, .72f) : role == 5 ? Vec(t.spark) : Vec(t.text);
    ImGui::PushStyleColor(ImGuiCol_Text, ink); ++inks; break; }
   case InkPop:
    if (inks > 0) { ImGui::PopStyleColor(); --inks; } break;
   case Button: button(c, tb, te, body, bold, click); break;
   case Tile: tile(c, tb, te, body, bold, click); break;
   case CardIcon: {
    const float size = c.f[1] > 0 ? c.f[1] : 42 * s;
    const ImVec2 a = ImGui::GetCursorScreenPos(), b(a.x + size, a.y + size);
    const bool live = c.f[3] > .5f;
    ImDrawList* dl = ImGui::GetWindowDrawList();
    dl->AddRectFilled(a, b, Col(live ? t.liveicbg : t.icbg), size * 9.f / 42.f);
    Icon(dl, body, size * 19.f / 42.f * bodyEm, ImVec2((a.x + b.x) * .5f, (a.y + b.y) * .5f), size,
         FirstChar(tb, te), Col(live ? t.liveictx : t.ictx));
    ImGui::Dummy(ImVec2(size, size));
    break; }
   case Switch: toggle(c, tb, te, body, bold, click); break;
   case Mark: {
    const float size = c.f[1] > 0 ? c.f[1] : 18 * s;
    const float prevH = ImGui::GetItemRectSize().y;
    const float lineH = prevH > size && prevH < 4 * size ? prevH : size;
    const ImVec2 a = ImGui::GetCursorScreenPos();
    Motif(ImGui::GetWindowDrawList(), ImVec2(a.x + size * .5f, a.y + lineH * .5f), size, Col(t.mark));
    ImGui::Dummy(ImVec2(size, lineH));
    break; }
   case ThemePicker: picker(c, tb, te, body, bold, click); break;
   case Persona: {
    const float size = c.f[1] > 0 ? c.f[1] : 336 * s;
    const ImVec2 a = ImGui::GetCursorScreenPos(), b(a.x + size, a.y + size);
    const float k = size / 336.f, r = 48 * k;
    ImDrawList* dl = ImGui::GetWindowDrawList();
    Shadow(dl, a, b, r, 10 * k, 30 * k, t.shadow, t.shadowA);
    unsigned long long tex = 0;
    for (const char* p = tb; te && p < te; ++p) {
     if (*p < '0' || *p > '9') { tex = 0; break; }
     tex = tex * 10 + unsigned(*p - '0');
    }
    tex = tex && PictureSet ? PictureSet(tex) : 0;
    if (tex) {
     const float inset = (1 - 1 / 1.065f) * .5f;   // picture scaled 1.065: ~3% cropped at each edge
     dl->AddImageRounded(ImTextureRef(ImTextureID(tex)), a, b, ImVec2(inset, inset), ImVec2(1 - inset, 1 - inset),
                         IM_COL32_WHITE, r);
    } else dl->AddRectFilled(a, b, Col(t.card), r);
    ImGui::Dummy(ImVec2(size, size));
    break; }
   case Caption: {
    // U+001E toggles bold: bold words in the title colour + the bold face, the rest in the current ink.
    // f[1] = the width to centre in; f[1] <= 0 = the text's own width, left-aligned (the two-tone Suite name).
    ImFont* face = ImGui::GetFont();
    const float px = ImGui::GetFontSize();
    float total = 0; bool on = false;
    for (const char* p = tb; te && p < te;) {
     const char* q = p; while (q < te && *q != '\x1e') ++q;
     total += Measure(on ? bold : face, px, p, q).x;
     if (q >= te) break; on = !on; p = q + 1;
    }
    const float width = c.f[1] > 0 ? c.f[1] : ImMax(1.f, total);
    const ImVec2 a = ImGui::GetCursorScreenPos();
    ImDrawList* dl = ImGui::GetWindowDrawList();
    float x = a.x + ImMax(0.f, (width - total) * .5f); on = false;
    const ImU32 normal = ImGui::GetColorU32(ImGuiCol_Text), strong = Col(t.title);
    for (const char* p = tb; te && p < te;) {
     const char* q = p; while (q < te && *q != '\x1e') ++q;
     ImFont* f = on ? bold : face;
     if (q > p) { dl->AddText(f, px, ImVec2(x, a.y), on ? strong : normal, p, q); x += Measure(f, px, p, q).x; }
     if (q >= te) break; on = !on; p = q + 1;
    }
    ImGui::Dummy(ImVec2(width, ImGui::GetTextLineHeight()));
    break; }
   case Toast: {
    if (!te || tb >= te) break;
    ImGuiWindow* w = ImGui::GetCurrentWindow();
    const float px = Px(13.5f, false);
    const ImVec2 ts = Measure(body, px, tb, te);
    const float cx = w->Pos.x + c.f[1], y = w->Pos.y + c.f[2];
    const ImVec2 a(cx - ts.x * .5f - 16 * s, y), b(cx + ts.x * .5f + 16 * s, y + ts.y + 16 * s);
    ImDrawList* dl = ImGui::GetForegroundDrawList();
    Shadow(dl, a, b, 14 * s, 4 * s, 14 * s, t.shadow, t.shadowA);
    dl->AddRectFilled(a, b, Col(t.card), 14 * s);
    dl->AddRect(a, b, Col(t.line), 14 * s, 0, 1);
    dl->AddText(body, px, ImVec2(a.x + 16 * s, a.y + 8 * s), Col(t.text), tb, te);
    break; }
   case More: {
    // Last inside the scrolling body child (Render.hs). While more sits below: the bottom edge fades into the
    // window gradient, so a cut row is not a hard sliver, and a down chevron sits by the scrollbar (Envy 12-13:
    // the maximised 5th "Your repo" row). Draw only: no item, no words, nothing clickable.
    ImGuiWindow* w = ImGui::GetCurrentWindow();
    if (w->ScrollMax.y - w->Scroll.y < 1.f) break;
    const ImRect in = w->InnerRect;
    const float fh = ImMin(18 * s, in.GetHeight() * .25f), y0 = in.Max.y - fh;
    auto bgAt = [&](float y, float a) {
     const float k = bgY1 > bgY0 ? ImSaturate((y - bgY0) / (bgY1 - bgY0)) : 1.f;
     ImVec4 v = ImLerp(Vec(t.bgTop), Vec(t.bgBot), k); v.w = a; return ImGui::GetColorU32(v);
    };
    ImDrawList* dl = w->DrawList;
    dl->AddRectFilledMultiColor(ImVec2(in.Min.x, y0), in.Max, bgAt(y0, 0), bgAt(y0, 0), bgAt(in.Max.y, .95f),
                                bgAt(in.Max.y, .95f));
    const float r = 13 * s, k = 5 * s;
    const ImVec2 cc(in.Max.x - r - 6 * s, in.Max.y - r - 4 * s);
    dl->AddCircleFilled(cc, r, Col(t.card));
    dl->AddCircle(cc, r, Col(t.bigline), 0, 1);
    const ImVec2 pts[3] = { ImVec2(cc.x - k, cc.y - k * .4f), ImVec2(cc.x, cc.y + k * .6f),
                            ImVec2(cc.x + k, cc.y - k * .4f) };
    dl->AddPolyline(pts, 3, Col(t.title), ImDrawFlags_None, 2 * s);
    break; }
   default: break;
  }
 }

 template <class Click>
 void button(const UICommand_C& c, const char* tb, const char* te, ImFont* body, ImFont* bold, Click& click) {
  const Theme& t = T();
  Span f[3]; Fields(tb, te, f, 3);
  const int flags = int(c.f[3]), kind = flags & 15;
  const bool greyed = flags & 16, latched = flags & 32, centred = flags & 64;
  const UiPick::Greyed off = GreyedLook();   // greyed = solid and readable, never see-through
  ImFont* face = kind == 3 || kind == 4 ? body : bold;
  const float px = kind == 1 ? Px(25, true) : kind == 2 ? Px(15.5f, true) : kind == 3 ? Px(13, false)
                 : kind == 4 ? ImGui::GetFontSize() : Px(13, true);
  const ImVec2 ts = Measure(face, px, f[0].b, f[0].e);
  float w = c.f[1], h = c.f[2];
  if (w <= 0) w = kind == 2 ? ts.x + (8 + 30 + 9 + 20) * s : kind == 4 ? ts.x : ts.x + 32 * s;
  if (h <= 0) h = kind == 4 ? ImMax(ts.y, ImGui::GetTextLineHeight()) : ts.y + 12 * s;
  ImVec2 a = ImGui::GetCursorScreenPos();
  if (centred) { a.x -= w * .5f; ImGui::SetCursorScreenPos(a); }
  bool hover = false, held = false;
  if (Item(c.id, ImVec2(w, h), hover, held) && !greyed) click(c.id);
  if (greyed) hover = held = false;
  if (hover) ImGui::SetMouseCursor(ImGuiMouseCursor_Hand);
  const bool down = held || (latched && !greyed);
  ImDrawList* dl = ImGui::GetWindowDrawList();
  const ImVec2 b(a.x + w, a.y + h);
  const ImU32 ink = greyed ? ImGui::GetColorU32(off.ink) : Col(t.btntx);
  auto plate = [&](float r, float edge, float border, unsigned trim, float dy, float blur) {
   if (greyed) Flat(dl, a, b, r, off); else Raised(dl, a, b, r, edge, border, trim, dy, blur, hover, down, 1, s);
  };
  switch (kind) {
   case 1: {   // big button under the art: glyph tile, label, line, note with the rule-15 dot
    const float edge = 5 * s, dy = down ? edge : 0;
    plate(24 * s, edge, 2 * s, t.trim, 12 * s, 30 * s);
    const ImVec2 ga(a.x + 10 * s, a.y + dy + 3 * s), gb(b.x - 10 * s, a.y + dy + 3 * s + h * .44f);
    if (!greyed) {
     const int v0 = dl->VtxBuffer.Size;
     dl->AddRectFilled(ga, gb, Col(0xFFFFFF, t.hl * .55f), 20 * s, ImDrawFlags_RoundCornersTop);
     AlphaY(dl, v0, ga.y, gb.y, 1, 0);
    }
    const float tile = 70 * s, tx = a.x + 24 * s, cy = (a.y + b.y) * .5f + dy;
    dl->AddRectFilled(ImVec2(tx, cy - tile * .5f), ImVec2(tx + tile, cy + tile * .5f), Col(0xFFFFFF, greyed ? 0 : .16f), 18 * s);
    dl->AddRect(ImVec2(tx, cy - tile * .5f), ImVec2(tx + tile, cy + tile * .5f), greyed ? ImGui::GetColorU32(off.edge) : Col(0xFFFFFF, .30f), 18 * s, 0, 1);
    PromptGlyph(dl, ImVec2(tx + tile * .5f, cy), 52 * s, greyed ? ink : Col(t.glyph), greyed, ImGui::GetColorU32(off.plate));
    const float x0 = tx + tile + 18 * s, tw = ImMax(1.f, b.x - 24 * s - x0);
    const float lpx = Px(13.5f, false), npx = Px(12.5f, true);
    const ImVec2 lsz = Measure(body, lpx, f[1].b, f[1].e, tw);
    const ImVec2 nsz = Measure(bold, npx, f[2].b, f[2].e, tw - 16 * s);
    const float total = ts.y + (f[1].empty() ? 0 : 5 * s + lsz.y) + (f[2].empty() ? 0 : 7 * s + nsz.y);
    float y = a.y + dy + (h - total) * .5f;
    dl->PushClipRect(a, ImVec2(b.x, b.y + edge), true);
    TextFit(dl, bold, px, ImVec2(x0, y), ink, f[0].b, f[0].e, tw); y += ts.y;
    if (!f[1].empty()) { y += 5 * s; dl->AddText(body, lpx, ImVec2(x0, y), greyed ? ink : Col(SmallTx(t), SmallA(.93f)), f[1].b, f[1].e, tw); y += lsz.y; }
    if (!f[2].empty()) {
     y += 7 * s;
     const ImVec2 dc(x0 + 4.5f * s, y + nsz.y * .5f);
     dl->AddCircleFilled(dc, 6.5f * s, Col(t.swring, greyed ? 0 : t.swringA));
     dl->AddCircleFilled(dc, 4.5f * s, greyed ? ink : Col(t.dot));
     dl->AddText(bold, npx, ImVec2(x0 + 16 * s, y), greyed ? ink : Col(SmallTx(t), SmallA(.95f)), f[2].b, f[2].e, tw - 16 * s);
    }
    dl->PopClipRect();
    break; }
   case 2: {   // "New here? Ask Claude": the glyph (30 px, rule 17), then the words
    const float edge = 3 * s, dy = down ? edge : 0;
    plate(16 * s, edge, 2 * s, t.trim, 7 * s, 16 * s);
    PromptGlyph(dl, ImVec2(a.x + (8 + 15) * s, (a.y + b.y) * .5f + dy), 30 * s, greyed ? ink : Col(t.glyph), greyed, ImGui::GetColorU32(off.plate));
    TextFit(dl, bold, px, ImVec2(a.x + (8 + 30 + 9) * s, a.y + dy + (h - ts.y) * .5f), ink, f[0].b, f[0].e,
            w - (8 + 30 + 9 + 12) * s);
    break; }
   case 3: {   // quiet (Refresh)
    if (greyed) Flat(dl, a, b, 12 * s, off);
    else {
     dl->AddRectFilled(a, b, Col(hover ? t.cardline : t.card), 12 * s);
     dl->AddRect(a, b, Col(t.line), 12 * s, 0, 1);
    }
    TextFit(dl, body, px, ImVec2(a.x + ImMax(6 * s, (w - ts.x) * .5f), a.y + (h - ts.y) * .5f), greyed ? ink : Col(t.text),
            f[0].b, f[0].e, w - 12 * s);
    break; }
   case 4: {   // link
    const ImU32 col = greyed ? Col(t.muted) : Col(t.title);
    TextFit(dl, body, px, ImVec2(a.x, a.y + (h - ts.y) * .5f), col, f[0].b, f[0].e, w + 1);
    if (hover) dl->AddLine(ImVec2(a.x, a.y + (h + ts.y) * .5f), ImVec2(a.x + ImMin(w, ts.x), a.y + (h + ts.y) * .5f), col, 1);
    break; }
   default: {  // small card button
    const float edge = 2 * s, dy = down ? edge : 0;
    plate(10 * s, edge, 1 * s, t.edge, 5 * s, 10 * s);
    TextFit(dl, bold, px, ImVec2(a.x + ImMax(4 * s, (w - ts.x) * .5f), a.y + dy + (h - ts.y) * .5f), ink,
            f[0].b, f[0].e, w - 8 * s);
    break; }
  }
 }

 template <class Click>
 void tile(const UICommand_C& c, const char* tb, const char* te, ImFont* body, ImFont* bold, Click& click) {
  const Theme& t = T();
  Span f[4]; Fields(tb, te, f, 4);   // icon, chip, label, line
  const int flags = int(c.f[3]);
  const bool greyed = flags & 16, mono = flags & 128, live = flags & 256;
  const ImVec2 a = ImGui::GetCursorScreenPos();
  const float w = ImMax(1.f, c.f[1]), h = ImMax(1.f, c.f[2]);
  const ImVec2 b(a.x + w, a.y + h);
  bool hover = false, held = false;
  if (Item(c.id, ImVec2(w, h), hover, held) && !greyed) click(c.id);
  if (greyed) hover = held = false;
  if (hover) ImGui::SetMouseCursor(ImGuiMouseCursor_Hand);
  ImDrawList* dl = ImGui::GetWindowDrawList();
  const float r = 12 * s;
  if (!greyed) Shadow(dl, a, b, r, 1 * s, 3 * s, t.shadow2, t.shadow2A * 1.5f);
  dl->AddRectFilled(a, b, Col(greyed ? t.grey : t.card), r);
  dl->AddRect(a, b, Col(greyed ? t.greyline : hover ? t.bigline : t.cardline), r, 0, 1);
  dl->PushClipRect(a, b, true);
  const float ic = 28 * s, cy = (a.y + b.y) * .5f;
  const ImVec2 ia(a.x + 10 * s, cy - ic * .5f), ib(ia.x + ic, ia.y + ic);
  dl->AddRectFilled(ia, ib, Col(live ? t.liveicbg : t.icbg), 9 * s);
  Icon(dl, body, Px(13, false), ImVec2((ia.x + ib.x) * .5f, cy), ic, FirstChar(f[0].b, f[0].e),
       Col(live ? t.liveictx : t.ictx));
  float right = b.x - 10 * s;
  if (!f[1].empty()) {
   const float cpx = mono ? Px(11, false) : Px(13, true);
   ImFont* cf = mono ? body : bold;
   const ImVec2 cs = Measure(cf, cpx, f[1].b, f[1].e);
   const float padX = (mono ? 8 : greyed ? 8 : 16) * s, padY = (mono ? 4 : greyed ? 3 : 6) * s;
   const float cw = ImMin(cs.x + 2 * padX, w * .45f), ch = cs.y + 2 * padY;
   const ImVec2 ca(right - cw, cy - ch * .5f), cb(right, cy + ch * .5f);
   if (greyed) {
    dl->AddRectFilled(ca, cb, Col(t.pillbg), 9 * s);
    TextFit(dl, cf, cpx, ImVec2(ca.x + padX, ca.y + padY), Col(t.pilltx), f[1].b, f[1].e, cw - 2 * padX);
   } else {
    const float edge = 2 * s, dy = held ? edge : 0;
    Raised(dl, ca, cb, (mono ? 8 : 10) * s, edge, mono ? 0 : 1 * s, t.edge, 3 * s, 6 * s, hover, held, 1, s);
    TextFit(dl, cf, cpx, ImVec2(ca.x + padX, ca.y + padY + dy), Col(t.btntx), f[1].b, f[1].e, cw - 2 * padX);
   }
   right = ca.x - 10 * s;
  }
  const float x0 = ib.x + 10 * s, tw = right - x0;
  const float lpx = Px(14, true), spx = Px(11.5f, false);
  const float lh = Measure(bold, lpx, "Ag", nullptr).y, sh = f[3].empty() ? 0 : Measure(body, spx, "Ag", nullptr).y;
  float y = cy - (lh + (sh > 0 ? 2 * s + sh : 0)) * .5f;
  // Greyed: the quiet ink, solid. The second line says WHY it is greyed, so it has to be readable.
  TextFit(dl, bold, lpx, ImVec2(x0, y), Col(greyed ? t.muted : t.text), f[2].b, f[2].e, tw);
  if (sh > 0) TextFit(dl, body, spx, ImVec2(x0, y + lh + 2 * s), Col(t.muted), f[3].b, f[3].e, tw);
  dl->PopClipRect();
 }

 template <class Click>
 void toggle(const UICommand_C& c, const char* tb, const char* te, ImFont* body, ImFont* bold, Click& click) {
  const Theme& t = T();
  Span f[3]; Fields(tb, te, f, 3);   // label, line, chip
  const bool on = c.f[3] > .5f;
  const ImVec2 a = ImGui::GetCursorScreenPos();
  const float w = ImMax(1.f, c.f[1]), h = ImMax(1.f, c.f[2]);
  const ImVec2 b(a.x + w, a.y + h);
  bool hover = false, held = false;
  if (Item(c.id, ImVec2(w, h), hover, held)) click(c.id);
  if (hover) ImGui::SetMouseCursor(ImGuiMouseCursor_Hand);
  ImDrawList* dl = ImGui::GetWindowDrawList();
  const float r = ImMin(18 * s, h * .5f);
  Shadow(dl, a, b, r, 2 * s, 8 * s, t.shadow2, t.shadow2A * 1.5f);
  dl->AddRectFilled(a, b, Col(t.card), r);
  dl->AddRect(a, b, Col(hover ? t.bigline : t.cardline), r, 0, 1);
  dl->PushClipRect(a, b, true);
  const float cy = (a.y + b.y) * .5f, sw = 58 * s, sh = 32 * s;
  const ImVec2 sa(a.x + 18 * s, cy - sh * .5f), sb(sa.x + sw, sa.y + sh);
  if (on) {
   const int v0 = dl->VtxBuffer.Size;
   dl->AddRectFilled(sa, sb, Col(0xFFFFFF), sh * .5f);
   ShadeY(dl, v0, sa.y, sb.y, t.ontop, t.on, t.on, .99f);
  } else dl->AddRectFilled(sa, sb, Col(t.off), sh * .5f);
  dl->AddRect(sa, sb, Col(on ? t.onedge : t.offedge), sh * .5f, 0, 1);
  const float kr = 12 * s;
  const ImVec2 kc(sa.x + 3 * s + kr + (on ? 26 * s : 0), cy);
  dl->AddCircleFilled(ImVec2(kc.x, kc.y + 2 * s), kr, Col(0x000000, .22f));
  dl->AddCircleFilled(kc, kr, Col(t.knob));
  const float x0 = sb.x + 16 * s, tw = ImMax(1.f, b.x - 18 * s - x0);
  const float lpx = Px(16, true), cpx = Px(11, true), dpx = Px(12.5f, false);
  const ImVec2 ls = Measure(bold, lpx, f[0].b, f[0].e);
  const ImVec2 ds = Measure(body, dpx, f[1].b, f[1].e, tw);
  float y = cy - (ls.y + (f[1].empty() ? 0 : 3 * s + ds.y)) * .5f;
  y = ImMax(y, a.y + 6 * s);
  const ImVec2 cs = Measure(bold, cpx, f[2].b, f[2].e);
  const float chipW = f[2].empty() ? 0 : cs.x + 14 * s;
  TextFit(dl, bold, lpx, ImVec2(x0, y), Col(t.text), f[0].b, f[0].e, tw - (chipW > 0 ? chipW + 6 * s : 0));
  if (chipW > 0) {
   const float cx = x0 + ImMin(ls.x, tw - chipW - 6 * s) + 6 * s, ch = cs.y + 4 * s;
   const ImVec2 ca(cx, y + (ls.y - ch) * .5f), cb(cx + chipW, ca.y + ch);
   dl->AddRectFilled(ca, cb, Col(on ? t.on : t.off), 8 * s);
   dl->AddText(bold, cpx, ImVec2(ca.x + 7 * s, ca.y + 2 * s), Col(on ? t.chiptx : t.muted), f[2].b, f[2].e);
  }
  if (!f[1].empty()) dl->AddText(body, dpx, ImVec2(x0, y + ls.y + 3 * s), Col(t.muted), f[1].b, f[1].e, tw);
  dl->PopClipRect();
 }

 template <class Click>
 void picker(const UICommand_C& c, const char* tb, const char* te, ImFont* body, ImFont* bold, Click& click) {
  const Theme& t = T();
  constexpr int kMax = 8;
  Span f[kMax]; const int count = ImMin(Fields(tb, te, f, kMax), kMax);
  if (count <= 0 || f[0].empty()) return;
  const int sel = int(c.f[1]);
  const float px = Px(13, false), bpx = Px(13, true), pad = 3 * s, gap = 2 * s, ox = 13 * s, oy = 5 * s;
  float widths[kMax]; float total = 2 * pad, textH = 0;
  for (int i = 0; i < count; ++i) {
   const ImVec2 sz = Measure(i == sel ? bold : body, i == sel ? bpx : px, f[i].b, f[i].e);
   widths[i] = sz.x + 2 * ox; total += widths[i] + (i ? gap : 0); textH = ImMax(textH, sz.y);
  }
  const float optH = textH + 2 * oy, H = optH + 2 * pad;
  const float prevH = ImGui::GetItemRectSize().y;
  ImVec2 a = ImGui::GetCursorScreenPos();
  a.x += 12 * s;
  if (prevH > H && prevH < 4 * H) a.y += (prevH - H) * .5f;
  ImDrawList* dl = ImGui::GetWindowDrawList();
  dl->AddRect(a, ImVec2(a.x + total, a.y + H), Col(t.line), 12 * s, 0, 1);
  float x = a.x + pad;
  for (int i = 0; i < count; ++i) {
   const ImVec2 oa(x, a.y + pad), ob(x + widths[i], a.y + pad + optH);
   ImGui::SetCursorScreenPos(oa);
   bool hover = false, held = false;
   const uint32_t id = c.id ? c.id + uint32_t(i) : 0;
   if (Item(id, ImVec2(widths[i], optH), hover, held)) click(id);
   if (hover) ImGui::SetMouseCursor(ImGuiMouseCursor_Hand);
   const bool on = i == sel;
   if (on) {
    dl->AddRectFilled(oa, ob, Col(t.tsbg), 9 * s);
    if (t.tsolA > 0) dl->AddLine(ImVec2(oa.x + 6 * s, oa.y + 1 * s), ImVec2(ob.x - 6 * s, oa.y + 1 * s), Col(t.tsol, t.tsolA), 2 * s);
   } else if (hover) dl->AddRectFilled(oa, ob, Col(t.card, .6f), 9 * s);
   ImFont* face = on ? bold : body;
   const float fpx = on ? bpx : px;
   const ImVec2 sz = Measure(face, fpx, f[i].b, f[i].e);
   dl->AddText(face, fpx, ImVec2(oa.x + (widths[i] - sz.x) * .5f, oa.y + (optH - sz.y) * .5f),
               Col(on ? t.tstx : t.muted), f[i].b, f[i].e);
   x += widths[i] + gap;
  }
 }
};

} // namespace UiSuite
