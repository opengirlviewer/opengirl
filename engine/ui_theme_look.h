#pragma once
// The look of each theme as DATA (lane-THEME 2026-12-22): colours, title, buttons, texture, corners.
// Included by ui_pick_theme.h inside namespace UiPick, after Palette. Drawing: ui_theme_look_draw.h.
// OPENGIRL_THEME_LOOK=0 = the look before 12-27.
enum LookTex{TexNone,TexPaper,TexLinen,TexWood,TexPlaid};
enum LookEdge{EdgeNone,EdgeLine,EdgeScallop,EdgeLace,EdgeGingham};
enum LookMotif{MotifNone,MotifHeart,MotifBat,MotifFlower};
struct TexSpec{int kind;float gain;};
struct Look{
 Palette p;
 unsigned titleTop,titleBot,titleInk,menuInk;TexSpec titleTex,bodyTex;unsigned plaid;
 int edge;unsigned edgeCol,edgeCol2;float edgeH;int motif;unsigned motifCol;
 unsigned btnTop,btnBot,btnEdge;float btnEdgeH;
 unsigned info,warn,danger,dangerPlate;   // links / good news, warnings, errors, the fill of a danger button
 float windowRound,frameRound;            // before the UI scale
 unsigned pageTop=0,pageBot=0;            // the page runs from one to the other over the window's height; 0,0 = flat p.body
 unsigned line=0;                         // windows, separators, plain buttons; 0 = p.border. Boxes to type in or tick keep p.border
 unsigned rowPick=0;                      // a picked row in a list; 0 = p.selected
 // The raised button = the main action, and what is picked, on or open: its face runs from onTop over p.selected to
 // onBot, with a rim, a lip under it and its own ink. Every other button is flat. onTop 0 = no raised buttons.
 unsigned onTop=0,onBot=0,onRim=0,onLip=0,onInk=0;float onLipH=0;
 unsigned cardLine=0;float cardShadow=0;  // a list or a reading pane is a card: p.well with this line and a soft shadow; 0 = no card
 float pageScene=1;                       // the user's share of the scene in a page, times this (at his 10 %: 2.4 = 24 %)
 unsigned shadow=0;float shadowA=0,shadowSpread=0,shadowDrop=0;   // around a window; before the UI scale
 bool strip=false;                        // a row of tabs or filters, and the bottom bar, is one white strip
 unsigned loginFrame=0,loginRim=0,loginMark=0;   // the login page: frame of the picture, its rim, the hearts; 0 = as before
 bool pieces=false;                       // menu, status and switches at the top are floating pieces, not two full-width bars
 unsigned scroll=0;float scrollW=12;      // the handle of a scroll bar, 0 = p.border; the bar's width before the UI scale
 unsigned winLine=0;                      // around a window and the bottom bar, and under the status bar; 0 = line
 unsigned bar=0;                          // the fill of the status bar and the bottom bar; 0 = p.body and p.raised
 unsigned rowHover=0;                     // a row, link or tab under the mouse; 0 = between p.raised and p.selected
 float cardScene=0;                       // as pageScene, for a card; 0 = a card is solid
};
inline constexpr Look looks[3]={
 // LOOKS BEGIN (written by theme_tools/look/make_looks.py from the option files)
 // CaliGirl as in OpenSuite (ui_suite_kit.h themes[0]): lavender to blush page, white cards, a nearly white header
 {{0xFBF8FE,0xF5E5F6,0xFFFFFF,0xFFFFFF,0xFFFFFF,0x9E6182,0x3B2340,0x684E6C,0xD05C9B,0xFFFFFF,0xFCE1EE,0xF6DCE8,0xB83D7E},
  0xFBF7FD,0xFBF7FD,0xB83D7E,0x3B2340,{0,0},{0,0},0x000000,
  1,0xEBD3EA,0xFFFFFF,0,1,0xD05C9B,
  0xFFFFFF,0xFFFFFF,0xFFFFFF,0,0x8A2353,0x7A4B00,0xA3123F,0xFFF4F6,8,6,
  0xEFE3FA,0xFCE7F2,0xEBD3EA,0xFCE1EE,0xFBECF3,0xEDC8DA,0xBE6895,0xCF9AB4,0x8A2353,2,0xF5C9DF,.14f,
  2.4f,0x461E46,.30f,18,5,true,0xF087B9,0xC95A97,0xE884B4,true,0xBE6895,8,0,0,0,1.6f},
 // CottageGirl tidied up (Yeuph 2026-12-22): her honey wood and red, the grain on the page and the red bars only
 {{0x993C30,0xDDB888,0xEBCFA4,0xEBCFA4,0xFFF0D9,0x764A26,0x3B2416,0x573820,0xC96F14,0xEBCFA4,0xF4C68A,0xE28426,0x94382C},
  0x993C30,0x993C30,0xFFF0D9,0xFFF0D9,{3,4.55f},{3,4.55f},0x000000,
  0,0,0,0,0,0,
  0xEBCFA4,0xEBCFA4,0xEBCFA4,0,0x7A2A20,0x6B3A00,0x8A281E,0xEECDA6,7,5,
  0xDDB888,0xDDB888,0xC08F55,0xF0B768,0xE28426,0xE28426,0x9A4E16,0,0x3B2416,0,0xC08F55,0,
  1.5f,0x321908,.38f,14,5,true,0,0,0,false,0x9A4E16,8,0x993C30,0xE6C696,0xE9BC84,1.8f},
 // goth_library
 {{0x120C18,0x1C1424,0x150E1C,0x2A1F36,0x120C18,0x886DA6,0xEDE6F2,0xB9A8CC,0x9A6BD0,0x3B2B50,0x4B3866,0x4B2F6B,0xE6B34D},
  0x3A2050,0x241430,0xF3E9C9,0xEDE6F2,{4,70},{0,0},0x8A5CC0,
  3,0x241430,0xE6B34D,5,2,0xE6B34D,
  0x483560,0x322444,0x0C0812,2,0xCDB4F0,0xE6B34D,0xF4A4B2,0x5C283A,7,6},
 // LOOKS END
};
// Which themes have a new look. GothGirl stays as she is (Yeuph 2026-12-22) but for three faults, see partsOn.
inline bool lookHas[3]={true,true,false};
inline bool lookWanted=true;              // PIN_RENDER; set once at UI start: LookWanted below
inline bool lookOn=false;                 // PIN_RENDER; set by UiPick::Apply: the theme in force draws its new look
// Every theme gets the rows of a list, the tabs in one strip and the small Sound / Music; off with lookWanted. In a theme
// without a new look they are drawn in its old colours (PartsOnly in ui_theme_look_draw.h).
inline bool partsOn=false;                // PIN_RENDER; set by UiPick::Apply
// OpenSuite is the same program with --suite and keeps the look before 12-27 until it shares this table. Told by the
// command line and not by a setting it would have to set: the viewers it starts would inherit that setting.
inline bool LookWanted(const char* setting,const char* commandLine){
 if(setting&&setting[0]=='0'&&!setting[1])return false;
 return !(commandLine&&std::strstr(commandLine,"--suite"));
}
inline const Look& L(){return looks[theme];}
