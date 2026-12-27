#pragma once
#include <cstdint>
#include <cstring>
namespace UiInputs {
// Profile About (widget 4219) holds 500 bytes + NUL: the server's About cap, MEASURED 10-26 on
// BoxName (600 ASCII bytes on the wire -> 500 kept; exactly 500 kept whole; 501 cut to 500; a
// 511-byte UTF-8 About kept 498, cut on a character boundary). Our DBStrings
// DB_USER_ABOUT_STR_LEN (511) is NOT what the server enforces. Haskell's
// ProfileEdit.aboutEditByteCap matches it. Every other field keeps its 256 bytes. lane-ALPHA.
constexpr uint32_t kAboutWidget=4219,kAboutBytes=501,kFieldBytes=256;
// The Enter copy (g_last_input_text) must hold the largest field whole.
constexpr uint32_t kLastTextBytes=kAboutBytes;
// INVSEARCH (lane-DEVFIX 12-06): the search / filter boxes keep their text (InputTextPersist), so each
// needs its own storage. Under id % 16 Area Search 3001 shared Local Chat's draft 1001, Event Search 15050
// shared Chat 1002, Quick Find 22000 shared Chat search 3008, and so on. The first kLiveFilterBoxes
// filter a local list as you type: their Persist box reports every edit, like On Air's (no Enter needed,
// g_last_input_text untouched). The last two are server searches: Enter still sends. Map search 18010
// already has its own storage (mapSearch). Haskell's list: Viewer.GUI.FilterBox.
constexpr uint32_t kFilterBoxIds[]={3001,3003,3004,3005,3006,3007,3008,3009,8600,22000,15050,16750};
constexpr int kFilterBoxes=int(sizeof(kFilterBoxIds)/sizeof(kFilterBoxIds[0]));
constexpr int kLiveFilterBoxes=10;
inline int filterBoxIndex(uint32_t widget){for(int i=0;i<kFilterBoxes;++i)if(kFilterBoxIds[i]==widget)return i;return -1;}
// SEND / submit boxes (lane-DEVFIX 12-06, Envy's GO on the INVSEARCH collision list): each gets its own
// storage, the IM 1100 pattern. Under id % 16 Local Chat 1001 shared group chat #6 9305; Chat 1002 shared
// group chat #7 9306, pay amount 17050 and the MFA code 60906; group chat #1 9300 the script text box
// 34100; #3 9302 the notice subject 9462 and the login account 60902; #4 9303 the notice body 9463; #5
// 9304 Ellie 35000 and the login password 60904 (the login menu runs in its own process,
// PreSession.hs:1040-1049, so the password never met the viewer's boxes). Group chat sends = 9300 + session.
// 59944 = the name for a new shape in My avatar (Viewer.GUI.AvatarWindow.idName).
constexpr uint32_t kSendBoxIds[]={1001,1002,9300,9301,9302,9303,9304,9305,9306,9307,9308,9309,
                                   9462,9463,17050,34100,35000,59944,60902,60904,60906};
constexpr int kSendBoxes=int(sizeof(kSendBoxIds)/sizeof(kSendBoxIds[0]));
inline int sendBoxIndex(uint32_t widget){for(int i=0;i<kSendBoxes;++i)if(kSendBoxIds[i]==widget)return i;return -1;}
// A Persist box that reports every edit instead of Enter: On Air's fields and the live filter boxes.
inline bool liveInput(uint32_t widget){
 if(widget>=35540&&widget<=35547)return true;
 const int i=filterBoxIndex(widget);return i>=0&&i<kLiveFilterBoxes;}
// People31011 shares the legacy modulo slot with IM1107. Its query must never
// become an IM draft (or vice versa). Other legacy fields keep their old storage.
struct Buffers {
 char legacy[16][256]{};
 char people[256]{};
 // Outfit name 32002 shared legacy slot 2 with the inventory Rename box 13058 (review F2, lane-OUTFIT
 // 11-10): a rename overwrote the outfit name, and typing in either box edited both. Its own storage.
 char outfit_name[256]{};
 // On Air broadcasting credentials/drafts must never alias Chat, IM or login.
 // This is storage for existing declarative InputText commands, not widgets.
 char broadcast[8][256]{};
 char about[kAboutBytes]{};
 // IM draft boxes 1100-1199 (one per conversation slot, Panels.hs) get their own storage:
 // modulo 16 they aliased Chat 1001 and each other (slot 0 = slot 16). Alpha triage A1.
 char im[100][256]{};
 // World Map search box 18010: modulo 16 it shared Chat's input 1002 (each showed the other's
 // text, and Search read chat). Alpha triage A2.
 char mapSearch[256]{};
 // The search / filter boxes above (kFilterBoxIds), one each.
 char filterBox[kFilterBoxes][256]{};
 // The send / submit boxes above (kSendBoxIds), one each.
 char sendBox[kSendBoxes][256]{};
 char* get(uint32_t widget){if(widget==kAboutWidget)return about;if(widget>=35540&&widget<=35547)return broadcast[widget-35540];if(widget>=1100&&widget<1200)return im[widget-1100];if(widget==18010)return mapSearch;const int fb=filterBoxIndex(widget);if(fb>=0)return filterBox[fb];const int sb=sendBoxIndex(widget);if(sb>=0)return sendBox[sb];return widget==31011?people:widget==32002?outfit_name:legacy[widget%16];}
 // Bytes get(widget) holds, NUL included: what every InputText on that buffer is given.
 static uint32_t capacity(uint32_t widget){return widget==kAboutWidget?kAboutBytes:kFieldBytes;}
 // renderer_set_input_buf: at most capacity-1 bytes, always NUL-terminated.
 void set(uint32_t widget,const char* text){char* b=get(widget);const uint32_t cap=capacity(widget);std::strncpy(b,text,cap-1);b[cap-1]='\0';}
};
}
