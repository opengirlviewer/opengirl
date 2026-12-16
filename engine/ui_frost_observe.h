#pragma once
// Private native gate observation only, OFF unless explicitly armed.
// PIN_RENDER: reads final ImGui rectangles; no handler injection or UI state write.
#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include "vendor/imgui/imgui.h"
#include "vendor/imgui/imgui_internal.h"
#include <cstdio>
#include <cstdlib>
namespace UiFrostObserve {
inline bool enabled(){static const bool on=[](){const char* e=og_getenv("OPENGIRL_FG1_UI_OBSERVE");return e&&e[0]=='1'&&e[1]==0;}();return on;}
inline void rect(unsigned id,ImVec2 lo,ImVec2 hi,float value,bool visible){
 if(!enabled()||ImGui::GetFrameCount()%30)return;
 std::printf("[FG1-UI] frame=%d id=%u x=%.3f y=%.3f w=%.3f h=%.3f value=%.3f visible=%d\n",
  ImGui::GetFrameCount(),id,lo.x,lo.y,hi.x-lo.x,hi.y-lo.y,value,visible?1:0);std::fflush(stdout);
}
inline void slider(unsigned id,float value){
 if(enabled()){const auto& b=GImGui->LastItemData.NavRect;rect(id,b.Min,b.Max,value,ImGui::IsItemVisible());}
}
inline void item(unsigned id,float value){
 if(enabled())rect(id,ImGui::GetItemRectMin(),ImGui::GetItemRectMax(),value,ImGui::IsItemVisible());
}
}
