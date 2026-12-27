#pragma once
// The windows that stand docked, by the id of their close button. savePanelState asks for them (renderer_get_docked_ids)
// and saves a window that is open and not docked as closed.
//
// The set is rebuilt from every list that holds a window. A list without one says nothing about docking: while a picture
// key hides the UI, the list is one line of text (Viewer/UiHidden.hs), and the windows come back where they stood.
//
// PIN_RENDER: written and read on the render thread only.
#include "renderer_c_api.h"
#include <unordered_set>

namespace UiDocked {

inline std::unordered_set<uint32_t> ids;

inline void beginList(const UICommand_C* cmds, uint32_t count) {
    for (uint32_t i = 0; i < count; ++i)
        if (cmds[i].type == UI_BEGIN_WINDOW) { ids.clear(); return; }
}

}  // namespace UiDocked
