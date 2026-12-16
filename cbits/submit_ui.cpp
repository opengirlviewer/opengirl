/* Declarative UI dispatch: receives UICmd array from Haskell, calls ImGui.
   This implements renderer_submit_ui for the Linux engine build.
   Struct layout must match UITypes.hs UICmdRaw Storable instance. */

#include <stdint.h>
#include <string.h>
#include <stdio.h>

/* Include ImGui from the engine vendor directory */
#include "imgui.h"

/* UICommand_C struct — 152 bytes, matches Haskell UICmdRaw Storable */
struct UICommand_C {
    uint32_t type;
    uint32_t id;
    float    f[4];
    char     text[128];
};

/* UIEvent_C struct — 24 bytes, matches Haskell UIEventRaw Storable */
struct UIEvent_C {
    uint32_t type;
    uint32_t id;
    float    f[4];
};

/* Command type constants — must match UITypes.hs */
enum {
    UI_BEGIN_WINDOW  = 1,
    UI_END_WINDOW    = 2,
    UI_TEXT           = 3,
    UI_BUTTON         = 4,
    UI_SLIDER_FLOAT   = 5,
    UI_CHECKBOX       = 6,
    UI_SEPARATOR      = 7,
    UI_TREE_PUSH      = 8,
    UI_TREE_POP       = 9,
    UI_INPUT_TEXT     = 10,
    UI_COMBO_BEGIN    = 11,
    UI_COMBO_ITEM     = 12,
    UI_COMBO_END      = 13,
    UI_SAME_LINE      = 14,
    UI_COLOR_TEXT     = 15,
    UI_PROGRESS_BAR   = 16,
    UI_TAB_BAR_BEGIN  = 17,
    UI_TAB_BAR_END    = 18,
    UI_TAB_ITEM       = 19,
    UI_TAB_ITEM_END   = 20,
    UI_MENU_BAR_BEGIN = 21,
    UI_MENU_BAR_END   = 22,
    UI_MENU_BEGIN     = 23,
    UI_MENU_END       = 24,
    UI_MENU_ITEM      = 25,
    UI_TOOLTIP        = 26,
    UI_TABLE_BEGIN    = 27,
    UI_TABLE_NEXT_COL = 28,
    UI_TABLE_END      = 29,
    UI_SET_WINDOW_POS = 30,
    UI_SET_WINDOW_SIZE = 31,
    UI_INDENT         = 32,
    UI_UNINDENT       = 33,
    UI_SET_SCROLL_Y   = 34,
    UI_BEGIN_CHILD    = 35,
    UI_END_CHILD      = 36,
    UI_DRAW_RECT_FILLED   = 37,
    UI_DRAW_CIRCLE_FILLED = 38,
    UI_DRAW_LINE          = 39,
    UI_INPUT_TEXT_PERSIST = 40,
    UI_INPUT_PASSWORD     = 41,
    UI_MAP_CLICK_AREA     = 42,
    UI_COLOR_BUTTON       = 43,
};

/* Event type constants */
enum {
    EVT_BUTTON_CLICKED   = 1,
    EVT_SLIDER_CHANGED   = 2,
    EVT_CHECKBOX_TOGGLED = 3,
    EVT_TREE_TOGGLED     = 4,
    EVT_TEXT_CHANGED     = 5,
    EVT_COMBO_SELECTED   = 6,
    EVT_MENU_ITEM_CLICKED = 7,
    EVT_TAB_CHANGED      = 8,
    EVT_MAP_DOUBLE_CLICKED = 9,
};

static uint32_t emit_event(UIEvent_C* events, uint32_t idx, uint32_t max_events,
                           uint32_t type, uint32_t id, float f0 = 0, float f1 = 0, float f2 = 0, float f3 = 0) {
    if (idx < max_events) {
        events[idx].type = type;
        events[idx].id   = id;
        events[idx].f[0] = f0;
        events[idx].f[1] = f1;
        events[idx].f[2] = f2;
        events[idx].f[3] = f3;
        return idx + 1;
    }
    return idx;
}

/* Last submitted input text — retrieved by Haskell after EVT_TEXT_CHANGED */
static char g_last_input_text[256] = "";
static bool g_tab_item_open = false;

/* Per-widget input buffers — global so renderer_get_input_buf can read them */
char g_input_bufs[16][256] = {};

extern "C"
void renderer_get_last_input_text(char* out, uint32_t max_len) {
    if (max_len > 0) {
        strncpy(out, g_last_input_text, max_len - 1);
        out[max_len - 1] = '\0';
    }
}

/* Write initial content to a specific input buffer (for pre-filling forms) */
extern "C"
void renderer_set_input_buf(uint32_t id, const char* text) {
    int buf_idx = id % 16;
    strncpy(g_input_bufs[buf_idx], text, 255);
    g_input_bufs[buf_idx][255] = '\0';
}

/* Read a specific input buffer by widget ID (for login form fields) */
extern "C"
void renderer_get_input_buf(uint32_t id, char* out, uint32_t max_len) {
    int buf_idx = id % 16;
    if (max_len > 0) {
        strncpy(out, g_input_bufs[buf_idx], max_len - 1);
        out[max_len - 1] = '\0';
    }
}

extern "C"
uint32_t renderer_submit_ui(const UICommand_C* cmds, uint32_t cmd_count,
                            UIEvent_C* events, uint32_t max_events) {
    uint32_t evt_count = 0;

    if (!ImGui::GetCurrentContext()) return 0;  /* No ImGui context yet */

    /* Shared input text buffer for InputText widgets */
    static char input_buf[256] = "";

    /* State flags for conditional Begin/End widgets.
       When a conditional Begin returns false, we skip commands until End. */
    bool combo_open = false;
    int menu_open_stack = 0;   /* nested menu depth (BeginMenu returned true) */
    int menu_skip_stack = 0;   /* nested menu depth (BeginMenu returned false) */
    bool tab_item_open = false;
    bool skip_tab_content = false;  /* skip until next TabItemEnd */
    bool table_open = false;        /* track if BeginTable succeeded */


    for (uint32_t i = 0; i < cmd_count; i++) {
        const UICommand_C& c = cmds[i];

        switch (c.type) {
        case UI_BEGIN_WINDOW: {
            ImGuiWindowFlags flags = 0;
            // Windows starting with "##" get no title bar (toolbar, etc.)
            if (c.text[0] == '#' && c.text[1] == '#') {
                flags = ImGuiWindowFlags_NoTitleBar | ImGuiWindowFlags_NoResize
                      | ImGuiWindowFlags_NoMove | ImGuiWindowFlags_NoScrollbar;
            }
            ImGui::Begin(c.text, nullptr, flags);
            break;
        }
        case UI_END_WINDOW:
            ImGui::End();
            break;
        case UI_TEXT:
            ImGui::TextUnformatted(c.text);
            break;
        case UI_BUTTON:
            if (ImGui::Button(c.text)) {
                evt_count = emit_event(events, evt_count, max_events,
                                       EVT_BUTTON_CLICKED, c.id);
            }
            break;
        case UI_SLIDER_FLOAT: {
            float val = c.f[0];
            if (ImGui::SliderFloat(c.text, &val, c.f[1], c.f[2])) {
                evt_count = emit_event(events, evt_count, max_events,
                                       EVT_SLIDER_CHANGED, c.id, val);
            }
            break;
        }
        case UI_CHECKBOX: {
            bool checked = (c.f[0] > 0.5f);
            if (ImGui::Checkbox(c.text, &checked)) {
                evt_count = emit_event(events, evt_count, max_events,
                                       EVT_CHECKBOX_TOGGLED, c.id, checked ? 1.0f : 0.0f);
            }
            break;
        }
        case UI_SEPARATOR:
            ImGui::Separator();
            break;
        case UI_TREE_PUSH: {
            bool open = ImGui::TreeNode(c.text);
            if (open) {
                evt_count = emit_event(events, evt_count, max_events,
                                       EVT_TREE_TOGGLED, c.id, 1.0f);
            }
            break;
        }
        case UI_TREE_POP:
            ImGui::TreePop();
            break;
        case UI_INPUT_TEXT: {
            /* Per-widget input buffer keyed by command id */
            int buf_idx = c.id % 16;
            char* buf = g_input_bufs[buf_idx];

            /* Use a unique ImGui label per widget id */
            char label[32];
            snprintf(label, sizeof(label), "##input_%u", c.id);

            if (ImGui::InputText(label, buf, 256,
                                 ImGuiInputTextFlags_EnterReturnsTrue)) {
                /* Save text for Haskell retrieval */
                strncpy(g_last_input_text, buf, sizeof(g_last_input_text) - 1);
                g_last_input_text[sizeof(g_last_input_text) - 1] = '\0';
                evt_count = emit_event(events, evt_count, max_events,
                                       EVT_TEXT_CHANGED, c.id);
                buf[0] = '\0';
            }
            break;
        }
        case UI_INPUT_TEXT_PERSIST: {
            /* Persistent text input — doesn't clear on Enter */
            int buf_idx = c.id % 16;
            char* buf = g_input_bufs[buf_idx];

            char label[32];
            snprintf(label, sizeof(label), "##input_%u", c.id);

            /* Set width if f[0] > 0 */
            if (c.f[0] > 0.0f) ImGui::SetNextItemWidth(c.f[0]);

            ImGui::InputText(label, buf, 256);
            break;
        }
        case UI_INPUT_PASSWORD: {
            /* Password input — persistent, masked with dots, fires event on Enter */
            int buf_idx = c.id % 16;
            char* buf = g_input_bufs[buf_idx];

            char label[32];
            snprintf(label, sizeof(label), "##input_%u", c.id);

            /* Set width if f[0] > 0 */
            if (c.f[0] > 0.0f) ImGui::SetNextItemWidth(c.f[0]);

            if (ImGui::InputText(label, buf, 256,
                                 ImGuiInputTextFlags_Password | ImGuiInputTextFlags_EnterReturnsTrue)) {
                evt_count = emit_event(events, evt_count, max_events,
                                       EVT_TEXT_CHANGED, c.id);
            }
            break;
        }
        case UI_COMBO_BEGIN: {
            int current = (int)c.f[0];
            if (ImGui::BeginCombo(c.text, "")) {
                /* Items follow as UI_COMBO_ITEM */
            }
            break;
        }
        case UI_COMBO_ITEM: {
            int idx = (int)c.f[0];
            if (ImGui::Selectable(c.text, false)) {
                evt_count = emit_event(events, evt_count, max_events,
                                       EVT_COMBO_SELECTED, c.id, (float)idx);
            }
            break;
        }
        case UI_COMBO_END:
            ImGui::EndCombo();
            break;
        case UI_SAME_LINE:
            if (c.f[0] > 0.0f)
                ImGui::SameLine(c.f[0]);
            else
                ImGui::SameLine();
            break;
        case UI_COLOR_TEXT:
            ImGui::TextColored(ImVec4(c.f[0], c.f[1], c.f[2], 1.0f), "%s", c.text);
            break;
        case UI_PROGRESS_BAR:
            ImGui::ProgressBar(c.f[0], ImVec2(-1, 0), c.text);
            break;
        case UI_TAB_BAR_BEGIN:
            ImGui::BeginTabBar(c.text);
            break;
        case UI_TAB_BAR_END:
            ImGui::EndTabBar();
            break;
        case UI_TAB_ITEM: {
            bool selected = (c.f[0] > 0.5f);
            ImGuiTabItemFlags flags = selected ? ImGuiTabItemFlags_SetSelected : 0;
            /* Green tint for selected tabs, brighter on hover */
            ImGui::PushStyleColor(ImGuiCol_TabSelected, ImVec4(0.15f, 0.55f, 0.15f, 1.0f));
            ImGui::PushStyleColor(ImGuiCol_TabDimmedSelected, ImVec4(0.10f, 0.40f, 0.10f, 1.0f));
            ImGui::PushStyleColor(ImGuiCol_TabHovered, ImVec4(0.20f, 0.65f, 0.20f, 1.0f));
            ImGui::PushStyleColor(ImGuiCol_TabSelectedOverline, ImVec4(0.3f, 1.0f, 0.3f, 1.0f));
            g_tab_item_open = ImGui::BeginTabItem(c.text, nullptr, flags);
            ImGui::PopStyleColor(4);
            if (g_tab_item_open) {
                evt_count = emit_event(events, evt_count, max_events,
                                       EVT_TAB_CHANGED, c.id, 0);
            }
            break;
        }
        case UI_TAB_ITEM_END:
            if (g_tab_item_open) ImGui::EndTabItem();
            break;
        case UI_MENU_BAR_BEGIN:
            ImGui::BeginMainMenuBar();
            break;
        case UI_MENU_BAR_END:
            ImGui::EndMainMenuBar();
            break;
        case UI_MENU_BEGIN:
            if (ImGui::BeginMenu(c.text)) {
                menu_open_stack++;
            } else {
                menu_skip_stack++;
            }
            break;
        case UI_MENU_END:
            if (menu_skip_stack > 0) {
                menu_skip_stack--;
            } else if (menu_open_stack > 0) {
                ImGui::EndMenu();
                menu_open_stack--;
            }
            break;
        case UI_MENU_ITEM: {
            if (menu_skip_stack > 0) break;  /* menu not open, skip items */
            bool enabled = (c.f[0] > 0.5f);
            if (ImGui::MenuItem(c.text, nullptr, false, enabled)) {
                evt_count = emit_event(events, evt_count, max_events,
                                       EVT_MENU_ITEM_CLICKED, c.id);
            }
            break;
        }
        case UI_TOOLTIP:
            ImGui::SetTooltip("%s", c.text);
            break;
        case UI_TABLE_BEGIN: {
            int cols = (int)c.f[0];
            table_open = ImGui::BeginTable(c.text, cols, ImGuiTableFlags_Borders | ImGuiTableFlags_RowBg);
            break;
        }
        case UI_TABLE_NEXT_COL:
            if (table_open) ImGui::TableNextColumn();
            break;
        case UI_TABLE_END:
            if (table_open) ImGui::EndTable();
            table_open = false;
            break;
        case UI_SET_WINDOW_POS: {
            ImGuiCond cond = (c.f[2] > 0.5f) ? ImGuiCond_Always : ImGuiCond_FirstUseEver;
            ImGui::SetNextWindowPos(ImVec2(c.f[0], c.f[1]), cond);
            break;
        }
        case UI_SET_WINDOW_SIZE: {
            ImGuiCond cond = (c.f[2] > 0.5f) ? ImGuiCond_Always : ImGuiCond_FirstUseEver;
            ImGui::SetNextWindowSize(ImVec2(c.f[0], c.f[1]), cond);
            break;
        }
        case UI_INDENT:
            ImGui::Indent();
            break;
        case UI_UNINDENT:
            ImGui::Unindent();
            break;
        case UI_SET_SCROLL_Y:
            if (c.f[0] > 999998.0f)
                ImGui::SetScrollHereY(1.0f);
            else
                ImGui::SetScrollY(c.f[0]);
            break;
        case UI_BEGIN_CHILD: {
            bool border = (c.f[2] > 0.5f);
            ImVec2 size(c.f[0], c.f[1]);
            ImGui::BeginChild(c.text, size, border ? ImGuiChildFlags_Borders : 0);
            break;
        }
        case UI_END_CHILD:
            ImGui::EndChild();
            break;
        case UI_DRAW_RECT_FILLED: {
            /* f[0]=x, f[1]=y, f[2]=w, f[3]=h, text[0..2]=RGB */
            ImVec2 wpos = ImGui::GetWindowPos();
            ImVec2 cpos = ImGui::GetCursorScreenPos();
            float x = cpos.x + c.f[0];
            float y = cpos.y + c.f[1];
            uint8_t r = (uint8_t)c.text[0], g = (uint8_t)c.text[1], b = (uint8_t)c.text[2];
            ImGui::GetWindowDrawList()->AddRectFilled(
                ImVec2(x, y), ImVec2(x + c.f[2], y + c.f[3]),
                IM_COL32(r, g, b, 255));
            break;
        }
        case UI_DRAW_CIRCLE_FILLED: {
            /* f[0]=cx, f[1]=cy, f[2]=radius, text[0..2]=RGB */
            ImVec2 cpos = ImGui::GetCursorScreenPos();
            float cx = cpos.x + c.f[0];
            float cy = cpos.y + c.f[1];
            uint8_t r = (uint8_t)c.text[0], g = (uint8_t)c.text[1], b = (uint8_t)c.text[2];
            ImGui::GetWindowDrawList()->AddCircleFilled(
                ImVec2(cx, cy), c.f[2],
                IM_COL32(r, g, b, 255));
            break;
        }
        case UI_DRAW_LINE: {
            /* f[0]=x1, f[1]=y1, f[2]=x2, f[3]=y2, text[0..2]=RGB */
            ImVec2 cpos = ImGui::GetCursorScreenPos();
            float x1 = cpos.x + c.f[0], y1 = cpos.y + c.f[1];
            float x2 = cpos.x + c.f[2], y2 = cpos.y + c.f[3];
            uint8_t r = (uint8_t)c.text[0], g = (uint8_t)c.text[1], b = (uint8_t)c.text[2];
            ImGui::GetWindowDrawList()->AddLine(
                ImVec2(x1, y1), ImVec2(x2, y2),
                IM_COL32(r, g, b, 255), 1.5f);
            break;
        }
        case UI_COLOR_BUTTON: {
            /* f[0]=r, f[1]=g, f[2]=b — tinted button */
            ImVec4 col(c.f[0], c.f[1], c.f[2], 1.0f);
            ImVec4 colHover(
                c.f[0] * 1.2f > 1.0f ? 1.0f : c.f[0] * 1.2f,
                c.f[1] * 1.2f > 1.0f ? 1.0f : c.f[1] * 1.2f,
                c.f[2] * 1.2f > 1.0f ? 1.0f : c.f[2] * 1.2f, 1.0f);
            ImVec4 colActive(c.f[0] * 0.8f, c.f[1] * 0.8f, c.f[2] * 0.8f, 1.0f);
            ImGui::PushStyleColor(ImGuiCol_Button, col);
            ImGui::PushStyleColor(ImGuiCol_ButtonHovered, colHover);
            ImGui::PushStyleColor(ImGuiCol_ButtonActive, colActive);
            if (ImGui::Button(c.text)) {
                evt_count = emit_event(events, evt_count, max_events,
                                       EVT_BUTTON_CLICKED, c.id);
            }
            ImGui::PopStyleColor(3);
            break;
        }
        case UI_MAP_CLICK_AREA: {
            /* f[0]=width, f[1]=height — invisible button that detects double-click */
            ImVec2 size(c.f[0], c.f[1]);
            ImVec2 cursor_before = ImGui::GetCursorScreenPos();
            ImGui::InvisibleButton(c.text[0] ? c.text : "##mapclick", size);
            if (ImGui::IsItemHovered() && ImGui::IsMouseDoubleClicked(0)) {
                ImVec2 mouse = ImGui::GetMousePos();
                float relX = mouse.x - cursor_before.x;
                float relY = mouse.y - cursor_before.y;
                evt_count = emit_event(events, evt_count, max_events,
                           EVT_MAP_DOUBLE_CLICKED, c.id, relX, relY);
            }
            break;
        }
        default:
            break;
        }
    }

    return evt_count;
}
