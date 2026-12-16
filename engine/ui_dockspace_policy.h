#pragma once
// The main dockspace's node flags, in one place so engine/tests/window_chrome_selftest.cpp drives the exact
// flags overlay_system.cpp submits (lane-DEVFIX 2026-12-07, bug 2).
//
// PassthruCentralNode: the central node is the 3D world, drawn through and clicked through while empty.
// NoDockingOverCentralNode (bug 2 W1): no window may dock INTO that node. A panel dropped on the world's centre
// target used to fill the world view ("launched with a full sized window", the owner 12-05), and the layout
// file then reopened it there on every open. Docking on the edges around the world is unchanged.
#include "imgui.h"

namespace UiDockspace {
inline constexpr ImGuiDockNodeFlags kMainFlags =
    ImGuiDockNodeFlags_PassthruCentralNode | ImGuiDockNodeFlags_NoDockingOverCentralNode;
}
