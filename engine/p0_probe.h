#pragma once

// ============================================================================
// P0 synthetic eval+solve headroom probe — [P0-DISPATCH]
// (morphism-P0, _DEFORMATION_MORPHISM_DESIGN_2026-07-06.md §8 / §3 S2g-ES)
// ============================================================================
//
// One-shot GPU compute dispatch that approximates the S1e anim eval+solve workload
// (curve-sample + nlerp blend + 4-level parent-chain hierarchy solve) for
// 64 avatars x 159 joints = 10176 invocations, times it with a timestamp query
// pool, and prints [P0-DISPATCH]. Measures whether the GPU can absorb the
// deformation operator alongside raster (gate: dispatch << 1 ms dGPU / << 2 ms
// iGPU => S2g-ES viable).
//
// Opt-in diagnostic: runs ONLY when OPENGIRL_P0_DISPATCH=1. All Vulkan objects
// (pipeline, descriptors, ~2 MB of buffers, query pool) are created and destroyed
// inside the probe. Call once at startup, after the VulkanContext's device is up
// (VulkanEngine::init tail, alongside the other one-shot GPU setup).

struct VulkanContext;

void P0Probe_RunOnce(VulkanContext* ctx);
