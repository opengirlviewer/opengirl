cmake_minimum_required(VERSION 3.20)
project(sl-engine VERSION 0.1.0 LANGUAGES CXX)

set(CMAKE_CXX_STANDARD 17)
set(CMAKE_CXX_STANDARD_REQUIRED ON)

# Find Vulkan SDK
find_package(Vulkan REQUIRED)

# --- [LINEAGE] build-provenance stamp (2026-08-01) -------------------------
# The engine announces the commit it was built from at init. Callers stamp it:
#
#     cmake -S engine -B engine/build_x -DBGH_GIT_SHA=$(git rev-parse --short HEAD)
#
# and the value lands on ONE translation unit (build_stamp.cpp), so re-stamping
# a new sha rebuilds a single object + the link rather than all ~60 engine TUs.
# It is a CACHE entry, so it survives `cmake --build` and shows in `cmake -LA`;
# it is refreshed by the merge chains' configure step, which is what keeps it
# from going stale.
#
# NOT stamped is a first-class case, never a build failure: a plain
# `cmake -S engine -B dir` with no -D, a source tarball, an exported tree, or a
# git-less machine all configure fine and report sha="unknown". The value is
# sanitised to [0-9A-Za-z-] so it is always a legal preprocessing token — an
# empty, quoted, or junk -D degrades to "unknown" instead of a compile error.
# The hyphen is allowed so build_engine.sh can pass a "<sha>-dirty" suffix;
# stringification of that token sequence round-trips exactly (verified against
# clang -Wall -Wextra -pedantic, including shas that lex as pp-numbers).
set(BGH_GIT_SHA "" CACHE STRING
    "Short git sha stamped into the engine binary and printed as [LINEAGE]; empty => \"unknown\"")
string(STRIP "${BGH_GIT_SHA}" BGH_GIT_SHA_CLEAN)
string(REGEX REPLACE "[^0-9A-Za-z-]" "" BGH_GIT_SHA_CLEAN "${BGH_GIT_SHA_CLEAN}")
# Require at least one alphanumeric: a value that sanitised down to punctuation
# only ("---") is not a sha, and saying so beats stamping nonsense.
string(REGEX MATCH "[0-9A-Za-z]" BGH_GIT_SHA_HASALNUM "${BGH_GIT_SHA_CLEAN}")
if(BGH_GIT_SHA_HASALNUM STREQUAL "")
    set(BGH_GIT_SHA_CLEAN "unknown")
endif()
message(STATUS "[LINEAGE] engine sha stamp = ${BGH_GIT_SHA_CLEAN}")
set_source_files_properties(build_stamp.cpp PROPERTIES
    COMPILE_DEFINITIONS "BGH_GIT_SHA=${BGH_GIT_SHA_CLEAN}")

# --- [DEVTOOLS] developer capture / dump tools (owner ruling 2026-11-10) ------
# The engine's capture and dump tools (texture / palette / joint dumps, RenderDoc trigger,
# object-id capture, G-buffer capture at a frame, certificate-row file, blink catcher, HDR
# capture) compile only with BG_DEV_TOOLS=ON. OFF = the user (kit) flavor: their bodies are
# compiled as no-ops, the DLL's export list is IDENTICAL in both flavors (only bodies change),
# so a dev exe and a user DLL can never fail to link or load. OFF by default ON PURPOSE, the
# same as the cabal flag dev-tools: these are dev tools, not features -- do not "fix" it.
# The fleet's remote build passes -DBG_DEV_TOOLS=ON for dev (tools/remote_build_BoxName.ps1
# -Flavor). A LOCAL engine build dir that is reconfigured after this lands comes up OFF:
# pass -DBG_DEV_TOOLS=ON once for a dev engine. The DLL prints "[BUILD] engine flavor=..."
# beside [LINEAGE], and tools/devtools_absence_scan.ps1 checks the canary in its bytes.
option(BG_DEV_TOOLS "Developer capture/dump tools in the engine DLL. NEVER in a user kit." OFF)
if(BG_DEV_TOOLS)
    add_compile_definitions(BG_DEV_TOOLS)
    message(STATUS "[DEVTOOLS] engine flavor = dev (BG_DEV_TOOLS=ON)")
else()
    message(STATUS "[DEVTOOLS] engine flavor = user (BG_DEV_TOOLS=OFF)")
endif()

# Engine static library (everything except main.cpp)
add_library(sl-engine-lib STATIC
    vram_ledger.cpp     # [VRAM-LEDGER] device-memory attribution (residual audit)
    vram_scale.cpp      # VRAM auto-scale: detect the card at init, derive every budget
    vk_context.cpp
    vk_engine.cpp
    renderer_api.cpp
    overlay_system.cpp
    ui_frost.cpp
    ui_upload_widgets.cpp   # slider in metres, drag area, the viewer's own pictures (called by renderer_c_api.cpp)
    imgui_login.cpp
    ibl_system.cpp
    shadow_system.cpp
    render_graph.cpp
    post_processing.cpp
    resource_manager.cpp
    mesh_cache.cpp
    mesh_decode.cpp
    mesh_lod_staging.cpp
    mesh_decimate.cpp  # R7.1 v1 grid-weld generated-LOD decimator
    mesh_simplify.cpp  # R7.2 area+topology-preserving generated-LOD decimator (R7.2)
    mesh_simplify_seams.cpp  # lane-UPLOAD: SimplifyParams::seamsTogether (off by default): both sides of a seam go together
    mesh_ladder.cpp    # R1 residency: collapse-ordered prefix ladder builder (FREE)
    mesh_ladder_cert.cpp  # R1b: per-level image certification on the gate's raster (fidelity_raster.h; FREE)
    ladder_pool.cpp    # R2 residency: ladder cache (default-ON) + background ladder builder
    proc_io.cpp        # [RTSLOW-IO lane-HPFEED 11-27] GetProcessIoCounters for [LADDER-RTSLOW] (in the lib: draw_builder's fixtures link it)
    ladder_gpu.cpp     # [lane M GI2] the builder's step 5b on a private GPU queue (default-ON, opt-out OPENGIRL_LADDER_GPU=0)
    qd_operator.cpp    # [HYB3 item 1] lane-QD's L1 collapse operator (kOpVersion 6; gate 6a = REF_L1_v3, FREE)
    ladder_hyb.cpp     # [HYB3 item 4] the GPU-screen + CPU-confirm scheduler (hyb3 rules; FREE)
    ladder_pixgpu.cpp  # [HYB3 item 2] lane-QD's GPU pixel screen (MODE 3 on ladder_gpu's submit threads; host FREE; opt-out OPENGIRL_PIXEL_GPU=0)
    ladder_pixcpu.cpp  # [HYB3 item 3] lane-QD's CPU confirm = qd raster()+compare() exact (qdc4 OPT levers; gate 6c; FREE)
    ladder_geocert.cpp # [HYB3 item 3b] lane-QD's FINE geo certificate behind Hooks::geo (EXACT / THRESH verdict-exact; gate 6c; FREE)
    mesh_decimate_gpu.cpp  # R7.1 GPU grid-weld decimation (compute-shader half)
    host_atlas.cpp
    sparse_atlas.cpp
    texture_manager.cpp
    vb_manager.cpp
    swapchain.cpp
    deferred_renderer.cpp
    stb_image_impl.cpp
    cgltf_impl.cpp
    gltf_loader.cpp
    gltf_material_contract.cpp
    terrain_system.cpp
    hi_z_system.cpp
    ui_render.cpp
    ui_pipeline.cpp
    ui_renderer.cpp
    particle_system.cpp
    sky_system.cpp
    reflection_probe_api.cpp
    reflection_cube.cpp
    reflection_scene_gpu.cpp
    reflection_owner.cpp
    portal_effect.cpp
    gpu_culling.cpp
    skin_combined.cpp
    bc7_encoder.cpp
    j2c_decode.cpp
    tam_bc7_cache.cpp   # TAM T2: bake decoded-cache (BC7 blocks on disk)
    tam_admit.cpp       # TAM INC-2b: the admission clamp (screen-floor entry policy)
    indirect_draw.cpp
    upscale_pass.cpp
    rt_accel.cpp
    rt_shadows.cpp
    rt_reflections.cpp
    ssao_system.cpp
    volumetric_system.cpp   # [VOLUMETRIC V1] volumetric light beams (default-ON)
    water_high.cpp          # the High water (Settings > Water quality)
    scene_graph.cpp
    palette_manager.cpp
    teleport_handler.cpp
    thread_ledger.cpp
    hang_watchdog.cpp
    blink_catcher.cpp   # BLINK-CATCHER: rolling low-res frame ring + F12 dump (default-ON)
    gpu_forensics.cpp   # TDR-HUNT: GPU checkpoints + VA bind/unbind ring
    p0_probe.cpp
    build_stamp.cpp

    vendor/imgui/imgui.cpp
    vendor/imgui/imgui_draw.cpp
    vendor/imgui/imgui_widgets.cpp
    vendor/imgui/imgui_tables.cpp
    vendor/imgui/imgui_demo.cpp
    vendor/imgui/imgui_impl_vulkan.cpp
    vendor/imgui/imgui_impl_win32.cpp
    vendor/imgui/misc/freetype/imgui_freetype.cpp   # colour emoji: the FreeType font loader (bgh-freetype below)
)

target_include_directories(sl-engine-lib PUBLIC
    ${CMAKE_CURRENT_SOURCE_DIR}
    ${CMAKE_CURRENT_SOURCE_DIR}/vendor/stb
    ${CMAKE_CURRENT_SOURCE_DIR}/vendor/cgltf
    ${CMAKE_CURRENT_SOURCE_DIR}/vendor/imgui
)
# OpenJPEG (libopenjp2, 2-clause BSD — engine/vendor/openjpeg/LICENSE) for the
# engine-side CPU J2C decode in j2c_decode.cpp. NOT Kakadu/KDU, the proprietary
# codec Linden Lab licenses for the official viewer.
#
# libopenjp2.a is a MinGW-format IMPORT library (54 members, all against
# openjp2.dll) and IS tracked in git, so a fresh clone links. The MSVC-format
# openjp2.lib that some viewer trees ship is the WRONG format here: this engine
# builds with GHC's bundled MinGW clang
# (CMAKE_CXX_COMPILER=C:/ghcup/ghc/9.12.2/mingw/bin/clang++.exe), not MSVC.
#
# The header in engine/vendor/openjpeg/ is upstream v2.5.3, matching the version
# string in openjp2.dll. If that DLL is ever replaced, re-fetch the header at
# the matching tag — a header/DLL mismatch on opj_image_comp_t would corrupt
# every decode silently.
set(OPENJP2_IMPORT_LIB ${CMAKE_CURRENT_SOURCE_DIR}/build_baseline/Release/libopenjp2.a)
if(NOT EXISTS ${OPENJP2_IMPORT_LIB})
    message(FATAL_ERROR "OpenJPEG import library missing: ${OPENJP2_IMPORT_LIB}")
endif()
target_link_libraries(sl-engine-lib PUBLIC Vulkan::Vulkan dwmapi ${OPENJP2_IMPORT_LIB})

# COLOUR EMOJI (lane-ALPHA 2026-11-05): FreeType 2.15.0 (FTL; engine/vendor/freetype/OPENGIRL_VENDOR.md for the
# source, sha256 and signature), built from the tree as a static library on every box: nothing to install. Only
# the truetype, sfnt and smooth modules (opengirl_config/.../ftmodule.h) and no zlib / bzip2 / png / HarfBuzz /
# Brotli. Used by ONE font source, Segoe UI Emoji (COLR/CPAL colour layers); all other UI text stays on
# stb_truetype (overlay_system.cpp). C, built by the CMAKE_C_COMPILER both build paths pass (the clang beside
# the C++ one: tools/remote_build_BoxName.ps1, build_engine.sh).
enable_language(C)
add_library(bgh-freetype STATIC
    vendor/freetype/src/base/ftsystem.c
    vendor/freetype/src/base/ftdebug.c
    vendor/freetype/src/base/ftinit.c
    vendor/freetype/src/base/ftbase.c
    vendor/freetype/src/base/ftbbox.c
    vendor/freetype/src/base/ftbdf.c
    vendor/freetype/src/base/ftbitmap.c
    vendor/freetype/src/base/ftcid.c
    vendor/freetype/src/base/ftfstype.c
    vendor/freetype/src/base/ftgasp.c
    vendor/freetype/src/base/ftglyph.c
    vendor/freetype/src/base/ftgxval.c
    vendor/freetype/src/base/ftmm.c
    vendor/freetype/src/base/ftotval.c
    vendor/freetype/src/base/ftpatent.c
    vendor/freetype/src/base/ftpfr.c
    vendor/freetype/src/base/ftstroke.c
    vendor/freetype/src/base/ftsynth.c
    vendor/freetype/src/base/fttype1.c
    vendor/freetype/src/base/ftwinfnt.c
    vendor/freetype/src/sfnt/sfnt.c
    vendor/freetype/src/truetype/truetype.c
    vendor/freetype/src/smooth/smooth.c
)
# opengirl_config FIRST: its freetype/config/ftmodule.h + ftoption.h replace the vendored ones.
target_include_directories(bgh-freetype BEFORE PUBLIC
    ${CMAKE_CURRENT_SOURCE_DIR}/vendor/freetype/opengirl_config
    ${CMAKE_CURRENT_SOURCE_DIR}/vendor/freetype/include
)
target_compile_definitions(bgh-freetype PRIVATE FT2_BUILD_LIBRARY)
if(MSVC)
    target_compile_options(bgh-freetype PRIVATE /W0)
else()
    target_compile_options(bgh-freetype PRIVATE -w)
endif()
target_link_libraries(sl-engine-lib PUBLIC bgh-freetype)

target_compile_definitions(sl-engine-lib PUBLIC VK_USE_PLATFORM_WIN32_KHR NOMINMAX)

# MSVC settings for library
if(MSVC)
    target_compile_options(sl-engine-lib PRIVATE /EHsc /W4)
    # Suppress warnings on ImGui vendor files
    set_source_files_properties(
        vendor/imgui/imgui.cpp
        vendor/imgui/imgui_draw.cpp
        vendor/imgui/imgui_widgets.cpp
        vendor/imgui/imgui_tables.cpp
        vendor/imgui/imgui_demo.cpp
        vendor/imgui/imgui_impl_vulkan.cpp
        vendor/imgui/imgui_impl_win32.cpp
        vendor/imgui/misc/freetype/imgui_freetype.cpp
        PROPERTIES COMPILE_FLAGS "/W0"
    )
endif()

# --- opengirlH Path B: Engine as shared library (DLL) ---
# Pure C API wrapper for Haskell foreign import ccall.
add_library(sl-engine-dll SHARED renderer_c_api.cpp dll_stubs.cpp scene_object_manager.cpp scene_resolve.cpp scene_draw_oracle.cpp draw_builder.cpp occlusion.cpp job_system.cpp anim_solve.cpp s2g_shadow.cpp s2g_prod.cpp collect_accum.cpp refit_scan.cpp feed_build_plan.cpp legacy_material_runtime.cpp)
# FEEDBUILD-PLAN stores raw bytes; keep the float-identity rail for future edits.
target_sources(sl-engine-dll PRIVATE evict_stage.cpp)
# E-1 eviction port (lane-ALPHA 2026-10-27): tier12 (grace set + Tier-1/Tier-2 picks + T1SKIP) in one render-thread call.
target_sources(sl-engine-dll PRIVATE evict_tier.cpp)
target_sources(sl-engine-dll PRIVATE avatar_wait.cpp)
# AV-ADM (lane-HPSCENE 2026-11-19): the AVLOAD admit pass's per-root part stats (root -> parts table, PIN_RENDER).
target_sources(sl-engine-dll PRIVATE avatar_admit.cpp)
# LOGQ R1 (lane-MAT 2026-10-30): fd 1 / fd 2 -> in-process pipe -> drain -> 32 MB ring -> writer -> ORIGINAL target, so
# no frame thread waits on log I/O. DLL-only: app/Logq.hs calls Logq_Init first in main; logq-selftest (cabal) links the
# same TU standalone (-DLOGQ_STANDALONE).
target_sources(sl-engine-dll PRIVATE logq.cpp)
# VISCORE (CPU arc lane B rung 1, 2026-09-23): the render thread's visible-set algebra over sorted uint32 lids.
target_sources(sl-engine-dll PRIVATE frame_core_vis.cpp)
# STAMP (CPU arc lane B rung 2, 2026-09-23): the engine stamps touched / visible meshes (eviction visSet by epoch).
target_sources(sl-engine-dll PRIVATE frame_core_stamp.cpp)
# Mesh upload (lane-UPLOAD 2026-12-22): draws the model of the upload window into plain memory on the CPU. It knows neither
# Vulkan nor the renderer. Viewer.Upload.Preview calls it; upload-preview-selftest (cabal) compiles the same file alone.
target_sources(sl-engine-dll PRIVATE upload_preview.cpp)
# The same window: lower levels of detail for a model that brings none (Viewer.Upload.Levels over mesh_simplify_seams.cpp).
target_sources(sl-engine-dll PRIVATE upload_levels.cpp)
# [PRIMTAN-CPP] (lane-MAT 2026-10-17): prim volume tangents, a BIT-EXACT port of Volume.hs withSweepTangents
# (computeTangents + the cap/side handedness rule). -ffp-contract=off keeps clang's separate mul+add equal to GHC's,
# so [PRIMTAN-CPP-ORACLE] can hold maxAbsXYZ at 0. Do NOT add -ffast-math to this TU.
target_sources(sl-engine-dll PRIVATE prim_tangents.cpp)
set_source_files_properties(prim_tangents.cpp PROPERTIES COMPILE_FLAGS "-ffp-contract=off")
set_source_files_properties(evict_stage.cpp PROPERTIES COMPILE_FLAGS "-ffp-contract=off")
set_source_files_properties(feed_build_plan.cpp PROPERTIES COMPILE_FLAGS "-ffp-contract=off")
# [DB-COMPANIONS] (lane-DEVTOOLS 2026-12-01): the DLL-only TUs that draw_builder.cpp calls into, for the executables that
# compile draw_builder.cpp OUTSIDE the DLL (emissive-fixture, heldtex-race-selftest). Their copied lists drifted and
# neither linked: STAMP's fcst_* calls (frame_core_stamp.cpp, master 6a0454297 09-28), then evict_tier_note_drained
# (evict_tier.cpp, 8182c35bc 10-27), then evict_stage_query_* (969fad1ba 10-30) and engine_evict_stage_cheap_*
# (5f46a250d / f7d042094 11-18). A DLL-only TU that draw_builder.cpp (or its companions) calls into goes HERE as well.
set(SL_DB_DLL_ONLY_SRCS evict_stage.cpp evict_tier.cpp frame_core_stamp.cpp)
target_sources(sl-engine-dll PRIVATE collect_infr.cpp)
# RICH2 complete authored-reference control. CPU-only actual DLL exports.
add_executable(rich2-collect-infr-selftest EXCLUDE_FROM_ALL tests/collect_infr_test.cpp)
target_link_libraries(rich2-collect-infr-selftest PRIVATE sl-engine-dll)
target_sources(sl-engine-dll PRIVATE draw_loop_mesh_set.cpp)
# refit_scan.cpp (REFITSCAN-MT, 2026-09-05) is a BIT-EXACT port of the Haskell texture-
# refit target math (screenFloorDiscard / refitTargetOn / refitTargetOff / repBoostSq in
# TextureCache.hs). -ffp-contract=off forbids FMA contraction so clang's separate mul+div
# matches GHC's — same discipline as collect_accum.cpp. Do NOT add -ffast-math to this TU
# (it would also rewrite logf(x)/logf(2) and break the [REFITSCAN-ORACLE] at EPS=0).
set_source_files_properties(refit_scan.cpp PROPERTIES COMPILE_FLAGS "-ffp-contract=off")
# collect_accum.cpp (COLLECT RIP rung 1, 2026-09-04) is a BIT-EXACT port of the Haskell
# cshardFoldObj distance/radius math (dx*dx+dy*dy+dz*dz, sqrt, /2). -ffp-contract=off
# forbids FMA contraction so clang's separate mul+add matches GHC's — same discipline
# as scene_resolve.cpp. Do NOT add -ffast-math to this TU.
set_source_files_properties(collect_accum.cpp PROPERTIES COMPILE_FLAGS "-ffp-contract=off")
# scene_resolve.cpp is a BIT-EXACT port of the Haskell transform-resolve oracle
# (cpp-scene-graph SLICE 1). -ffp-contract=off forbids FMA contraction so clang's
# separate mul+add matches GHC's, keeping the A/B oracle at EPS=0. Do NOT add
# -ffast-math to this TU (or globally) — it would break the bit-exact oracle.
set_source_files_properties(scene_resolve.cpp PROPERTIES COMPILE_FLAGS "-ffp-contract=off")
# scene_draw_oracle.cpp reconstructs objRadius = sqrt(Sum scale^2)/2 in C++ and
# compares the resulting LOD pick to Haskell's (GHC-computed) avRadius pick at
# EXACT-0. -ffp-contract=off forbids FMA contraction so clang's sx*sx+sy*sy
# matches GHC's separate mul+add — a last-ULP divergence here would flip a band
# on a margin-straddling object. Same bit-exact discipline as scene_resolve.cpp.
set_source_files_properties(scene_draw_oracle.cpp PROPERTIES COMPILE_FLAGS "-ffp-contract=off")
# anim_solve.cpp is the palette-engine port's permanent anim eval/solve TU. S0 is a
# byte-inert skeleton store/echo with no FP math, but the -ffp-contract=off flag
# lands NOW (same discipline as scene_resolve.cpp) so the EXACT-0 determinism switch
# is present before S1d/S1e put any pose/solve floating-point on the line — FMA
# contraction would otherwise diverge clang's mul+add from GHC's separate ops.
set_source_files_properties(anim_solve.cpp PROPERTIES COMPILE_FLAGS "-ffp-contract=off")
# [lane M 10-11] The mesh decimator's TUs (every target that compiles them, ladder-cutbench included). A cached
# ladder is keyed by content + kOpVersion only (ladder_pool.cpp keyOf), so its bytes must not depend on the build or
# the CPU. -ffp-contract=off forbids FMA contraction, so a future -march / x86-64-v3 flag cannot move ladders per CPU.
# It DOES change object code on today's baseline x86-64 (fmuladd vs separate mul/add shapes scheduling), so it was
# measured, not argued (BoxName, 10-11): ladders + packs byte-identical on 1606 static + 300 rigged meshes, operator CPU
# time within noise (sum ratio 0.990 vs a 0.977-0.988 same-exe spread). Memo lanes/lane-M_BUILDDEP_LADDERS_2026-10-11.md.
# Do NOT add -ffast-math to these TUs. A change to their output needs a kOpVersion bump (mesh_ladder.h).
set_source_files_properties(mesh_simplify.cpp mesh_simplify_seams.cpp mesh_ladder.cpp mesh_ladder_cert.cpp ladder_gpu.cpp ladder_pool.cpp
    mesh_decimate.cpp qd_operator.cpp ladder_hyb.cpp ladder_pixgpu.cpp ladder_pixcpu.cpp
    ladder_geocert.cpp PROPERTIES COMPILE_FLAGS "-ffp-contract=off")
# Unify DLL naming across MSVC and MinGW/Clang: no "lib" prefix. Matches the
# tracked repo-root sl-engine-dll.dll and cabal's -lsl-engine-dll expectation.
set_target_properties(sl-engine-dll PROPERTIES PREFIX "" IMPORT_PREFIX "")
target_include_directories(sl-engine-dll PRIVATE
    ${CMAKE_CURRENT_SOURCE_DIR}
    ${CMAKE_CURRENT_SOURCE_DIR}/vendor/stb
    ${CMAKE_CURRENT_SOURCE_DIR}/vendor/cgltf
    ${CMAKE_CURRENT_SOURCE_DIR}/vendor/imgui
    ${Vulkan_INCLUDE_DIR}
)
target_compile_definitions(sl-engine-dll PRIVATE RENDERER_DLL_EXPORT VK_USE_PLATFORM_WIN32_KHR NOMINMAX)
target_link_libraries(sl-engine-dll PRIVATE sl-engine-lib)
if(MSVC)
    target_compile_options(sl-engine-dll PRIVATE /EHsc /W4)
endif()
add_dependencies(sl-engine-dll shaders)

# DRAWLOOP: serial frozen-POD set conversion; correctness fixture, no Vulkan.
add_executable(drawloop-mesh-set-selftest
    tests/draw_loop_mesh_set_test.cpp draw_loop_mesh_set.cpp)
target_include_directories(drawloop-mesh-set-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
target_compile_definitions(drawloop-mesh-set-selftest PRIVATE DRAWLOOP_STATIC NOMINMAX)
if(MSVC)
    target_compile_options(drawloop-mesh-set-selftest PRIVATE /EHsc /W4)
endif()

# Legacy targets (shim, sl-engine exe, tests, sl-viewer) — only built when
# their source directories exist. For opengirlH we only need sl-engine-dll.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/../shim/CMakeLists.txt)
    add_subdirectory(${CMAKE_CURRENT_SOURCE_DIR}/../shim ${CMAKE_CURRENT_BINARY_DIR}/shim)

    add_executable(sl-engine WIN32 main.cpp)
    target_link_libraries(sl-engine PRIVATE sl-shim-lib)
    if(MSVC)
        target_compile_options(sl-engine PRIVATE /EHsc /W4)
    endif()
endif()

if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/test_main.cpp)
    add_executable(sl-engine-tests tests/test_main.cpp tests/bridge_stubs.cpp)
    target_link_libraries(sl-engine-tests PRIVATE sl-engine-lib)
    if(MSVC)
        target_compile_options(sl-engine-tests PRIVATE /EHsc /W4)
    endif()
endif()

# Mission 49c: deterministic production-render-path emissive fixture.  This is
# a real Vulkan window (gbuffer/forward -> lighting -> bloom -> composite), not
# a shader-math unit test, so its captured pixels witness where hue is lost.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/emissive_fixture.cpp)
    add_executable(emissive-fixture WIN32
        tests/emissive_fixture.cpp avatar_wait.cpp
        renderer_c_api.cpp dll_stubs.cpp scene_object_manager.cpp scene_resolve.cpp
        scene_draw_oracle.cpp draw_builder.cpp occlusion.cpp job_system.cpp
        anim_solve.cpp s2g_shadow.cpp s2g_prod.cpp feed_build_plan.cpp ${SL_DB_DLL_ONLY_SRCS})
    target_link_libraries(emissive-fixture PRIVATE sl-engine-lib user32 gdi32 gdiplus)
    target_compile_definitions(emissive-fixture PRIVATE RENDERER_DLL_EXPORT WIN32_LEAN_AND_MEAN)
    if(MSVC)
        target_compile_options(emissive-fixture PRIVATE /EHsc /W4)
    endif()
endif()

# LLAW1 local-light fixture (lane L): renders the fixed local-light scene through the engine DLL and captures the
# G-buffer + HDR targets. EXCLUDE_FROM_ALL - built only on request (remote_build -NinjaTargets local-light-fixture), so a
# gate's fixture is always compiled against the same headers as the DLL it loads.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/local_light_fixture.cpp)
    add_executable(local-light-fixture EXCLUDE_FROM_ALL tests/local_light_fixture.cpp)
    target_include_directories(local-light-fixture PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
    target_link_libraries(local-light-fixture PRIVATE sl-engine-dll user32 shell32)
endif()

# Standing-avatar store-orphan instrument: Vulkan-free forced-case proof and
# dense-store microbenchmark.  It compiles the scene store with only the job
# plumbing that scene_object_manager.cpp references; no renderer is initialized.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/standing_orphan_census_selftest.cpp)
    add_executable(standing-orphan-census-selftest
        tests/standing_orphan_census_selftest.cpp
        scene_object_manager.cpp job_system.cpp thread_ledger.cpp)
    target_include_directories(standing-orphan-census-selftest PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_definitions(standing-orphan-census-selftest PRIVATE
        RENDERER_DLL_EXPORT NOMINMAX)
    if(MSVC)
        target_compile_options(standing-orphan-census-selftest PRIVATE /EHsc /W4)
    endif()
endif()

# TAM teardown lifecycle: production store/drain/idempotence plus a test-only
add_executable(avatar-wait-snapshot-selftest tests/avatar_wait_snapshot_test.cpp
    scene_object_manager.cpp job_system.cpp thread_ledger.cpp)
target_include_directories(avatar-wait-snapshot-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
target_compile_definitions(avatar-wait-snapshot-selftest PRIVATE RENDERER_DLL_EXPORT NOMINMAX)

add_executable(camera-probe-selftest camera_probe_test.cpp)
target_link_libraries(camera-probe-selftest PRIVATE sl-engine-dll)
target_compile_definitions(camera-probe-selftest PRIVATE NOMINMAX)

# [WINCHROME] lane-DEVFIX 2026-12-07, bug 2: headless ImGui selftest of the main dockspace flags
# (ui_dockspace_policy.h: nothing docks over the world) and the minimize / maximize / restore title-bar
# buttons (ui_window_chrome.h), and (W4, Panels pull-out) a docked window stays docked when the panel code forces
# its rect. Vendored ImGui core only, no Vulkan. Run from the repo root:
#   window-chrome-selftest.exe config/panel_layout_default.ini      (and --neg: must report "discriminates")
#   window-chrome-selftest.exe config/panel_layout_default.ini --neg-dockpos   (must report "discriminates")
add_executable(window-chrome-selftest EXCLUDE_FROM_ALL tests/window_chrome_selftest.cpp
    vendor/imgui/imgui.cpp vendor/imgui/imgui_draw.cpp vendor/imgui/imgui_widgets.cpp vendor/imgui/imgui_tables.cpp)
target_include_directories(window-chrome-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR} ${CMAKE_CURRENT_SOURCE_DIR}/vendor/imgui)
target_compile_definitions(window-chrome-selftest PRIVATE NOMINMAX)
if(MSVC)
    target_compile_options(window-chrome-selftest PRIVATE /EHsc)
endif()

# [UI-INI] lane-HPSCENE 2026-12-13, I1: the panel-layout writer (ui_ini_writer.h) -- temp + rename bytes = fopen "wt",
# latest wins under a held write, shutdown join with a pending write, a failing path; a NEG control in each. No ImGui,
# no Vulkan. Run anywhere: ui-ini-writer-selftest.exe -> "ui-ini-writer-selftest: PASS (N checks)", exit 0.
add_executable(ui-ini-writer-selftest EXCLUDE_FROM_ALL tests/ui_ini_writer_selftest.cpp)
target_include_directories(ui-ini-writer-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
target_compile_definitions(ui-ini-writer-selftest PRIVATE NOMINMAX)
if(MSVC)
    target_compile_options(ui-ini-writer-selftest PRIVATE /EHsc)
endif()

# [UITEX] lane-HUNTC 2026-12-21: a full descriptor pool gives picture id 0 and writes nothing (World Map tiles). ImGui's
# Vulkan backend runs on stub functions: no GPU, no window. Run anywhere: ui-texture-pool-selftest.exe, exit 0 = PASS.
add_executable(ui-texture-pool-selftest EXCLUDE_FROM_ALL tests/ui_texture_pool_selftest.cpp
    vendor/imgui/imgui.cpp vendor/imgui/imgui_draw.cpp vendor/imgui/imgui_widgets.cpp vendor/imgui/imgui_tables.cpp
    vendor/imgui/imgui_impl_vulkan.cpp)
target_include_directories(ui-texture-pool-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR} ${CMAKE_CURRENT_SOURCE_DIR}/vendor/imgui ${Vulkan_INCLUDE_DIRS})
target_compile_definitions(ui-texture-pool-selftest PRIVATE NOMINMAX IMGUI_IMPL_VULKAN_NO_PROTOTYPES)

# [TEXANIM] lane D 2026-10-01: texture-animation evaluator (pure) and runtime (stub materials) selftests.
add_executable(texanim-selftest tests/texanim_selftest.cpp)
target_include_directories(texanim-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
add_executable(texanim-runtime-selftest tests/texanim_runtime_selftest.cpp)
target_include_directories(texanim-runtime-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
# [TEXANIM] duet item 67 2026-12-13: randomized property checks of the mode math (seeded; args: iterations seed).
add_executable(texanim-props tests/texanim_props.cpp)
target_include_directories(texanim-props PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})

# [HELDTEX] lane A 2026-09-25: two-thread race selftest over the REAL g_heldTextures / g_failedTex functions
# (heldtex-race-selftest = lock PASS; heldtex-race-selftest --negctl = lock off, must be detected or crash).
# draw_builder.cpp is compiled into the DLL target, not sl-engine-lib, so the selftest compiles it with the same
# companion sources the emissive fixture uses (Vulkan is never initialized; only the held/failed-set functions run).
# + ${SL_DB_DLL_ONLY_SRCS} (12-01): without them this target has not linked since master 6a0454297 (09-28).
add_executable(heldtex-race-selftest
    tests/heldtex_race_test.cpp avatar_wait.cpp
    renderer_c_api.cpp dll_stubs.cpp scene_object_manager.cpp scene_resolve.cpp
    scene_draw_oracle.cpp draw_builder.cpp occlusion.cpp job_system.cpp
    anim_solve.cpp s2g_shadow.cpp s2g_prod.cpp feed_build_plan.cpp ${SL_DB_DLL_ONLY_SRCS})
target_link_libraries(heldtex-race-selftest PRIVATE sl-engine-lib user32 gdi32 gdiplus)
target_compile_definitions(heldtex-race-selftest PRIVATE RENDERER_DLL_EXPORT WIN32_LEAN_AND_MEAN)

# The real renderer_submit_ui loop with real ImGui and no GPU: tree nodes. Same companion sources as above, because
# renderer_c_api.cpp needs draw_builder.cpp, which is only in the DLL target.
add_executable(ui-command-loop-selftest EXCLUDE_FROM_ALL
    tests/ui_command_loop_selftest.cpp avatar_wait.cpp
    renderer_c_api.cpp dll_stubs.cpp scene_object_manager.cpp scene_resolve.cpp
    scene_draw_oracle.cpp draw_builder.cpp occlusion.cpp job_system.cpp
    anim_solve.cpp s2g_shadow.cpp s2g_prod.cpp feed_build_plan.cpp ${SL_DB_DLL_ONLY_SRCS})
target_link_libraries(ui-command-loop-selftest PRIVATE sl-engine-lib user32 gdi32 gdiplus)
target_compile_definitions(ui-command-loop-selftest PRIVATE RENDERER_DLL_EXPORT WIN32_LEAN_AND_MEAN
    OG_PANELS_SRC="${CMAKE_CURRENT_SOURCE_DIR}/../src/Viewer/GUI/Panels.hs")

# The viewer in a Windows user folder with accents or another script: start, panel layout. No window, no GPU.
# overlay_system.cpp needs the companion sources, which are only in the DLL target.
add_executable(user-folder-selftest EXCLUDE_FROM_ALL
    tests/user_folder_selftest.cpp avatar_wait.cpp
    renderer_c_api.cpp dll_stubs.cpp scene_object_manager.cpp scene_resolve.cpp
    scene_draw_oracle.cpp draw_builder.cpp occlusion.cpp job_system.cpp
    anim_solve.cpp s2g_shadow.cpp s2g_prod.cpp feed_build_plan.cpp ${SL_DB_DLL_ONLY_SRCS})
target_link_libraries(user-folder-selftest PRIVATE sl-engine-lib user32 gdi32 gdiplus)
target_compile_definitions(user-folder-selftest PRIVATE RENDERER_DLL_EXPORT WIN32_LEAN_AND_MEAN)

# [POOLFULL] 2026-12-22: the card's pool of materials runs full in the real engine; refusals, log lines, and parts that come
# back. The test includes draw_builder.cpp itself (its tables are static), so that file is not in the list. Run it in the
# folder of a built viewer (it needs a Vulkan device and "shaders"), best on AMD: its driver counts the pool exactly.
add_executable(material-pool-full-selftest
    tests/material_pool_full_selftest.cpp avatar_wait.cpp
    renderer_c_api.cpp dll_stubs.cpp scene_object_manager.cpp scene_resolve.cpp
    scene_draw_oracle.cpp occlusion.cpp job_system.cpp
    anim_solve.cpp s2g_shadow.cpp s2g_prod.cpp feed_build_plan.cpp ${SL_DB_DLL_ONLY_SRCS})
target_link_libraries(material-pool-full-selftest PRIVATE sl-engine-lib user32 gdi32 gdiplus)
target_compile_definitions(material-pool-full-selftest PRIVATE RENDERER_DLL_EXPORT WIN32_LEAN_AND_MEAN)

# [MATSWEEP] 2026-12-22: 240,000 colours on one part through the real engine, a still part beside it, and every holder of a
# material number. The test includes draw_builder.cpp itself (its tables are static), so that file is not in the list.
# Run it in the folder of a built viewer (it needs a Vulkan device and "shaders").
add_executable(material-sweep-selftest
    tests/material_sweep_selftest.cpp avatar_wait.cpp
    renderer_c_api.cpp dll_stubs.cpp scene_object_manager.cpp scene_resolve.cpp
    scene_draw_oracle.cpp occlusion.cpp job_system.cpp
    anim_solve.cpp s2g_shadow.cpp s2g_prod.cpp feed_build_plan.cpp ${SL_DB_DLL_ONLY_SRCS})
target_link_libraries(material-sweep-selftest PRIVATE sl-engine-lib user32 gdi32 gdiplus)
target_compile_definitions(material-sweep-selftest PRIVATE RENDERER_DLL_EXPORT WIN32_LEAN_AND_MEAN)

# [START-WORDS] A PC whose graphics can't start (no driver, too old, no memory): words, not a window that vanishes. The
# test answers the first Vulkan calls itself, so it needs no GPU. Same companion sources as above.
add_executable(start-words-selftest EXCLUDE_FROM_ALL
    tests/start_words_selftest.cpp avatar_wait.cpp
    renderer_c_api.cpp dll_stubs.cpp scene_object_manager.cpp scene_resolve.cpp
    scene_draw_oracle.cpp draw_builder.cpp occlusion.cpp job_system.cpp
    anim_solve.cpp s2g_shadow.cpp s2g_prod.cpp feed_build_plan.cpp ${SL_DB_DLL_ONLY_SRCS})
target_link_libraries(start-words-selftest PRIVATE sl-engine-lib user32 gdi32 gdiplus)
target_compile_definitions(start-words-selftest PRIVATE RENDERER_DLL_EXPORT WIN32_LEAN_AND_MEAN)

# [UITEX] 2026-12-22: the UI's pool of pictures (World Map tiles) runs full in the real engine, on the real driver. Run it in
# the folder of a built viewer (it needs a Vulkan device and "shaders"), on AMD: its driver counts the pool exactly.
add_executable(ui-pictures-full-selftest EXCLUDE_FROM_ALL
    tests/ui_pictures_full_selftest.cpp avatar_wait.cpp
    renderer_c_api.cpp dll_stubs.cpp scene_object_manager.cpp scene_resolve.cpp
    scene_draw_oracle.cpp draw_builder.cpp occlusion.cpp job_system.cpp
    anim_solve.cpp s2g_shadow.cpp s2g_prod.cpp feed_build_plan.cpp ${SL_DB_DLL_ONLY_SRCS})
target_link_libraries(ui-pictures-full-selftest PRIVATE sl-engine-lib user32 gdi32 gdiplus)
target_compile_definitions(ui-pictures-full-selftest PRIVATE RENDERER_DLL_EXPORT WIN32_LEAN_AND_MEAN)

add_executable(cloud-drawn-selftest tests/cloud_drawn_test.cpp tests/bridge_stubs.cpp)
target_link_libraries(cloud-drawn-selftest PRIVATE sl-engine-lib)

add_executable(atlas-grow-selftest tests/atlas_grow_test.cpp tests/bridge_stubs.cpp)
target_link_libraries(atlas-grow-selftest PRIVATE sl-engine-lib)

# [LEGACY-FACE-SIGN] (b') NEON back-face fix: s rides in MaterialUBOData byte 316; .w == 0 for every
# non-+-1 material, and s survives a params update through the one UBO pack choke point. CPU only.
add_executable(legacy-face-sign-selftest tests/legacy_face_sign_selftest.cpp tests/bridge_stubs.cpp)
target_link_libraries(legacy-face-sign-selftest PRIVATE sl-engine-lib)

add_executable(skin-combined-plan-selftest tests/skin_combined_plan_test.cpp)
# When the pool of worn meshes is emptied, and that it never turns into a loop. CPU only.
add_executable(invbind-refill-selftest tests/invbind_refill_selftest.cpp)
target_include_directories(invbind-refill-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
add_executable(skin-pos16-selftest tests/skin_pos16_test.cpp)
# [WINDOW-SIZE] a window that has no area any more when its new size is applied (minimized, dragged up to the title bar): the real
# swapchain.cpp over stand-ins for its Vulkan calls (no card, no window). Fails before the fix: views from the destroyed images.
add_executable(window-size-selftest EXCLUDE_FROM_ALL tests/window_size_selftest.cpp swapchain.cpp)
target_include_directories(window-size-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR} ${Vulkan_INCLUDE_DIRS})
# [ATLAS-P2 lane M 10-03] release-on-pressure rules QC (burst floor live + Hmin, K cap, idle floors, NEGCTL no-floor burst).
add_executable(atlas-release-policy-selftest tests/atlas_release_policy_test.cpp)
target_include_directories(atlas-release-policy-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
# [ATLAS-VA-SHIPPED lane-PUMP 10-17] derived-atlas VA reserve = shipped size; growth under the unchanged budget gate (BoxName TestVenue
# numbers), opt-out reproduces the 178.75 MB cap, NEG TEX_HEADROOM_MB=3000 refuses every bind.
# [ATLAS-SMALL lane-PUMP 10-19] the SMALL class (896 -> SMALL, 2,304 / 3,648 -> not), its H / V rules and their opt-outs.
add_executable(atlas-va-policy-selftest tests/atlas_va_policy_test.cpp)
target_include_directories(atlas-va-policy-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
# [GEOBUDGET Duet item 68, Rule 1] VA reserve from the reproducible budget per card class (4 / 6 / 8 GB), its opt-out,
# the dial case, the sparseAddressSpaceSize fallback test and a 200k sweep (never below master, never above the cap).
add_executable(geo-budget-policy-selftest tests/geo_budget_policy_test.cpp)
target_include_directories(geo-budget-policy-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
# [L1 item 149 12-20] the change-driven skinned add-to-graph (l1_skin_patch.h): FULL vs L1 pipelines over random edit
# streams, byte-equal list / graph / guard / notes every frame; NEG (dropped G2 mark, dropped generation bump) and six
# broken-mechanism mocks must be CAUGHT. Standalone: no viewer, no GPU. Run: l1-skinbuild-patch-selftest [seeds] [frames]
# [L1 head-guard 12-21] + the per-avatar head-guard rung: both engines run the head-guard plan over live transforms /
# palette readiness / attachment / mint / shelter; scenarios S1-S4 (hidden pair, system bake, live transform, live palette
# readiness) with NEG (crowd-wide rule, records-only PATCH) and mocks (no demote, no beard / notes replay, no action cache).
add_executable(l1-skinbuild-patch-selftest tests/l1_skinbuild_patch_selftest.cpp)
target_include_directories(l1-skinbuild-patch-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
# [L1 head-guard 12-21] is the head-guard plan (head_guard_plan.h) avatar-local? For every avatar of constructed crowds
# (random, clones, shared objectLIDs, 600-record crowds, duplicate objectLIDs inside one avatar): the crowd plan restricted
# to the avatar == the avatar's plan alone, and the same for random unions of avatars. Two broken-environment mocks
# (a describe / a shelter read that sees other records) must FAIL. Run: head-guard-locality-selftest [crowdsPerKind]
add_executable(head-guard-locality-selftest tests/head_guard_locality_selftest.cpp)
target_include_directories(head-guard-locality-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
# [SKKEPT item 167 12-22] the skinned body build's output as an ordered index over the per-avatar store (skin_kept_list.h):
# after every build of seeded edit streams (change, enter, leave, freed, LID reuse, ties, teleport, abandoned / inline build,
# snapshot rewrites) the list == an independent reference (append all, stable sort, digest, touch sets). Every planted break
# must be CAUGHT in its build, mock1 / mock2 (broken comparers) must FAIL. No viewer, no GPU. Run: skin-kept-list-selftest
add_executable(skin-kept-list-selftest tests/skin_kept_list_selftest.cpp)
target_include_directories(skin-kept-list-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
# [UMA-DEVTYPE lane-ALPHA 10-29] host-atlas UMA iff integrated AND the 2 GB size test: BoxName / ReBAR / BoxName 680M /
# big-iGPU / virtual-CPU-other cases, a 200k randomized sweep (narrowing-only, integrated == master), NEGCTL mutants.
add_executable(host-atlas-uma-policy-selftest tests/host_atlas_uma_policy_test.cpp)
target_include_directories(host-atlas-uma-policy-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
# A card that refuses the memory of the host atlas: the viewer goes on without it. Vulkan is answered by the test itself.
add_executable(host-atlas-refused-selftest EXCLUDE_FROM_ALL tests/host_atlas_refused_test.cpp host_atlas.cpp)
target_include_directories(host-atlas-refused-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR} ${Vulkan_INCLUDE_DIRS})
target_compile_definitions(host-atlas-refused-selftest PRIVATE NOMINMAX)
# [ATLAS-P1 lane M 10-03] stride-aligned sparse chunk granule QC (owner-box arithmetic, every edge aligned, NEGCTL old 32 MiB).
add_executable(atlas-granule-selftest tests/atlas_granule_test.cpp)
target_include_directories(atlas-granule-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
# [ATLAS-P0 lane M 10-03] bound-relative atlas pressure QC (free bytes exact, never higher, identity at q=0, NEGCTL).
add_executable(atlas-press-selftest tests/atlas_press_test.cpp)
target_include_directories(atlas-press-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
# [M6o-b lane M 10-03] residency trim pass order QC (off-frustum first when budgetTight; cap-1 case + NEGCTL).
add_executable(ladder-trim-order-selftest tests/ladder_trim_order_test.cpp)
target_include_directories(ladder-trim-order-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
# [M6k-W2c lane M 10-03] pressure-loadgate texture rule QC (Envy 02:5x guards a-c).
add_executable(avatar-wait-w2c-selftest tests/avatar_wait_w2c_test.cpp)
target_include_directories(avatar-wait-w2c-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
# [REV3 lane M 10-20] load-window close term A, the stalled avatar: one-way signals, Envy's 15/13 flicker selftest, NEGCTLs.
# [REV3b] + FT-AVATAR notreq progress and capture-exclusion inheritance: Envy's five fixtures (R1-R5), NEGCTLs, randomized refs.
add_executable(avatar-wait-stall-selftest tests/avatar_wait_stall_test.cpp)
target_include_directories(avatar-wait-stall-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
# [M6l lane M 10-03] ladder disk cache policy QC: clamp math, LRU-by-use eviction order, session pin, NEGCTL.
add_executable(ladder-cache-policy-selftest tests/ladder_cache_policy_test.cpp)
target_include_directories(ladder-cache-policy-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
# [RTSLOW-IO lane-HPFEED 11-27] proc_io_snap: P1 write 8 MB -> write delta >= 8 MB, P2 read it back -> read delta >= 8 MB,
#   P3 every counter monotone; NEG a no-I/O interval through the P1 check must FAIL. Links proc_io.cpp alone (no stubs).
add_executable(proc-io-selftest tests/proc_io_selftest.cpp proc_io.cpp)
target_include_directories(proc-io-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
target_include_directories(skin-pos16-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
add_executable(skin-vertex-gpu-selftest tests/skin_vertex_gpu_test.cpp)
# VQUANT census: the skinned GPU record's error on real content (every cached .mesh, production decoder).
#   skin-vq-census LocalDir/cache/meshes out.tsv
add_executable(skin-vq-census tests/skin_vq_census.cpp tests/bridge_stubs.cpp)
target_link_libraries(skin-vq-census PRIVATE sl-engine-lib)
target_include_directories(skin-vq-census PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
target_include_directories(skin-vertex-gpu-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
target_include_directories(skin-combined-plan-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
add_executable(skin-identity-memo-selftest tests/skin_resolved_identity_memo_test.cpp)
target_include_directories(skin-identity-memo-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
# [JSSBO-CD] lane-LB 2026-10-13: header-only change-driven updateJointSSBO pieces (keys, lane replay, NEGs).
add_executable(jssbo-cd-selftest tests/jssbo_cd_test.cpp)
target_include_directories(jssbo-cd-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})

if(WIN32)
    add_executable(sk-mat-event-sync-selftest tests/sk_mat_event_sync_test.cpp)
    target_include_directories(sk-mat-event-sync-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_definitions(sk-mat-event-sync-selftest PRIVATE NOMINMAX)
endif()

# TAM teardown lifecycle: production store/drain/idempotence plus a test-only
# short-deadline stuck-writer positive control. No Vulkan dependency.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/tam_shutdown_selftest.cpp)
    add_executable(tam-shutdown-selftest
        tests/tam_shutdown_selftest.cpp tam_bc7_cache.cpp)
    target_include_directories(tam-shutdown-selftest PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_definitions(tam-shutdown-selftest PRIVATE
        TAM_SHUTDOWN_SELFTEST TAM_SHUTDOWN_TIMEOUT_MS=300)   # [TAM-ABANDON] was 100: room for the 100 ms stop-drain cap
    if(MSVC)
        target_compile_options(tam-shutdown-selftest PRIVATE /EHsc /W4)
    endif()
endif()

# Mission 44a: Vulkan-free production scene-store fixture.  Run once with the
# default and once with OPENGIRL_PART_SHELTER=0 for the detector-power NEGCTL.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/part_admission_selftest.cpp)
    add_executable(part-admission-selftest
        tests/part_admission_selftest.cpp
        scene_object_manager.cpp job_system.cpp thread_ledger.cpp)
    target_include_directories(part-admission-selftest PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_definitions(part-admission-selftest PRIVATE
        RENDERER_DLL_EXPORT NOMINMAX)
    if(MSVC)
        target_compile_options(part-admission-selftest PRIVATE /EHsc /W4)
    endif()
endif()

# scSnap R1 (2026-09-04): Vulkan-free correctness fixture for the seq-ordered
# journal drains (scene_journal_drain / scene_xform_drain). Modelled on
# part-admission-selftest above; same engine link set, no Vulkan dependency.
# Lane A rung #2 (2026-09-24): the XformRec mirror + per-lid stamps against the real store,
# randomized writer sequences incl. the removeBatch cascade; `negctl` arg = the anti-vacuity run.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/scene_gen_selftest.cpp)
    add_executable(scene-gen-selftest
        tests/scene_gen_selftest.cpp
        scene_object_manager.cpp scene_resolve.cpp job_system.cpp thread_ledger.cpp)
    target_include_directories(scene-gen-selftest PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_definitions(scene-gen-selftest PRIVATE
        RENDERER_DLL_EXPORT NOMINMAX)
endif()

# [DUMP-B] lane-DEVTOOLS 2026-12-01: the terminate dump's fault stash end to end (HangWatchdog_NoteAv ->
# exception stream + register pages + BGVEH comment). Children A-D under `--out <dir>`; `--check <dmp>` = the
# stash gate on one dump (a pre-DUMP-B dump must FAIL it). Vulkan-free; hang_watchdog.cpp's link set.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/termdump_fault_selftest.cpp)
    add_executable(termdump-fault-selftest
        tests/termdump_fault_selftest.cpp
        hang_watchdog.cpp thread_ledger.cpp job_system.cpp)
    target_include_directories(termdump-fault-selftest PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_definitions(termdump-fault-selftest PRIVATE
        RENDERER_DLL_EXPORT NOMINMAX)
endif()

if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/scene_snapshot_selftest.cpp)
    add_executable(scene-snapshot-selftest
        tests/scene_snapshot_selftest.cpp
        scene_object_manager.cpp job_system.cpp thread_ledger.cpp)
    target_include_directories(scene-snapshot-selftest PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_definitions(scene-snapshot-selftest PRIVATE
        RENDERER_DLL_EXPORT NOMINMAX)
    if(MSVC)
        target_compile_options(scene-snapshot-selftest PRIVATE /EHsc /W4)
    endif()
endif()

# [SEATKEEP] lane-BUG 2026-11-17: removeBatch keeps a SEATED avatar (attachments too) when only its
# seat is killed, at its world transform. scene-gen-selftest's link set (scene_resolve.cpp needed).
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/seat_keep_selftest.cpp)
    add_executable(seat-keep-selftest
        tests/seat_keep_selftest.cpp
        scene_object_manager.cpp scene_resolve.cpp job_system.cpp thread_ledger.cpp)
    target_include_directories(seat-keep-selftest PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_definitions(seat-keep-selftest PRIVATE
        RENDERER_DLL_EXPORT NOMINMAX)
endif()

# [LIGHTDEPTH] lane-BUG 2026-11-26: the avatar-rooted light batch (scene_attach_live_world_pos_batch) equals the
# per-lid scene_attach_live_world_pos at levels 1..17, per-lid reach = kAttachLiveMaxParents (16);
# `--negctl-cap4` = the anti-vacuity run (the pre-fix '> 4' refusal; must FAIL). seat-keep-selftest's link set.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/attach_live_depth_selftest.cpp)
    add_executable(attach-live-depth-selftest
        tests/attach_live_depth_selftest.cpp
        scene_object_manager.cpp scene_resolve.cpp job_system.cpp thread_ledger.cpp)
    target_include_directories(attach-live-depth-selftest PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_definitions(attach-live-depth-selftest PRIVATE
        RENDERER_DLL_EXPORT NOMINMAX)
endif()

# scSnap R2 (2026-09-04): Vulkan-free fixture for scene_snapshot_advance with the
# F1 view-level harness (a C++ model of the Haskell dispatcher). Same link set.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/scene_snapshot_advance_selftest.cpp)
    add_executable(scene-snapshot-advance-selftest
        tests/scene_snapshot_advance_selftest.cpp
        scene_object_manager.cpp job_system.cpp thread_ledger.cpp)
    target_include_directories(scene-snapshot-advance-selftest PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_definitions(scene-snapshot-advance-selftest PRIVATE
        RENDERER_DLL_EXPORT NOMINMAX)
    if(MSVC)
        target_compile_options(scene-snapshot-advance-selftest PRIVATE /EHsc /W4)
    endif()
endif()

# The store's camera query now uses the authoritative transform composition.
# Keep that body's -ffp-contract=off property in these Vulkan-free store fixtures too.
foreach(store_fixture standing-orphan-census-selftest avatar-wait-snapshot-selftest
        part-admission-selftest scene-snapshot-selftest scene-snapshot-advance-selftest)
    if(TARGET ${store_fixture})
        target_sources(${store_fixture} PRIVATE scene_resolve.cpp)
    endif()
endforeach()

# V1 NEGCTL pre-bench witness (board _NEXTRUNG_BOARD_2026-08-10.md  4.5).
# Header-only, no Vulkan, no engine link -- so the NEGCTLs can be witnessed
# before the bench is released, which is the whole discipline: "a control that
# cannot fire proves nothing", and [FBSORT] NEGCTL v1 correctly BLOCKED a merge
# for exactly this. Builds in ~1 s and is a hard gate on the V1 build.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/shadow_trigger_selftest.cpp)
    add_executable(shadow-trigger-selftest tests/shadow_trigger_selftest.cpp)
    if(MSVC)
        target_compile_options(shadow-trigger-selftest PRIVATE /EHsc /W4)
    endif()
endif()

# KHR_texture_transform convention witness: header-only/no Vulkan. It verifies
# the direct glTF origin pivot, explicit-identity byte stability, and the known
# five-float representation limit for rotated non-uniform scale.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/khr_texture_transform_selftest.cpp)
    add_executable(khr-texture-transform-selftest
        tests/khr_texture_transform_selftest.cpp)
    target_include_directories(khr-texture-transform-selftest PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR})
    if(MSVC)
        target_compile_options(khr-texture-transform-selftest PRIVATE /EHsc /W4)
    endif()
endif()

# PBR core channel contract: header-only/no Vulkan. It covers the exact
# eligibility matrix, factor/channel composition, cache identity, and named
# negative controls before any owner visual run.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/pbr_material_core_selftest.cpp)
    add_executable(pbr-material-core-selftest
        tests/pbr_material_core_selftest.cpp)
    target_include_directories(pbr-material-core-selftest PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_definitions(pbr-material-core-selftest PRIVATE
        PBR_SHADER_SOURCE_DIR="${CMAKE_CURRENT_SOURCE_DIR}/shaders")
    if(MSVC)
        target_compile_options(pbr-material-core-selftest PRIVATE /EHsc /W4)
    endif()
endif()

# PBR phase-2 engine-local replay probe. A locked row stream drives numerical
# texel/factor inputs through the same pure composition contract used above.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/pbr_channel_replay_probe.cpp)
    add_executable(pbr-channel-replay-probe
        tests/pbr_channel_replay_probe.cpp)
    target_include_directories(pbr-channel-replay-probe PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_definitions(pbr-channel-replay-probe PRIVATE
        PBR_REPLAY_ROWS_PATH="${CMAKE_CURRENT_SOURCE_DIR}/tests/pbr_channel_replay_rows.csv")
    if(MSVC)
        target_compile_options(pbr-channel-replay-probe PRIVATE /EHsc /W4)
    endif()
endif()

# PBR phase-3 exact per-slot KHR transform replay and named order/slot controls.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/pbr_transform_replay_probe.cpp)
    add_executable(pbr-transform-replay-probe
        tests/pbr_transform_replay_probe.cpp)
    target_include_directories(pbr-transform-replay-probe PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_definitions(pbr-transform-replay-probe PRIVATE
        PBR_TRANSFORM_ROWS_PATH="${CMAKE_CURRENT_SOURCE_DIR}/tests/pbr_transform_replay_rows.csv")
    if(MSVC)
        target_compile_options(pbr-transform-replay-probe PRIVATE /EHsc /W4)
    endif()
endif()

# PBR G4-C complete glTF core sampler-state bijection. Header-only/no Vulkan;
# all 108 effective filter/wrap tuples and powered alias controls run anywhere.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/pbr_sampler_policy_probe.cpp)
    add_executable(pbr-sampler-policy-probe
        tests/pbr_sampler_policy_probe.cpp)
    target_include_directories(pbr-sampler-policy-probe PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR})
    if(MSVC)
        target_compile_options(pbr-sampler-policy-probe PRIVATE /EHsc /W4)
    endif()
endif()

# PBR G2B-A alpha classification replay. Locked rows cover all three modes,
# the MASK equality boundary, and both preregistered negative controls.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/pbr_alpha_replay_probe.cpp)
    add_executable(pbr-alpha-replay-probe
        tests/pbr_alpha_replay_probe.cpp)
    target_include_directories(pbr-alpha-replay-probe PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_definitions(pbr-alpha-replay-probe PRIVATE
        PBR_ALPHA_ROWS_PATH="${CMAKE_CURRENT_SOURCE_DIR}/tests/pbr_alpha_replay_rows.csv")
    if(MSVC)
        target_compile_options(pbr-alpha-replay-probe PRIVATE /EHsc /W4)
    endif()
endif()

# PBR G2B-B static visible cull selection replay. Locked rows cover the exact
# arm x PBR x double-sided matrix plus direct/MDI order and inversion controls.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/pbr_cull_selection_probe.cpp)
    add_executable(pbr-cull-selection-probe
        tests/pbr_cull_selection_probe.cpp)
    target_include_directories(pbr-cull-selection-probe PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_definitions(pbr-cull-selection-probe PRIVATE
        PBR_CULL_ROWS_PATH="${CMAKE_CURRENT_SOURCE_DIR}/tests/pbr_cull_selection_rows.csv")
    if(MSVC)
        target_compile_options(pbr-cull-selection-probe PRIVATE /EHsc /W4)
    endif()
endif()

# PBR G2B-D transparent-order identity witness. Locked mixed legacy/PBR rows
# exercise the exact production comparator, parallel permutation, non-instanced
# batch identity, and the ascending-polarity negative control.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/pbr_transparent_order_probe.cpp)
    add_executable(pbr-transparent-order-probe
        tests/pbr_transparent_order_probe.cpp)
    target_include_directories(pbr-transparent-order-probe PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_definitions(pbr-transparent-order-probe PRIVATE
        PBR_ORDER_ROWS_PATH="${CMAKE_CURRENT_SOURCE_DIR}/tests/pbr_transparent_order_rows.csv")
    if(MSVC)
        target_compile_options(pbr-transparent-order-probe PRIVATE /EHsc /W4)
    endif()
endif()

# PBR G3-B pure tangent-frame consumption witness. Locked directional rows
# cover orthonormalization, mirrored handedness, face flips, and fallback.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/pbr_tangent_frame_probe.cpp)
    add_executable(pbr-tangent-frame-probe
        tests/pbr_tangent_frame_probe.cpp)
    target_include_directories(pbr-tangent-frame-probe PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_definitions(pbr-tangent-frame-probe PRIVATE
        PBR_TANGENT_ROWS_PATH="${CMAKE_CURRENT_SOURCE_DIR}/tests/pbr_tangent_frame_rows.csv")
    if(MSVC)
        target_compile_options(pbr-tangent-frame-probe PRIVATE /EHsc /W4)
    endif()
endif()

# PBR G3-C current tangent-generator parity seam. The pure probe locks the
# production engine derivative/finalization for standard/mirrored/degenerate UVs.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/pbr_tangent_generate_probe.cpp)
    add_executable(pbr-tangent-generate-probe
        tests/pbr_tangent_generate_probe.cpp)
    target_include_directories(pbr-tangent-generate-probe PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_definitions(pbr-tangent-generate-probe PRIVATE
        PBR_TANGENT_GENERATE_ROWS_PATH="${CMAKE_CURRENT_SOURCE_DIR}/tests/pbr_tangent_generate_rows.csv")
    if(MSVC)
        target_compile_options(pbr-tangent-generate-probe PRIVATE /EHsc /W4)
    endif()
endif()

# [FRAMEFIX] (lane-MAT 2026-10-17) a transformed normal map's frame (pbr_tangent_frame.glsl pbrMapTangentFrame,
# mirror pbr_tangent_frame.h) vs GEOMETRIC truth through the real packing (uv_transform_matrix.h); the unfixed frame
# is the planted NEG and must fail; the GLSL helper text is locked to the mirror. Pure CPU, no GPU.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/pbr_map_frame_probe.cpp)
    add_executable(pbr-map-frame-probe tests/pbr_map_frame_probe.cpp)
    target_include_directories(pbr-map-frame-probe PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_definitions(pbr-map-frame-probe PRIVATE
        PBR_TANGENT_FRAME_GLSL_PATH="${CMAKE_CURRENT_SOURCE_DIR}/shaders/pbr_tangent_frame.glsl")
endif()

# PBR G3-D emissive/direct-light isolation witness. Locked rows cover zero,
# below/above-knee emission, and a direct-light A/B pair.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/pbr_emissive_compose_probe.cpp)
    add_executable(pbr-emissive-compose-probe
        tests/pbr_emissive_compose_probe.cpp)
    target_include_directories(pbr-emissive-compose-probe PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR})
    target_compile_definitions(pbr-emissive-compose-probe PRIVATE
        PBR_EMISSIVE_ROWS_PATH="${CMAKE_CURRENT_SOURCE_DIR}/tests/pbr_emissive_compose_rows.csv")
    if(MSVC)
        target_compile_options(pbr-emissive-compose-probe PRIVATE /EHsc /W4)
    endif()
endif()

# Crash-classifier witness: pure injected addresses only. This target never
# installs the VEH and never raises an exception, so classifier discrimination
# can be verified without manufacturing a crash.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/crash_classifier_selftest.cpp)
    add_executable(crash-classifier-selftest tests/crash_classifier_selftest.cpp)
    target_include_directories(crash-classifier-selftest PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR})
    if(MSVC)
        target_compile_options(crash-classifier-selftest PRIVATE /EHsc /W4)
    endif()
endif()

# C2 capacity-aware palette-frame chunk planner. Header-only/no Vulkan so the
# >120 and forced-low-cap boundary can fire synthetically on every developer box.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/palframe_chunk_selftest.cpp)
    add_executable(palframe-chunk-selftest tests/palframe_chunk_selftest.cpp)
    target_include_directories(palframe-chunk-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
    if(MSVC)
        target_compile_options(palframe-chunk-selftest PRIVATE /EHsc /W4)
    endif()
endif()

if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/../app/main.cpp)
    set(APP_SRC_DIR ${CMAKE_CURRENT_SOURCE_DIR}/../app)
    add_executable(sl-viewer WIN32
        ${APP_SRC_DIR}/main.cpp
        ${APP_SRC_DIR}/app.cpp
        ${APP_SRC_DIR}/input.cpp
        ${APP_SRC_DIR}/network/sl_login.cpp
        ${APP_SRC_DIR}/network/sl_circuit.cpp
        ${APP_SRC_DIR}/network/sl_caps.cpp
        ${APP_SRC_DIR}/network/sl_message_handler.cpp
        ${APP_SRC_DIR}/network/sl_object_cache.cpp
        ${APP_SRC_DIR}/foundation/types.cpp
        ${APP_SRC_DIR}/foundation/log.cpp
        ${APP_SRC_DIR}/foundation/config.cpp
        ${APP_SRC_DIR}/foundation/filesystem.cpp
        ${APP_SRC_DIR}/foundation/image_decode.cpp
        ${APP_SRC_DIR}/foundation/thread_pool.cpp
        ${APP_SRC_DIR}/texture_stream.cpp
        ${APP_SRC_DIR}/mesh_stream.cpp
        ${APP_SRC_DIR}/prim_mesh.cpp
        tests/bridge_stubs.cpp
    )
    target_include_directories(sl-viewer PRIVATE
        ${APP_SRC_DIR}
        ${APP_SRC_DIR}/foundation
        ${CMAKE_SOURCE_DIR}/../../vendor/viewer/build-vc180-64/packages/include/openjpeg
        ${CMAKE_SOURCE_DIR}/../../vendor/viewer/build-vc180-64/packages/include/zlib-ng
    )
    target_link_libraries(sl-viewer PRIVATE sl-engine-lib rpcrt4 winhttp bcrypt ws2_32
        ${CMAKE_SOURCE_DIR}/../../vendor/viewer/build-vc180-64/packages/lib/release/openjp2.lib
        ${CMAKE_SOURCE_DIR}/../../vendor/viewer/build-vc180-64/packages/lib/release/zlib.lib
    )
    target_compile_definitions(sl-viewer PRIVATE WIN32_LEAN_AND_MEAN)
    if(MSVC)
        target_compile_options(sl-viewer PRIVATE /EHsc /W4)
        target_link_options(sl-viewer PRIVATE /STACK:4194304)
    endif()
endif()

# --- Shader compilation ---
find_program(GLSLC glslc HINTS "$ENV{VULKAN_SDK}/Bin")

if(NOT GLSLC)
    message(FATAL_ERROR "glslc not found. Install the Vulkan SDK or add glslc to PATH.")
endif()

set(SHADER_SRC_DIR ${CMAKE_CURRENT_SOURCE_DIR}/shaders)

# [lane M GI2 10-10] the ladder builder's GPU kernels are EMBEDDED in ladder_gpu.cpp as SPIR-V words (glslc -mfmt=c), not
# runtime .spv files, so they stay out of SHADER_SOURCES. Port gate: the words' md5 begins C04DDF95 (cert) / D4A8501A (flip).
set(LADDER_GPU_INC_DIR ${CMAKE_CURRENT_BINARY_DIR}/ladder_gpu_inc)
file(MAKE_DIRECTORY ${LADDER_GPU_INC_DIR})
set(LADDER_GPU_INCS "")
foreach(k certgpu flipgpu pix_raster pix_cmp)   # [HYB3 item 2] + the pixel screen's two kernels (ladder_pixgpu.cpp)
  # glslc from Vulkan SDK 1.4.350.0 crashes at -O on the two pix kernels, so they build without -O.
  if("${k}" MATCHES "^pix_")
    set(LADDER_GLSLC_OPT "")
  else()
    set(LADDER_GLSLC_OPT -O)
  endif()
  add_custom_command(OUTPUT ${LADDER_GPU_INC_DIR}/ladder_${k}.inc
      COMMAND ${GLSLC} --target-env=vulkan1.2 ${LADDER_GLSLC_OPT} -mfmt=c ${SHADER_SRC_DIR}/ladder_${k}.comp -o ${LADDER_GPU_INC_DIR}/ladder_${k}.inc
      DEPENDS ${SHADER_SRC_DIR}/ladder_${k}.comp
      COMMENT "Embedding ladder_${k}.comp -> SPIR-V words")
  list(APPEND LADDER_GPU_INCS ${LADDER_GPU_INC_DIR}/ladder_${k}.inc)
endforeach()
target_sources(sl-engine-lib PRIVATE ${LADDER_GPU_INCS})
target_include_directories(sl-engine-lib PRIVATE ${LADDER_GPU_INC_DIR})
set_source_files_properties(ladder_gpu.cpp PROPERTIES OBJECT_DEPENDS "${LADDER_GPU_INCS}")
set_source_files_properties(ladder_pixgpu.cpp PROPERTIES OBJECT_DEPENDS "${LADDER_GPU_INCS}")
# [lane M GI2 r2 10-10] the builder-GPU service's QC + NEG controls (Envy's GI1 review F1 / F2 / F3 / F5 / F7):
#   ladder-gpu-selftest [deviceIndex]   exit 0 = every check PASS and every NEG FIRED
add_executable(ladder-gpu-selftest tests/ladder_gpu_selftest.cpp tests/bridge_stubs.cpp)
target_link_libraries(ladder-gpu-selftest PRIVATE sl-engine-lib)
# [HYB3 item 5 lane-OP 10-17] desk gates 6a' (product == bench operator path), 6b' (the scheduler through the product
# wrappers == lane-QD's reference picks) and 6e (the runtime selection over assembled blobs, 1080p + 2160p, + NEG).
#   hyb-ladder-selftest <gpx6 rows.tsv> <t6 picks.tsv> <CLM bindir> <out.tsv>
add_executable(hyb-ladder-selftest tests/hyb_ladder_selftest.cpp tests/bridge_stubs.cpp)
target_link_libraries(hyb-ladder-selftest PRIVATE sl-engine-lib)
# hyb-geotier-neg: the geo tier record's NEG unit (geocert review 8227ef03): a cached single-tier geo judged at another tier
#   is REFUSED (geo FAIL, or the full geo). No arguments; exit 0 = PASS.
add_executable(hyb-geotier-neg tests/hyb_geotier_neg.cpp tests/bridge_stubs.cpp)
target_link_libraries(hyb-geotier-neg PRIVATE sl-engine-lib)
# qdop-cancel-unit: the operator's cancel poll (ON1 review A2): nullptr == never-true byte-identical; a true predicate stops
#   within 256 pops with no trailing snapshots. No arguments; exit 0 = PASS.
add_executable(qdop-cancel-unit tests/qdop_cancel_unit.cpp tests/bridge_stubs.cpp)
target_link_libraries(qdop-cancel-unit PRIVATE sl-engine-lib)
# [HYB3 item 5 lane-OP 10-17] the engine decode vs qd's CLM decode, bit for bit on the operator's input + the operator's output.
#   hyb-decode-eq <items.tsv key TAB asset.mesh> <CLM bindir> <out.tsv>
add_executable(hyb-decode-eq tests/hyb_decode_eq.cpp tests/bridge_stubs.cpp)
target_link_libraries(hyb-decode-eq PRIVATE sl-engine-lib)
# [WORNNRM lane-LOOK 2026-12-22] a worn mesh's normals + tangents agree with the geometry the loader itself draws (files in
#   test/fixtures/worn_normals). worn-normals-selftest <that dir> [dump.bin] | neg <that dir> | time <dir of *.mesh> [rounds]
add_executable(worn-normals-selftest tests/worn_normals_test.cpp tests/bridge_stubs.cpp)
target_link_libraries(worn-normals-selftest PRIVATE sl-engine-lib)
# [HYB3 item 5 lane-OP 10-17, Envy ruling 6bed943e] the reference CLM bins from the ENGINE decoder (the product's operator
# input), gated bit for bit against the shipped DLL's exported decode, a read-back and the operator's levels; --neg plants 1 bit.
#   hyb-engine-bins <items.tsv key TAB asset.mesh> <outdir> [--dll <sl-engine-dll.dll>] [--neg]
add_executable(hyb-engine-bins tests/hyb_engine_bins.cpp tests/bridge_stubs.cpp)
target_link_libraries(hyb-engine-bins PRIVATE sl-engine-lib)
# [lane-OP 10-17, ruling 6bed943e item 4] which creator LOD the decode ships per mesh, and why (HIGH > 65,536 vertices = overflow).
#   hyb-lod-census <dir of *.mesh | items.tsv> <out.tsv>
add_executable(hyb-lod-census tests/hyb_lod_census.cpp tests/bridge_stubs.cpp)
target_link_libraries(hyb-lod-census PRIVATE sl-engine-lib)
set(SHADER_OUT_DIR ${CMAKE_CURRENT_BINARY_DIR}/shaders)
file(MAKE_DIRECTORY ${SHADER_OUT_DIR})
set(PBR_TANGENT_FRAME_INCLUDE ${SHADER_SRC_DIR}/pbr_tangent_frame.glsl)
set(PBR_EMISSIVE_INCLUDE ${SHADER_SRC_DIR}/pbr_emissive.glsl)

set(SHADER_SOURCES
    ${SHADER_SRC_DIR}/ui_frost.comp
    ${SHADER_SRC_DIR}/triangle.vert
    ${SHADER_SRC_DIR}/triangle.frag
    ${SHADER_SRC_DIR}/textured.vert
    ${SHADER_SRC_DIR}/textured.frag
    ${SHADER_SRC_DIR}/pbr.vert
    ${SHADER_SRC_DIR}/shadow.vert
    ${SHADER_SRC_DIR}/shadow_alpha.vert
    ${SHADER_SRC_DIR}/shadow_alpha.frag
    ${SHADER_SRC_DIR}/gbuffer.vert
    ${SHADER_SRC_DIR}/gbuffer.frag
    ${SHADER_SRC_DIR}/lighting.vert
    ${SHADER_SRC_DIR}/lighting.frag
    ${SHADER_SRC_DIR}/forward.frag
    ${SHADER_SRC_DIR}/bloom_extract.frag
    ${SHADER_SRC_DIR}/bloom_blur.frag
    ${SHADER_SRC_DIR}/composite.frag
    ${SHADER_SRC_DIR}/fxaa.frag
    ${SHADER_SRC_DIR}/brdf_lut.frag
    ${SHADER_SRC_DIR}/equirect_to_cube.frag
    ${SHADER_SRC_DIR}/irradiance_convolve.frag
    ${SHADER_SRC_DIR}/prefilter_env.frag
    ${SHADER_SRC_DIR}/skinned_gbuffer.vert
    ${SHADER_SRC_DIR}/skinned_gbuffer_xmat.vert
    ${SHADER_SRC_DIR}/gbuffer_xmat_nu.frag
    ${SHADER_SRC_DIR}/gbuffer_xmat_dyn.frag
    ${SHADER_SRC_DIR}/skinned_pbr.vert
    ${SHADER_SRC_DIR}/skinned_shadow.vert
    ${SHADER_SRC_DIR}/terrain_gbuffer.frag
    ${SHADER_SRC_DIR}/water.vert
    ${SHADER_SRC_DIR}/water.frag
    ${SHADER_SRC_DIR}/water_high.vert
    ${SHADER_SRC_DIR}/water_high.frag
    ${SHADER_SRC_DIR}/water_high_under.vert
    ${SHADER_SRC_DIR}/water_high_under.frag
    ${SHADER_SRC_DIR}/water_high_waves.comp
    ${SHADER_SRC_DIR}/water_high_light.comp
    ${SHADER_SRC_DIR}/water_high_foam.comp
    ${SHADER_SRC_DIR}/water_high_stand.comp
    ${SHADER_SRC_DIR}/water_high_copy.comp
    ${SHADER_SRC_DIR}/hiz_downsample.comp
    ${SHADER_SRC_DIR}/grid_weld.comp  # R7.1 GPU grid-weld decimation (pass1)
    ${SHADER_SRC_DIR}/ui.vert
    ${SHADER_SRC_DIR}/ui.frag
    ${SHADER_SRC_DIR}/hud.vert
    ${SHADER_SRC_DIR}/hud.frag
    ${SHADER_SRC_DIR}/particle.vert
    ${SHADER_SRC_DIR}/particle.frag
    ${SHADER_SRC_DIR}/particle_sim.comp
    ${SHADER_SRC_DIR}/sky.vert
    ${SHADER_SRC_DIR}/sky.frag
    ${SHADER_SRC_DIR}/portal.vert
    ${SHADER_SRC_DIR}/portal.frag
    ${SHADER_SRC_DIR}/gpu_cull.comp
    ${SHADER_SRC_DIR}/skin_combined.comp
    ${SHADER_SRC_DIR}/bc7_encode.comp
    ${SHADER_SRC_DIR}/p0_probe.comp
    ${SHADER_SRC_DIR}/anim_unit.comp
    ${SHADER_SRC_DIR}/anim_unit_batch.comp
    ${SHADER_SRC_DIR}/fsr_rcas.frag
    ${SHADER_SRC_DIR}/ssao.frag
    ${SHADER_SRC_DIR}/ssao_blur.frag
    ${SHADER_SRC_DIR}/volumetric.frag
    ${SHADER_SRC_DIR}/volumetric_upsample.frag
    ${SHADER_SRC_DIR}/rt_shadow.rgen
    ${SHADER_SRC_DIR}/rt_shadow.rmiss
    ${SHADER_SRC_DIR}/rt_shadow.rchit
    ${SHADER_SRC_DIR}/rt_reflect.rgen
    ${SHADER_SRC_DIR}/rt_reflect.rmiss
    ${SHADER_SRC_DIR}/rt_reflect.rchit
)

set(SPIRV_OUTPUTS)
# VQUANT: the production skinned vertex modules read the quantised GPU record (engine/skin_vertex_gpu.h,
# kSkinGpuFormat). The plain <name>.vert.spv stays the legacy 84 B module (OPENGIRL_SKIN_VQ=0, the
# position16 variants, and the VQ probe's reference clones). Keep -DOPENGIRL_SKIN_VQ == kSkinGpuFormat.
set(SKIN_VQ_FORMAT 3)
foreach(SKIN_SHADER skinned_gbuffer skinned_gbuffer_xmat skinned_pbr skinned_shadow)
    set(VQ_SPV ${SHADER_OUT_DIR}/${SKIN_SHADER}_vq.vert.spv)
    add_custom_command(OUTPUT ${VQ_SPV}
        COMMAND ${GLSLC} -DOPENGIRL_SKIN_VQ=${SKIN_VQ_FORMAT} ${SHADER_SRC_DIR}/${SKIN_SHADER}.vert -o ${VQ_SPV}
        DEPENDS ${SHADER_SRC_DIR}/${SKIN_SHADER}.vert ${SHADER_SRC_DIR}/skin_vertex_input.glsl ${SHADER_SRC_DIR}/skinning.glsl ${SHADER_SRC_DIR}/skin_combined.glsl ${SHADER_SRC_DIR}/skin_pos16.glsl)
    list(APPEND SPIRV_OUTPUTS ${VQ_SPV})
endforeach()
# Actual 80-byte packed input variants; the fp32 modules stay independently compiled.
foreach(SKIN_SHADER skinned_gbuffer skinned_gbuffer_xmat skinned_pbr skinned_shadow)
    set(POS16_SPV ${SHADER_OUT_DIR}/${SKIN_SHADER}_pos16.vert.spv)
    add_custom_command(OUTPUT ${POS16_SPV}
        COMMAND ${GLSLC} -DOPENGIRL_SKIN_POS16=1 ${SHADER_SRC_DIR}/${SKIN_SHADER}.vert -o ${POS16_SPV}
        DEPENDS ${SHADER_SRC_DIR}/${SKIN_SHADER}.vert ${SHADER_SRC_DIR}/skin_vertex_input.glsl ${SHADER_SRC_DIR}/skin_pos16.glsl ${SHADER_SRC_DIR}/skinning.glsl ${SHADER_SRC_DIR}/skin_combined.glsl)
    list(APPEND SPIRV_OUTPUTS ${POS16_SPV})
endforeach()

foreach(SHADER ${SHADER_SOURCES})
    get_filename_component(SHADER_NAME ${SHADER} NAME)
    set(SPIRV_FILE ${SHADER_OUT_DIR}/${SHADER_NAME}.spv)
    # RT shaders (.rgen, .rmiss, .rchit) require Vulkan 1.2 target
    set(GLSLC_FLAGS "")
    if(SHADER_NAME MATCHES "\\.(rgen|rmiss|rchit|rint|rahit|rcall)$")
        set(GLSLC_FLAGS "--target-env=vulkan1.2")
    endif()
    # [SKMERGE-XMAT] GL_EXT_nonuniform_qualifier needs the 1.2 target too
    if(SHADER_NAME STREQUAL "gbuffer_xmat_nu.frag")
        set(GLSLC_FLAGS "--target-env=vulkan1.2")
    endif()
    set(SHADER_DEPENDS ${SHADER})
    if(SHADER_NAME MATCHES "^skinned_.*[.]vert$")
        list(APPEND SHADER_DEPENDS ${SHADER_SRC_DIR}/skinning.glsl ${SHADER_SRC_DIR}/skin_combined.glsl ${SHADER_SRC_DIR}/skin_pos16.glsl ${SHADER_SRC_DIR}/skin_vertex_input.glsl)
    endif()
    if(SHADER_NAME MATCHES "^(gbuffer|gbuffer_xmat_dyn|gbuffer_xmat_nu|forward)\\.frag$")
        list(APPEND SHADER_DEPENDS ${PBR_TANGENT_FRAME_INCLUDE})
    endif()
    if(SHADER_NAME MATCHES "^(lighting|forward)\\.frag$")
        list(APPEND SHADER_DEPENDS ${PBR_EMISSIVE_INCLUDE} ${SHADER_SRC_DIR}/reflection_probe.glsl ${SHADER_SRC_DIR}/reflection_selector.glsl ${SHADER_SRC_DIR}/pbr_clearcoat_zero.glsl ${SHADER_SRC_DIR}/pbr_brdf_sample.glsl ${SHADER_SRC_DIR}/local_light.glsl ${CMAKE_CURRENT_SOURCE_DIR}/reflection_bindings.h)
    endif()
    # [VOLUMETRIC V1] both passes include the shared scene-UBO prefix; the march reuses LLAW.
    if(SHADER_NAME MATCHES "^volumetric(_upsample)?\\.frag$")
        list(APPEND SHADER_DEPENDS ${SHADER_SRC_DIR}/volumetric_common.glsl ${SHADER_SRC_DIR}/local_light.glsl)
    endif()
    # the water mirrors the sky it is drawn under: both run the same atmosphere code
    if(SHADER_NAME MATCHES "^(sky[.]frag|water[.]vert)$")
        list(APPEND SHADER_DEPENDS ${SHADER_SRC_DIR}/sky_atmosphere.glsl)
    endif()
    if(SHADER_NAME STREQUAL "water.frag")
        list(APPEND SHADER_DEPENDS ${SHADER_SRC_DIR}/water_own_waves.glsl)
    endif()
    if(SHADER_NAME MATCHES "^water_high")
        list(APPEND SHADER_DEPENDS ${SHADER_SRC_DIR}/water_high.glsl ${SHADER_SRC_DIR}/water_air.glsl ${SHADER_SRC_DIR}/water_own_waves.glsl)
    endif()
    if(SHADER_NAME MATCHES "^(gbuffer|gbuffer_xmat_dyn|gbuffer_xmat_nu|forward|lighting)[.]frag$")
        list(APPEND SHADER_DEPENDS ${SHADER_SRC_DIR}/legacy_specular.glsl)
    endif()
    add_custom_command(
        OUTPUT ${SPIRV_FILE}
        COMMAND ${GLSLC} ${GLSLC_FLAGS} ${SHADER} -o ${SPIRV_FILE}
        DEPENDS ${SHADER_DEPENDS}
        COMMENT "Compiling ${SHADER_NAME} -> SPIR-V"
    )
    list(APPEND SPIRV_OUTPUTS ${SPIRV_FILE})
endforeach()

add_custom_target(shaders ALL DEPENDS ${SPIRV_OUTPUTS})

add_executable(reflection-capture-descriptors-selftest tests/reflection_capture_descriptors_selftest.cpp)
target_include_directories(reflection-capture-descriptors-selftest PRIVATE ${Vulkan_INCLUDE_DIRS})

set(SELECTOR_ORACLE_SPV ${CMAKE_CURRENT_BINARY_DIR}/reflection-selector-oracle.spv)
add_custom_command(OUTPUT ${SELECTOR_ORACLE_SPV}
    COMMAND ${GLSLC} --target-env=vulkan1.2 ${CMAKE_CURRENT_SOURCE_DIR}/tests/reflection_selector_oracle.comp -o ${SELECTOR_ORACLE_SPV}
    DEPENDS tests/reflection_selector_oracle.comp shaders/reflection_selector.glsl)
add_executable(reflection-selector-gpu-selftest tests/reflection_selector_gpu_selftest.cpp ${SELECTOR_ORACLE_SPV})
target_link_libraries(reflection-selector-gpu-selftest PRIVATE Vulkan::Vulkan)
set(CLEARCOAT_ORACLE_SPV ${CMAKE_CURRENT_BINARY_DIR}/pbr-clearcoat-oracle.spv)
add_custom_command(OUTPUT ${CLEARCOAT_ORACLE_SPV}
    COMMAND ${GLSLC} --target-env=vulkan1.2 ${CMAKE_CURRENT_SOURCE_DIR}/tests/pbr_clearcoat_zero_oracle.comp -o ${CLEARCOAT_ORACLE_SPV}
    DEPENDS tests/pbr_clearcoat_zero_oracle.comp shaders/pbr_clearcoat_zero.glsl)
add_custom_target(pbr-clearcoat-gpu-oracle DEPENDS ${CLEARCOAT_ORACLE_SPV} reflection-selector-gpu-selftest)
set(BRDF_ORACLE_SPV ${CMAKE_CURRENT_BINARY_DIR}/pbr-brdf-oracle.spv)
add_custom_command(OUTPUT ${BRDF_ORACLE_SPV}
    COMMAND ${GLSLC} --target-env=vulkan1.2 ${CMAKE_CURRENT_SOURCE_DIR}/tests/pbr_brdf_oracle.comp -o ${BRDF_ORACLE_SPV}
    DEPENDS tests/pbr_brdf_oracle.comp shaders/pbr_brdf_sample.glsl)
add_custom_target(pbr-brdf-gpu-oracle DEPENDS ${BRDF_ORACLE_SPV} reflection-selector-gpu-selftest)

# Copy compiled shaders next to DLL output
add_custom_command(TARGET sl-engine-dll POST_BUILD
    COMMAND ${CMAKE_COMMAND} -E copy_directory
        ${SHADER_OUT_DIR}
        $<TARGET_FILE_DIR:sl-engine-dll>/shaders
    COMMENT "Copying SPIR-V shaders to DLL output directory"
)

# Optional targets — only add dependencies/copies when they exist
if(TARGET sl-engine)
    add_dependencies(sl-engine shaders)
    add_custom_command(TARGET sl-engine POST_BUILD
        COMMAND ${CMAKE_COMMAND} -E copy_directory
            ${SHADER_OUT_DIR}
            $<TARGET_FILE_DIR:sl-engine>/shaders
        COMMENT "Copying SPIR-V shaders to engine output directory"
    )
endif()
# R7.2 fidelity gate (2026-09-18): the topology + area (integral) probe for the replacement
# decimator. It links the REAL operator (mesh_simplify.cpp) and the REAL old weld
# (mesh_decimate.cpp) and measures both against analytic primitives whose area and Euler
# characteristic are known exactly, refusing to judge if its own accounting is wrong.
# This is the gate that retires the R7.1 grid weld (measured: a sphere at the shipped 8% band kept
# 6.5% of its area with chi 2->16 and 77 boundary edges) and it must be run before any band
# operator is accepted. Build: ninja -C <build> genlod-fidelity-probe
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/genlod_fidelity_probe.cpp)
  add_executable(genlod-fidelity-probe
    tests/genlod_fidelity_probe.cpp
    mesh_simplify.cpp
    mesh_simplify_seams.cpp
    mesh_decimate.cpp)
  target_include_directories(genlod-fidelity-probe PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
endif()

# AVATAR fidelity probe (2026-09-18): runs BOTH decimators on REAL avatar .mesh assets decoded by
# the ENGINE'S OWN decoder (decode_asset_to_cpu, LOD_FIRST_AVAILABLE), so the geometry measured is
# the geometry the viewer builds bands from. Reports per-avatar and aggregate topology (chi /
# boundary / non-manifold) and area-integral retention, plus whether the INPUT avatars are watertight.
# Links sl-engine-lib for the decoder; mesh_simplify.cpp is added directly because it is not in the
# lib yet (nothing calls it in the engine).
#   ninja -C <build> avatar-fidelity-probe
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/avatar_fidelity_probe.cpp)
  add_executable(avatar-fidelity-probe
    tests/avatar_fidelity_probe.cpp
    tests/bridge_stubs.cpp)
  target_link_libraries(avatar-fidelity-probe PRIVATE sl-engine-lib)
  target_include_directories(avatar-fidelity-probe PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
endif()

# F1 FIDELITY GATE (2026-09-20, dC): THE PER-BUILD GATE the owner asked for. It measures
# PROJECTED GEOMETRIC ERROR IN PIXELS of the band the SHIPPING operator builds against the
# full-resolution reference for the same asset: symmetric surface distance (all vertices +
# face centroids + edge midpoints, point-to-triangle) projected at the band's own worst-case
# distance, plus a 6-view silhouette boundary deviation. PASS/FAIL per band against a pixel
# budget, with an A/A control that must be exactly 0 and creator-LOD calibration rows.
# The band geometry comes from mesh_build_shipping_band_for_gate() (mesh_decode.cpp), i.e.
# the same operator call, rim rule and error ceilings the in-engine makeBand() uses.
#   ninja -C <build> fidelity-gate
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/fidelity_gate.cpp)
  add_executable(fidelity-gate
    tests/fidelity_gate.cpp
    tests/bridge_stubs.cpp)
  target_link_libraries(fidelity-gate PRIVATE sl-engine-lib)
  target_include_directories(fidelity-gate PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
  target_compile_definitions(fidelity-gate PRIVATE NOMINMAX)
endif()

# QEM OPERATOR census (2026-09-22, Opus 5.5 QEM operator lane): band counts, refusals, per-guard rejection
# counters and operator time through the SAME shipping entry point the fidelity gate uses, on the same
# pinned manifest -- the counts half of every operator before/after.   ninja -C <build> qem-operator-probe
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/qem_operator_probe.cpp)
  add_executable(qem-operator-probe
    tests/qem_operator_probe.cpp
    tests/bridge_stubs.cpp)
  target_link_libraries(qem-operator-probe PRIVATE sl-engine-lib)
  target_include_directories(qem-operator-probe PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
  target_compile_definitions(qem-operator-probe PRIVATE NOMINMAX)
endif()

# R1 LADDER probe (2026-09-22, Opus 5.5 ladder lane): builds the collapse-ordered prefix ladder (mesh_ladder.cpp) on
# real rigged assets decoded by the engine's own decoder and checks R1's oracles against the packed BLOB: (a) level 0
# bitwise HIGH, (b) prefix bound, (c) monotone levels, (d) concurrent determinism, (e) brute-force deviation vs the
# certified per-level errors (rest + 3 poses); writes price.py-format curves for (f).   ninja -C <build> ladder-probe
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/ladder_probe.cpp)
  add_executable(ladder-probe
    tests/ladder_probe.cpp
    tests/bridge_stubs.cpp)
  target_link_libraries(ladder-probe PRIVATE sl-engine-lib)
  target_include_directories(ladder-probe PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
  target_compile_definitions(ladder-probe PRIVATE NOMINMAX)
endif()

# R3 occlusion-numbering oracle (2026-09-23, DEDUP/R2 lane): a mesh created from its ladder and the occlusion filter's
# ladder variant share one numbering (remap(HIGH) == IB_0, hash accept) and a raw filter is refused.
# PRE-WARM (2026-09-23, coordinator item 4): offline ladder + cost-curve cache for a capture's meshes.
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/ladder_prewarm.cpp)
  add_executable(ladder-prewarm tests/ladder_prewarm.cpp tests/bridge_stubs.cpp)
  target_link_libraries(ladder-prewarm PRIVATE sl-engine-lib)
  target_include_directories(ladder-prewarm PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
  target_compile_definitions(ladder-prewarm PRIVATE NOMINMAX)
endif()
# [N1 / N2 lane-OP 10-18] the pool's failed-job arms on its own job path (test-only hooks, no env var): an other-tier FINAL
#   survives a refused final (N2 NEG), an exception drops an unconfirmed PREVIEW with no NEG (N1, F8 parity).
#   ladder-pool-fail-unit <asset.mesh> <new scratch cache dir>; exit 0 = PASS.
add_executable(ladder-pool-fail-unit tests/ladder_pool_fail_unit.cpp tests/bridge_stubs.cpp)
target_link_libraries(ladder-pool-fail-unit PRIVATE sl-engine-lib)
target_include_directories(ladder-pool-fail-unit PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
target_compile_definitions(ladder-pool-fail-unit PRIVATE NOMINMAX)
# [STARTUNLOCKED lane-HPFEED 11-27] the pool start's phase B (mkdir + spawns) off g_mu: POS (a render-thread stand-in and a second
#   lookup return < 1 s while a 3 s phase B runs), NEG (OPENGIRL_LADDER_START_UNLOCKED=0 waits >= 2.5 s: must trip), RACE x 200
#   (first lookup + shutdown at three points: shutdown < 5.5 s, g_live == 0, no child past 10 s). Each case is a child process.
#   ladder-start-unlocked-selftest <asset.mesh> <new scratch dir>; exit 0 = PASS (the scratch dir is removed on PASS).
add_executable(ladder-start-unlocked-selftest tests/ladder_start_unlocked_selftest.cpp tests/bridge_stubs.cpp)
target_link_libraries(ladder-start-unlocked-selftest PRIVATE sl-engine-lib)
target_include_directories(ladder-start-unlocked-selftest PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
target_compile_definitions(ladder-start-unlocked-selftest PRIVATE NOMINMAX)
# [F2 lane-OP 10-18, FF review F2] the pixel screen's big-triangle work: charged in the slice cost (rows identical to the pre-F2
#   planner, no slice over max(items, its forced part), NEG: the pre-F2 planner is), and a forced part over the bound ROUTED.
#   ladder-pix-f2-unit [deviceIndex]; exit 0 = PASS. ladder-pix-f2-census --assets <dir> --out <rows.tsv> [--threads N]: the
#   same counts on real content, host only (sets the bound).
add_executable(ladder-pix-f2-unit tests/ladder_pix_f2_unit.cpp tests/bridge_stubs.cpp)
target_link_libraries(ladder-pix-f2-unit PRIVATE sl-engine-lib)
# [NANBIN lane-HPFEED 12-07] ladder_pix_cmp.comp bins a NaN slide inside its own slot (top bin, clamped): raw-readback
#   conservation + canary + top-bin checks on a NaN level, 4 NEGs. ladder-pix-nanbin [deviceIndex]; exit 0 = PASS, 3 = VOID.
add_executable(ladder-pix-nanbin tests/ladder_pix_nanbin.cpp tests/bridge_stubs.cpp)
target_link_libraries(ladder-pix-nanbin PRIVATE sl-engine-lib)
#   ladder-pix-f2-route <new scratch dir> [--dev N] <asset | list>...: screened vs forced-ROUTED pool builds (Envy bar B2).
add_executable(ladder-pix-f2-route tests/ladder_pix_f2_route.cpp tests/bridge_stubs.cpp)
target_link_libraries(ladder-pix-f2-route PRIVATE sl-engine-lib)
target_include_directories(ladder-pix-f2-route PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
target_compile_definitions(ladder-pix-f2-route PRIVATE NOMINMAX)
add_executable(ladder-pix-f2-census tests/ladder_pix_f2_census.cpp tests/bridge_stubs.cpp)
target_link_libraries(ladder-pix-f2-census PRIVATE sl-engine-lib)
target_include_directories(ladder-pix-f2-census PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
target_compile_definitions(ladder-pix-f2-census PRIVATE NOMINMAX)

# [lane M GI2 G2] the BoxName leg's oracle: the GPU arm's viewer ladder cache vs the CPU arm's (ladderHash + lane selection).
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/ladder_cachecmp.cpp)
  add_executable(ladder-cachecmp tests/ladder_cachecmp.cpp tests/bridge_stubs.cpp)
  target_link_libraries(ladder-cachecmp PRIVATE sl-engine-lib)
  target_include_directories(ladder-cachecmp PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
  target_compile_definitions(ladder-cachecmp PRIVATE NOMINMAX)
endif()

if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/ladder_occl_check.cpp)
  add_executable(ladder-occl-check tests/ladder_occl_check.cpp tests/bridge_stubs.cpp)
  target_link_libraries(ladder-occl-check PRIVATE sl-engine-lib)
  target_include_directories(ladder-occl-check PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
  target_compile_definitions(ladder-occl-check PRIVATE NOMINMAX)
endif()

# R7.3 half-edge rewrite validation (2026-09-19). Header-only, links nothing. Covers:
#   step 1 -- the DCEL reproduces the independent face-set accounting exactly (V/E/F/chi/boundary/
#             non-manifold) AND the one-ring walk returns the correct neighbour SET for every vertex,
#             including open fans at boundary vertices;
#   step 2 -- EDGE COLLAPSE, checked after EVERY collapse against an independently derived face list.
# This target exists so the ENGINE BUILD verifies the structure; without it a probe can reference a method
# the engine header does not have and nothing fails (which is exactly what happened once).
if(EXISTS ${CMAKE_CURRENT_SOURCE_DIR}/tests/halfedge_step1_probe.cpp)
  add_executable(halfedge-step1-probe tests/halfedge_step1_probe.cpp)
  target_include_directories(halfedge-step1-probe PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
endif()

if(TARGET sl-engine-tests)
    add_dependencies(sl-engine-tests shaders)
    add_custom_command(TARGET sl-engine-tests POST_BUILD
        COMMAND ${CMAKE_COMMAND} -E copy_directory
            ${SHADER_OUT_DIR}
            $<TARGET_FILE_DIR:sl-engine-tests>/shaders
        COMMENT "Copying SPIR-V shaders to test output directory"
    )
endif()
if(TARGET emissive-fixture)
    add_dependencies(emissive-fixture shaders)
    add_custom_command(TARGET emissive-fixture POST_BUILD
        COMMAND ${CMAKE_COMMAND} -E copy_directory
            ${SHADER_OUT_DIR}
            $<TARGET_FILE_DIR:emissive-fixture>/shaders
        COMMENT "Copying SPIR-V shaders next to the M49c emissive fixture"
    )
endif()
if(TARGET sl-viewer)
    add_dependencies(sl-viewer shaders)
    add_custom_command(TARGET sl-viewer POST_BUILD
        COMMAND ${CMAKE_COMMAND} -E copy_directory
            ${SHADER_OUT_DIR}
            $<TARGET_FILE_DIR:sl-viewer>/shaders
        COMMENT "Copying SPIR-V shaders to viewer output directory"
    )
endif()

# Theme-only CPU contract test links the same ImGui material code as production.
add_executable(ui-pick-material-selftest tests/ui_pick_selftest.cpp
    vendor/imgui/imgui.cpp vendor/imgui/imgui_draw.cpp
    vendor/imgui/imgui_tables.cpp vendor/imgui/imgui_widgets.cpp)
target_include_directories(ui-pick-material-selftest PRIVATE vendor/imgui)

add_executable(ui-greyed-button-selftest tests/ui_greyed_button_selftest.cpp
    vendor/imgui/imgui.cpp vendor/imgui/imgui_draw.cpp
    vendor/imgui/imgui_tables.cpp vendor/imgui/imgui_widgets.cpp)
target_include_directories(ui-greyed-button-selftest PRIVATE vendor/imgui)

add_executable(ui-theme-look-selftest tests/ui_theme_look_selftest.cpp
    vendor/imgui/imgui.cpp vendor/imgui/imgui_draw.cpp
    vendor/imgui/imgui_tables.cpp vendor/imgui/imgui_widgets.cpp)
target_include_directories(ui-theme-look-selftest PRIVATE vendor/imgui)

add_executable(ui-title-marks-selftest tests/ui_title_marks_selftest.cpp
    vendor/imgui/imgui.cpp vendor/imgui/imgui_draw.cpp
    vendor/imgui/imgui_tables.cpp vendor/imgui/imgui_widgets.cpp)
target_include_directories(ui-title-marks-selftest PRIVATE vendor/imgui)

add_executable(ui-components-selftest tests/ui_components_selftest.cpp
    vendor/imgui/imgui.cpp vendor/imgui/imgui_draw.cpp
    vendor/imgui/imgui_tables.cpp vendor/imgui/imgui_widgets.cpp)
target_include_directories(ui-components-selftest PRIVATE vendor/imgui)


# Production OverlaySystem defaults/session reset with real ImGui saved settings.
# CPU only: no renderer initialization, GPU, credentials or network.
add_executable(ui-engine-visibility-selftest tests/ui_engine_visibility_selftest.cpp
    vendor/imgui/imgui.cpp vendor/imgui/imgui_draw.cpp
    vendor/imgui/imgui_tables.cpp vendor/imgui/imgui_widgets.cpp)
target_include_directories(ui-engine-visibility-selftest PRIVATE . vendor/imgui)
target_link_libraries(ui-engine-visibility-selftest PRIVATE Vulkan::Vulkan)

# Live-scale/status reflow and narrow-page reachability use native ImGui geometry.
add_executable(ui-viewport-reflow-selftest tests/ui_viewport_reflow_selftest.cpp
    vendor/imgui/imgui.cpp vendor/imgui/imgui_draw.cpp
    vendor/imgui/imgui_tables.cpp vendor/imgui/imgui_widgets.cpp)
target_include_directories(ui-viewport-reflow-selftest PRIVATE vendor/imgui)

# UI-SB: actual component geometry from the production Haskell command stream.
add_executable(ui-status-geometry-selftest tests/ui_status_geometry_selftest.cpp
    vendor/imgui/imgui.cpp vendor/imgui/imgui_draw.cpp
    vendor/imgui/imgui_tables.cpp vendor/imgui/imgui_widgets.cpp)
target_include_directories(ui-status-geometry-selftest PRIVATE vendor/imgui)

# RICH1 production bridge/ABI controls; CPU only, no renderer initialization.
# Reuse the inherited projection CPU controls; no new harness.
add_executable(rich1-projection-selftest tests/rich1_projection_selftest.cpp)
target_compile_options(rich1-projection-selftest PRIVATE -ffp-contract=off)
add_executable(rich1-projection-api-selftest tests/rich1_projection_api_selftest.cpp)
target_compile_options(rich1-projection-api-selftest PRIVATE -ffp-contract=off)

add_executable(rich1-legacy-material-selftest tests/rich1_legacy_material_selftest.cpp)

# Exact legacy priority math has a function-local FP contraction guard.
# Do not change FP flags for the scene manager's unrelated geometry.
add_executable(rich1-reference-index-selftest tests/rich1_reference_index_selftest.cpp)
target_compile_options(rich1-reference-index-selftest PRIVATE -ffp-contract=off)

add_executable(rich1-reference-store-selftest tests/rich1_reference_store_selftest.cpp)
target_link_libraries(rich1-reference-store-selftest PRIVATE sl-engine-dll)
target_compile_options(rich1-reference-store-selftest PRIVATE -ffp-contract=off)

add_executable(rich1-route-selftest tests/rich1_route_selftest.cpp)
target_link_libraries(rich1-route-selftest PRIVATE sl-engine-dll)

# Synthetic exact index/request/demand and role-aware admission controls; no GPU.
add_executable(rich1-tailbudget-native-selftest tests/rich1_tailbudget_selftest.cpp)
target_compile_options(rich1-tailbudget-native-selftest PRIVATE -ffp-contract=off)

# RICH S1b CPU contract and compile-only GLSL oracle. Oracle SPIR-V stays in
# tests/, outside the shipped 67-shader set. No renderer/GPU execution here.
add_executable(rich1-s1b-selftest tests/legacy_specular_selftest.cpp)
target_include_directories(rich1-s1b-selftest PRIVATE ${Vulkan_INCLUDE_DIRS})
set(LEGACY_SPECULAR_ORACLE_SPV ${CMAKE_CURRENT_BINARY_DIR}/tests/legacy_specular_oracle.comp.spv)
add_custom_command(
    OUTPUT ${LEGACY_SPECULAR_ORACLE_SPV}
    COMMAND ${CMAKE_COMMAND} -E make_directory ${CMAKE_CURRENT_BINARY_DIR}/tests
    COMMAND ${GLSLC} ${CMAKE_CURRENT_SOURCE_DIR}/tests/legacy_specular_oracle.comp -o ${LEGACY_SPECULAR_ORACLE_SPV}
    DEPENDS tests/legacy_specular_oracle.comp shaders/legacy_specular.glsl shaders/pbr_tangent_frame.glsl)
add_custom_target(legacy-specular-shader-oracle DEPENDS ${LEGACY_SPECULAR_ORACLE_SPV})
add_dependencies(rich1-s1b-selftest legacy-specular-shader-oracle)

# Actual role-state policy and frozen old-capacity counterexample.
add_executable(rich2-role-capacity-selftest tests/rich2_role_capacity_selftest.cpp)

# FG1/SB1: CPU-only production ImGui command dispatch, layout and synthetic input.
add_executable(ui-status-single-row-selftest tests/ui_status_single_row_selftest.cpp
    vendor/imgui/imgui.cpp vendor/imgui/imgui_draw.cpp
    vendor/imgui/imgui_tables.cpp vendor/imgui/imgui_widgets.cpp)
target_include_directories(ui-status-single-row-selftest PRIVATE vendor/imgui)

# Status-bar region: overflow-only shrink, give-back after drops, ink-width ellipsis (lane-ALPHA 10-25). FREE, CPU-only.
add_executable(ui-status-region-selftest tests/ui_status_region_selftest.cpp)
target_include_directories(ui-status-region-selftest PRIVATE .)

# Profile About box: 500 bytes whole (the server's cap), every other field 256 (lane-ALPHA 10-26). FREE, CPU-only.
add_executable(ui-about-input-selftest tests/ui_about_input_selftest.cpp)
# Profile About box typing through the real ImGui InputTextMultiline: stops at the cap, never half a char.
add_executable(ui-about-typing-selftest tests/ui_about_typing_selftest.cpp
    vendor/imgui/imgui.cpp vendor/imgui/imgui_draw.cpp
    vendor/imgui/imgui_tables.cpp vendor/imgui/imgui_widgets.cpp)
target_include_directories(ui-about-typing-selftest PRIVATE vendor/imgui)
# INVSEARCH: search / filter boxes and send boxes never share a buffer; the live set; NEGCTL master's
# id % 16 rule (lane-DEVFIX 12-06). FREE, CPU-only.
add_executable(ui-filterbox-input-selftest tests/ui_filterbox_input_selftest.cpp)

# FG3499: inspect actual ImGui composition, no Vulkan/window or screenshot.
add_executable(ui-frost-composition-selftest tests/ui_frost_composition_selftest.cpp
    vendor/imgui/imgui.cpp vendor/imgui/imgui_draw.cpp
    vendor/imgui/imgui_tables.cpp vendor/imgui/imgui_widgets.cpp)
target_include_directories(ui-frost-composition-selftest PRIVATE vendor/imgui)

# FG4353: real draw-stream same-frame edit counterexample, no Vulkan/window.
add_executable(ui-frost-frame-selftest EXCLUDE_FROM_ALL tests/ui_frost_frame_selftest.cpp
 vendor/imgui/imgui.cpp vendor/imgui/imgui_draw.cpp vendor/imgui/imgui_tables.cpp vendor/imgui/imgui_widgets.cpp)
target_include_directories(ui-frost-frame-selftest PRIVATE . vendor/imgui)
add_executable(ui-frost-frame-old-selftest EXCLUDE_FROM_ALL tests/ui_frost_frame_selftest.cpp
 vendor/imgui/imgui.cpp vendor/imgui/imgui_draw.cpp vendor/imgui/imgui_tables.cpp vendor/imgui/imgui_widgets.cpp)
target_include_directories(ui-frost-frame-old-selftest PRIVATE . vendor/imgui)
target_compile_definitions(ui-frost-frame-old-selftest PRIVATE FG_FROZEN_6DE=1)


# On Air broadcast UI contracts. CPU only: no Vulkan device or audio source.
add_executable(dj-ui-components-selftest EXCLUDE_FROM_ALL tests/dj_ui_components_selftest.cpp
    vendor/imgui/imgui.cpp vendor/imgui/imgui_draw.cpp
    vendor/imgui/imgui_tables.cpp vendor/imgui/imgui_widgets.cpp)
target_include_directories(dj-ui-components-selftest PRIVATE vendor/imgui)

# Offers and script prompts that open while you type (ui_unasked_window.h). CPU only. NEG: --old.
add_executable(unasked-window-selftest EXCLUDE_FROM_ALL tests/unasked_window_selftest.cpp
    vendor/imgui/imgui.cpp vendor/imgui/imgui_draw.cpp
    vendor/imgui/imgui_tables.cpp vendor/imgui/imgui_widgets.cpp)
target_include_directories(unasked-window-selftest PRIVATE . vendor/imgui)
target_compile_definitions(unasked-window-selftest PRIVATE
    OG_RENDERER_SRC="${CMAKE_CURRENT_SOURCE_DIR}/renderer_c_api.cpp"
    OG_PANELSPEC_SRC="${CMAKE_CURRENT_SOURCE_DIR}/../src/Viewer/GUI/PanelSpec.hs")

# One group's chat in two windows at once (Messages + Group Chat) is one text box. CPU only. NEG: --two-texts.
add_executable(shared-box-selftest EXCLUDE_FROM_ALL tests/shared_box_selftest.cpp
    vendor/imgui/imgui.cpp vendor/imgui/imgui_draw.cpp
    vendor/imgui/imgui_tables.cpp vendor/imgui/imgui_widgets.cpp)
target_include_directories(shared-box-selftest PRIVATE . vendor/imgui)
target_compile_definitions(shared-box-selftest PRIVATE
    OG_RENDERER_SRC="${CMAKE_CURRENT_SOURCE_DIR}/renderer_c_api.cpp")

# No toast button lands under a click meant for another one (ui_toast_guard.h). CPU only. NEG: --old.
add_executable(toast-guard-selftest EXCLUDE_FROM_ALL tests/toast_guard_selftest.cpp
    vendor/imgui/imgui.cpp vendor/imgui/imgui_draw.cpp
    vendor/imgui/imgui_tables.cpp vendor/imgui/imgui_widgets.cpp)
target_include_directories(toast-guard-selftest PRIVATE . vendor/imgui)
target_compile_definitions(toast-guard-selftest PRIVATE
    OG_RENDERER_SRC="${CMAKE_CURRENT_SOURCE_DIR}/renderer_c_api.cpp")

# uiTextFull 127-B fix (2026-12-04): UI_TEXT_CONT gather (ui_text_gather.h). CPU only:
# no ImGui, no Vulkan. POS join == original, NEG master, orphan rule, 64 KiB cap.
# Named -cpp-: the Haskell half is the cabal target ui-text-cont-selftest, and remote_build puts BOTH
# kinds of extra target at <pin>\extra\<name>.exe, so equal names would overwrite each other.
add_executable(ui-text-cont-cpp-selftest EXCLUDE_FROM_ALL tests/ui_text_cont_selftest.cpp)
target_include_directories(ui-text-cont-cpp-selftest PRIVATE .)

# Bottom-dock floor (alpha 5, owner 12-05): ui_bottom_floor.h, the per-frame rule that puts a bottom corner
# slot window on the screen's bottom edge or above the toolbar island, and the island's own width + centring
# (islandWidth / narrowToIsland). CPU only: no ImGui, no Vulkan.
add_executable(ui-bottom-floor-cpp-selftest EXCLUDE_FROM_ALL tests/ui_bottom_floor_selftest.cpp)
target_include_directories(ui-bottom-floor-cpp-selftest PRIVATE .)

# [SL-GROUND] sl_ground_mix.h: a region's four ground pictures lie where Second Life shows them (48 places, the border
# between two regions, corner order, broken ranges). CPU only: no engine library, no Vulkan. NEG: --old, --neg.
add_executable(ground-mix-cpp-selftest EXCLUDE_FROM_ALL tests/ground_mix_selftest.cpp)
target_include_directories(ground-mix-cpp-selftest PRIVATE .)

# CJK UI fonts (CJK card, 2026-12-04): cjk_font_pick.h pick order, opt-out, glyph filter (exclude == complement of
# the CJK blocks), font header check. CPU only: no ImGui, no Vulkan. `--sysfonts` also checks the real system files.
add_executable(ui-cjk-font-cpp-selftest EXCLUDE_FROM_ALL tests/ui_cjk_font_selftest.cpp)
target_include_directories(ui-cjk-font-cpp-selftest PRIVATE .)

# Slider in metres, drag area, the viewer's own pictures (lane-UPLOAD 2026-12-22): ui_upload_widgets.* through real ImGui
# frames and a stand-in for the GPU. CPU only: no Vulkan, no window. Run anywhere: "UI_UPLOAD_WIDGETS_SELFTEST PASS ...",
# exit code 0; with --neg it must end with FAIL and exit code 1.
add_executable(ui-upload-widgets-selftest EXCLUDE_FROM_ALL tests/ui_upload_widgets_selftest.cpp ui_upload_widgets.cpp
    vendor/imgui/imgui.cpp vendor/imgui/imgui_draw.cpp vendor/imgui/imgui_tables.cpp vendor/imgui/imgui_widgets.cpp)
target_include_directories(ui-upload-widgets-selftest PRIVATE . vendor/imgui)
target_compile_definitions(ui-upload-widgets-selftest PRIVATE NOMINMAX)

# The lower levels of detail that the uploader makes (mesh_simplify_seams.cpp): a closed mesh stays closed, on random meshes and on
# broken ones (with the word "hostile"). CPU only, run anywhere: "SEAM_TEST PASS ...", exit code 0.
add_executable(mesh-simplify-seams-selftest EXCLUDE_FROM_ALL tests/upload_levels/seam_test.cpp tests/upload_levels/judge.cpp
    mesh_simplify_seams.cpp mesh_simplify.cpp)
target_include_directories(mesh-simplify-seams-selftest PRIVATE .)
target_compile_definitions(mesh-simplify-seams-selftest PRIVATE NOMINMAX)
