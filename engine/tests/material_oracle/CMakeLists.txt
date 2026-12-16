cmake_minimum_required(VERSION 3.20)
project(material-oracle LANGUAGES CXX)
set(CMAKE_CXX_STANDARD 17)
get_filename_component(ENGINE "${CMAKE_CURRENT_SOURCE_DIR}/../.." ABSOLUTE)
add_subdirectory("${ENGINE}" production)
add_library(material-oracle SHARED
    oracle.cpp saturation_fixture.cpp
    "${ENGINE}/renderer_c_api.cpp" "${ENGINE}/dll_stubs.cpp"
    "${ENGINE}/scene_object_manager.cpp" "${ENGINE}/scene_resolve.cpp"
    "${ENGINE}/scene_draw_oracle.cpp" "${ENGINE}/occlusion.cpp"
    "${ENGINE}/job_system.cpp" "${ENGINE}/anim_solve.cpp"
    "${ENGINE}/s2g_shadow.cpp" "${ENGINE}/s2g_prod.cpp"
    "${ENGINE}/collect_accum.cpp" "${ENGINE}/refit_scan.cpp" "${ENGINE}/feed_build_plan.cpp"
    "${ENGINE}/collect_infr.cpp" "${ENGINE}/draw_loop_mesh_set.cpp" "${ENGINE}/evict_stage.cpp"
    "${ENGINE}/evict_tier.cpp")
# Match the canonical shipping helper contract; do not change oracle.cpp flags.
set_source_files_properties("${ENGINE}/feed_build_plan.cpp" PROPERTIES COMPILE_FLAGS "-ffp-contract=off")
get_target_property(ENGINE_SOURCES sl-engine-lib SOURCES)
list(REMOVE_ITEM ENGINE_SOURCES renderer_api.cpp)
set_property(TARGET sl-engine-lib PROPERTY SOURCES ${ENGINE_SOURCES})
target_sources(sl-engine-lib PRIVATE "${CMAKE_CURRENT_SOURCE_DIR}/texture_oracle.cpp")
target_compile_definitions(material-oracle PRIVATE RENDERER_DLL_EXPORT WIN32_LEAN_AND_MEAN)
target_link_libraries(material-oracle PRIVATE sl-engine-lib user32 gdi32 gdiplus shell32)
add_dependencies(material-oracle shaders)
set_target_properties(material-oracle PROPERTIES PREFIX "")

set(ORACLE_DRAW_BUILDER_SOURCE "" CACHE FILEPATH "Validation-only mutated source; empty uses the production file")
if(ORACLE_DRAW_BUILDER_SOURCE)
    target_compile_definitions(material-oracle PRIVATE ORACLE_DRAW_BUILDER_SOURCE="${ORACLE_DRAW_BUILDER_SOURCE}")
endif()

target_compile_definitions(sl-engine-lib PRIVATE MATERIAL_ORACLE_DEPTH)
target_compile_definitions(material-oracle PRIVATE MATERIAL_ORACLE_DEPTH)

option(JOINT_NATIVE_RECORDER "Validation-only native lifecycle recorder" OFF)
if(JOINT_NATIVE_RECORDER)
 target_compile_definitions(sl-engine-lib PRIVATE JOINT_NATIVE_RECORDER)
 target_compile_definitions(material-oracle PRIVATE JOINT_NATIVE_RECORDER)
 target_sources(sl-engine-lib PRIVATE
   "${CMAKE_CURRENT_SOURCE_DIR}/joint_recorder.cpp"
   "${CMAKE_CURRENT_SOURCE_DIR}/joint_recorder_vulkan.cpp"
   "${CMAKE_CURRENT_SOURCE_DIR}/joint_capture.cpp"
   "${CMAKE_CURRENT_SOURCE_DIR}/joint_inputs.cpp"
   "${CMAKE_CURRENT_SOURCE_DIR}/joint_atlas_route.cpp"
   "${CMAKE_CURRENT_SOURCE_DIR}/joint_ownership.cpp"
   "${CMAKE_CURRENT_SOURCE_DIR}/joint_transform.cpp"
   "${CMAKE_CURRENT_SOURCE_DIR}/joint_objects.cpp"
   "${CMAKE_CURRENT_SOURCE_DIR}/joint_resource_stages.cpp"
   "${CMAKE_CURRENT_SOURCE_DIR}/joint_resource_prelude.cpp"
   "${CMAKE_CURRENT_SOURCE_DIR}/j7_fixture.cpp"
   "${CMAKE_CURRENT_SOURCE_DIR}/j7_shader.cpp"
   "${CMAKE_CURRENT_SOURCE_DIR}/j7_clock.cpp"
   "${CMAKE_CURRENT_SOURCE_DIR}/j7_surface.cpp")
endif()



# Canonical helper present in the reviewed 92-TU provider, now in the target.
set_source_files_properties("${ENGINE}/evict_stage.cpp" PROPERTIES COMPILE_FLAGS "-ffp-contract=off")
