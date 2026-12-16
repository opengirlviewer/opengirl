/* bridge_stubs.cpp — engine-stub translation-unit for sl-engine-tests target.
 *
 * Stage 2 scope: the mesh_cache unit tests do NOT invoke Vulkan paths — they
 * exercise only mesh_buffers_* (allocation, atomic refcount, queue bookkeeping)
 * and the destroy-queue drain site, which itself calls Renderer_DestroyBuffer.
 * That function's implementation in renderer_api.cpp already early-returns when
 * gEngine == nullptr, so no Vulkan initialization is required.
 *
 * Stubs for LIB→DLL-only references: renderer_api.cpp (in the shared static
 * lib) calls into draw_builder.cpp (compiled into the DLL target only). The
 * DLL link resolves them for real; the tests link needs no-op stand-ins.
 */

#include <cstdint>
class TextureManager;
// AVWAIT consumes live scene state, absent in the standalone engine unit tests.
class SceneGraph;
void engine_avatar_wait(uint64_t, TextureManager&, const SceneGraph*) {}
void engine_avatar_wait_clouds(const uint8_t*, uint32_t) {}
// VQUANT probe load gate reader (avatar_wait.cpp is DLL-only): "no census yet".
void avatarWaitLastCensus(uint64_t& f, uint32_t& w, uint32_t& t, uint32_t& n, uint32_t& d) { f = 0; w = 0xFFFFFFFFu; t = n = d = 0; }
void avatarWaitLastCensus(uint64_t& f, uint32_t& w, uint32_t& t) { f = 0; w = 0xFFFFFFFFu; t = 0; }   /* DECIM probe's overload */
#include "s2g_prod.h"

/* ADD-TO-GRAPH change-guard invalidation hooks (2026-07-02) — real impls in
 * draw_builder.cpp; the tested paths (Renderer_SceneClear/RemoveSkinned* with
 * gEngine==nullptr) early-return before state matters, so no-ops are exact. */
extern "C" void engine_drawbuilder_skinadd_invalidate_all(void) {}
extern "C" void engine_drawbuilder_skinadd_invalidate_avatar(uint32_t) {}
extern "C" void engine_drawbuilder_skinadd_invalidate_range(uint32_t, uint32_t, uint32_t) {}

/* FB1S (2026-08-13) — real impls in draw_builder.cpp, which is a DLL-ONLY source
 * (CMakeLists.txt:152); the lib references them from renderer_api.cpp's retire
 * chokepoint and vk_engine.cpp's endFrameBody tail. Same situation and same fix as
 * the three invalidation hooks above. No-ops are exact for the tests: the retire
 * chokepoint early-returns on gEngine==nullptr before reaching the hook, and the
 * body build tick is depth-2-only, which the tests never reach. */
extern "C" void engine_drawbuilder_note_retired_buffers(uint64_t, uint64_t) {}
extern "C" double engine_skinned_body_build_tick(void) { return 0.0; }
extern "C" void engine_skinned_body_print_stats(unsigned long long) {}
/* [FB1S-OVL] (2026-11-26) -- real impls in draw_builder.cpp (DLL-only). vk_engine.cpp calls them only at engine
 * depth 2, which the tests never reach. arm == 0 means "no overlap": the engine-build strand is never started. */
extern "C" int engine_skinned_body_ovl_arm(void) { return 0; }
extern "C" void engine_skinned_body_ovl_release(double, int) {}
extern "C" void engine_skinned_body_ovl_strand_enter(void) {}
/* [FB1S-OVL landing gate] same situation: F1.1 window + count note (engine lane only). 0 = off. */
extern "C" void engine_skinned_body_ovl_front_begin(void) {}
extern "C" int engine_skinned_body_ovl_enabled(void) { return 0; }   /* [F8] 0 = no strand is created in the tests */
extern "C" void engine_skinned_body_ovl_ef_note(const char*) {}

/* Memstorm-tripwire fingerprint counters (2026-07-03) — real impls live in
 * draw_builder.cpp (rigged-map counts) and renderer_c_api.cpp (staging
 * depth/bytes wrappers), both DLL-target-only. texture_manager.cpp (in the
 * lib) reads them solely for the tripwire's one-shot forensic verdict; the
 * tests never trip it, so zeros are exact. The tests link had been broken
 * since 33c3c457 introduced these refs — surfaced by the first full ninja. */
extern "C" uint32_t engine_rigged_invbind_count(void) { return 0; }
extern "C" uint32_t engine_avatar_skin_state_count(void) { return 0; }
extern "C" uint32_t engine_rigged_decisions_count(void) { return 0; }
extern "C" uint64_t lod_staging_bytes(void) { return 0; }
extern "C" uint32_t mesh_staging_depth(void) { return 0; }
extern "C" uint64_t mesh_staging_bytes(void) { return 0; }
/* [NRDRIFT-FIELD material-class close] real impl in draw_builder.cpp (DLL-target only);
 * texture_manager.cpp's soft-alpha verdict-flip journal references it. Tests don't build
 * draws, so a no-op stub is exact. */
extern "C" void engine_nr_push_ready_uuid(const uint8_t*) {}

/* [AMCENSUS] auto-alpha-mask eligible-fraction census (war-table GPU lever 2) — real impls
 * in draw_builder.cpp (DLL-target only); vk_engine.cpp's syncCommittedSceneDraws calls them
 * once per frame. The tests never run a frame or commit a scene graph, so returning
 * "not a sample frame" is exact and the note/flush stubs are unreachable. */
extern "C" uint32_t engine_amcensus_sample_due(void) { return 0; }
extern "C" void engine_amcensus_note(uint64_t, uint32_t, uint32_t) {}
extern "C" void engine_amcensus_flush(uint64_t) {}
/* MISSION-09 post-commit attachment oracle; the tests never run a frame or arm
 * the probe, so the LIB->DLL bridge is an exact no-op here. */
extern "C" void engine_attachment_follow_postcommit_probe(void) {}

/* S1b per-avatar appearance-slot mass-clear (2026-07-06) — real impl in
 * anim_solve.cpp (DLL-target only). renderer_api.cpp's Renderer_PaletteClear
 * (in the lib) now drops all avatar slots on TP (design _PALETTE_S1D line 715).
 * The tested paths reach Renderer_PaletteClear only with gEngine==nullptr, which
 * early-returns before the slot-clear, so a no-op stub is exact. Non-extern-C to
 * match the C++ linkage declared in renderer_api.h. */
void Renderer_AvatarSlotClearAll() {}

/* S2G shadow context capture (2026-07-07) — real impl in s2g_shadow.cpp (DLL-target
 * only). vk_engine.cpp (in the lib) calls S2G_Shadow_Init at init to hand the GPU
 * eval+solve shadow its Vulkan context. The tests never init the engine (gEngine==
 * nullptr paths), so a no-op stub is exact. Non-extern-C to match the C++ linkage in
 * s2g_shadow.h; forward-declared VulkanContext since only the pointer type is used. */
struct VulkanContext;
void S2G_Shadow_Init(VulkanContext*) {}

/* Native shadow-source build (master, 2026-09-27) -- real impls in draw_builder.cpp (DLL-target only); vk_engine.cpp
 * (in the lib) calls these three. The tools never init the engine, so no-op stubs are exact. Added 10-02 (lane M) when
 * ladder-prewarm stopped linking against the lib (ld.lld: undefined symbol engine_shadow_*_native). */
struct CameraParams;
extern "C" uint64_t engine_shadow_geometry_generation_native() { return 0; }
extern "C" uint64_t engine_shadow_pose_generation_native() { return 0; }
extern "C" void engine_build_shadow_source_native(const CameraParams*, uint32_t) {}

/* S2G-ES production hooks (2026-07-09) — real impls in s2g_prod.cpp (DLL-target
 * only). vk_engine.cpp (in the lib) calls S2G_Prod_Init at init, then per frame
 * S2G_Prod_RecordDispatch (now also passed the device joint buffer as void* for the
 * ES.2 authoritative write) and S2G_Prod_DidAuthWrite (barrier widening). The tests
 * never init the engine, so no-op stubs are exact — DidAuthWrite returns false so the
 * upload barrier stays the legacy transfer->vertex shape. cmdBuffer/jointSSBODevice
 * are void* so no Vulkan header is needed here. */
void S2G_Prod_Init(VulkanContext*) {}
struct S2GProdFrameFeed::Impl {};
S2GProdFrameFeed::S2GProdFrameFeed() : _impl(std::make_unique<Impl>()) {}
S2GProdFrameFeed::~S2GProdFrameFeed() = default;
S2GProdFrameFeed::S2GProdFrameFeed(S2GProdFrameFeed&&) noexcept = default;
S2GProdFrameFeed& S2GProdFrameFeed::operator=(S2GProdFrameFeed&&) noexcept = default;
void S2G_Prod_DetachFrameFeed(S2GProdFrameFeed&) {}
uint64_t S2G_Prod_FrameFeedHash(const S2GProdFrameFeed&) { return 0; }
uint64_t S2G_Prod_CallerFrameFeedHash() { return 0; }
void S2G_Prod_RecordDispatch(S2GProdFrameFeed&, void*, uint32_t, void*) {}
bool S2G_Prod_DidAuthWrite() { return false; }
/* Frame-start feed reset (2026-07-09 ES.2 fold): vk_engine.cpp beginFrame() calls it
 * every frame to drop any un-dispatched fed accumulation on an endFrame early-return. */
void S2G_Prod_ResetFrameFeed() {}

/* S2G-ES.3a echo hooks (2026-07-09) — real impls in s2g_prod.cpp (DLL-target only).
 * vk_engine.cpp (in the lib) calls S2G_Prod_PrepareEcho at the top of updateJointSSBO;
 * renderer_api.cpp (in the lib) calls S2G_Prod_EchoClear (Renderer_PaletteClear, TP) +
 * S2G_Prod_EchoClearPalette (Renderer_PaletteGatherClear per-avatar free). The tests
 * never init the engine, so no-op stubs are exact. */
void S2G_Prod_PrepareEcho(S2GProdFrameFeed&, uint32_t) {}
void S2G_Prod_EchoClear() {}
void S2G_Prod_EchoClearPalette(uint32_t) {}

/* S2G-ES.3c hooks (2026-07-09, THE FLIP) — real impls in s2g_prod.cpp (DLL-target only).
 * vk_engine.cpp (in the lib) calls S2G_Prod_Es3cActive() in updateJointSSBO's Move C
 * dirty-erase; renderer_api.cpp (in the lib) calls S2G_Prod_ForceFullNext via the inert
 * Renderer_S2gForceFullNext wrapper. The tests never init the engine (flip resolves off). */
bool S2G_Prod_Es3cActive() { return false; }
void S2G_Prod_ForceFullNext(uint32_t) {}

/* [S2G-PET] witness hooks (2026-11-04, lane-PET-C) — real impls in s2g_prod.cpp (DLL-target only).
 * renderer_api.cpp calls S2G_Prod_PetWatchSet (Renderer_S2gPetWatch); anim_solve.cpp calls
 * S2G_Prod_NotePetSolved at its serial feed sites. Report-only instruments: no-op stubs are exact. */
void S2G_Prod_PetWatchSet(const uint64_t*, uint32_t) {}
void S2G_Prod_NotePetSolved(uint64_t, uint64_t) {}
/* the PALSOLVE-MT oracle's watch-set queries (anim_solve.cpp): no watch set in the tests. */
uint32_t S2G_Prod_PetWatchCount() { return 0; }
bool S2G_Prod_PetWatched(uint64_t, uint64_t) { return false; }

/* L0 (JOBSYS design 2026-08-05) — job_system.cpp is a DLL-TARGET-ONLY TU, and L0 added
 * the first lib->job_system references: thread_ledger.cpp appends the dispatcher census
 * to its window line, and vk_engine.cpp publishes the [JOBSYS] sizing budget at init.
 * Both are pure instruments, so no-op stand-ins are EXACT for the tests link (which
 * neither dispatches jobs nor brings up an engine). Same pattern as the draw_builder
 * stubs above. NOT extern "C" — these are C++-mangled, so the signatures must match
 * job_system.h exactly or the link stays broken while looking fixed. */
#include "job_system.h"
void job_dispatch_census(JobDispatchCensus* out, bool /*reset*/) {
    if (out) *out = JobDispatchCensus{};
}
void job_budget_publish() {}
/* PRE-EXISTING BREAK, fixed in passing (JOBSYS-1 2026-08-06): thread_ledger.cpp
 * started calling job_physical_core_count() for the [BMAP] core denominator without
 * a matching stub here, so the sl-engine-tests target has failed to LINK on master
 * since that landed (master's build_clang/sl-engine-tests.exe is stale, dated before
 * it). 0 is the honest stub value — the header's contract is "0 == topology query
 * unavailable, callers must not treat it as a core count", which is exactly the
 * situation in a test binary that never queries the machine. */
unsigned job_physical_core_count() { return 0; }
/* SAME CLASS AGAIN, caught by the merge train (2026-08-09): J1 added two
 * job_pool_stats_tick() call sites to vk_engine.cpp -- which is in sl-engine-lib --
 * for the [JOBPOOL] window print, while job_system.cpp stayed DLL-target-only. The
 * shipping DLL was never affected (it compiles job_system.cpp directly); only the
 * tests link broke. A no-op is EXACT here for the same reason as the two above: the
 * tick is a pure instrument that prints a periodic window, and the test binary never
 * runs a frame loop to tick. Recurrence #3 of the lib->DLL-TU reference class --
 * the durable fix is a CMake decision (move job_system.cpp into the lib, or give the
 * tests their own target list), not another stub; flagged to the supervisor. */
void job_pool_stats_tick(unsigned long long /*frameCount*/) {}

/* PRE-EXISTING TEST-LINK BREAK, surfaced by the M42 full-build gate (2026-08-24):
 * C3 added more lib->job_system references after this bridge last caught up.
 * job_system.cpp remains DLL-target-only, while sl-engine-tests links the static
 * library. The test binary never initializes an engine or constructs worker
 * pools, so a zero sizing record and no-op publishers are exact test seams. */
const PoolSizing& pool_sizing() {
    static const PoolSizing sizing{};
    return sizing;
}
int pool_sizing_negctl() { return 0; }
void pool_sizing_audit() {}
void pool_sizing_report_actual(int, unsigned) {}
void pool_sizing_publish() {}

/* The remaining missing references are implemented by draw_builder.cpp and
 * scene_object_manager.cpp in the shipping DLL. sl-engine-tests does not compile
 * those translation units and never runs a frame, performs a scene lookup, or
 * consumes material events. These inert bridges therefore preserve its scope. */
struct CSceneObject;
extern "C" const float* dbLookupFaceCentroid(uint64_t, uint32_t) { return nullptr; }
extern "C" void engine_sk_material_asset_event(uint8_t, const uint8_t*, uint8_t) {}

/* scene_get_object was declared dllimport when vk_engine.cpp entered the static
 * library, so that object references the COFF import-pointer symbol rather than
 * the function symbol itself. Supply the null lookup through that exact seam. */
extern "C" uint8_t test_scene_get_object(uint32_t, CSceneObject*) { return 0; }
using SceneGetObjectFn = uint8_t (*)(uint32_t, CSceneObject*);
extern "C" SceneGetObjectFn __imp_scene_get_object = test_scene_get_object;
/* the DECIM probe (vk_engine.cpp, in the lib) names avatars via scene_find_by_uuid: same import-pointer seam */
extern "C" uint32_t test_scene_find_by_uuid(const uint8_t*) { return 0; }
using SceneFindByUuidFn = uint32_t (*)(const uint8_t*);
extern "C" SceneFindByUuidFn __imp_scene_find_by_uuid = test_scene_find_by_uuid;

// Rung 6 added this library -> DLL-TU import. The standalone engine tests do
// not have a scene/frustum; keep the bridge explicit and reject accidental use.
extern "C" uint32_t test_mesh_frustum_resident_mask(const uint8_t*, uint32_t, uint8_t*) {
    std::abort();
}
using FrustumResidentMaskFn = uint32_t (*)(const uint8_t*, uint32_t, uint8_t*);
extern "C" FrustumResidentMaskFn __imp_mesh_frustum_resident_mask = test_mesh_frustum_resident_mask;

/* PBR probe hooks are DLL-only implementations. These standalone tests never
 * initialize or run a renderer. Abort if that scope changes, rather than
 * silently inventing a scene generation or successful capture. */
#include <cstdlib>
extern "C" uint64_t test_scene_get_generation() { std::abort(); }
extern "C" uint64_t test_scene_get_transform_generation() { std::abort(); }
using SceneGenerationFn = uint64_t (*)();
extern "C" SceneGenerationFn __imp_scene_get_generation = test_scene_get_generation;
extern "C" SceneGenerationFn __imp_scene_get_transform_generation = test_scene_get_transform_generation;
struct DBFrameParams;
namespace rp977 {
struct DrawFaces;
bool prepareDrawFaces(const DBFrameParams&, const float*, float, DrawFaces&, uint64_t, uint64_t) {
    std::abort();
}
}

/* 2026-09-13 (PBR family merge) — the PBR lane added three new LIB -> DLL-TU
 * references that the shipping DLL resolves against draw_builder.cpp but that
 * sl-engine-tests (lib + these stubs, no draw_builder.cpp) cannot. Same class
 * and same fix as every bridge above; the tests link was already broken on
 * origin/pbr-on-master-2026-09-13 before this merge.
 *
 * texture_animation_forget_after_cleanup is a post-cleanup map clear reached
 * only from Renderer_Shutdown, which the tests never call — the no-op is exact.
 * The three rp977 probe hooks are reached only from a running frame /
 * reflection capture, which these standalone tests never start; abort rather
 * than invent a revision or a capture key, matching prepareDrawFaces above. */
extern "C" void texture_animation_forget_after_cleanup(void) {}
namespace rp977 {
uint64_t residentGeometryRevision() { std::abort(); }
bool animatedCaptureEnabled() { std::abort(); }
void animationCaptureKey(const float[3], float, uint64_t&, uint64_t&) { std::abort(); }
void retainResidentCoverage(const DrawFaces&, uint64_t) { std::abort(); }
}

/* 2026-10-10 (lane-LB) — five more LIB -> DLL-TU references that the shipping DLL resolves against draw_builder.cpp /
 * renderer_c_api.cpp and that lib + these stubs could not, which broke the ladder-prewarm link (and any other lib +
 * stubs target). Same class and fix as every bridge above. renderer_j2c_stats is dllimport from the lib (the
 * import-pointer seam, like scene_get_object); the rest are reached only from a running frame or the atlas load-state
 * probe, which these standalone tools never start, so they abort. The two STATIC-CENSUS atomics are data: defined idle. */
#include <atomic>
#include <memory>
#include <unordered_set>
extern "C" void test_renderer_j2c_stats(uint32_t*, uint32_t*, uint64_t*, uint64_t*, uint64_t*, uint64_t*) { std::abort(); }
using J2cStatsFn = void (*)(uint32_t*, uint32_t*, uint64_t*, uint64_t*, uint64_t*, uint64_t*);
extern "C" J2cStatsFn __imp_renderer_j2c_stats = test_renderer_j2c_stats;
struct DrawCommand;
std::shared_ptr<const std::unordered_set<uint64_t>> scensus_lane_ibs() { std::abort(); }
void engine_certfix_post_sync(const DrawCommand*, size_t, const DrawCommand*, size_t) { std::abort(); }
std::atomic<int> g_scensusRecArm{0};
std::atomic<uint64_t> g_scensusRecTick{0};
