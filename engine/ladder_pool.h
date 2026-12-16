/* ladder_pool.h -- R2 of the residency design (memory/_OPUS55_RESIDENCY_DESIGN_2026-09-22.md s1.1, s8):
 * the ladder CACHE (default-ON) and the BACKGROUND ladder builder. Decimation never gates arrival.
 *
 * WHAT R2 DOES.
 *   - The create path (mesh_create_decode_to_blob_impl, a decode WORKER) calls on_create() with the asset bytes and
 *     the decoded HIGH it already holds. It looks the ladder up in the on-disk cache by (asset content, builder
 *     params, operator version): a HIT is header-validated against this HIGH and counted; a MISS queues a build.
 *     Either way the mesh is created as HIGH, immediately, exactly as the decimator-off build creates it.
 *   - A small pool of LOWEST-priority threads builds queued ladders (ladder::ladder_build over a fresh decode of
 *     the asset) and writes them to the cache. A later session's create finds them.
 *
 * WHAT R2 DOES NOT DO (fork, decided and written down; see the R2 commit). A hit does not yet upload the ladder:
 * the ladder's numbering is not HIGH's (the exact-record weld renumbers), and two consumers read HIGH's numbering
 * today -- the occlusion filter (residency review 9.1) and the creator-LOD swap. Renumbering the resident mesh
 * before R3 keys those consumers on ladderHash would re-open the 9.1 misindex class. R3 switches creation to the
 * ladder together with its consumers. Until then the cache is filled and verified, and draws are HIGH or the
 * creator LODs, exactly as master.
 *
 * THREADING / PIN CLASS: on_create runs on decode workers (FREE; one leaf mutex around the queue). The pool
 * threads are FREE (CPU + file IO over owned copies). tick() and shutdown() run on the render thread.
 * Opt-out: OPENGIRL_LADDER=0 (no lookups, no builds). Knobs: OPENGIRL_LADDER_THREADS (base builders, default 2),
 * OPENGIRL_LADDER_THREADS_MAX (idle-scaled ceiling, default logical cores - 2; OPENGIRL_LADDER_SCALE=0 pins the base),
 * OPENGIRL_LADDER_CACHE_DIR (default cache\ladders under the working directory), OPENGIRL_LADDER_CACHE_MB
 * (default 2048, pruned oldest-written-first at pool start), OPENGIRL_LADDER_SPILLQ_MB (spill writer RAM, default 128).
 * R2b: the build queue holds KEYS; missed assets spill to <cache>\pending and resume across sessions (ladder_pool.cpp). */
#pragma once

#include <cstdint>
#include <vector>

struct CpuMesh;

namespace ladder { struct Header; }
namespace ladder_pixgpu { struct BigCensus; }
namespace ladder_gpu { struct Service; }

namespace ladder_pool {

bool enabled();

/* [STATIC lane M 10-07, Envy 16:0x ruling] THE CLASS SWITCH. Which mesh classes the pool serves: a class that is off never
 * enters on_create (no lookup, no build queued, no cache key on the mesh), buildOne or prewarm_one, so its meshes are created
 * and drawn exactly as master creates them. STATIC (non-rigged mesh assets): default ON, OPENGIRL_STATIC_LADDER=0 opts out.
 * RIGGED: OFF in code, not an env switch -- the rigged selector failed G2 at c5 (+1.08 ms in-session), and a failing class
 * is not a working feature; it turns on only when the PA per-patch arc passes its own gates. */
constexpr bool kRiggedClass = false;
bool static_enabled();
inline bool class_on(bool isRigged) { return isRigged ? kRiggedClass : static_enabled(); }

/* Decode-worker hook. `high` is the decoded HIGH the mesh is about to be created from (before any weld).
 * [R3] Returns true on a cache HIT; when `hitBlob` is non-null the hit's full, integrity-checked ladder blob is
 * read into it (payload hash + ladder_view), so the caller can create the mesh from the ladder's level 0. */
bool on_create(const uint8_t* asset, uint32_t len, const CpuMesh& high, std::vector<uint8_t>* hitBlob = nullptr,
               uint64_t* keyOut = nullptr);   /* [M10] keyOut: the ladder cache key, whenever a lookup was made;
                                                 [NEG lane-LB] 0 on a negative-cache hit (refused / undecodable: never a ladder) */

/* [M10 lane M 10-02] HOT ATTACH. Every queued build ends by reporting its key here: `ok` = a valid ladder is now in
 * the cache (written, or found already cached), else `dead` (refused, undecodable, not rigged, write failed). The
 * render thread drains both (bounded; a full list stops recording until drained). Default ON; OPENGIRL_LADDER_HOT=0
 * opts out (live meshes then get their ladder at the next decode, as before M10). */
bool hot_enabled();
void drain_done(std::vector<uint64_t>& ok, std::vector<uint64_t>& dead);
/* [DORMANT lane M 10-06] true while the effective tier is 0: a cache hit is created as HIGH with its key and reported ready
 * (note_ready) so the M10 hot attach brings the ladder in place once a pressure tier arms it. OPENGIRL_LADDER_DORMANT=0 opts
 * out (eager create from the ladder). Any thread. */
bool dormant();
void note_ready(uint64_t key);
/* [BUDGET lane M 10-06] the renderer reports a restore (first non-0x0 surface after skipped frames); a running slack build
 * yields within a frame of it. slack_in_flight = slack builds running now (the [RESTORE-FF] witness). Any thread. */
void note_restore();
int  slack_in_flight();
/* [RESTORE-VIS lane M 10-06] true while this process's own top-level window is minimized or hidden (render thread polls it
 * once per frame for the visibility-edge restore witness; the OOD 0x0 path does not fire on every driver). */
bool own_window_hidden();

/* [R3] Create meshes from their ladder on a hit: DEFAULT ON, opt-out OPENGIRL_LADDER_CREATE=0. Off = R2 behaviour
 * (the mesh is always created as HIGH in the asset's own numbering; the cache still fills). */
bool create_enabled();
/* [R3] The selection tier: OPENGIRL_LADDER_TIER = 0 FAITHFUL (default), 1 LOSSY, 2 AGGRESSIVE; -1 = OFF (level 0 only,
 * no lanes). Certified legality per tier comes only from LevelRec::dCert[tier] (+inf = illegal). */
int tier();
/* [CURVEV 10-10] a cached ladder's cost curves count only at TODAY's producer: curves enabled (OPENGIRL_LADDER_CURVES=1)
 * and stamped at ladder::kCurveVersion. Otherwise they are treated as absent (the pre-warm rebuilds them when curves are
 * on), so selection never depends on which build wrote the cache entry. */
bool curves_usable(const ladder::Header& h);

/* [R3] For the occlusion job (any worker thread): the cached ladder's source->ladder vertex permutation for this
 * asset, when a valid entry exists and was built from a HIGH of `srcVerts` vertices. */
bool perm_for_asset(const uint8_t* asset, uint32_t len, uint32_t srcVerts,
                    std::vector<uint16_t>& perm, uint64_t& ladderHash, uint32_t& ladderVerts);
/* [PRE-WARM] build this asset's ladder (+ cost curves when OPENGIRL_LADDER_CURVES=1) and write the cache entry (offline
 * tool; any thread, the caller parallelises). 0 written, 1 already cached (with curves, when they are requested),
 * 2 not rigged / undecodable, 3 build refused, 4 curve failed, 5 write failed. force = rebuild even if cached. */
int prewarm_one(const uint8_t* asset, uint32_t len, bool force = false);
/* [F2] offline (ladder-pix-f2-census, any thread): this asset through the pool's own decode, static wrap and HYB prepare (a rigged
 * mesh is measured even while kRiggedClass is off: the tool labels it a FUTURE price), then the
 * pixel screen's big-triangle count on that grid and bands (ladder_pixgpu::big_census; host only, no GPU). 0 ok, 2 not built by
 * the pool / undecodable, 3 prepare refused, 4 no census (bad grid / bands). prepareUs = the prepare's own time (Envy bar B3). */
int f2_census_one(const uint8_t* asset, uint32_t len, ladder_pixgpu::BigCensus* out, uint32_t* srcTris, bool* rigged,
                  uint64_t* prepareUs);
/* [N1] TEST ONLY (ladder-pool-fail-unit; a test-only setter, never an env var). test_set_fault: 0 none, 1 = the build throws right
 * after its preview step, 2 = the final is refused (BUILD_TOPOLOGY). test_run_job: the job on_create would queue for this asset
 * (a fresh build, or the re-walk of a PREVIEW / other-tier entry; nothing for a current entry or a NEG), spilled and built on
 * THIS thread through the builders' own buildOne (no pool threads are started). test_disk / test_set_entry_flags: the entry's
 * HYB flags (mesh_ladder.h kHybPreview, walked tier + 1 in bits 4-5) as validEntry reads them, and a fixture that re-marks them. */
struct TestJob { bool ran = false, threw = false, previewDropped = false, negWritten = false; };
struct TestDisk { bool entry = false; uint32_t hybFlags = 0; bool neg = false; };
void test_set_fault(int kind);
/* [F2 B2] TEST ONLY: the pixel service the pool's builds use (prewarm_one, test_run_job, the builders): a harness's standalone
 * service; null = the engine's (engine_pixel_service). Set before a build, cleared before the service is destroyed. */
void test_set_pixel_service(ladder_gpu::Service* s);
TestJob test_run_job(const uint8_t* asset, uint32_t len);
TestDisk test_disk(const uint8_t* asset, uint32_t len);
bool test_set_entry_flags(const uint8_t* asset, uint32_t len, uint32_t hybFlags);
/* [STARTUNLOCKED lane-HPFEED 11-27] TEST ONLY (ladder-start-unlocked-selftest; never an env var). test_set_start_delay_ms: a slow
 * mkdir stand-in inside the start's phase B (set before the first on_create). test_start_state: 0 not started, 1 phase B
 * running, 2 phase B done. test_live: g_live (running pool threads + start reservations not yet spawned or given back). */
void test_set_start_delay_ms(int ms);
int  test_start_state();
int  test_live();
/* [STARTUNLOCKED F1-F3 lane-HPFEED 11-27] TEST ONLY (ladder-start-unlocked-selftest; never an env var). test_set_start_fault: 1 = a
 * throw inside phase B's guarded mkdir block, 2 = a throw before it (uncaught: the pre-F2 model). test_set_session_start_late: the
 * writer's prepareDir takes the session start itself, as before F1 (the NEG). test_prepared: prepareDir's prune is done.
 * test_start_result: the claimer's spawned / givenBack / mkdirThrew; false until phase B is done. */
void test_set_start_fault(int kind);
void test_set_session_start_late(bool on);
bool test_prepared();
bool test_start_result(int* spawned, int* givenBack, bool* mkdirThrew);
/* [R4] the cache key of this asset's ladder, and the integrity-checked blob stored under a key (any thread). */
uint64_t key_for_asset(const uint8_t* asset, uint32_t len);
bool blob_for_key(uint64_t key, std::vector<uint8_t>& blob);
/* [R3] the cached, integrity-checked ladder blob for this asset (offline oracles; any thread). */
bool blob_for_asset(const uint8_t* asset, uint32_t len, std::vector<uint8_t>& blob);

/* [SELECTOR 09-23] How the frame reaches the monitor, set once per frame by the engine (render thread) and read by the
 * budget selector: output (present) size, render height, the sharpening pass (RCAS: unvalidated -> kCostUnknown ->
 * HIGH), and proj[1][1] = 1/tan(vfov/2). Relaxed atomics. */
void set_present(uint32_t presentW, uint32_t presentH, uint32_t renderH, bool rcas, float projYY);
/* [M7 lane M 10-02] the atlas-pressure tier (draw_builder's M6 policy, render thread; relaxed atomic). While it is
 * > 0, ONE builder may run in the foreground at idle priority (plan D2: a crowded fresh scene must not wait for the
 * player to alt-tab before its distant meshes get ladders). OPENGIRL_LADDER_PRESSURE_BUILD=0 opts out. */
void set_pressure(int tier);
/* [M8 lane M 10-02] the user's mesh-detail tier (Prefs > Advanced Graphics > Mesh detail): -1 OFF (never decimate,
 * not even under pressure), 0 FAITHFUL (default), 1 LOSSY, 2 AGGRESSIVE. It is the BASELINE for instances outside the
 * near band; atlas pressure steps that baseline up (draw_builder, M6). Render thread writes, any thread reads. */
void set_user_tier(int tier);
int  user_tier();
struct PresentState { uint32_t presentW = 0, presentH = 0, renderH = 0; bool rcas = false; float projYY = 0.0f; };
PresentState present();
/* The per-frame budget in OUTPUT pixels (the owner's FAITHFUL 0.005 % of W x H; OPENGIRL_LADDER_BUDGET_FRAC overrides
 * the fraction, 0 = the selector draws HIGH everywhere). */
uint32_t frame_budget_px();
const char* selector_budget_note();   /* for the [LADDER-CREATE] witness line */

/* Render thread: prints [LADDER-BUILD] every 600 frames. */
void tick(uint32_t frame);

/* [M6g] for the render-thread slow-frame witness: ladders built so far, and builders currently allowed to take jobs
 * (after the pool cap). Any thread. */
uint64_t built_count();
int active_builders();
/* [M6g] memory witness for the render thread (kept here so draw_builder needs no windows.h): the process page-fault
 * count (cheap, sampled every frame), and system available MB + process commit MB (sampled on a slow frame only). */
uint32_t page_faults();
void mem_witness(uint32_t* availMB, double* commitMB);
/* [LADDER-LOAD lane-LB] absolute QPC milliseconds = the perf CSV's qpcFrameMs clock, so census lines join frame rows by
 * time (the census, [LADDER-LOAD] and the CSV each count frames differently). Any thread. */
double qpc_ms();
/* [LOAD-WINDOW lane-LB] the ladder load window (ladder_pool.cpp loadWindowStep: open at startup, a TP, or a batch of new
 * on-frustum content; close at L1 or a 60 s cap). note_load_start: any thread (teleport_clear_engine_state). The hook is
 * called on the render thread once per edge (lane M: ladder_gpu::set_load_window); nullptr = none. load_window: any thread. */
void note_load_start();
/* [TPMIN lane-ALPHA 2026-11-08] the teleport screen's readiness probe: out4 = [static, mOut, mFp, mRes + mDrop].
 * static (1/0) = loadWindowStep's static term, latched since the last note_load_start; the other three = loadFrame's last
 * mesh probe (in-frustum wanted meshes not yet resident or dropped / wanted / resident + dropped). Any thread, POD out,
 * relaxed loads, no lock. */
void tp_probe(uint32_t* out4);
/* [DISKCAP-SCOPE lane-BUG 2026-11-25] the .ldr entries' byte total this pool keeps (g_ldrBytes: the start scan's total
 * after its prune + every install since, re-synced by each mid-session pass) and whether the start scan ran
 * (*outPrepared). Pending spills and .neg files are NOT in it. Any thread, read-only, no lock. */
uint64_t disk_ldr_bytes(bool* outPrepared);
/* [FARFIRST lane M 10-12] far-first build ORDER (ladder_pool.cpp takeJob). note_far: render thread (draw_builder
 * slSelectFrameBody), per pending mesh's ladder key the scale-normalised asset-unit distance v = d / (mx x scale) of a static
 * instance (the pool keeps the max per key). far_epoch: bumps at each startup / TP load edge, when the reports are cleared.
 * Default ON; OPENGIRL_LADDER_FARFIRST=0 opts out (note_far then ignores every report). Any thread. */
bool far_first_on();
uint32_t far_epoch();
/* [RANK SATDEC fix #2] vPrev (nullable, per report): the SAME instance's previously reported v this epoch (0 = its first report),
 * so a re-report replaces that instance's demand weight instead of adding a second instance. */
void note_far(const uint64_t* keys, const float* v, uint32_t n, const float* vPrev = nullptr);
/* [RANK] the build order's saving estimate (takeJob): demand_weight(v) = the fraction of a mesh's triangles an instance at
 * v (the note_far units) removes, max(0, 1 - d0 / v), d0 = the far-class cut of the user tier. note_demand: render thread,
 * lane M's rigged demand, SET semantics per key: w = the sum of demand_weight over the key's drawn instances. Any thread. */
float demand_weight(float v);
void note_demand(const uint64_t* keys, const float* w, uint32_t n);
void set_load_window_hook(void (*fn)(bool));
bool load_window();
/* [AFTERLOAD lane-OP 10-14] builds wait for the load (ladder_pool.cpp afterLoadOn; default ON, OPENGIRL_LADDER_AFTERLOAD=0
 * opts out). after_load_on: any thread. note_avatar_census: render thread, once per [AVWAIT-SUM] census with its v2 (tight)
 * waiting count -- the window's close rule reads it. note_swap: render thread, the static selector changed an instance's drawn
 * lane; toLane = it now draws a lane (a coarser draw, frozen out while the window is open: the witness counts those inside
 * a window, target 0), else it went back to HIGH (a refinement, legal at any time, reported). */
bool after_load_on();
void note_avatar_census(uint64_t frame, uint32_t v2waiting);
/* [AFTERLOAD fix 1 lane-OP 10-15] render thread, once per census with its PRESSURE LOADGATE `holds`: the window never closes
 * before a hold seen since it opened (the 120 s cap is the only early exit). */
void note_load_gate(uint64_t frame, bool holds);
void note_swap(bool toLane);
/* [M6g] split arm S: OPENGIRL_LADDER_TRIM=0 turns residency TRIMS off (no shrink, hot attach FULL only) while picks and
 * lanes stay on. Default ON. */
bool trim_enabled();

/* Render thread, at renderer shutdown: stop and join the pool, print the final [LADDER-BUILD] line. */
void shutdown();
/* The pool's [LADDER-BUILD] / [LADDER-HYB] summary lines now, frame 0 (offline tools: ladder-prewarm prints them at DONE so
 * geoTierRefused is SEEN, not inferred; the pool counters a prewarm build does not touch read 0). */
void print_summary(const char* when);

}  // namespace ladder_pool
