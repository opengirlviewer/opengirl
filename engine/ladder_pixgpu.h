/* ladder_pixgpu.h -- (b1) HYB3 item 2: the decimator's GPU PIXEL SCREEN (ladder_gpu MODE 3). [lane-QD 2026-10-17]
 * Build ruling lanes/lane-OP_HYB3_BUILD_RULING_2026-10-17.md 5c5aa187 + ADDENDUM 1 (compute raster on the CPU oracle's rule);
 * port spec lanes/lane-QD_HYB3_PORT_SPEC_2026-10-17.md 0fc57e96 s4 / s7. Interface: ladder_hyb.h (kInterfaceVersion 2).
 *
 * One job per mesh: every grid level vs HIGH, at every band, over qd's 8 views -> MeshRows::row[b][l].g (+ HAVE_G), pxMesh,
 * atlasRef. The measurement is lane-QD's desk GPU screen (qd_gpx6 830c5bd9 + gpx_cmp.comp be30e2fe) with its hardware raster
 * replaced by the compute raster (shaders/ladder_pix_raster.comp, ladder_pix_cmp.comp). Frames are qd makeFrame's, in double on
 * the host (kViews, the 1920 x 1080 clip, SS = clamp(ceil(sqrt(16384 / (Wpx Hpx))), 1, 8)); ztol = 3 px of the band; suns
 * az 30 deg x el 30 / 60 / 90 deg. Values are FP32 GPU counts: NOT bit-exact to the CPU oracle; gate 6d judges them (0 unsafe
 * previews vs the engine-flag CPU oracle, K margin), and the CPU confirm (item 3) decides every final level.
 *
 * atlasRef (qd_gpx4h3r rule, kept so the rows mean what the gate's rows meant): a band with ANY view tile wider than 3840 or
 * taller than 2160 samples is not rasterised; all its rows get atlasRef = 1 (ladder_hyb drops them: the band stays HIGH).
 *
 * Threading / pin class: start() and finish() are FREE (builder threads; POD in, POD out). The GPU work runs on ladder_gpu's
 * submit threads under MODE 3 (its pin, unchanged: private queue, sliced, headroom-paced; never the graphics queue). Any
 * failure (no service, arena cap, Vulkan error, cancel) -> finish() returns false and sets MeshRows::screen = 0, so ladder_hyb
 * ROUTES every band of the mesh (the CPU walk; safe, only slower to leave HIGH).
 */
#pragma once

#include "ladder_gpu.h"
#include "ladder_hyb.h"

#include <memory>
#include <string>
#include <vector>

namespace ladder_pixgpu {

static_assert(ladder_hyb::kInterfaceVersion == 2, "ladder_pixgpu is built against ladder_hyb.h v2");

constexpr double kPxPerM = 935.3;   /* qd kPxPerM: 1080p, 60 deg vfov */
constexpr int kViews = 8;
constexpr int kAtlasW = 3840, kAtlasH = 2160;

struct Screen;   /* one mesh's job: the packed inputs, the GPU ticket and the counters */

/* Packs g (copies every array it needs: g may be freed once this returns) and queues the job on `svc` (ladder_gpu::
 * engine_pixel_service() in the engine, a create_standalone service in the harnesses). pxMesh[b] = mesh units per px at band b
 * (the frame's sPx and ztol = 3 sPx; qd: kBandM[b] / (kPxPerM * mx), see px_mesh_qd). It is an INPUT, not derived from g.mx,
 * so the caller owns the band definition (lane-OP's mx / screen-size-band question, 10-17). Returns null when svc is null; the
 * caller then treats the mesh as screen = 0. */
std::shared_ptr<Screen> start(ladder_gpu::Service* svc, const ladder_hyb::Grid& g, const double pxMesh[ladder_hyb::kBands]);
/* qd's band rule: out[b] = kBandM[b] / (kPxPerM * mx) (qd_gpx6 row column pxMesh). */
void px_mesh_qd(double mx, double out[ladder_hyb::kBands]);
/* Blocks until the job ends. Fills m.pxMesh, m.row[b][l].g / atlasRef / have |= HAVE_G for every band x level, and m.screen
 * (1 = ok, 0 = failed; then no row gets HAVE_G). Returns ok; *why gets the failure text. msGpu = the job's GPU time. */
bool finish(Screen& s, ladder_hyb::MeshRows& m, std::string* why = nullptr, double* msGpu = nullptr);
void cancel(Screen& s);

/* qd's per-mesh frame for one (band, view), double, exactly makeFrame (qd.cpp b699ddac L1334): exposed for the 6c / 6d hosts. */
struct Frame { double r[3], u[3], f[3]; double ox = 0, oy = 0, sPx = 1, ss = 1; int SS = 1, Wpx = 1, Hpx = 1, W = 1, H = 1; };
void make_frame(const float* pos, uint32_t nVerts, double sPx, int view, Frame& F);

/* [lane-QD 10-17m, Envy's L2 count] after finish(): this job's own measured device-local need on ONE slot (PixOut::devNeedMB;
 * 0 if it failed or was never submitted), and the exact PERSISTENT part start() planned (mesh arrays + the (key, id) sample
 * buffer + counters; the per-slice lists, which grow with the GPU's slice size, are the difference) */
double dev_need_mb(const Screen& s);
double planned_mb(const Screen& s);
/* [Envy 18:4x] after finish(): raster slices this job planned, and how many of them the 16 MB byte cap (kBigCapTris) alone ended */
uint64_t raster_slices(const Screen& s, uint64_t* bigCapBinds);
/* [G6, Envy 10-18 02:3x] after finish(): plannedB (start()'s formula) and the bytes persistentBuffers() actually asked pix_buffer
 * for. The slicing exactness check prints both once per mesh, and they must be EQUAL. false (requested = 0) = no job was
 * submitted (every band an atlasRef), nothing to compare. */
bool persistent_bytes(const Screen& s, uint64_t* planned, uint64_t* requested);
/* [G6, lane-QD 10-18] TEST ONLY (pix6d's trailing bigcap=<tris> arg, the point-screen slicing exactness check): sets the byte cap
 * the slice tests read (0 = back to kBigCapTris, 4 M triangles). Call before any start(). The product never calls it and no env
 * var reaches it, so the shipped viewer always slices at kBigCapTris. */
void test_set_big_cap_tris(uint64_t tris);

/* [F2, FF review F2, lane-OP 10-18] the big-triangle passes scan each big triangle's whole bbox; start() counts those samples per
 * (group, arm) on the host, cost() charges them, and a mesh whose forced slice part (a group's HIGH + one level tile) exceeds the
 * bound is ROUTED (start() returns null). slice_stats after finish(): slices; slices whose big work alone exceeds max(items, the
 * forced part) (0 under F2); the largest per-slice big samples / units; the forced part; the job's largest slice GPU ms. false =
 * nothing was submitted. big_census: the same packing and counts with no service and no GPU (ladder-pix-f2-census), plus the
 * naive per-view recount and its cell mismatches (Envy: the fast path's shortcuts shown exact, not asserted). routed_big:
 * meshes ROUTED by the bound this process, + the host time in the counts and the meshes counted. */
struct SliceStats { uint64_t slices = 0, overBudget = 0, sliceBigMax = 0, sliceUnitsMax = 0, forcedBigMax = 0, bigSum = 0, hostUs = 0; double sliceMsMax = 0; };
bool slice_stats(const Screen& s, SliceStats* out);
struct BigCensus { uint64_t groups = 0, tiles = 0, forcedBigMax = 0, tileBigMax = 0, bigSum = 0, hostUs = 0, bound = 0;
                   uint64_t edgeUs = 0, projUs = 0, loopUs = 0;   /* the fast count's phases: edge test / projection / candidates */
                   uint64_t naiveUs = 0, naiveMismatch = 0;   /* the naive per-view count (every triangle, every group): its time, and
                                                               * the (group, arm) cells where it differs from the fast count (must be 0) */
                   bool routed = false; };
bool big_census(const ladder_hyb::Grid& g, const double pxMesh[ladder_hyb::kBands], BigCensus* out);
uint64_t routed_big(double* hostMs = nullptr, uint64_t* meshes = nullptr);
/* [F2] TEST ONLY (ladder-pix-f2-unit's NEG arm): 1 = the pre-F2 planner (no big term in cost(), no routing); 0 = the product. No
 * env var reaches it. test_set_force_route (ladder-pix-f2-route, Envy bar B2): every mesh ROUTED as if over the bound, so a
 * routed build can be compared with the screened one. route_bound = kRouteBigSamples. */
void test_set_f2_mode(int mode);
void test_set_force_route(bool on);
uint64_t route_bound();
/* [NANBIN lane-HPFEED 12-07] TEST ONLY (ladder-pix-nanbin): after finish(), a copy of the job's raw readback. slot = band *
 * nLevels + level; per slot cntPerSlot counters (cnt[11] = slide samples) and histPerSlot hist words (bin 0 .. histTop; the
 * last word, histTop + 1, is never written by ladder_pix_cmp.comp). false = nothing was submitted / downloaded. Read only:
 * the product never calls it and no env var reaches it. */
struct RawCounts { int slots = 0, nLevels = 0, cntPerSlot = 0, histPerSlot = 0, histTop = 0; std::vector<uint32_t> cnt, hist; };
bool test_raw_counts(const Screen& s, RawCounts* out);

}  // namespace ladder_pixgpu
