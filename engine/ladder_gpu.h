/* ladder_gpu.h -- [lane M GI1 10-10, engine since GI2] the ladder builder's GPU kernels behind one C++ interface
 * (prereg lanes/lane-M_PREREG_gpuint_2026-10-10.md): step 5b's two-sided lattice certificate (cert) and the coherent-normal
 * flip predicate (flip). POD in, POD out; no Haskell, no frame path.
 *
 * One Service owns a queue, the two pipelines and TWO slots (GI2 r2, review F3): each slot has its own command buffer, fence,
 * timestamp pool, staging/readback and device arena, and its own submit thread popping the shared job queue, so two jobs are
 * in flight ([lane-QD 10-17m] ONE slot on a small-VRAM device: set_vram_budget_mb below). A job runs as several SUBMISSIONS of bounded GPU time (adaptive slice size, target 2 ms; 16 ms inside the load
 * window, set_load_window): a long mesh never holds the GPU for one long dispatch (frame stall on a shared GPU, TDR on a weak
 * one). The queue is touched only by vkQueueSubmit under the builder queue lock g_queueMx (GI2 r4: device_wait_idle takes it
 * too, below); every wait is a fence wait outside it.
 * Any number of builder workers call in concurrently: each packs its job on its own thread (BVHs, lattice, queries), queues
 * it, and waits only on that job's ticket. The kernels are the gated ones (shaders/ladder_certgpu.comp MODE 1,
 * shaders/ladder_flipgpu.comp MODE 2), embedded in the binary as SPIR-V words at build time.
 *
 * Two ways to get a Service:
 *   engine_service()   the engine DLL's: the renderer's VkDevice and its PRIVATE builder queue (vk_engine.cpp initLogicalDevice
 *                      publishes it). Created lazily by the first builder worker that asks; nullptr when kBuilderGpu is false
 *                      (below), when OPENGIRL_LADDER_GPU=0, when the device has no private compute queue, or when creation failed: the
 *                      builder then runs its CPU path. One [LADDER-GPU] ON / OFF line says which. PIN: the submit threads are
 *                      PIN_ENGINE(builder-queue): their own queue, pools, fences and arenas; never hs-render, no frame node; the
 *                      one engine-visible lock is the builder queue lock g_queueMx (device_wait_idle), held by a submit thread
 *                      only around vkQueueSubmit and with nothing else taken inside.
 *   create_standalone  offline tools (the ladder bench, ladder-gpu-selftest): an own instance + device.
 *
 * Result contracts (the CPU path in mesh_ladder.cpp decides everything a result does not prove):
 *   cert: per (level, direction), the float kernel's max(d + rho) PLUS cert_margin(scale, value), a proven bound on the float
 *         error (lanes/lane-M_GI2_CERTBOUND_2026-10-10.md), so the stored value is >= the exact certificate. rho is rounded
 *         UP to float; the kernel's inside test carries a tolerance (r3). A non-finite result fails the job (the CPU path).
 *   flip: per query, bit 0 = the float verdict, bit 1 = UNCERTAIN (the float verdict may differ from the CPU's double one:
 *         the caller decides those with its own double code). A certain verdict equals the CPU's (gate: 13.8 M queries, 0 diffs).
 *         The caller must not send a face whose double normal is within the kernel's float error (flip_route_cpu): its float
 *         normal may be exactly zero, which the kernel treats as certain (review F1).
 * Any failure (no device, device lost, a BVH deeper than the kernels' stacks, OOM, the arena cap, a closed service, an
 * exception) returns ok = false + why: the caller runs the CPU path for that mesh. A cancelled job returns ok = false,
 * why = "cancelled" and is not a failure. */
#pragma once

#include <vulkan/vulkan.h>

#include <atomic>
#include <cstdint>
#include <future>
#include <memory>
#include <mutex>
#include <string>
#include <vector>

namespace ladder_gpu {

struct Service;

/* ---- the engine's service ----
 * engine_publish: initLogicalDevice, once per VkDevice, right after vkGetDeviceQueue. queue == VK_NULL_HANDLE = the device has
 * no private builder queue (offReason says why). Re-publishing (a new engine after Renderer_Shutdown) starts a fresh slot. */
void engine_publish(VkPhysicalDevice pd, VkDevice dev, uint32_t queueFamily, VkQueue queue, const char* offReason);
/* [PLANB lane-OP 2026-10-15, Envy [6525e3] ruling] THE BUILDER-GPU SWITCH, in code, not an env switch (kRiggedClass's pattern):
 * false = engine_service() is nullptr for every build (the CPU path, "[LADDER-GPU] OFF reason=kBuilderGpu=false") and
 * initLogicalDevice requests no private builder queue, so the device is created exactly as before GI2. Why: W5 run 4 lost the
 * device on BoxName's RTX 3070 (10-15 07:12:56, nvlddmkm 153) ~4 frames after this builder's first GPU work, and the builder
 * code is the same on the scenery path. It turns on again only with a root cause + fix re-gated on the 3070. Offline tools
 * (create_standalone) are not affected. */
constexpr bool kBuilderGpu = false;
/* [HYB3 lane-OP 10-17; memo 4.11 STEP-4 ADDENDUM A1 (Envy [5a5d34]) + build ruling 77a8a00a ADDENDUM 1] THE PIXEL-SCREEN SWITCH.
 * The decimator's GPU pixel screen (MODE 3, lane-QD's ladder_pixgpu, ladder_hyb.h item 2) has its OWN switch, not tied to
 * kBuilderGpu: true + the env opt-OUT OPENGIRL_PIXEL_GPU=0. The engine service (and vk_engine's private builder queue) comes up
 * when EITHER switch is on; engine_service() (cert / flip) stays nullptr while kBuilderGpu is false (Plan B unchanged, its OFF
 * line printed as before), engine_pixel_service() is the screen's ([LADDER-PIXGPU] ON / OFF). MODE 3 shares the queue, its
 * lock and the VRAM arena, so no 10-24 ship without the BoxName 3070 after-load leg (A2); a failing leg sets this false in
 * code, never an opt-in. */
/* [PIXOFF lane-HPFEED 12-10, Envy] false by the rule above: BoxName 3070 leg b14 (dvPY12 arm M) died in Service::submitWait ~2 frames after [LADDER-PIXGPU] ON (ARMM_VERDICT 08d080b6). */
/* ⛔ [HANG-HUNT GUARD, Envy 12-15] STAYS false. Every device-lost build in the 12-02..12-14 census (BoxName + Vast RTX 3090) ran with
 * this TRUE (private compute queue open; builder off in all of them). Do NOT turn it on until the Ampere A/B has run (OFF arm =
 * master, 75 legs; ON arm = forced-on control that must reproduce). If ON hangs and OFF is clean, the hang is localized to this
 * queue: it stays false until that cause is named + fixed + passes the same Ampere bar. */
/* [PIXQ1 lane-HPFEED 12-17, Envy] the A/B ran: ON on the compute-only family lost the device (11 of 130 legs), ON on queue #1
 * of the graphics family did not (0 of 123). vk_engine's initLogicalDevice now picks graphics-family queue #1 whenever this
 * switch is on. STILL false: turning it on waits for the queue-idle read (190 legs on the 3090) and Envy's word. */
constexpr bool kPixelGpu = false;
/* The builder workers' service: lazily created on the first call (pipelines built on the calling worker, never the render
 * thread); nullptr = the CPU path. Thread-safe, lock-free after the first call. */
Service* engine_service();
/* [HYB3] the pixel screen's service: the same Service as engine_service() when both are on; nullptr when kPixelGpu is false,
 * OPENGIRL_PIXEL_GPU=0, or there is no private queue (ladder_hyb: every band ROUTED, the CPU walk). Thread-safe. */
Service* engine_pixel_service();
/* Renderer_Shutdown, after ladder_pool::shutdown() and before the engine destroys its device: close() (queued jobs fail, the
 * builders run the CPU path; the jobs in flight finish their current slice; every object the service owns is destroyed).
 * The Service struct itself stays allocated: a straggling worker still holding the pointer sees `closed` and runs the CPU
 * path. */
void engine_close();
/* The load window (prereg s6a): true while the session is loading = 16 ms GPU slices, false after load-done = 2 ms. Global,
 * atomic, default false; read by every service at each slice. */
void set_load_window(bool loading);
/* [SATDEC fix #2, review B3] release the builder GPU arenas: every slot holding one trims it at once (it holds no job). Called
 * at the load window's close and when the atlas pressure tier rises to >= 1; a slot also trims after 5 s without a job, so
 * the arena's VRAM (up to ~160 MB on a big mesh) is not held for the rest of the session. Any thread. */
void request_trim();
void request_trim(Service* s);   /* the same for one service (ladder-gpu-selftest G7: a standalone service) */
/* [lane-QD 10-17m; Envy 18:1x + 18:3x, memory lever L1] THE SLOT COUNT. A slot keeps its own arena at its high-water size until
 * its 5 s idle trim, so two slots hold two arenas even when jobs only alternate (BoxName, pix6dm 8db3c878: device-local peak 246.2 /
 * 266.8 MB vs the 5 % cap 194.6 MB of vramBudgetMB 3,891). Decided ONCE per service, at creation, by Envy's formula: 2 slots iff
 * 1.1 x the measured 2-slot concurrent peak (kPeak2cMB, ladder_gpu.cpp) <= 5 % of vramBudgetMB, else 1. DEFAULT ON; opt-out
 * OPENGIRL_LADDER_GPU_ONE_SLOT=0 (2 slots); diagnostic force OPENGIRL_LADDER_GPU_SLOTS=1|2 = LEG SCAFFOLDING, not a feature switch
 * (printed: the run is labelled, never a reading of the rule). Every slotRule names the budget the rule read and its own count,
 * also under a force / opt-out (Envy 10-17n F4: the product keeps the LIVE budget, so a box can flip 1 <-> 2 with what else holds
 * VRAM; legs that score the owner's numbers pin N and say so). Engine: the budget is the viewer's own vramBudgetMB, set here before the first engine_service() /
 * engine_pixel_service() (unset = 1 slot, the rule's safe side). Standalone: the rule applies only when
 * OPENGIRL_LADDER_GPU_BUDGET_MB is set, else 2 (desk tools and selftests unchanged). No result depends on the count: a job's
 * buffers, fence and outputs are its slot's alone. */
void set_vram_budget_mb(uint32_t mb);
int slot_count(const Service* s);
const char* slot_reason(const Service* s);   /* why that count (the ON line's slotRule) */
/* [GI2 r4, G2 item 5; lock order lane M 10-11, Envy ruling] Vulkan's host-synchronization rule for vkDeviceWaitIdle covers
 * EVERY VkQueue of the device, so every engine vkDeviceWaitIdle goes through this one and holds BOTH queue locks:
 *   1. g_queueMx, the builder queue lock (the submit threads hold it around vkQueueSubmit, never around a fence wait), THEN
 *   2. the engine's graphics queue lock (VulkanContext::queueMx, withQueue), published by engine_set_gfx_queue_lock.
 * LOCK ORDER: g_queueMx < queueMx. Nothing takes them the other way (no withQueue body calls device_wait_idle or submits
 * through a builder service: lanes/lane-M_QUEUE_LOCK_ORDER_2026-10-11.md lists every site); nothing else is taken while
 * queueMx is held here. The rest of the DAG: _TEXMGR_LOCK_AUDIT_2026-08-10.md at the repo root. Any thread except one that
 * already holds queueMx or g_queueMx; returns vkDeviceWaitIdle's result. A wait here can outlast one builder slice (<= 16 ms
 * load / 2 ms play) or one withQueue body, never a whole job. Standalone services (no engine) take g_queueMx only.
 * NEG OPENGIRL_LADDER_GPU_NEG=nolock (diagnostic, default absent, GI2 r7) skips both locks: the VUID oracle's control. */
VkResult device_wait_idle(VkDevice dev, const char* site = __builtin_FUNCTION(), int line = __builtin_LINE());   /* [r8 DIAG] site = the caller */
/* The engine's graphics queue lock for device_wait_idle (step 2 above): initLogicalDevice, right after engine_publish, with
 * &_ctx.queueMx; VulkanEngine::cleanup, right after vkDestroyDevice, with nullptr. */
void engine_set_gfx_queue_lock(std::mutex* m);
/* [PIXUNION 2026-12-03: Duet item 38's slot stamps] VulkanEngine::noteDeviceLost calls this once, at the first
 * VK_ERROR_DEVICE_LOST, on the thread that saw it. Prints one [LADDER-GPU-LOST] line per running slot of the engine's service
 * (in flight or idle, cls, items, submits, last submit and fence-done times on the qpc_ms clock; one "service=none" line when
 * there is no service). Both streams. Needs no extension: the slot lines are the builder-queue localizer that also works on AMD.
 * (Land 2026-12-04: the PIXCKPT pix-queue checkpoint dump that ran after these lines is not in master; it read 0 markers at
 * the real 12-04 03:20 loss.) */
void note_device_lost();
bool diag_trace();   /* [r8 DIAG, throwaway] OPENGIRL_LADDER_GPU_TRACE=1 */
/* [GI2 r4, G2 item 2] builds that asked engine_service() and got the CPU path because the slot decided OFF (opt-out, no private
 * queue, create failed) or was closed: printed on the CLOSED line. The NEG OPENGIRL_LADDER_GPU_NEG=noqueue (diagnostic, default
 * absent) publishes the device as if it had no private queue: OFF reason "NEG noqueue", every build on the CPU route. */
uint64_t engine_cpu_routed();
/* [OPEN 1 b9 AV] TEST ONLY (ladder-gpu-selftest G2c's NEG child): true = engineServiceDecide skips its null pd / device guard.
 * The product never calls it and no env var reaches it, so the shipped viewer always keeps the guard. */
void test_disable_null_guard(bool off);

/* ---- offline tools ----
 * A standalone Vulkan device (the discrete GPU if any, else device 0; deviceIndex >= 0 forces one). spvDir = nullptr or ""
 * uses the embedded kernels; otherwise ladder-certgpu.spv / ladder-flipgpu.spv are read from that directory. */
Service* create_standalone(const char* spvDir, int deviceIndex, std::string* why);
/* Fails every queued job (ok = false, never run), lets the jobs in flight finish their slice, joins the submit threads and
 * destroys the service's objects. Later jobs complete at once with ok = false. Idempotent. Leaves the device alone. */
void close(Service* s);
void destroy(Service* s);   /* standalone services only: close + the device + instance + the struct */
const char* device_name(const Service* s);
VkDevice device_handle(const Service* s);   /* [GI2 r4] ladder-gpu-selftest G2a: device_wait_idle against live jobs */
/* NEG controls (bench / selftest oracles only, 0 = off): 1 = cert rho x 0.97, 2 = cert greedy BVH descent, 3 = flip: UNCERTAIN
 * cleared, 4 = flip: the all-sliver-ball rule off (m > 0 with float tot == 0 not UNCERTAIN), 5 = cert: the plain inside test
 * (no tolerance: the r2 kernel's unbounded under-estimate beyond acute tips) */
void set_neg(Service* s, int neg);
/* Test hook (0 = adaptive): at most this many points (cert) / queries (flip) per submission. */
void set_max_slice(Service* s, uint32_t items);
/* [review #2] fault injection, ladder-gpu-selftest only (the viewer never calls it; no env knob). 0 = off; 1 = build_src_topo,
 * 2 = packCert, 3 = enqueue's push_back throw std::bad_alloc; 4 = startThreads throws std::system_error at slot 1 (slot 0 is
 * already running). Process-wide. fault_hits() counts the throws taken. */
enum Fault { FAULT_OFF = 0, FAULT_SRC_TOPO = 1, FAULT_PACK_CERT = 2, FAULT_ENQUEUE = 3, FAULT_THREAD_START = 4 };
void set_fault(int site);
uint32_t fault_hits();
/* totals since create: jobs, GPU ms (timestamps; 0 when the queue has none), the submit threads' own CPU ms (user + kernel),
 * submissions, cancelled jobs, OOM / arena-cap job failures, the arena's peak MB (both slots) */
struct Totals { uint64_t certJobs = 0, certLevelJobs = 0, certPoints = 0, flipJobs = 0, flipQueries = 0, failures = 0;
                uint64_t submits = 0, cancelled = 0, oom = 0, idleTrims = 0;   /* [fix #2 B3] arenas released while idle */
                uint64_t pixJobs = 0;                                           /* [HYB3] MODE 3 jobs completed ok */
                double gpuMsCert = 0, gpuMsFlip = 0, submitThreadCpuMs = 0, arenaPeakMB = 0, maxSliceGpuMs = 0, gpuMsPix = 0;
                /* [lane-QD 10-17j, Envy Q2] the arena now (both slots) and its DEVICE-LOCAL share, peak + now = the buffers whose
                 * SELECTED memory type sits in a DEVICE_LOCAL heap (ON1 review A4: on a UMA iGPU staging / readback can be there too,
                 * and then count): the VRAM rule reads arenaDevPeakMB, the release check arenaNowMB = the floor after the drain */
                double arenaNowMB = 0, arenaDevPeakMB = 0, arenaDevNowMB = 0;
                /* [lane-QD 10-17m, L1 / L2] the slot count; the largest device-local need of ONE pix job (PixOut::devNeedMB: what a
                 * single slot must hold for it, Envy's L2 count); per pix buffer index, the largest allocation either slot made */
                int slots = 0;
                double pixJobNeedPeakMB = 0, pixBufPeakMB[16] = {}; };
Totals totals(Service* s);

/* The cert's additive margin: the proven bound on how far the float value can fall below the double one, for a coordinate
 * scale (max |x| of the vertex array) and the float value itself: 30 ulp(scale) + 13 u value, ulp(scale) =
 * 2^(floor(log2 scale) - 23), u = 2^-24 (lanes/lane-M_GI2_CERTBOUND_2026-10-10.md; needs the r3 kernel's toleranced inside
 * test and stop threshold). */
double cert_margin(double scale, double value);
/* The gate's upper bar on (stored - CPU) (Envy's F5 ruling: never below the proven two-sided bound): max(1e-6 scale,
 * 151 ulp(scale) + 30 u value). */
double cert_gate_excess(double scale, double value);
/* review F1: true = decide this face with the CPU's double predicate, never on the GPU. The face's double normal
 * |(Q - P) x (R - P)| is within 4x the kernel's own float normal error bound (errN = 4 u scale perimeter), so its float normal
 * may be exactly zero or point anywhere. scale = max |x| of the flip job's vertex array (FlipIn.v). */
bool flip_route_cpu(const double* P, const double* Q, const double* R, double scale);

/* [PACK-R lane M 10-10] the source surface's median-split BVH topology (perm, BFS nodes, exact double boxes, the flip
 * kernel's per-node area / perimeter sums), built ONCE per mesh and shared by packCert and every packFlip of that mesh. Both
 * packers split exactly this way, so the nodes they emit from it are byte-identical to a private build (both run buildTopo;
 * against the pre-PACK-R per-node rescan they can differ only in the sign of a zero box bound, see buildTopo). Packing runs
 * synchronously inside cert_async / flip_async, so the caller keeps it alive only across those calls. Null (or built over
 * a different v / triangle list) = the packer builds its own. v and the triangle list must NOT change between
 * build_src_topo and the cert_async / flip_async calls that use it: the packers' check (usableTopo) sees pointer identity
 * and the triangle count only, never an in-place edit. */
struct SrcTopo;
std::shared_ptr<const SrcTopo> build_src_topo(const double* v, const int* srcT, uint32_t nSrcT);

struct CertLevel {
    const int* t = nullptr; uint32_t nT = 0;   /* the level's triangles (indices into v) */
    const uint8_t* nsLS = nullptr;             /* lattice subdivisions per level triangle (level -> source), the CPU's own plan */
    const uint8_t* nsSL = nullptr;             /* per source triangle (source -> level) */
};
struct CertIn {
    const double* v = nullptr; uint32_t nV = 0;   /* the shared vertex array (3 nV) */
    const int* srcT = nullptr; uint32_t nSrcT = 0;
    std::vector<CertLevel> levels;
    const SrcTopo* srcTopo = nullptr;             /* [PACK-R] optional shared source topology (build_src_topo) */
};
struct CertOut {
    std::vector<double> dLS, dSL;   /* per input level, margin included */
    double scale = 0, msHost = 0, msGpu = 0;
    uint64_t points = 0;
    uint32_t submits = 0;
    bool ok = false;
    std::string why;
    std::atomic<bool> cancel{ false };   /* the caller abandons the job: the submit thread stops at its next check */
};

struct FlipIn {
    const double* v = nullptr; uint32_t nV = 0;      /* the source surface: vertices + triangles */
    const int* srcT = nullptr; uint32_t nSrcT = 0;
    const int* q = nullptr; const double* r = nullptr; uint32_t nQ = 0;   /* query faces (3 indices each, non-degenerate) + the CPU's radius */
    const SrcTopo* srcTopo = nullptr;                /* [PACK-R] optional shared source topology (build_src_topo) */
};
struct FlipOut {
    std::vector<uint8_t> res;   /* per query: bit 0 verdict, bit 1 UNCERTAIN */
    double msHost = 0, msGpu = 0;
    uint32_t uncertain = 0, sliverBalls = 0, submits = 0;   /* sliverBalls: UNCERTAIN by the all-sliver-ball rule (review F1 b) */
    bool ok = false;
    std::string why;
    std::atomic<bool> cancel{ false };
};

/* A ticket owns the result (review F6): the job holds its own reference, so a caller that unwinds or abandons a cancelled
 * job never leaves the submit thread writing freed memory. `done` completes when `out` is final (also on every failure). */
struct CertTicket { std::shared_ptr<CertOut> out; std::future<void> done; };
struct FlipTicket { std::shared_ptr<FlipOut> out; std::future<void> done; };

/* Asynchronous: packing runs on the calling thread before these return; `in`'s arrays may be freed once they return. A packing
 * failure or a closed service completes the ticket at once (out->ok = false). */
CertTicket cert_async(Service* s, const CertIn& in);
FlipTicket flip_async(Service* s, const FlipIn& in);

/* ---- [HYB3 lane-OP 10-17] MODE 3: the decimator's GPU pixel screen (ladder_hyb.h item 2, lane-QD's ladder_pixgpu) ----
 * The kernels and their recording live in lane-QD's files behind PixKernels / PixWork; this file owns every Vulkan object a slot
 * holds and runs a pix job exactly like cert / flip: the slot's own command buffer, fence and timestamps (written by the
 * service around each slice), sliced submissions (the flip class's ramp: 2 ms play / 16 ms load targets), T4-B's serialMu in the
 * load window, g_queueMx around vkQueueSubmit only, the per-slot arena cap (pix buffers count against it with cert / flip),
 * cancel, close, OOM -> trim. Any failure returns ok = false (+ why): ladder_hyb then ROUTES every band of that mesh. */
constexpr int kPixBufs = 16, kPixLayouts = 4;
static_assert(kPixBufs <= 16, "Totals::pixBufPeakMB holds one entry per pix buffer");
struct PixSliceCtx;   /* one slot, one job, one slice (ladder_gpu.cpp); the accessors below are valid inside record / collect */
VkCommandBuffer pix_cb(PixSliceCtx& c);   /* begun by the service; compute + transfer commands only */
/* This slot's device-local storage buffer i in [0, kPixBufs), >= bytes (usage STORAGE | TRANSFER_SRC | TRANSFER_DST). Contents
 * persist across the slices of one job; asking for more bytes than it has replaces it (contents lost). Over the cap: the job
 * fails ("arena cap"). Never call it for a buffer the slice already recorded commands on. */
VkBuffer pix_buffer(PixSliceCtx& c, int i, VkDeviceSize bytes);
/* Records a staged copy src -> dst[dstOff, +bytes) into this slice (the staging is per slice, <= PixWork::staging_bytes() per
 * slice in total). The caller records its own TRANSFER -> COMPUTE barrier (pix_barrier) before the first read. */
void pix_upload(PixSliceCtx& c, VkBuffer dst, VkDeviceSize dstOff, const void* src, VkDeviceSize bytes);
/* Records src[srcOff, +bytes) -> the slot's readback at rbOff (<= PixWork::readback_bytes()), with the COMPUTE -> TRANSFER and
 * TRANSFER -> HOST barriers; collect reads pix_readback_map(c) + rbOff after the fence. */
void pix_download(PixSliceCtx& c, VkBuffer src, VkDeviceSize srcOff, VkDeviceSize rbOff, VkDeviceSize bytes);
const void* pix_readback_map(PixSliceCtx& c);
VkDescriptorSet pix_set(PixSliceCtx& c, int which);   /* this slot's set for PixKernels layout `which` (allocated once per slot) */
void pix_barrier(PixSliceCtx& c, VkPipelineStageFlags src, VkAccessFlags srcA, VkPipelineStageFlags dst, VkAccessFlags dstA);
bool pix_cancelled(const PixSliceCtx& c);

/* Once per Service: made by the FIRST pix job's PixWork::make_kernels and created on that caller's thread (pix_async), destroyed
 * at close. layouts(): the descriptor-set layouts pix_set allocates per slot (n <= kPixLayouts) and each one's storage-buffer
 * descriptor count. */
struct PixKernels {
    virtual ~PixKernels() = default;
    virtual bool create(VkDevice dev, VkPhysicalDevice pd, std::string* why) = 0;
    virtual int  layouts(VkDescriptorSetLayout out[kPixLayouts], uint32_t storageDescriptors[kPixLayouts]) const = 0;
    virtual void destroy(VkDevice dev) = 0;
};
/* One mesh: lane-QD's packing (done by the caller before pix_async) + recording. */
struct PixWork {
    virtual ~PixWork() = default;
    virtual std::unique_ptr<PixKernels> make_kernels() const = 0;
    virtual size_t staging_bytes() const = 0;    /* the most this job uploads in any one slice */
    virtual size_t readback_bytes() const = 0;   /* the most it reads back in any one slice */
    /* Record at most `items` work units into pix_cb(c); returns the units recorded; 0 = finished (that slice is not submitted). */
    virtual uint32_t record(PixSliceCtx& c, PixKernels& k, uint32_t items) = 0;
    virtual bool collect(PixSliceCtx& c, PixKernels& k) = 0;   /* after each submitted slice's fence; false fails the job */
};
struct PixOut {
    double msGpu = 0;
    double sliceMsMax = 0;   /* [F2 lane-OP 10-18] the job's longest slice (GPU timestamps, else wall): the 2 ms target's witness */
    /* [lane-QD 10-17m, L2] this job's own device-local need: per pix buffer the largest size it asked for, summed, + staging /
     * readback when their memory type sits in a DEVICE_LOCAL heap (a UMA device). The slot may hold more (another job's
     * high-water); this is what ONE slot needs for THIS mesh. Set on success. */
    double devNeedMB = 0;
    uint32_t submits = 0;
    bool ok = false;
    std::string why;
    std::atomic<bool> cancel{ false };
};
struct PixTicket { std::shared_ptr<PixOut> out; std::future<void> done; };
/* Asynchronous, like cert_async: make_kernels / create run on the calling thread the first time; a closed service, a failed
 * kernel create or a null service completes the ticket at once (ok = false). */
PixTicket pix_async(Service* s, std::shared_ptr<PixWork> w);

}  // namespace ladder_gpu
