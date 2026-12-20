/* test_main.cpp — Stage 2 lifecycle unit tests for Variant B mesh_cache.
 *
 * Assertions covered:
 *   1. NULL-handle safety across all v1-minimum FFI entry points.
 *   2. Basic lifecycle: create → release → buffers enqueued for FIF-deferred destroy.
 *   3. Refcount correctness: retain×N + release×N holds the handle; final release
 *      to refcount=0 frees and enqueues.
 *   4. Threaded refcount atomicity: N=8 threads × K=10000 iterations of
 *      retain/release each — strong ref preserved, handle not freed.
 *   5. LOD selector parity: port of selectLODBuffers (MeshCache.hs:127) matches
 *      Haskell thresholds within float tolerance.
 *   6. Destroy-queue drain: advance frame counter past FIF window + drain empties
 *      the queue; Renderer_DestroyBuffer no-ops with gEngine == nullptr in tests.
 *   7. Invalid create inputs (zero handles/counts) return nullptr.
 *   8. SkinInfoC deep-copy: joint names / matrices copied, caller mutation
 *      does not affect stored data.
 *
 * Stage 2 gate: all tests pass under Clang Release + Debug. No Vulkan init
 * required — tests exercise mesh_buffers_* path only; drain site's call into
 * Renderer_DestroyBuffer early-returns because gEngine remains uninitialized.
 */

#include "skin_vertex_gpu.h"
#include "mesh_cache.h"
#include "mesh_decode.h"
#include "renderer_types.h"   // kDeferredDestroyRing (single source of truth)
#include "sk_g2_decision.h"

#include <cassert>
#include <cstdlib>
#include <cstdio>
#include <cstring>
#include <thread>
#include <vector>

/* Private thread_ledger.cpp test seam. Mirrored here to keep the train confined to
 * thread_ledger.cpp + this test file; none of these declarations enter a public header. */
struct ThreadLedgerCensusTestObject {
    uint32_t tid;
    uint32_t flags;
    uint64_t token;
    uint64_t creation100ns;
    uint64_t cycles;
    uint64_t kernel100ns;
    uint64_t user100ns;
};

struct ThreadLedgerCensusTestSnapshot {
    uint32_t succeeded;
    uint32_t objectCount;
    const ThreadLedgerCensusTestObject* objects;
};

struct ThreadLedgerCensusTestStats {
    uint64_t bornUK100;
    uint64_t diedUK100;
    uint64_t skipped;
    uint64_t published;
    uint32_t bornN;
    uint32_t diedN;
    uint32_t sumUserMs;
    uint32_t sumKernMs;
    uint32_t sumWallMs;
    uint32_t sumUtilPermille;
    uint32_t bmapSeq;
    uint32_t bmapRows;
    uint32_t bmapCpuCentiMs;
    uint32_t bmapWallCentiMs;
    uint32_t bmapLogicalCoresSpanPacked;
    uint32_t bmapWindowFrames;
    uint32_t bmapSpanWindows;
    uint32_t bmapCarrySaturated;
    uint32_t cachedThreads;
    uint32_t primed;
};

extern "C" void ThreadLedger_TestResetCensus();
extern "C" void ThreadLedger_TestInstallCensusScript(
    const ThreadLedgerCensusTestSnapshot*, uint32_t);
extern "C" int ThreadLedger_TestPrimeCensus();
extern "C" void ThreadLedger_TestRunCensus(uint64_t, uint64_t, double);
extern "C" void ThreadLedger_TestCensusStats(ThreadLedgerCensusTestStats*);

/* [G2W1A-MEMO] test-only link stub. libsl-engine-lib.a(renderer_api.cpp.obj) Renderer_Shutdown calls
 * lod_cheapmed_emit_final (renderer_api.cpp:185/191), which only draw_builder.cpp defines (sl-engine-dll, not the
 * lib), so sl-engine-tests failed to link. Same no-op stub as tests/ladder_gpu_selftest.cpp:56 and
 * tests/ladder_pix_nanbin.cpp:40. Not in tests/bridge_stubs.cpp: those two targets also compile bridge_stubs.cpp
 * and would then define it twice. */
extern "C" void lod_cheapmed_emit_final() {}

namespace {

int g_passed = 0;
int g_failed = 0;

#define TEST_ASSERT(cond, msg) do { \
    if (!(cond)) { \
        std::fprintf(stderr, "  FAIL: %s (line %d): %s\n", __func__, __LINE__, msg); \
        g_failed++; \
        return; \
    } \
} while (0)

#define TEST_PASS() do { \
    std::printf("  PASS: %s\n", __func__); \
    g_passed++; \
} while (0)

/* ---- Test 1: NULL-handle safety ---- */
void test_null_handle_safety() {
    mesh_buffers_retain_impl(nullptr);
    mesh_buffers_release_impl(nullptr);

    TEST_ASSERT(mesh_buffers_is_rigged_impl(nullptr) == 0,
                "is_rigged(NULL) must return 0");
    TEST_ASSERT(mesh_buffers_get_skin_info_impl(nullptr) == nullptr,
                "get_skin_info(NULL) must return nullptr");

    BufferHandle_C vb = 0, ib = 0;
    uint32_t ic = 0, rc = 0;
    const MeshBuffersRange_C* ranges = nullptr;
    int32_t result = mesh_buffers_select_lod_impl(
        nullptr, 0.0f, 1.0f, &vb, &ib, &ic, &ranges, &rc);
    TEST_ASSERT(result == -1, "select_lod(NULL) must return -1");

    TEST_PASS();
}

/* ---- Test 2: Basic lifecycle ---- */
void test_basic_lifecycle() {
    const uint32_t pre_size = mesh_cache_get_destroy_queue_size();

    MeshBuffersC_S* h = mesh_buffers_create_impl(
        /*vb*/ 0x1001, /*ib*/ 0x1002, /*ic*/ 3,
        /*ranges*/ nullptr, /*count*/ 0,
        /*rigged*/ 0,
        /*bsm*/ nullptr,
        /*skin_joint_count*/ 0, nullptr, nullptr, nullptr,
        /*med*/ nullptr, /*low*/ nullptr, /*lowest*/ nullptr);
    TEST_ASSERT(h != nullptr, "create with valid VB/IB/IC must return non-null");
    TEST_ASSERT(mesh_buffers_is_rigged_impl(h) == 0, "non-rigged mesh reports 0");
    TEST_ASSERT(mesh_buffers_get_skin_info_impl(h) == nullptr, "no skin → nullptr");

    mesh_buffers_release_impl(h);

    const uint32_t post_size = mesh_cache_get_destroy_queue_size();
    TEST_ASSERT(post_size == pre_size + 2,
                "refcount→0 must enqueue high-LOD vb + ib (2 handles)");

    TEST_PASS();
}

/* ---- Test 3: Refcount retain×N + release×N ---- */
void test_refcount_retain_release() {
    const uint32_t pre_size = mesh_cache_get_destroy_queue_size();

    MeshBuffersC_S* h = mesh_buffers_create_impl(
        0x2001, 0x2002, 6, nullptr, 0, 0, nullptr,
        0, nullptr, nullptr, nullptr,
        nullptr, nullptr, nullptr);
    TEST_ASSERT(h != nullptr, "create non-null");

    /* refcount: 1 (strong) → 4 after 3 retains */
    mesh_buffers_retain_impl(h);
    mesh_buffers_retain_impl(h);
    mesh_buffers_retain_impl(h);

    /* 3 releases → back to 1, not freed yet */
    mesh_buffers_release_impl(h);
    mesh_buffers_release_impl(h);
    mesh_buffers_release_impl(h);
    TEST_ASSERT(mesh_cache_get_destroy_queue_size() == pre_size,
                "3 releases of 4-ref handle must NOT trigger free");

    /* Final release → 0, enqueue */
    mesh_buffers_release_impl(h);
    TEST_ASSERT(mesh_cache_get_destroy_queue_size() == pre_size + 2,
                "final release must enqueue 2 handles (vb+ib)");

    TEST_PASS();
}

/* ---- Test 4: Threaded refcount atomicity ---- */
void test_threaded_refcount() {
    const uint32_t pre_size = mesh_cache_get_destroy_queue_size();

    MeshBuffersC_S* h = mesh_buffers_create_impl(
        0x3001, 0x3002, 3, nullptr, 0, 0, nullptr,
        0, nullptr, nullptr, nullptr,
        nullptr, nullptr, nullptr);
    TEST_ASSERT(h != nullptr, "create non-null");
    /* refcount = 1 (strong) preserved across threaded retain/release pairs */

    constexpr int N = 8;
    constexpr int K = 10000;
    std::vector<std::thread> threads;
    threads.reserve(N);
    for (int i = 0; i < N; i++) {
        threads.emplace_back([h]() {
            for (int j = 0; j < K; j++) {
                mesh_buffers_retain_impl(h);
                mesh_buffers_release_impl(h);
            }
        });
    }
    for (auto& t : threads) t.join();

    /* If refcount atomicity holds, strong ref survives all N*K transient refs. */
    TEST_ASSERT(mesh_cache_get_destroy_queue_size() == pre_size,
                "strong ref must survive N*K=80000 threaded retain/release pairs");

    /* Final release → free */
    mesh_buffers_release_impl(h);
    TEST_ASSERT(mesh_cache_get_destroy_queue_size() == pre_size + 2,
                "final release of threaded handle must enqueue vb+ib");

    std::printf("    (N=%d threads × K=%d iters = %d total retain/release pairs)\n",
                N, K, N * K);
    TEST_PASS();
}

/* ---- Test 5a: LOD selector with only high LOD ---- */
void test_lod_selector_high_only() {
    MeshBuffersC_S* h = mesh_buffers_create_impl(
        0x4001, 0x4002, 30, nullptr, 0, 0, nullptr,
        0, nullptr, nullptr, nullptr,
        nullptr, nullptr, nullptr);
    TEST_ASSERT(h != nullptr, "create non-null");

    BufferHandle_C vb, ib;
    uint32_t ic, rc;
    const MeshBuffersRange_C* ranges;

    /* radius=1.0 → threshHigh=8.33, threshMedium=33.3, threshLow=66.7 */
    int32_t result = mesh_buffers_select_lod_impl(
        h, 0.0f, 1.0f, &vb, &ib, &ic, &ranges, &rc);
    TEST_ASSERT(result == 0, "select_lod success");
    TEST_ASSERT(vb == 0x4001 && ib == 0x4002 && ic == 30,
                "distance=0 with radius=1 → high-LOD buffers");

    /* distance=100 (> threshLow) but no lower LODs → still high (fallback chain) */
    result = mesh_buffers_select_lod_impl(
        h, 100.0f, 1.0f, &vb, &ib, &ic, &ranges, &rc);
    TEST_ASSERT(result == 0 && vb == 0x4001,
                "distance=far with no lower LODs → fallback to high");

    mesh_buffers_release_impl(h);
    TEST_PASS();
}

/* ---- Test 5b: LOD selector with medium LOD ---- */
void test_lod_selector_with_medium() {
    MeshBuffersRange_C med_ranges[1] = {{0, 15}};
    LODBuffersC_C med;
    med.present = 1;
    med._pad[0] = 0; med._pad[1] = 0; med._pad[2] = 0;
    med.vertex_buffer = 0x5501;
    med.index_buffer  = 0x5502;
    med.index_count   = 15;
    med.submesh_count = 1;
    med.submesh_ranges = med_ranges;

    MeshBuffersC_S* h = mesh_buffers_create_impl(
        0x5001, 0x5002, 30, nullptr, 0, 0, nullptr,
        0, nullptr, nullptr, nullptr,
        &med, nullptr, nullptr);
    TEST_ASSERT(h != nullptr, "create with medium LOD");

    BufferHandle_C vb, ib;
    uint32_t ic, rc;
    const MeshBuffersRange_C* ranges;

    /* distance=0 (< threshHigh=8.33) → high */
    mesh_buffers_select_lod_impl(h, 0.0f, 1.0f, &vb, &ib, &ic, &ranges, &rc);
    TEST_ASSERT(vb == 0x5001, "distance=0 → high");

    /* distance=10 (> threshHigh=8.33, < threshMedium=33.3) → medium */
    mesh_buffers_select_lod_impl(h, 10.0f, 1.0f, &vb, &ib, &ic, &ranges, &rc);
    TEST_ASSERT(vb == 0x5501 && ib == 0x5502 && ic == 15,
                "distance=10 with medium present → medium-LOD");

    /* distance=50 (> threshMedium, < threshLow=66.7) — low absent → falls to medium */
    mesh_buffers_select_lod_impl(h, 50.0f, 1.0f, &vb, &ib, &ic, &ranges, &rc);
    TEST_ASSERT(vb == 0x5501, "distance=50 with no low → fallback to medium");

    /* distance=100 (> threshLow) — lowest absent, low absent → medium */
    mesh_buffers_select_lod_impl(h, 100.0f, 1.0f, &vb, &ib, &ic, &ranges, &rc);
    TEST_ASSERT(vb == 0x5501, "distance=100 with no lowest/low → fallback to medium");

    mesh_buffers_release_impl(h);
    TEST_PASS();
}

/* ---- Test 5c: Radius floor at 0.5 ---- */
void test_lod_selector_radius_floor() {
    MeshBuffersC_S* h = mesh_buffers_create_impl(
        0x6001, 0x6002, 30, nullptr, 0, 0, nullptr,
        0, nullptr, nullptr, nullptr,
        nullptr, nullptr, nullptr);
    TEST_ASSERT(h != nullptr, "create non-null");

    BufferHandle_C vb, ib;
    uint32_t ic, rc;
    const MeshBuffersRange_C* ranges;

    /* radius=0.1 → floored to 0.5, threshHigh = 0.5 * 2.0 / 0.24 = 4.17
     * distance=3 < 4.17 → high */
    mesh_buffers_select_lod_impl(h, 3.0f, 0.1f, &vb, &ib, &ic, &ranges, &rc);
    TEST_ASSERT(vb == 0x6001, "radius floor to 0.5 preserves high at d=3");

    /* radius=0.0 (extreme) → also floored to 0.5 */
    mesh_buffers_select_lod_impl(h, 3.0f, 0.0f, &vb, &ib, &ic, &ranges, &rc);
    TEST_ASSERT(vb == 0x6001, "radius=0 floor to 0.5");

    mesh_buffers_release_impl(h);
    TEST_PASS();
}

/* ---- Test 6: Destroy-queue drain past FIF window ----
 * Note: this test needs a known queue state. Prior tests accumulate entries
 * without draining — so first we advance enough frames to make ALL prior
 * entries drainable, then drain to a known-empty queue, then test the drain
 * window semantics in isolation. */
void test_destroy_queue_drain() {
    /* Normalize queue state: advance past any prior entries' FIF window, drain. */
    for (int i = 0; i < 5; i++) mesh_cache_advance_destroy_frame_impl();
    mesh_cache_drain_pending_destroys_impl();
    TEST_ASSERT(mesh_cache_get_destroy_queue_size() == 0,
                "prior-test entries drained to empty starting state");

    MeshBuffersC_S* h = mesh_buffers_create_impl(
        0x7001, 0x7002, 3, nullptr, 0, 0, nullptr,
        0, nullptr, nullptr, nullptr,
        nullptr, nullptr, nullptr);
    mesh_buffers_release_impl(h);  /* refcount→0, enqueue 2 */

    TEST_ASSERT(mesh_cache_get_destroy_queue_size() == 2,
                "enqueued 2 handles (vb+ib) post-release");

    /* Same-frame drain must NOT remove — FIF-deferred guarantee. Entries
     * enqueued this frame have notBeforeFrameIdx = current+FRAMES_IN_FLIGHT. */
    mesh_cache_drain_pending_destroys_impl();
    TEST_ASSERT(mesh_cache_get_destroy_queue_size() == 2,
                "same-frame drain must preserve deferred entries");

    /* Advance the full retirement ring, then drain.
     * FIF-arm audit 2026-07-30: this was two literal advance calls with a comment
     * claiming the ring was 2 — already wrong (mesh_cache's ring has been 3), and it
     * only passed because 2 advances happened to clear a 3-deep ring's first entries.
     * At clock=3 the ring is 4 and two advances leave the queue non-empty, so the test
     * fails for a reason that has nothing to do with what it is testing. Loop the
     * derived constant so it is correct at any depth. */
    for (uint64_t i = 0; i < kDeferredDestroyRing; i++)
        mesh_cache_advance_destroy_frame_impl();
    mesh_cache_drain_pending_destroys_impl();

    /* Drain calls Renderer_DestroyBuffer which early-returns with gEngine==nullptr
     * in test context — entries still removed from queue. */
    TEST_ASSERT(mesh_cache_get_destroy_queue_size() == 0,
                "drain past FIF window must clear enqueued entries");

    TEST_PASS();
}

/* ---- Test 7: Invalid create inputs ---- */
void test_create_invalid_inputs() {
    /* Zero VB handle → invalid → null. */
    MeshBuffersC_S* h1 = mesh_buffers_create_impl(
        0, 0x8002, 3, nullptr, 0, 0, nullptr,
        0, nullptr, nullptr, nullptr, nullptr, nullptr, nullptr);
    TEST_ASSERT(h1 == nullptr, "create with vb=0 must return nullptr");

    /* Zero IB handle → invalid → null. */
    MeshBuffersC_S* h2 = mesh_buffers_create_impl(
        0x8001, 0, 3, nullptr, 0, 0, nullptr,
        0, nullptr, nullptr, nullptr, nullptr, nullptr, nullptr);
    TEST_ASSERT(h2 == nullptr, "create with ib=0 must return nullptr");

    /* Zero index count → invalid → null. */
    MeshBuffersC_S* h3 = mesh_buffers_create_impl(
        0x8001, 0x8002, 0, nullptr, 0, 0, nullptr,
        0, nullptr, nullptr, nullptr, nullptr, nullptr, nullptr);
    TEST_ASSERT(h3 == nullptr, "create with ic=0 must return nullptr");

    TEST_PASS();
}

/* ---- Test 8: Skin info deep copy ---- */
void test_skin_info_deep_copy() {
    /* Use mutable char arrays (not string literals) so we can verify deep-copy
     * via post-create mutation. */
    char name_head[]  = "mHead";
    char name_neck[]  = "mNeck";
    char name_chest[] = "mChest";
    const char* joint_names[3] = {name_head, name_neck, name_chest};

    float inv_bind[48];  /* 3 joints × 16 floats */
    for (int i = 0; i < 48; i++) inv_bind[i] = static_cast<float>(i);

    MeshBuffersC_S* h = mesh_buffers_create_impl(
        0x9001, 0x9002, 6, nullptr, 0, 1, nullptr,
        /*skin_joint_count*/ 3,
        joint_names, inv_bind, nullptr,
        nullptr, nullptr, nullptr);
    TEST_ASSERT(h != nullptr, "create rigged with skin");
    TEST_ASSERT(mesh_buffers_is_rigged_impl(h) == 1, "rigged flag set");

    const SkinInfoC_S* si = mesh_buffers_get_skin_info_impl(h);
    TEST_ASSERT(si != nullptr, "skin info non-null");
    TEST_ASSERT(si->joint_count == 3, "joint_count preserved");
    TEST_ASSERT(std::strcmp(si->joint_names[0], "mHead") == 0, "joint name 0 copied");
    TEST_ASSERT(std::strcmp(si->joint_names[1], "mNeck") == 0, "joint name 1 copied");
    TEST_ASSERT(std::strcmp(si->joint_names[2], "mChest") == 0, "joint name 2 copied");

    /* Verify DEEP copy: mutate caller's arrays, handle's data unchanged. */
    name_head[0] = 'X';
    inv_bind[0]  = -999.0f;
    TEST_ASSERT(si->joint_names[0][0] == 'm',
                "joint name must be deep-copied (stays 'm' when caller mutates)");
    TEST_ASSERT(si->inv_bind_matrices[0] == 0.0f,
                "inv_bind matrices must be deep-copied (stays 0.0 when caller mutates)");
    TEST_ASSERT(si->inv_bind_matrices[47] == 47.0f, "inv_bind[47] copied");
    TEST_ASSERT(si->alt_inv_bind_matrices == nullptr, "alt_inv nullptr when not passed");

    mesh_buffers_release_impl(h);
    TEST_PASS();
}

/* ---- Test 9: G2 budget transition truth table ---- */
void test_g2_budget_transition_dirty() {
    TEST_ASSERT(!skG2BudgetTransitionDirty(false, false),
                "full->full must stay clean");
    TEST_ASSERT(skG2BudgetTransitionDirty(true, false),
                "full->cheap must dirty");
    TEST_ASSERT(skG2BudgetTransitionDirty(true, true),
                "cheap->cheap remains conservatively dirty");
    TEST_ASSERT(skG2BudgetTransitionDirty(false, true),
                "cheap->full must dirty even when the current cheap set is empty");
    TEST_PASS();
}

/* ---- Test 10: default-on mesh staging ownership transfer ---- */
void test_mesh_staging_zero_copy_lifecycle() {
    mesh_staging_clear_impl();
    uint8_t uuid[16] = {0xA1};
    const uint8_t payload[] = {1, 2, 3, 4, 5};

    TEST_ASSERT(mesh_staging_push_impl(uuid, payload, sizeof(payload), 17, 0) == 1,
                "staging push accepted");
    TEST_ASSERT(mesh_staging_bytes_impl() == sizeof(payload),
                "queued bytes counted");

    MeshStagedItem first{};
    TEST_ASSERT(mesh_staging_drain_impl(1, &first) == 1,
                "first drain succeeds");
    TEST_ASSERT(std::memcmp(first.bytes, payload, sizeof(payload)) == 0,
                "drain preserves payload");
    TEST_ASSERT(first.payload_kind == MESH_PAYLOAD_RAW_ENGINE &&
                first.source_len == sizeof(payload),
                "legacy completion preserves byte-32 kind and source length");
    uint8_t* const firstPtr = first.bytes;

    mesh_staging_requeue_impl(first.uuid, first.bytes, first.len,
                              first.gen, first.payload_kind);
    MeshStagedItem second{};
    TEST_ASSERT(mesh_staging_drain_impl(1, &second) == 1,
                "requeued payload drains again");
    TEST_ASSERT(second.bytes == firstPtr,
                "default path preserves allocation identity");
    mesh_staging_free_impl(second.bytes);
    TEST_ASSERT(mesh_staging_bytes_impl() == 0,
                "free decrements exact outstanding bytes");
    TEST_ASSERT(mesh_staging_push_impl(uuid, payload, 0, 18, 0) == 0,
                "zero-length payload rejected");
    TEST_PASS();
}

CpuMesh makeStaticCreateBlobMesh() {
    CpuMesh mesh;
    mesh.staticVerts.resize(3);
    mesh.staticVerts[0].pos[0] = 1.0f;
    mesh.staticVerts[1].pos[1] = 2.0f;
    mesh.staticVerts[2].pos[2] = 3.0f;
    mesh.idx = {0, 1, 2};
    mesh.ranges.push_back(MeshBuffersRange_C{0, 3});
    return mesh;
}

CpuMesh makeRiggedCreateBlobMesh() {
    CpuMesh mesh;
    mesh.isRigged = true;
    mesh.rigVerts.resize(3);
    mesh.rigVerts[0].pos[0] = 1.0f;
    mesh.rigVerts[1].pos[1] = 2.0f;
    mesh.rigVerts[2].pos[2] = 3.0f;
    mesh.rigVerts[0].jointIndices[0] = 7;
    mesh.rigVerts[0].jointWeights[0] = 1.0f;
    mesh.idx = {0, 1, 2};
    mesh.ranges.push_back(MeshBuffersRange_C{0, 3});
    mesh.jointNames = {"mPelvis", "mTorso"};
    mesh.invBind.resize(32, 0.0f);
    mesh.invBind[0] = mesh.invBind[5] = mesh.invBind[10] = mesh.invBind[15] = 1.0f;
    mesh.invBind[16] = mesh.invBind[21] = mesh.invBind[26] = mesh.invBind[31] = 1.0f;
    mesh.hasInvBind = true;
    mesh.altInvBind = mesh.invBind;
    mesh.hasAlt = true;
    return mesh;
}

bool createBlobStructurallyRejected(const std::vector<uint8_t>& bytes) {
    uint32_t reason = 0;
    return validate_mesh_create_blob_structure_impl(
               bytes.data(), static_cast<uint32_t>(bytes.size()), &reason) ==
               MESH_CREATE_BLOB_CORRUPT && reason == 13u;
}

/* FREE/PIN_SOLE_FORCER data gate: both geometry families and decoder failure. */
void test_mesh_create_blob_roundtrip() {
    for (const CpuMesh& mesh : {makeStaticCreateBlobMesh(), makeRiggedCreateBlobMesh()}) {
        uint32_t len = 0;
        uint8_t* blob = pack_cpu_mesh_blob(mesh, 0, &len);
        TEST_ASSERT(blob && len > sizeof(MeshCreateBlobHeader),
                    "success mesh packs beyond its header");
        uint32_t reason = 99;
        TEST_ASSERT(validate_mesh_create_blob_structure_impl(blob, len, &reason) ==
                        MESH_CREATE_BLOB_VALID && reason == 0,
                    "production structural parser accepts packed mesh");
        MeshCreateBlobHeader h{};
        std::memcpy(&h, blob, sizeof(h));
        TEST_ASSERT(h.auditId != 0 && (h.auditHashLo != 0 || h.auditHashHi != 0),
                    "Step-3 audit identity/hash populate the reserved fields");
        TEST_ASSERT((h.indicesOffset & 7u) == 0 && (h.rangesOffset & 7u) == 0,
                    "non-empty sections are eight-byte aligned");
        TEST_ASSERT(std::memcmp(blob + h.indicesOffset, mesh.idx.data(),
                                mesh.idx.size() * sizeof(uint16_t)) == 0,
                    "index payload round-trips exactly");
        TEST_ASSERT(std::memcmp(blob + h.rangesOffset, mesh.ranges.data(),
                                mesh.ranges.size() * sizeof(MeshBuffersRange_C)) == 0,
                    "range payload round-trips exactly");
        if (mesh.isRigged) {
            TEST_ASSERT(h.rigVerts == 3 && h.staticVerts == 0 && h.joints == 2,
                        "rigged counts preserved");
            TEST_ASSERT(h.invFloats == 32 && h.altFloats == 32 &&
                        h.jointNameBytes == 13,
                        "rigged skin sections preserved");
            // VQUANT: the blob carries the packed skinned GPU record (MESH_CREATE_BLOB_RIG_GPU),
            // byte-identical to packSkinnedVerticesForGpu over the decoded records.
            std::vector<uint8_t> packed(mesh.rigVerts.size() * skinnedGpuStride());
            packSkinnedVerticesForGpu(mesh.rigVerts.data(), uint32_t(mesh.rigVerts.size()), packed.data());
            TEST_ASSERT((h.flags & MESH_CREATE_BLOB_RIG_GPU) != 0 &&
                        std::memcmp(blob + h.rigVertsOffset, packed.data(), packed.size()) == 0,
                        "rigged vertex payload is the packed GPU record, exactly");
            const uint32_t expectedJointOffsets[] = {0u, 7u, 13u};
            TEST_ASSERT(std::memcmp(blob + h.jointOffsetsOffset,
                                    expectedJointOffsets,
                                    sizeof(expectedJointOffsets)) == 0,
                        "joint offset table round-trips exactly");
            TEST_ASSERT(std::memcmp(blob + h.jointNamesOffset,
                                    "mPelvismTorso", 13u) == 0,
                        "joint names round-trip exactly");
            TEST_ASSERT(std::memcmp(blob + h.invBindOffset, mesh.invBind.data(),
                                    mesh.invBind.size() * sizeof(float)) == 0 &&
                        std::memcmp(blob + h.altInvBindOffset, mesh.altInvBind.data(),
                                    mesh.altInvBind.size() * sizeof(float)) == 0,
                        "skin matrices round-trip exactly");
        } else {
            TEST_ASSERT(h.staticVerts == 3 && h.rigVerts == 0 && h.joints == 0,
                        "static counts preserved");
            TEST_ASSERT(std::memcmp(blob + h.staticVertsOffset, mesh.staticVerts.data(),
                                    mesh.staticVerts.size() * sizeof(PBRVertex)) == 0,
                        "static vertex payload round-trips exactly");
        }
        mesh_create_blob_free_impl(blob);
    }

    for (uint32_t expected : {10u, 11u, 12u, 13u}) {
        uint32_t len = 0;
        uint8_t* blob = pack_cpu_mesh_blob(CpuMesh{}, expected, &len);
        TEST_ASSERT(blob && len == sizeof(MeshCreateBlobHeader),
                    "decoder failure packs header-only");
        uint32_t reason = 0;
        TEST_ASSERT(validate_mesh_create_blob_structure_impl(blob, len, &reason) ==
                        MESH_CREATE_BLOB_FAILURE && reason == expected,
                    "decoder failure reason preserved exactly");
        mesh_create_blob_free_impl(blob);
    }

    uint32_t decodedLen = 0;
    int32_t decodedReason = 0;
    uint8_t* decoded = mesh_create_decode_to_blob_impl(nullptr, 0, &decodedLen, &decodedReason);
    TEST_ASSERT(decoded && decodedReason == 10 &&
                    decodedLen == sizeof(MeshCreateBlobHeader),
                "pure decoder seam preserves null-input header failure");
    mesh_create_blob_free_impl(decoded);
    TEST_PASS();
}

/* Structural corruption directions use the production parser, with no hash mask. */
void test_mesh_create_blob_malformed() {
    uint32_t staticLen = 0, riggedLen = 0;
    uint8_t* staticRaw = pack_cpu_mesh_blob(makeStaticCreateBlobMesh(), 0, &staticLen);
    uint8_t* riggedRaw = pack_cpu_mesh_blob(makeRiggedCreateBlobMesh(), 0, &riggedLen);
    TEST_ASSERT(staticRaw && riggedRaw, "malformed fixtures pack");
    const std::vector<uint8_t> staticBase(staticRaw, staticRaw + staticLen);
    const std::vector<uint8_t> riggedBase(riggedRaw, riggedRaw + riggedLen);
    mesh_create_blob_free_impl(staticRaw);
    mesh_create_blob_free_impl(riggedRaw);

    auto mutate = [](std::vector<uint8_t>& bytes, auto fn) {
        MeshCreateBlobHeader h{};
        std::memcpy(&h, bytes.data(), sizeof(h));
        fn(h);
        std::memcpy(bytes.data(), &h, sizeof(h));
    };
    auto rejectStatic = [&](auto fn) {
        std::vector<uint8_t> bytes = staticBase;
        mutate(bytes, fn);
        return createBlobStructurallyRejected(bytes);
    };
    auto rejectRigged = [&](auto fn) {
        std::vector<uint8_t> bytes = riggedBase;
        mutate(bytes, fn);
        return createBlobStructurallyRejected(bytes);
    };

    std::vector<uint8_t> truncated(staticBase.begin(),
                                   staticBase.begin() + sizeof(MeshCreateBlobHeader) - 1u);
    TEST_ASSERT(createBlobStructurallyRejected(truncated), "truncated header rejected");
    TEST_ASSERT(rejectStatic([](auto& h){ h.magic ^= 1u; }), "wrong magic rejected");
    TEST_ASSERT(rejectStatic([](auto& h){ ++h.totalBytes; }), "wrong total rejected");
    TEST_ASSERT(rejectStatic([](auto& h){ h.flags |= 0x80000000u; }),
                "unknown flag rejected");
    TEST_ASSERT(rejectStatic([](auto& h){ h.rigVerts = 1; }),
                "dual vertex families rejected");
    TEST_ASSERT(rejectStatic([](auto& h){ h.indices = UINT32_MAX; }),
                "oversized index section rejected");
    TEST_ASSERT(rejectStatic([](auto& h){ ++h.indicesOffset; }),
                "unaligned section rejected");
    TEST_ASSERT(rejectStatic([](auto& h){ h.indicesOffset = h.staticVertsOffset; }),
                "overlapping sections rejected");
    TEST_ASSERT(rejectRigged([](auto& h){ h.flags &= ~MESH_CREATE_BLOB_HAS_INV_BIND; }),
                "alternate bind without inverse bind rejected");
    TEST_ASSERT(rejectRigged([](auto& h){ h.joints = UINT32_MAX; }),
                "overflowing joint count rejected");

    std::vector<uint8_t> badJoint = riggedBase;
    MeshCreateBlobHeader rh{};
    std::memcpy(&rh, badJoint.data(), sizeof(rh));
    const uint32_t wrongLast = rh.jointNameBytes - 1u;
    std::memcpy(badJoint.data() + rh.jointOffsetsOffset +
                    static_cast<size_t>(rh.joints) * sizeof(uint32_t),
                &wrongLast, sizeof(wrongLast));
    TEST_ASSERT(createBlobStructurallyRejected(badJoint),
                "joint offset terminator mismatch rejected");
    badJoint = riggedBase;
    std::memcpy(&rh, badJoint.data(), sizeof(rh));
    badJoint[rh.jointNamesOffset + 1u] = 0;
    TEST_ASSERT(createBlobStructurallyRejected(badJoint),
                "embedded joint-name NUL rejected");

    uint32_t failureLen = 0;
    uint8_t* failureRaw = pack_cpu_mesh_blob(CpuMesh{}, 10, &failureLen);
    std::vector<uint8_t> badFailure(failureRaw, failureRaw + failureLen);
    mesh_create_blob_free_impl(failureRaw);
    mutate(badFailure, [](auto& h){ h.reason = 9; });
    TEST_ASSERT(createBlobStructurallyRejected(badFailure),
                "undocumented failure reason rejected");
    TEST_PASS();
}

/* ---- Test 15: Step-2 packed completion ABI (FREE POD encode/decode) ---- */
void test_mesh_create_queue_abi_roundtrip() {
    mesh_staging_clear_impl();
    MeshStagingOwnership empty{};
    TEST_ASSERT(mesh_staging_ownership_snapshot_impl(&empty) == 1 &&
                empty.queued_owners == 0 && empty.outstanding_owners == 0 &&
                empty.retained_bytes == 0,
                "queue ABI fixture starts owner-empty");

    uint8_t uuid[16] = {0x79, 0x02, 0xA5};
    constexpr uint32_t sourceLen = 777777u;
    constexpr uint32_t generation = 29u;
    uint32_t blobLen = 0;
    uint8_t* blob = pack_cpu_mesh_blob(makeStaticCreateBlobMesh(), 0, &blobLen);
    TEST_ASSERT(blob != nullptr, "prepared success fixture packs");
    const std::vector<uint8_t> expected(blob, blob + blobLen);
    TEST_ASSERT(mesh_staging_push_prepared_impl(
                    uuid, blob, blobLen, sourceLen, generation) == 1,
                "valid packed completion submits");
    /* Accepted submit owns a COPY. The worker temporary may die immediately. */
    mesh_create_blob_free_impl(blob);

    MeshStagedItem completed{};
    TEST_ASSERT(mesh_staging_drain_impl(1, &completed) == 1,
                "packed completion drains as one POD item");
    uint32_t reason = 99u;
    const int32_t validation = validate_mesh_create_blob_structure_impl(
        completed.bytes, completed.len, &reason);
    const bool successAbiOk =
        std::memcmp(completed.uuid, uuid, sizeof(uuid)) == 0 &&
        completed.payload_kind == MESH_PAYLOAD_CPU_BLOB &&
        completed.source_len == sourceLen && completed.gen == generation &&
        completed.len == blobLen &&
        std::memcmp(completed.bytes, expected.data(), expected.size()) == 0 &&
        validation == MESH_CREATE_BLOB_VALID && reason == 0u;
    mesh_staging_free_impl(completed.bytes);
    TEST_ASSERT(successAbiOk,
                "completion POD preserves uuid/kind/source/gen/blob exactly");

    /* Decoder failures are completions, not queue corruption or missing owners. */
    uint32_t failureLen = 0;
    uint8_t* failure = pack_cpu_mesh_blob(CpuMesh{}, 12u, &failureLen);
    TEST_ASSERT(failure != nullptr &&
                mesh_staging_push_prepared_impl(
                    uuid, failure, failureLen, 0u, generation + 1u) == 1,
                "zero-source header-only decoder failure submits");
    mesh_create_blob_free_impl(failure);
    MeshStagedItem failed{};
    TEST_ASSERT(mesh_staging_drain_impl(1, &failed) == 1,
                "failure completion drains");
    reason = 0u;
    const bool failureAbiOk =
        failed.payload_kind == MESH_PAYLOAD_CPU_BLOB &&
        failed.source_len == 0u &&
        validate_mesh_create_blob_structure_impl(failed.bytes, failed.len, &reason) ==
            MESH_CREATE_BLOB_FAILURE &&
        reason == 12u;
    mesh_staging_free_impl(failed.bytes);
    TEST_ASSERT(failureAbiOk, "failure reason crosses the completion ABI exactly");

    /* The queue preserves sabotage for the one production parser at completion. */
    uint32_t badLen = 0;
    uint8_t* bad = pack_cpu_mesh_blob(makeStaticCreateBlobMesh(), 0, &badLen);
    TEST_ASSERT(bad != nullptr, "corrupt-submit fixture packs");
    bad[0] ^= 1u;
    const uint8_t corruptAccepted = mesh_staging_push_prepared_impl(
        uuid, bad, badLen, sourceLen, generation);
    mesh_create_blob_free_impl(bad);
    MeshStagedItem corrupt{};
    const uint32_t corruptDrained = mesh_staging_drain_impl(1, &corrupt);
    reason = 0u;
    const bool corruptRejectedAtCompletion =
        corruptDrained == 1 && corrupt.payload_kind == MESH_PAYLOAD_CPU_BLOB &&
        validate_mesh_create_blob_structure_impl(
            corrupt.bytes, corrupt.len, &reason) == MESH_CREATE_BLOB_CORRUPT &&
        reason == 13u;
    if (corruptDrained == 1) mesh_staging_free_impl(corrupt.bytes);
    MeshStagingOwnership afterReject{};
    TEST_ASSERT(corruptAccepted == 1 && corruptRejectedAtCompletion &&
                mesh_staging_ownership_snapshot_impl(&afterReject) == 1 &&
                afterReject.queued_owners == 0 &&
                afterReject.outstanding_owners == 0 &&
                afterReject.retained_bytes == 0,
                "corruption crosses queue exactly and completion parser rejects it");
    TEST_PASS();
}

/* ---- Test 16: Step-2 authoritative queue ownership and all readers ---- */
void test_mesh_create_queue_ownership() {
    mesh_staging_clear_impl();
    uint8_t uuidA[16] = {0x79, 0xA1};
    uint8_t uuidB[16] = {0x79, 0xB2};
    uint32_t len = 0;
    uint8_t* blob = pack_cpu_mesh_blob(makeStaticCreateBlobMesh(), 0, &len);
    TEST_ASSERT(blob != nullptr, "ownership fixture packs");
    TEST_ASSERT(mesh_staging_push_prepared_impl(uuidA, blob, len, 1001u, 31u) == 1,
                "prepared owner enters queued state");
    mesh_create_blob_free_impl(blob);

    MeshStagingOwnership owners{};
    uint8_t queuedUuid[16] = {};
    TEST_ASSERT(mesh_staging_ownership_snapshot_impl(&owners) == 1 &&
                owners.queued_owners == 1 && owners.outstanding_owners == 0 &&
                owners.retained_bytes == len &&
                mesh_staging_depth_impl() == 1 && mesh_staging_bytes_impl() == len &&
                mesh_staging_snapshot_uuids_impl(queuedUuid, 1) == 1 &&
                std::memcmp(queuedUuid, uuidA, sizeof(uuidA)) == 0,
                "every queued reader accounts for the same sole owner");

    MeshStagedItem first{};
    TEST_ASSERT(mesh_staging_drain_impl(1, &first) == 1,
                "queued owner moves to outstanding");
    uint8_t* const identity = first.bytes;
    TEST_ASSERT(mesh_staging_ownership_snapshot_impl(&owners) == 1 &&
                owners.queued_owners == 0 && owners.outstanding_owners == 1 &&
                owners.retained_bytes == len && mesh_staging_depth_impl() == 0 &&
                mesh_staging_bytes_impl() == len,
                "drain moves ownership without changing retained bytes");

    TEST_ASSERT(mesh_staging_requeue_prepared_impl(first.bytes) == 1,
                "checked requeue reports committed transfer");
    TEST_ASSERT(mesh_staging_ownership_snapshot_impl(&owners) == 1 &&
                owners.queued_owners == 1 && owners.outstanding_owners == 0 &&
                owners.retained_bytes == len,
                "requeue commits queue owner before erasing outstanding owner");
    MeshStagedItem second{};
    TEST_ASSERT(mesh_staging_drain_impl(1, &second) == 1 &&
                second.bytes == identity && second.payload_kind == MESH_PAYLOAD_CPU_BLOB &&
                second.gen == 31u &&
                std::memcmp(second.uuid, uuidA, sizeof(uuidA)) == 0,
                "requeue preserves allocation identity and registry metadata");
    mesh_staging_free_impl(second.bytes);
    mesh_staging_free_impl(second.bytes);
    TEST_ASSERT(mesh_staging_requeue_prepared_impl(second.bytes) == 0,
                "released pointer cannot acquire a second owner");
    TEST_ASSERT(mesh_staging_ownership_snapshot_impl(&owners) == 1 &&
                owners.queued_owners == 0 && owners.outstanding_owners == 0 &&
                owners.retained_bytes == 0,
                "free is exact and duplicate release is inert");

    /* Clear owns queued nodes only; a drained reader remains accounted until free. */
    blob = pack_cpu_mesh_blob(makeStaticCreateBlobMesh(), 0, &len);
    TEST_ASSERT(blob != nullptr &&
                mesh_staging_push_prepared_impl(uuidA, blob, len, 2001u, 32u) == 1 &&
                mesh_staging_push_prepared_impl(uuidB, blob, len, 2002u, 32u) == 1,
                "clear fixture has two queued owners");
    mesh_create_blob_free_impl(blob);
    MeshStagedItem outstanding{};
    TEST_ASSERT(mesh_staging_drain_impl(1, &outstanding) == 1,
                "clear fixture moves one owner outstanding");
    mesh_staging_clear_impl();
    TEST_ASSERT(mesh_staging_ownership_snapshot_impl(&owners) == 1 &&
                owners.queued_owners == 0 && owners.outstanding_owners == 1 &&
                owners.retained_bytes == len,
                "render clear frees queued owner but not a live completion reader");
    mesh_staging_free_impl(outstanding.bytes);
    TEST_ASSERT(mesh_staging_ownership_snapshot_impl(&owners) == 1 &&
                owners.queued_owners == 0 && owners.outstanding_owners == 0 &&
                owners.retained_bytes == 0,
                "last outstanding reader release reaches quiescence");
    TEST_PASS();
}

/* ---- Test 17: Step-3 production apply, corruption firewall, capacity retry ---- */
void test_mesh_create_production_apply() {
    mesh_staging_clear_impl();
    MeshCreateAsyncStats start{};
    mesh_create_async_stats_impl(&start);

    /* Corrupt logical payload after the producer stored its audit hash.  The
     * production entry must reject before its first Renderer_CreateBuffer call. */
    uint32_t badLen = 0;
    uint8_t* bad = pack_cpu_mesh_blob(makeStaticCreateBlobMesh(), 0, &badLen);
    TEST_ASSERT(bad != nullptr, "production-corruption fixture packs");
    MeshCreateBlobHeader badHeader{};
    std::memcpy(&badHeader, bad, sizeof(badHeader));
    TEST_ASSERT(badHeader.auditId != 0 && badHeader.staticVertsOffset < badLen,
                "audit fixture carries producer identity/hash");
    bad[badHeader.staticVertsOffset] ^= 0x01u;
    TEST_ASSERT(mesh_buffers_create_from_blob_impl(bad, badLen) == nullptr &&
                mesh_decode_last_fail_reason_impl() == 13,
                "production apply rejects hash sabotage as corruption");
    mesh_create_blob_free_impl(bad);
    MeshCreateAsyncStats afterCorrupt{};
    mesh_create_async_stats_impl(&afterCorrupt);
    TEST_ASSERT(afterCorrupt.apply_attempts == start.apply_attempts + 1 &&
                afterCorrupt.hash_mismatch_unique == start.hash_mismatch_unique + 1 &&
                afterCorrupt.upload_attempts == start.upload_attempts,
                "corruption is observed uniquely and cannot reach GPU upload");

    /* Header-only decoder failure crosses the same production entry, preserving
     * its terminal reason while remaining structurally/audit valid. */
    uint32_t failureLen = 0;
    uint8_t* failure = pack_cpu_mesh_blob(CpuMesh{}, 12u, &failureLen);
    TEST_ASSERT(failure != nullptr &&
                mesh_buffers_create_from_blob_impl(failure, failureLen) == nullptr &&
                mesh_decode_last_fail_reason_impl() == 12,
                "production apply preserves prepared decoder-failure reason");
    mesh_create_blob_free_impl(failure);

    /* With no initialized renderer the valid blob reaches the allocation seam
     * and deterministically reports capacity.  Requeue must retain the exact
     * allocation and a later apply must not invoke worker decode again. */
    uint8_t uuid[16] = {0x84, 0x03, 0xCA, 0xFE};
    uint32_t validLen = 0;
    uint8_t* valid = pack_cpu_mesh_blob(makeStaticCreateBlobMesh(), 0, &validLen);
    TEST_ASSERT(valid != nullptr &&
                mesh_staging_push_prepared_impl(uuid, valid, validLen, 4321u, 84u) == 1,
                "valid production blob queues");
    mesh_create_async_note_queued(valid, validLen, MESH_PAYLOAD_CPU_BLOB);
    mesh_create_blob_free_impl(valid);
    MeshStagedItem first{};
    TEST_ASSERT(mesh_staging_drain_impl(1, &first) == 1,
                "valid production blob drains");
    uint8_t* const identity = first.bytes;
    MeshCreateAsyncStats beforeCapacity{};
    mesh_create_async_stats_impl(&beforeCapacity);
    TEST_ASSERT(mesh_buffers_create_from_blob_impl(first.bytes, first.len) == nullptr &&
                mesh_decode_last_fail_reason_impl() == 2,
                "valid blob reaches deterministic capacity seam");
    TEST_ASSERT(mesh_staging_requeue_prepared_impl(first.bytes) == 1,
                "capacity owner commits checked requeue");
    MeshStagedItem second{};
    TEST_ASSERT(mesh_staging_drain_impl(1, &second) == 1 &&
                second.bytes == identity,
                "capacity retry preserves the same allocation");
    MeshCreateAsyncStats afterRequeue{};
    mesh_create_async_stats_impl(&afterRequeue);
    TEST_ASSERT(afterRequeue.prepared_ok == beforeCapacity.prepared_ok &&
                afterRequeue.prepared_fail == beforeCapacity.prepared_fail,
                "requeue performs no second worker decode");
    TEST_ASSERT(mesh_buffers_create_from_blob_impl(second.bytes, second.len) == nullptr &&
                mesh_decode_last_fail_reason_impl() == 2,
                "later same-blob apply remains capacity-retryable");
    mesh_staging_free_impl(second.bytes);

    MeshCreateAsyncStats finish{};
    mesh_create_async_stats_impl(&finish);
    MeshStagingOwnership owners{};
    TEST_ASSERT(finish.apply_attempts == start.apply_attempts + 4 &&
                finish.upload_attempts == start.upload_attempts + 2 &&
                finish.cap_retry == start.cap_retry + 2 &&
                finish.validated_fail_unique == start.validated_fail_unique + 1 &&
                finish.validated_ok_unique == start.validated_ok_unique + 1,
                "production counters distinguish validate, upload, and retry spans");
    TEST_ASSERT(mesh_staging_ownership_snapshot_impl(&owners) == 1 &&
                owners.queued_owners == 0 && owners.outstanding_owners == 0 &&
                owners.retained_bytes == 0,
                "production apply/requeue/release reaches ownership zero");
    TEST_PASS();
}

enum : uint32_t {
    kCensusPresent = 1u << 0,
    kCensusOpen = 1u << 1,
    kCensusSample = 1u << 2,
    kCensusAlive = 1u << 3,
    kCensusSynchronize = 1u << 4,
    kCensusUndefinedLiveExitNonzero = 1u << 5,
    kCensusNormal = kCensusPresent | kCensusOpen | kCensusSample |
                    kCensusAlive | kCensusSynchronize,
};

/* ---- Test 18: failed initial snapshot retries priming without a birth ---- */
void test_thread_census_failed_initial_prime() {
    const ThreadLedgerCensusTestObject first[] = {
        {7, kCensusNormal, 101, 100, 1000, 100, 200},
    };
    const ThreadLedgerCensusTestObject second[] = {
        {7, kCensusNormal, 101, 100, 1200, 130, 240},
    };
    const ThreadLedgerCensusTestSnapshot script[] = {
        {0, 0, nullptr},
        {1, 1, first},
        {1, 1, second},
    };
    ThreadLedger_TestResetCensus();
    ThreadLedger_TestInstallCensusScript(script, 3);
    TEST_ASSERT(ThreadLedger_TestPrimeCensus() == 0,
                "failed initial snapshot must not prime");
    ThreadLedger_TestRunCensus(600, 600, 1000.0);
    ThreadLedgerCensusTestStats afterRetry{};
    ThreadLedger_TestCensusStats(&afterRetry);
    TEST_ASSERT(afterRetry.primed == 1 && afterRetry.published == 0 &&
                afterRetry.bornUK100 == 0 && afterRetry.bornN == 0,
                "first good window is a retry baseline, not a birth publication");
    ThreadLedger_TestRunCensus(1200, 600, 1000.0);
    ThreadLedgerCensusTestStats measured{};
    ThreadLedger_TestCensusStats(&measured);
    TEST_ASSERT(measured.published == 1 && measured.bornUK100 == 0 &&
                measured.bornN == 0 && measured.bmapRows == 1,
                "first measured window must delta the retry baseline");
    ThreadLedger_TestResetCensus();
    TEST_PASS();
}

/* ---- Test 19: same-TID/same-creation collision is death plus birth ---- */
void test_thread_census_same_tick_replacement() {
    const ThreadLedgerCensusTestObject initial[] = {
        {11, kCensusNormal, 201, 500, 1000, 100, 200},
    };
    const ThreadLedgerCensusTestObject replacement[] = {
        {11, kCensusNormal, 202, 500, 400, 40, 60},
        {11, kCensusSample, 201, 500, 1100, 130, 240},
    };
    const ThreadLedgerCensusTestSnapshot script[] = {
        {1, 1, initial},
        {1, 2, replacement},
    };
    ThreadLedger_TestResetCensus();
    ThreadLedger_TestInstallCensusScript(script, 2);
    TEST_ASSERT(ThreadLedger_TestPrimeCensus() == 1, "initial collision fixture primes");
    ThreadLedger_TestRunCensus(600, 600, 1000.0);
    ThreadLedgerCensusTestStats stats{};
    ThreadLedger_TestCensusStats(&stats);
    TEST_ASSERT(stats.bornUK100 == 100 && stats.bornN == 1 &&
                stats.diedUK100 == 70 && stats.diedN == 1 && stats.bmapRows == 2,
                "dead retained object and same-tick replacement must be distinct rows");
    ThreadLedger_TestResetCensus();
    TEST_PASS();
}

/* ---- Test 20: failed window carries its denominator into the next publish ---- */
void test_thread_census_skipped_window_neutral() {
    const ThreadLedgerCensusTestObject baseline[] = {
        {13, kCensusNormal, 301, 700, 0, 0, 0},
    };
    const ThreadLedgerCensusTestObject firstGood[] = {
        {13, kCensusNormal, 301, 700, 1000000, 500000, 500000},
    };
    const ThreadLedgerCensusTestObject secondGood[] = {
        {13, kCensusNormal, 301, 700, 3000000, 1500000, 1500000},
    };
    const ThreadLedgerCensusTestSnapshot script[] = {
        {1, 1, baseline},
        {1, 1, firstGood},
        {0, 0, nullptr},
        {1, 1, secondGood},
    };
    ThreadLedger_TestResetCensus();
    ThreadLedger_TestInstallCensusScript(script, 4);
    TEST_ASSERT(ThreadLedger_TestPrimeCensus() == 1, "neutral-window fixture primes");
    ThreadLedger_TestRunCensus(600, 600, 1000.0);
    ThreadLedgerCensusTestStats first{};
    ThreadLedger_TestCensusStats(&first);
    TEST_ASSERT(first.published == 1 && first.bmapRows == 1 &&
                first.bmapCpuCentiMs == 10000 &&
                first.bmapWallCentiMs == 100000 &&
                first.bmapWindowFrames == 600,
                "first zero-baseline delta must publish its nonzero CPU/wall/frame span");
    ThreadLedger_TestRunCensus(1200, 600, 1000.0);
    ThreadLedgerCensusTestStats skipped{};
    ThreadLedger_TestCensusStats(&skipped);
    TEST_ASSERT(skipped.published == first.published && skipped.bmapSeq == first.bmapSeq,
                "failed census must publish nothing");
    ThreadLedger_TestRunCensus(1800, 600, 1000.0);
    ThreadLedgerCensusTestStats last{};
    ThreadLedger_TestCensusStats(&last);
    TEST_ASSERT(last.sumUtilPermille == first.sumUtilPermille &&
                last.bmapCpuCentiMs == first.bmapCpuCentiMs * 2 &&
                last.bmapWallCentiMs == first.bmapWallCentiMs * 2 &&
                last.bmapWindowFrames == first.bmapWindowFrames * 2 &&
                last.bmapSpanWindows == 2 && last.bmapCarrySaturated == 0,
                "good-failed-good constant CPU must keep utilization unchanged");
    ThreadLedger_TestResetCensus();
    TEST_PASS();
}

/* ---- Test 21: denied fresh open falls back to the live retained handle ---- */
void test_thread_census_denied_open_fallback() {
    const ThreadLedgerCensusTestObject baseline[] = {
        {17, kCensusNormal, 401, 900, 100000, 100000, 200000},
    };
    const ThreadLedgerCensusTestObject denied[] = {
        {17, kCensusPresent | kCensusSample | kCensusAlive,
             401, 900, 120000, 130000, 240000},
    };
    const ThreadLedgerCensusTestSnapshot script[] = {
        {1, 1, baseline},
        {1, 1, denied},
    };
    ThreadLedger_TestResetCensus();
    ThreadLedger_TestInstallCensusScript(script, 2);
    TEST_ASSERT(ThreadLedger_TestPrimeCensus() == 1, "denied-open fixture primes");
    ThreadLedger_TestRunCensus(600, 600, 1000.0);
    ThreadLedgerCensusTestStats stats{};
    ThreadLedger_TestCensusStats(&stats);
    TEST_ASSERT(stats.bmapRows == 1 && stats.bmapCpuCentiMs == 700 &&
                stats.bornN == 0 && stats.diedN == 0,
                "stable cached thread must be sampled through its retained handle");
    ThreadLedger_TestResetCensus();
    TEST_PASS();
}

/* ---- Test 22: denied SYNCHRONIZE never removes a queryable thread ---- */
void test_thread_census_denied_synchronize_still_samples() {
    const uint32_t queryOnly = kCensusPresent | kCensusOpen | kCensusSample |
                               kCensusAlive;
    const ThreadLedgerCensusTestObject baseline[] = {
        {23, kCensusNormal, 501, 1000, 100000, 100000, 200000},
        {29, queryOnly,     502, 1100, 200000, 200000, 300000},
    };
    const ThreadLedgerCensusTestObject current[] = {
        {23, kCensusNormal, 501, 1000, 120000, 130000, 240000},
        {29, queryOnly,     502, 1100, 240000, 250000, 380000},
    };
    const ThreadLedgerCensusTestSnapshot script[] = {
        {1, 2, baseline},
        {1, 2, current},
    };
    ThreadLedger_TestResetCensus();
    ThreadLedger_TestInstallCensusScript(script, 2);
    TEST_ASSERT(ThreadLedger_TestPrimeCensus() == 1,
                "query-only thread must prime when SYNCHRONIZE is denied");
    ThreadLedger_TestRunCensus(600, 600, 1000.0);
    ThreadLedgerCensusTestStats stats{};
    ThreadLedger_TestCensusStats(&stats);
    TEST_ASSERT(stats.published == 1 && stats.bmapRows == 2 &&
                stats.bmapCpuCentiMs == 2000 &&
                stats.bornN == 0 && stats.diedN == 0,
                "SYNCHRONIZE denial must not blind a queryable sampled TID");
    ThreadLedger_TestResetCensus();
    TEST_PASS();
}

/* ---- Test 23: a long failed run saturates carried metadata safely ---- */
void test_thread_census_carried_metadata_saturates() {
    constexpr uint32_t kFailedWindows = 2147;
    const ThreadLedgerCensusTestObject baseline[] = {
        {31, kCensusNormal, 601, 1200, 0, 0, 0},
    };
    const ThreadLedgerCensusTestObject finalSample[] = {
        {31, kCensusNormal, 601, 1200, 0,
             214800000000ull, 214800000000ull},
    };
    std::vector<ThreadLedgerCensusTestSnapshot> script;
    script.reserve(kFailedWindows + 2u);
    script.push_back({1, 1, baseline});
    for (uint32_t i = 0; i < kFailedWindows; ++i)
        script.push_back({0, 0, nullptr});
    script.push_back({1, 1, finalSample});

    ThreadLedger_TestResetCensus();
    ThreadLedger_TestInstallCensusScript(script.data(),
                                         static_cast<uint32_t>(script.size()));
    TEST_ASSERT(ThreadLedger_TestPrimeCensus() == 1, "saturation fixture primes");
    uint64_t frame = 0;
    for (uint32_t i = 0; i < kFailedWindows; ++i) {
        frame += 600;
        ThreadLedger_TestRunCensus(frame, 600, 20000.0);
    }
    frame += 600;
    ThreadLedger_TestRunCensus(frame, 600, 20000.0);
    ThreadLedgerCensusTestStats stats{};
    ThreadLedger_TestCensusStats(&stats);
    TEST_ASSERT(stats.skipped == kFailedWindows && stats.published == 1 &&
                stats.bmapSpanWindows == kFailedWindows + 1u,
                "all failed windows must remain explicit in the saturated span");
    TEST_ASSERT(stats.bmapCarrySaturated == 1 &&
                stats.bmapWallCentiMs == 360000000u &&
                stats.bmapWindowFrames == 108000u &&
                stats.bmapCpuCentiMs == 360000000u,
                "one-hour wall/frame/CPU caps must engage before uint32 publication");
    TEST_ASSERT(stats.sumUtilPermille > 0 && stats.sumUtilPermille <= 1000,
                "saturated utilization must remain in [0,100] percent");
    ThreadLedger_TestResetCensus();
    TEST_PASS();
}

/* ---- Test 24: query-only identity is steady and retained sample failure is neutral ---- */
void test_thread_census_query_only_steady_and_sample_failure() {
    const uint32_t queryOnly = kCensusPresent | kCensusOpen | kCensusSample |
                               kCensusAlive;
    const ThreadLedgerCensusTestObject baseline[] = {
        {37, queryOnly, 701, 1500, 300, 10000, 20000},
    };
    const ThreadLedgerCensusTestObject steady[] = {
        {37, queryOnly,     702, 1500, 350, 13000, 22000},
        {37, kCensusSample | kCensusAlive | kCensusUndefinedLiveExitNonzero,
             701, 1500, 350, 13000, 22000},
    };
    const ThreadLedgerCensusTestSnapshot steadyScript[] = {
        {1, 1, baseline},
        {1, 2, steady},
    };
    ThreadLedger_TestResetCensus();
    ThreadLedger_TestInstallCensusScript(steadyScript, 2);
    TEST_ASSERT(ThreadLedger_TestPrimeCensus() == 1,
                "query-only steady fixture primes without SYNCHRONIZE");
    ThreadLedger_TestRunCensus(600, 600, 1000.0);
    ThreadLedgerCensusTestStats steadyStats{};
    ThreadLedger_TestCensusStats(&steadyStats);
    TEST_ASSERT(steadyStats.bornUK100 == 0 && steadyStats.bornN == 0 &&
                steadyStats.diedUK100 == 0 && steadyStats.diedN == 0 &&
                steadyStats.bmapRows == 1 && steadyStats.bmapCpuCentiMs == 50,
                "query-only 300-to-350 sample must be steady delta 50, never 400");

    const ThreadLedgerCensusTestObject retryBaseline[] = {
        {39, queryOnly, 711, 1600, 300, 10000, 20000},
    };
    const ThreadLedgerCensusTestObject retainedSampleFails[] = {
        {39, kCensusPresent | kCensusAlive, 711, 1600, 350, 13000, 22000},
    };
    const ThreadLedgerCensusTestObject retryGood[] = {
        {39, queryOnly, 711, 1600, 380, 15000, 23000},
    };
    const ThreadLedgerCensusTestSnapshot retryScript[] = {
        {1, 1, retryBaseline},
        {1, 1, retainedSampleFails},
        {1, 1, retryGood},
    };
    ThreadLedger_TestResetCensus();
    ThreadLedger_TestInstallCensusScript(retryScript, 3);
    TEST_ASSERT(ThreadLedger_TestPrimeCensus() == 1,
                "retained-sample-failure fixture primes");
    ThreadLedger_TestRunCensus(600, 600, 1000.0);
    ThreadLedgerCensusTestStats failedSample{};
    ThreadLedger_TestCensusStats(&failedSample);
    TEST_ASSERT(failedSample.published == 1 && failedSample.bmapRows == 0 &&
                failedSample.bmapCpuCentiMs == 0 && failedSample.bornN == 0 &&
                failedSample.diedN == 0 && failedSample.cachedThreads == 1,
                "failed retained sample skips attribution and preserves the cached record");
    ThreadLedger_TestRunCensus(1200, 600, 1000.0);
    ThreadLedgerCensusTestStats resumed{};
    ThreadLedger_TestCensusStats(&resumed);
    TEST_ASSERT(resumed.published == 2 && resumed.bmapRows == 1 &&
                resumed.bmapCpuCentiMs == 80 && resumed.bornN == 0 &&
                resumed.diedN == 0 && resumed.cachedThreads == 1,
                "next good retained window resumes steady from the cached baseline");
    ThreadLedger_TestResetCensus();
    TEST_PASS();
}

/* ---- Test 25: a long successful single window is never carry-capped ---- */
void test_thread_census_long_single_window_exact() {
    const ThreadLedgerCensusTestObject baseline[] = {
        {41, kCensusNormal, 801, 1700, 0, 0, 0},
    };
    const ThreadLedgerCensusTestObject current[] = {
        {41, kCensusNormal, 801, 1700, 0, 9000000000ull, 9000000000ull},
    };
    const ThreadLedgerCensusTestSnapshot script[] = {
        {1, 1, baseline},
        {1, 1, current},
    };
    ThreadLedger_TestResetCensus();
    ThreadLedger_TestInstallCensusScript(script, 2);
    TEST_ASSERT(ThreadLedger_TestPrimeCensus() == 1, "long-window fixture primes");
    ThreadLedger_TestRunCensus(600, 600, 7200000.0);
    ThreadLedgerCensusTestStats stats{};
    ThreadLedger_TestCensusStats(&stats);
    TEST_ASSERT(stats.bmapWallCentiMs == 720000000u &&
                stats.bmapWindowFrames == 600u &&
                stats.bmapCpuCentiMs == 180000000u &&
                stats.bmapSpanWindows == 1u && stats.bmapCarrySaturated == 0u,
                "churn-free 7,200,000-ms window must retain exact wall/frame/CPU values");
    TEST_ASSERT(stats.bmapCpuCentiMs * 4ull == stats.bmapWallCentiMs,
                "long-window busy cores must remain exactly 0.25");
    ThreadLedger_TestResetCensus();
    TEST_PASS();
}

} /* anonymous namespace */

int main() {
#ifdef _WIN32
    _putenv_s("OPENGIRL_MESH_CREATE_BLOB_AUDIT", "1");
    _putenv_s("OPENGIRL_MESH_CREATE_BLOB_SABOTAGE", "0");
#else
    setenv("OPENGIRL_MESH_CREATE_BLOB_AUDIT", "1", 1);
    setenv("OPENGIRL_MESH_CREATE_BLOB_SABOTAGE", "0", 1);
#endif
    std::printf("=== mesh_cache Stage-3 lifecycle tests ===\n");

    test_null_handle_safety();
    test_basic_lifecycle();
    test_refcount_retain_release();
    test_threaded_refcount();
    test_lod_selector_high_only();
    test_lod_selector_with_medium();
    test_lod_selector_radius_floor();
    test_destroy_queue_drain();
    test_create_invalid_inputs();
    test_skin_info_deep_copy();
    test_g2_budget_transition_dirty();
    test_mesh_staging_zero_copy_lifecycle();
    test_mesh_create_blob_roundtrip();
    test_mesh_create_blob_malformed();
    test_mesh_create_queue_abi_roundtrip();
    test_mesh_create_queue_ownership();
    test_mesh_create_production_apply();
    test_thread_census_failed_initial_prime();
    test_thread_census_same_tick_replacement();
    test_thread_census_skipped_window_neutral();
    test_thread_census_denied_open_fallback();
    test_thread_census_denied_synchronize_still_samples();
    test_thread_census_carried_metadata_saturates();
    test_thread_census_query_only_steady_and_sample_failure();
    test_thread_census_long_single_window_exact();

    std::printf("\n=== Results: %d passed, %d failed ===\n", g_passed, g_failed);
    return (g_failed == 0) ? 0 : 1;
}
