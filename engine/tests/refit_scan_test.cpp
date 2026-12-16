/* refit_scan_test.cpp — REFITSCAN-MT kernel: standalone correctness harness.
 *
 * Links refit_scan.cpp + job_system.cpp with stub ledger symbols (the snapcull_kernel_test
 * pattern) — no Vulkan, no engine init. Drives refitScanRunImpl over synthetic tables and
 * proves the properties the in-viewer oracle cannot cheaply exercise:
 *
 *   T1  PARTITION INDEPENDENCE: the parallel run (default cutoff, the real pool at the real
 *       size) writes byte-for-byte the same three output arrays and counts as the serial run
 *       (cutoff = SIZE_MAX) for every interesting row count (0, 1, cutoff-1, cutoff, cutoff+1,
 *       primes, 20011) — i.e. neither the chunk partition nor the gather order leaks into the
 *       result. This is the "ordered stitch" property; the sort keys are deliberately tie-heavy
 *       (many equal distSq / curDiscard) so stability is exercised, not assumed.
 *   T2  Map.fromList SEMANTICS on the engine lists: an unsorted engMax/rep table with duplicate
 *       keys yields the same output as the pre-deduplicated (last-wins) sorted table.
 *   T3  TAKE + CAP: refitBatch / sharpenBatchN bound the outputs; an undersized output array
 *       sets the CAPPED stat and never writes past max.
 *   T4  GUARDS: no distMap entry ⇒ never a demote/sharpen candidate; self-baked needs no dist;
 *       cooldown inside the window excludes; hud overrides self on the sharpen side.
 *
 * Byte-identity against the HASKELL comprehensions is NOT this test's claim — that is the
 * default-ON [REFITSCAN-ORACLE] in the viewer (same inputs, EPS=0), with its NEGCTL.
 *
 * Build (ghcup clang, from the worktree root; RENDERER_DLL_EXPORT makes SCENE_API dllexport
 * so defining the C entry points in an exe is legal):
 *   (since REFITTABLES rung 8 refit_scan.cpp includes renderer_api.h, so add -I"$VULKAN_SDK/Include")
 *   clang++ -O2 -std=gnu++17 -ffp-contract=off -DRENDERER_DLL_EXPORT -Iengine \
 *           engine/tests/refit_scan_test.cpp engine/refit_scan.cpp engine/job_system.cpp \
 *           -o engine/build_clang/refit-scan-test.exe
 */

#include "../refit_scan.h"

#include <cstdio>
#include <cstring>
#include <cstdint>
#include <cstddef>
#include <map>
#include <string>
#include <vector>

// ---- stub ledger (job_system.cpp references these) ------------------------
void     ThreadLedger_RegisterThisThread(const char*) {}
uint64_t ThreadLedger_ThreadCycles() { return 0; }
void     ThreadLedger_JobAccum(const char*, uint64_t, uint32_t) {}
bool     ThreadLedger_JobAccountingEnabled() { return false; }

// ---- stub engine snapshots (refit_scan_run's REFITTABLES engine-tables arm, rung 8, 2026-09-09) --
// This harness drives refitScanRunImpl only, so these are never called. Without them the exe has not
// linked since rung 8 (ld.lld: undefined symbol Renderer_SnapshotResolution / _SnapshotMaxRepeats;
// found by lane-ALPHA 2026-10-29 building T5).
uint32_t Renderer_SnapshotResolution(uint8_t*, uint32_t) { return 0; }
uint32_t Renderer_SnapshotMaxRepeats(uint8_t*, uint32_t) { return 0; }

static int g_pass = 0, g_fail = 0;
#define CHECK(cond, msg) do { \
    if (cond) { ++g_pass; } \
    else { ++g_fail; std::fprintf(stderr, "  FAIL (line %d): %s\n", __LINE__, msg); } \
} while (0)

/* Deterministic hash → 16-byte key. Row keys are made ascending by construction (the
 * Haskell side hands Map.toAscList order); side tables are subsets. */
static uint64_t mix(uint64_t x) {
    x ^= x >> 29; x *= 0xBF58476D1CE4E5B9ull; x ^= x >> 32; return x;
}
struct Key { uint8_t b[16]; };
static Key keyOf(uint32_t i) {
    /* big-endian ordinal in the first 8 bytes ⇒ ascending memcmp order in i; hash in the tail */
    Key k; uint64_t hi = (uint64_t)i * 7919ull + 1ull, lo = mix((uint64_t)i * 0x9E3779B97F4A7C15ull);
    for (int j = 0; j < 8; j++) k.b[j] = (uint8_t)(hi >> (56 - 8 * j));
    for (int j = 0; j < 8; j++) k.b[8 + j] = (uint8_t)(lo >> (56 - 8 * j));
    return k;
}

struct Synth {
    std::vector<RefitScanRow> rows;
    std::vector<RefitScanKVF> dist, size, rep, repShuffled;
    std::vector<RefitScanKVI> engMax, engMaxShuffled, cooldown;
    std::vector<Key> selfTex, hud, inflight, selfBaked;
};

static void pushKVF(std::vector<RefitScanKVF>& v, const Key& k, float f) { RefitScanKVF e; std::memcpy(e.uuid, k.b, 16); e.v = f; v.push_back(e); }
static void pushKVI(std::vector<RefitScanKVI>& v, const Key& k, int32_t i) { RefitScanKVI e; std::memcpy(e.uuid, k.b, 16); e.v = i; v.push_back(e); }

static Synth makeSynth(uint32_t n, uint32_t seed) {
    Synth s;
    for (uint32_t i = 0; i < n; i++) {
        const Key k = keyOf(i);
        const uint64_t h = mix((uint64_t)i * 31ull + seed);
        RefitScanRow r; std::memcpy(r.uuid, k.b, 16); r.curDiscard = (int32_t)(h % 5u); s.rows.push_back(r);
        /* ~85 % have a distance; tie-heavy: 8 distinct values */
        if ((h >> 8) % 100u < 85u) pushKVF(s.dist, k, (float)(((h >> 16) % 8u) * 900u + 100u));
        if ((h >> 24) % 100u < 70u) pushKVF(s.size, k, 0.25f + (float)((h >> 32) % 6u));
        if ((h >> 40) % 100u < 90u) pushKVI(s.engMax, k, (int32_t)(64u << ((h >> 48) % 5u)));
        if ((h >> 52) % 100u < 30u) pushKVF(s.rep, k, (float)((h >> 56) % 40u));
        if ((h >> 4)  % 100u < 10u) pushKVI(s.cooldown, k, (int32_t)(1000 - (int32_t)((h >> 12) % 60u)));  /* frameCount 1000 */
        if ((h >> 20) % 100u <  3u) s.selfTex.push_back(k);
        if ((h >> 28) % 100u <  2u) s.hud.push_back(k);
        if ((h >> 36) % 100u <  4u) s.inflight.push_back(k);
        if ((h >> 44) % 100u <  2u) s.selfBaked.push_back(k);
    }
    /* T2 material: engine-order copies with duplicates whose LAST value is the sorted table's */
    s.engMaxShuffled = s.engMax;
    s.repShuffled    = s.rep;
    for (size_t i = 0; i + 1 < s.engMaxShuffled.size(); i += 2) std::swap(s.engMaxShuffled[i], s.engMaxShuffled[i + 1]);
    for (size_t i = 0; i + 1 < s.repShuffled.size(); i += 2)    std::swap(s.repShuffled[i], s.repShuffled[i + 1]);
    /* duplicates: an EARLIER wrong value followed later by the real one (last wins) */
    if (!s.engMax.empty()) {
        RefitScanKVI bogus = s.engMax[0]; bogus.v = 7;
        s.engMaxShuffled.insert(s.engMaxShuffled.begin(), bogus);
        s.engMaxShuffled.push_back(s.engMax[0]);
    }
    if (!s.rep.empty()) {
        RefitScanKVF bogus = s.rep[0]; bogus.v = 99.0f;
        s.repShuffled.insert(s.repShuffled.begin(), bogus);
        s.repShuffled.push_back(s.rep[0]);
    }
    return s;
}

static RefitScanTable tbl(const void* p, size_t n, uint8_t sorted) { RefitScanTable t; t.ptr = n ? p : nullptr; t.n = (uint32_t)n; t.sorted = sorted; t.pad[0] = t.pad[1] = t.pad[2] = 0; return t; }

static RefitScanInputs inputsOf(const Synth& s, bool engineOrder) {
    RefitScanInputs in;
    in.rows      = tbl(s.rows.data(), s.rows.size(), 1);
    in.dist      = tbl(s.dist.data(), s.dist.size(), 1);
    in.size      = tbl(s.size.data(), s.size.size(), 1);
    in.engMax    = engineOrder ? tbl(s.engMaxShuffled.data(), s.engMaxShuffled.size(), 0) : tbl(s.engMax.data(), s.engMax.size(), 1);
    in.rep       = engineOrder ? tbl(s.repShuffled.data(), s.repShuffled.size(), 0)       : tbl(s.rep.data(), s.rep.size(), 1);
    in.cooldown  = tbl(s.cooldown.data(), s.cooldown.size(), 1);
    in.selfTex   = tbl(s.selfTex.data(), s.selfTex.size(), 1);
    in.hud       = tbl(s.hud.data(), s.hud.size(), 1);
    in.inflight  = tbl(s.inflight.data(), s.inflight.size(), 1);
    in.selfBaked = tbl(s.selfBaked.data(), s.selfBaked.size(), 1);
    return in;
}

static RefitScanParams paramsDefault() {
    RefitScanParams p;
    p.frameCount = 1000; p.cooldownFrames = 30; p.residencyOn = 1; p.demoteEligible = 1;
    p.sharpenOk = 1; p.selfBakeOk = 1; p.pressureFloor = 1; p.bufferSteps = 1;
    p.refitBatch = 4; p.sharpenBatchN = 16;
    p.vramP = 0.84f; p.vramFast = 0.80f; p.hpx = 1080.0f;
    p.kProj = 1080.0f / (2.0f * 0.57735026f);   /* hpx / (2 tan 30°) — any fixed Float works here */
    p.severeVramP = 1.1f;
    return p;
}

struct Result {
    std::vector<RefitScanOut> d, s, b;
    uint32_t st[REFIT_SCAN_STAT_COUNT];
    uint32_t ok;
};

static Result run(const RefitScanInputs& in, const RefitScanParams& p, size_t cutoff,
                  uint32_t maxD, uint32_t maxS, uint32_t maxB) {
    Result r;
    r.d.assign(maxD ? maxD : 1, RefitScanOut{});
    r.s.assign(maxS ? maxS : 1, RefitScanOut{});
    r.b.assign(maxB ? maxB : 1, RefitScanOut{});
    r.ok = refitScanRunImpl(&in, &p, r.d.data(), maxD, r.s.data(), maxS, r.b.data(), maxB, r.st, cutoff);
    r.d.resize(r.st[REFIT_SCAN_STAT_DEMOTE_OUT]);
    r.s.resize(r.st[REFIT_SCAN_STAT_SHARPEN_OUT]);
    r.b.resize(r.st[REFIT_SCAN_STAT_SELFBAKE_OUT]);
    return r;
}

static bool sameOut(const std::vector<RefitScanOut>& a, const std::vector<RefitScanOut>& b) {
    if (a.size() != b.size()) return false;
    return a.empty() || std::memcmp(a.data(), b.data(), a.size() * sizeof(RefitScanOut)) == 0;
}

static void caseT1(uint32_t n) {
    Synth s = makeSynth(n, 17u + n);
    RefitScanInputs in = inputsOf(s, false);
    RefitScanParams p = paramsDefault();
    const uint32_t maxB = (uint32_t)s.selfBaked.size();
    Result ser = run(in, p, (size_t)-1, 4, 16, maxB);
    Result par = run(in, p, kRefitScanDefaultCutoff, 4, 16, maxB);
    char msg[160];
    std::snprintf(msg, sizeof msg, "T1 n=%u ok flags", n);                 CHECK(ser.ok == 1 && par.ok == 1, msg);
    std::snprintf(msg, sizeof msg, "T1 n=%u demote identical", n);         CHECK(sameOut(ser.d, par.d), msg);
    std::snprintf(msg, sizeof msg, "T1 n=%u sharpen identical", n);        CHECK(sameOut(ser.s, par.s), msg);
    std::snprintf(msg, sizeof msg, "T1 n=%u selfbake identical", n);       CHECK(sameOut(ser.b, par.b), msg);
    std::snprintf(msg, sizeof msg, "T1 n=%u candidate counts identical", n);
    CHECK(ser.st[REFIT_SCAN_STAT_DEMOTE_CAND] == par.st[REFIT_SCAN_STAT_DEMOTE_CAND]
       && ser.st[REFIT_SCAN_STAT_SHARPEN_CAND] == par.st[REFIT_SCAN_STAT_SHARPEN_CAND]
       && ser.st[REFIT_SCAN_STAT_SELFBAKE_CAND] == par.st[REFIT_SCAN_STAT_SELFBAKE_CAND], msg);
    std::snprintf(msg, sizeof msg, "T1 n=%u serial arm ran one chunk", n); CHECK(ser.st[REFIT_SCAN_STAT_PAR_CHUNKS] == (n ? 1u : 0u), msg);
    if (n >= kRefitScanDefaultCutoff) {
        std::snprintf(msg, sizeof msg, "T1 n=%u parallel arm ran >1 chunk", n); CHECK(par.st[REFIT_SCAN_STAT_PAR_CHUNKS] > 1u, msg);
    }
    CHECK(ser.st[REFIT_SCAN_STAT_ANOMALIES] == 0 && par.st[REFIT_SCAN_STAT_ANOMALIES] == 0, "T1 no anomalies on synthetic data");
    CHECK(ser.st[REFIT_SCAN_STAT_CAPPED] == 0 && par.st[REFIT_SCAN_STAT_CAPPED] == 0, "T1 not capped");
    /* the demote/sharpen takes are bounded and the self-baked side is complete */
    CHECK(ser.d.size() <= 4 && ser.s.size() <= 16, "T1 takes bounded");
    CHECK(ser.b.size() == ser.st[REFIT_SCAN_STAT_SELFBAKE_CAND], "T1 selfbake complete");
}

static void caseT2() {
    Synth s = makeSynth(6007, 5u);
    RefitScanParams p = paramsDefault();
    const uint32_t maxB = (uint32_t)s.selfBaked.size();
    RefitScanInputs sorted = inputsOf(s, false);
    RefitScanInputs engine = inputsOf(s, true);
    Result a = run(sorted, p, kRefitScanDefaultCutoff, 4, 16, maxB);
    Result b = run(engine, p, kRefitScanDefaultCutoff, 4, 16, maxB);
    CHECK(a.ok == 1 && b.ok == 1, "T2 ok");
    CHECK(sameOut(a.d, b.d) && sameOut(a.s, b.s) && sameOut(a.b, b.b), "T2 unsorted+duplicate engine tables == sorted last-wins tables");
    CHECK(a.st[REFIT_SCAN_STAT_DEMOTE_CAND] == b.st[REFIT_SCAN_STAT_DEMOTE_CAND]
       && a.st[REFIT_SCAN_STAT_SHARPEN_CAND] == b.st[REFIT_SCAN_STAT_SHARPEN_CAND], "T2 candidate counts");
    /* T2b: last-wins must be LIVE, not vacuous — a row whose decision FLIPS between the two
     * candidate values. Hand-built: 100 m away, radius 0.5, cur 2, native 1024 vs bogus 7.
     * nativeDim = engMax * 2^cur (cur 2 => x4); projectedPx = 0.5*kProj/100 ~= 4.68 px:
     *   1024: nativeDim 4096, ratio ~= 876 => floor 4 => screenTarget min 4 (4-1) = 3,
     *         not fillsScreen => effFloor = pressureFloor 1 => target 3 > 2
     *         => DEMOTE candidate, not sharpen.
     *   7:    nativeDim 28, ratio ~= 6.0 => floor 2 => screenTarget min 4 (2-1) = 1,
     *         not fillsScreen => effFloor = pressureFloor 1 => target 1 < 2
     *         => SHARPEN candidate (target 1), not demote (targetDemote 1 !> 2).
     * So if the dedup kept the FIRST duplicate the bogus-last table would behave like
     * the truth table, and this case would fail. */
    {
        Synth h;
        Key k = keyOf(0);
        RefitScanRow r; std::memcpy(r.uuid, k.b, 16); r.curDiscard = 2; h.rows.push_back(r);
        pushKVF(h.dist, k, 10000.0f); pushKVF(h.size, k, 0.5f);
        pushKVI(h.engMax, k, 1024);                     /* sorted truth: 1024 */
        pushKVI(h.engMaxShuffled, k, 1024);
        pushKVI(h.engMaxShuffled, k, 7);                /* engine order, bogus LAST ⇒ 7 wins */
        RefitScanParams q = paramsDefault();
        RefitScanInputs truth = inputsOf(h, false);
        RefitScanInputs bogus = inputsOf(h, true);
        Result t = run(truth, q, kRefitScanDefaultCutoff, 4, 16, 0);
        Result g = run(bogus, q, kRefitScanDefaultCutoff, 4, 16, 0);
        CHECK(t.ok == 1 && g.ok == 1, "T2b ok");
        CHECK(t.d.size() == 1 && t.s.empty() && t.d[0].target == 3, "T2b truth (1024): demote target 3, no sharpen");
        CHECK(g.s.size() == 1 && g.d.empty() && g.s[0].target == 1, "T2b bogus-last (7): sharpen target 1, no demote — LAST duplicate won");
        /* and a duplicate-free table holding only the bogus value must match bogus-last exactly */
        Synth h2 = h; h2.engMaxShuffled.clear(); pushKVI(h2.engMaxShuffled, k, 7);
        RefitScanInputs bogusOnly = inputsOf(h2, true);
        Result g2 = run(bogusOnly, q, kRefitScanDefaultCutoff, 4, 16, 0);
        CHECK(g2.ok == 1 && sameOut(g.s, g2.s) && sameOut(g.d, g2.d), "T2b bogus-last == bogus-only byte for byte");
    }
}

static void caseT3() {
    Synth s = makeSynth(3001, 9u);
    RefitScanParams p = paramsDefault();
    RefitScanInputs in = inputsOf(s, false);
    const uint32_t maxB = (uint32_t)s.selfBaked.size();
    Result full = run(in, p, kRefitScanDefaultCutoff, 4, 16, maxB);
    CHECK(full.ok == 1 && full.st[REFIT_SCAN_STAT_CAPPED] == 0, "T3 baseline not capped");
    if (full.st[REFIT_SCAN_STAT_DEMOTE_CAND] >= 2) {
        Result capped = run(in, p, kRefitScanDefaultCutoff, 1, 16, maxB);
        CHECK(capped.st[REFIT_SCAN_STAT_CAPPED] == 1, "T3 undersized demote output sets CAPPED");
        CHECK(capped.d.size() == 1 && sameOut(capped.d, std::vector<RefitScanOut>(full.d.begin(), full.d.begin() + 1)), "T3 capped prefix equals the full run's prefix");
    }
    RefitScanParams p0 = p; p0.refitBatch = 0; p0.sharpenBatchN = 0;
    Result none = run(in, p0, kRefitScanDefaultCutoff, 4, 16, maxB);
    CHECK(none.ok == 1 && none.d.empty() && none.s.empty(), "T3 take 0 ⇒ empty demote/sharpen");
    CHECK(none.st[REFIT_SCAN_STAT_CAPPED] == 0, "T3 take 0 is not a cap");
    RefitScanParams pn = p; pn.refitBatch = -3;
    Result neg = run(in, pn, kRefitScanDefaultCutoff, 4, 16, maxB);
    CHECK(neg.ok == 1 && neg.d.empty(), "T3 negative take ⇒ empty (Haskell take semantics)");
}

static void caseT4() {
    /* hand-built rows: a = no dist (never demote/sharpen; may selfbake), b = cooled-in,
     * c = self+hud (hud overrides on sharpen), d = plain demote */
    Synth s;
    Key ka = keyOf(0), kb = keyOf(1), kc = keyOf(2), kd = keyOf(3);
    auto row = [&](const Key& k, int32_t cur) { RefitScanRow r; std::memcpy(r.uuid, k.b, 16); r.curDiscard = cur; s.rows.push_back(r); };
    /* b has the SAME geometry as c (a sharpen candidate at cur 4) so that only the cooldown
     * can exclude it — otherwise the cooldown check would be vacuous. cur 4, not 3: a
     * near+large object clamps screenFloor at 4, so tOn = min 4 (4 - bufferSteps 1) = 3;
     * sharpen needs tOn < cur, so cur must EXCEED 3 for the row to be sharpen-eligible. */
    row(ka, 3); row(kb, 4); row(kc, 4); row(kd, 0);
    pushKVF(s.dist, kb, 100.0f); pushKVF(s.dist, kc, 100.0f); pushKVF(s.dist, kd, 100000.0f);
    pushKVF(s.size, kb, 5.0f);   pushKVF(s.size, kc, 5.0f);   pushKVF(s.size, kd, 0.3f);
    pushKVI(s.engMax, kb, 1024); pushKVI(s.engMax, kc, 1024); pushKVI(s.engMax, kd, 1024);
    pushKVI(s.cooldown, kb, 995);            /* frameCount 1000 - 995 = 5 < 30 ⇒ NOT cooled */
    s.selfTex.push_back(kc); s.hud.push_back(kc);
    s.selfBaked.push_back(ka);
    RefitScanParams p = paramsDefault();
    RefitScanInputs in = inputsOf(s, false);
    Result r = run(in, p, kRefitScanDefaultCutoff, 4, 16, 1);
    CHECK(r.ok == 1, "T4 ok");
    /* a: self-baked, cur 3 > 0, no cooldown ⇒ selfbake candidate with distSq 0.0 (no dist) */
    CHECK(r.b.size() == 1 && std::memcmp(r.b[0].uuid, ka.b, 16) == 0 && r.b[0].target == 0 && r.b[0].distSq == 0.0f, "T4 selfbake needs no dist; distSq defaults 0.0; target 0");
    /* b: cooled-in ⇒ neither side */
    bool bIn = false;
    for (auto& e : r.d) if (std::memcmp(e.uuid, kb.b, 16) == 0) bIn = true;
    for (auto& e : r.s) if (std::memcmp(e.uuid, kb.b, 16) == 0) bIn = true;
    CHECK(!bIn, "T4 cooldown inside the window excludes");
    /* c: self ⇒ never demote; hud ⇒ sharpen-eligible (cur 4, near+large ⇒ tOn 3 < 4) */
    bool cDem = false, cSh = false;
    for (auto& e : r.d) if (std::memcmp(e.uuid, kc.b, 16) == 0) cDem = true;
    for (auto& e : r.s) if (std::memcmp(e.uuid, kc.b, 16) == 0) cSh = true;
    CHECK(!cDem, "T4 self texture never demotes");
    CHECK(cSh, "T4 hud-pinned self texture stays sharpen-eligible");
    /* d: far + tiny + cur 0 ⇒ target > 0 ⇒ demote */
    bool dDem = false;
    for (auto& e : r.d) if (std::memcmp(e.uuid, kd.b, 16) == 0) { dDem = true; CHECK(e.target > 0 && e.curDiscard == 0, "T4 demote target > cur"); }
    CHECK(dDem, "T4 far tiny texture demotes");
    /* a: no dist ⇒ not in demote/sharpen */
    bool aIn = false;
    for (auto& e : r.d) if (std::memcmp(e.uuid, ka.b, 16) == 0) aIn = true;
    for (auto& e : r.s) if (std::memcmp(e.uuid, ka.b, 16) == 0) aIn = true;
    CHECK(!aIn, "T4 no distMap entry ⇒ never demote/sharpen");
    /* NULL args refused */
    uint32_t st[REFIT_SCAN_STAT_COUNT];
    CHECK(refitScanRunImpl(nullptr, &p, nullptr, 0, nullptr, 0, nullptr, 0, st, 1) == 0, "T4 NULL inputs refused");
}

int main() {
    const size_t c = kRefitScanDefaultCutoff;
    const uint32_t counts[] = { 0u, 1u, 2u, (uint32_t)c - 1u, (uint32_t)c, (uint32_t)c + 1u, 1021u, 4099u, 6007u, 20011u };
    for (uint32_t n : counts) caseT1(n);
    caseT2();
    caseT3();
    caseT4();
    std::printf("refit_scan_test: %d passed, %d failed\n", g_pass, g_fail);
    return g_fail == 0 ? 0 : 1;
}
