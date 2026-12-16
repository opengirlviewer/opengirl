/* ladder_pool_fail_unit.cpp -- [N1 / N2, lane-OP 10-18, Envy ruling: F8 parity] the pool's failed-job arms on its own job path
 * (ladder_pool test_run_job -> buildOne, synchronous, no pool threads, no GPU: every band ROUTED, so no job here writes a preview
 * of its own; the PREVIEW / other-tier entries are re-marked fixtures).
 *   A  fresh build                                   -> a FINAL at the walk tier
 *   B  N2 (NEG: the old `previewHash || job.rewalk` arm drops it): other-tier FINAL + a refused final -> the entry STAYS, NEG written
 *   G  review 10-18 (1) (NEG: without the tier in the NEG it re-walks every session): after B, the next job at the same tier
 *      is NOT run, the other-tier FINAL is served; G2: at a third tier it re-walks once
 *   E  other-tier FINAL + an exception               -> the entry stays, no NEG
 *   C  F8 kept: PREVIEW + a refused final            -> the preview is dropped, NEG written
 *   D  N1 (NEG: the old catch keeps it): PREVIEW + an exception -> the preview is dropped, NO NEG
 *   F  no entry + an exception                       -> nothing on disk, no NEG
 * usage: ladder-pool-fail-unit <asset.mesh (a class the pool builds)> <new scratch cache dir>; exit 0 = PASS. */
#include "mesh_decode.h"
#include "mesh_ladder.h"
#include "ladder_pool.h"
#include "fidelity_skeleton.h"

#include <cstdio>
#include <cstdlib>
#include <filesystem>
#include <fstream>
#include <string>
#include <vector>

namespace {
int g_fail = 0;
void check(bool ok, const char* cs, const char* what) {
    std::printf("[POOL-FAIL-UNIT] %s %s: %s\n", cs, ok ? "ok  " : "FAIL", what);
    if (!ok) ++g_fail;
}
}  // namespace

int main(int argc, char** argv) {
    if (argc < 3) { std::fprintf(stderr, "usage: ladder-pool-fail-unit <asset.mesh> <new scratch cache dir>\n"); return 2; }
    const std::filesystem::path dir = argv[2];
    if (std::filesystem::exists(dir)) { std::fprintf(stderr, "cache dir exists (give a new one): %s\n", argv[2]); return 2; }
    std::filesystem::create_directories(dir);
    _putenv_s("OPENGIRL_LADDER_CACHE_DIR", dir.string().c_str());
    {
        std::vector<const char*> names;
        for (unsigned i = 0; i < kFgSkeletonCount; ++i) names.push_back(kFgSkeleton[i].name);
        mesh_decode_set_skeleton_impl(names.data(), (unsigned)names.size());
    }
    std::ifstream f(argv[1], std::ios::binary);
    const std::vector<uint8_t> a((std::istreambuf_iterator<char>(f)), std::istreambuf_iterator<char>());
    if (a.empty()) { std::fprintf(stderr, "empty asset: %s\n", argv[1]); return 2; }
    const uint8_t* p = a.data();
    const uint32_t n = (uint32_t)a.size();
    char name[32];
    std::snprintf(name, sizeof name, "%016llx.neg", (unsigned long long)ladder_pool::key_for_asset(p, n));
    const std::filesystem::path neg = dir / name;
    auto clearNeg = [&] { std::error_code ec; std::filesystem::remove(neg, ec); return !ladder_pool::test_disk(p, n).neg; };

    /* A: the fixture FINAL, and the walk tier it records */
    ladder_pool::test_set_fault(0);
    ladder_pool::TestJob r = ladder_pool::test_run_job(p, n);
    ladder_pool::TestDisk d = ladder_pool::test_disk(p, n);
    check(r.ran && !r.threw && d.entry && !(d.hybFlags & ladder::kHybPreview) && !d.neg, "A", "fresh build -> a FINAL, no NEG");
    const uint32_t tierBits = d.hybFlags & 0x30u;
    check(tierBits != 0, "A", "the FINAL records its walked tier");
    if (!d.entry || tierBits == 0) {
        std::printf("[POOL-FAIL-UNIT] FAIL: no fixture entry (is the asset's class built by the pool?)\n");
        return 1;
    }
    const uint32_t otherTier = (tierBits == 0x10u ? 0x20u : 0x10u);   /* walked tier 1 / 0 */
    const uint32_t previewFlags = ladder::kHybPreview | tierBits;

    /* B: N2 */
    check(ladder_pool::test_set_entry_flags(p, n, otherTier) && ladder_pool::test_disk(p, n).hybFlags == otherTier, "B", "re-marked an other-tier FINAL");
    ladder_pool::test_set_fault(2);
    r = ladder_pool::test_run_job(p, n);
    d = ladder_pool::test_disk(p, n);
    check(r.ran && !r.threw, "B", "the re-walk ran and its final was refused");
    check(d.entry && d.hybFlags == otherTier && !r.previewDropped, "B", "N2: the other-tier FINAL survives the refusal");
    check(d.neg && r.negWritten, "B", "the refusal wrote its NEG");

    /* G: review 10-18 (1): the NEG records the refused tier, so the next session serves the other-tier FINAL, no re-walk */
    ladder_pool::test_set_fault(0);
    r = ladder_pool::test_run_job(p, n);
    d = ladder_pool::test_disk(p, n);
    check(!r.ran && d.entry && d.hybFlags == otherTier && d.neg, "G", "a walk refused at this tier is not re-queued");
    /* G2: at a third tier the NEG does not match: that tier re-walks once (fixture state restored after) */
    const int tier0 = ladder_pool::user_tier();
    const int walked = (int)(tierBits >> 4) - 1, other = (int)(otherTier >> 4) - 1;
    const int third = 3 - walked - other;
    ladder_pool::set_user_tier(third);
    r = ladder_pool::test_run_job(p, n);
    d = ladder_pool::test_disk(p, n);
    check(r.ran && !r.threw && d.entry && (d.hybFlags & (0x30u | ladder::kHybPreview)) == ((uint32_t)(third + 1) << 4), "G2", "another tier re-walks once (NEG tier differs)");
    ladder_pool::set_user_tier(tier0);
    check(ladder_pool::test_set_entry_flags(p, n, otherTier), "G2", "re-marked the other-tier FINAL");
    check(clearNeg(), "B", "NEG cleared for the next case");

    /* E: other-tier FINAL + an exception */
    ladder_pool::test_set_fault(1);
    r = ladder_pool::test_run_job(p, n);
    d = ladder_pool::test_disk(p, n);
    check(r.ran && r.threw, "E", "the re-walk threw");
    check(d.entry && d.hybFlags == otherTier && !r.previewDropped && !d.neg && !r.negWritten, "E", "the other-tier FINAL stays, no NEG");

    /* C: F8 kept */
    check(ladder_pool::test_set_entry_flags(p, n, previewFlags), "C", "re-marked a PREVIEW");
    ladder_pool::test_set_fault(2);
    r = ladder_pool::test_run_job(p, n);
    d = ladder_pool::test_disk(p, n);
    check(r.ran && !r.threw && !d.entry && r.previewDropped, "C", "F8: a refused final drops the PREVIEW");
    check(d.neg && r.negWritten, "C", "the refusal wrote its NEG");
    check(clearNeg(), "C", "NEG cleared for the next case");

    /* D: N1 */
    ladder_pool::test_set_fault(0);
    r = ladder_pool::test_run_job(p, n);
    check(r.ran && ladder_pool::test_disk(p, n).entry, "D", "fixture FINAL rebuilt");
    check(ladder_pool::test_set_entry_flags(p, n, previewFlags), "D", "re-marked a PREVIEW");
    ladder_pool::test_set_fault(1);
    r = ladder_pool::test_run_job(p, n);
    d = ladder_pool::test_disk(p, n);
    check(r.ran && r.threw, "D", "the re-walk threw");
    check(!d.entry && r.previewDropped, "D", "N1: an exception drops the PREVIEW (F8 parity)");
    check(!d.neg && !r.negWritten, "D", "N1: an exception writes NO NEG");

    /* F: no entry + an exception */
    r = ladder_pool::test_run_job(p, n);
    d = ladder_pool::test_disk(p, n);
    check(r.ran && r.threw && !d.entry && !d.neg && !r.negWritten, "F", "a fresh job's exception: nothing on disk, no NEG");

    ladder_pool::test_set_fault(0);
    ladder_pool::print_summary("pool-fail-unit");
    std::printf("[POOL-FAIL-UNIT] %s fails=%d\n", g_fail ? "FAIL" : "PASS", g_fail);
    std::fflush(stdout);
    return g_fail ? 1 : 0;
}
