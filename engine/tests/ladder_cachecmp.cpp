/* ladder_cachecmp.cpp -- [lane M GI2 G2, Envy ruling item 1] the BoxName leg's oracle: two VIEWER ladder caches, the GPU arm
 * (default) and the CPU arm (OPENGIRL_LADDER_GPU=0), each grown from an empty OPENGIRL_LADDER_CACHE_DIR on the same capture,
 * compared entry by entry on the keys BOTH arms built. Per common key (the production reader: header + payload hash +
 * ladder_view, then ladder_lanes_from_view, the lanes the runtime derives from a cached file):
 *   - ladderHash (the collapse ladder),
 *   - the lane SELECTION, GI1's definition (ladder_cutbench --gpucmp): ladderHash, nLevels, which levels are the lanes, their
 *     prefixV / indexCount, slackM, the curves, and per-tier legality (finite dCert),
 *   - blob bytes (listed, not barred: the certs differ by design within the per-job bar, GI1),
 *   - drift of the cert-derived floats (dCert, epsColor, epsPosed): count, downward count (GPU < CPU), relative range.
 * REFUSES (rc 3) under --min common keys, when the arms' builder params / operator version / file format differ, or when an
 * entry the other arm read fails to read. NEG (always run, on the keys that matched): every 7th gets lane 1 moved in a copy
 * of its CPU lanes (selection must flag it, hash must not), every 7th from the 3rd gets its ladderHash flipped (hash must
 * flag it), and every 7th with a lane gets that lane's level made illegal at every tier (dCert = inf) in a copy of the CPU
 * BLOB, re-derived through ladder_lanes_from_view (selection must flag it). A NEG that flags fewer than it perturbed, or
 * perturbs none, = a blind oracle (rc 4).
 * [review #5, Envy GO 10-10] two more GATED terms, because ladderHash excludes the certificates and the perm:
 *   - CERT DOMINANCE over EVERY level of the blob (not only the lanes): GPU >= CPU for dCert (each tier; a level the GPU makes
 *     legal (finite) where the CPU forbids it (inf) counts as down) and for epsColor / epsRest / epsPosed. The GPU certificates
 *     carry the float margin by design (mesh_ladder.cpp step 5b), so ANY GPU value below the CPU's is a non-conservative
 *     switch distance: the key is a diff. Upward drift stays listed (the margin).
 *   - perm[src] -> ladder byte-equal (consumers: occlusion R3 remap, the MIP-lane inverse map).
 *   NEG: every 7th clean matched key from the 5th gets one finite dCert of a level >= 1 set ONE float ulp below the CPU's in a
 *   copy of its GPU blob (dominance must count it down); every 7th from the 6th gets perm[0] / perm[1] swapped in a copy
 *   (unequal entries only; permEqual must fail).
 * usage: ladder-cachecmp --gpu <dir> --cpu <dir> [--min N] [--tsv <file>]
 * rc 0 = PASS (0 hash, 0 selection, 0 cert-down, 0 perm diffs), 1 = diffs (listed), 2 = usage, 3 = REFUSED, 4 = NEG SILENT. */
#include "mesh_decode.h"
#include "mesh_ladder.h"

#include <algorithm>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <filesystem>
#include <map>
#include <string>
#include <vector>

namespace {

constexpr uint32_t kFileMagic  = 0x4352444Cu;   /* "LDRC": ladder_pool.cpp's FileHeader, read as it is written there */
constexpr uint32_t kFileFormat = 1;
#pragma pack(push, 1)
struct FileHeader {
    uint32_t magic, format;
    uint64_t key, assetHash;
    uint32_t assetLen, blobLen;
    uint64_t blobHash, paramsHash;
    uint32_t opVersion;
    uint32_t reserved[3];
};
#pragma pack(pop)
static_assert(sizeof(FileHeader) == 64, "ladder cache FileHeader is 64 bytes");

uint64_t fnv(const uint8_t* p, size_t n) {
    uint64_t h = 1469598103934665603ull;
    for (size_t i = 0; i < n; ++i) { h ^= (uint64_t)p[i]; h *= 1099511628211ull; }
    return h;
}

struct Entry { FileHeader fh{}; std::vector<uint8_t> blob; LadderLanesPack lanes; };

/* ladder_pool.cpp readBlob's checks, on an explicit path: magic, format, key, sane length, payload hash, structural view. */
bool readEntry(const std::filesystem::path& p, uint64_t key, Entry& e, const char** why) {
    FILE* f = _wfopen(p.c_str(), L"rb");
    if (!f) { *why = "open"; return false; }
    bool ok = std::fread(&e.fh, sizeof e.fh, 1, f) == 1;
    if (!ok) *why = "header";
    else if (e.fh.magic != kFileMagic || e.fh.format != kFileFormat || e.fh.key != key) { ok = false; *why = "magic/format/key"; }
    else if (e.fh.blobLen == 0 || e.fh.blobLen >= (1u << 30)) { ok = false; *why = "blobLen"; }
    if (ok) {
        e.blob.resize(e.fh.blobLen);
        ok = std::fread(e.blob.data(), 1, e.blob.size(), f) == e.blob.size();
        if (!ok) *why = "short";
    }
    std::fclose(f);
    if (ok && fnv(e.blob.data(), e.blob.size()) != e.fh.blobHash) { ok = false; *why = "payload hash"; }
    ladder::View v;
    if (ok && !ladder::ladder_view(e.blob.data(), e.blob.size(), v, nullptr)) { ok = false; *why = "ladder_view"; }
    if (ok) ladder_lanes_from_view(v, e.lanes);
    return ok;
}

/* GI1's SELECTION (ladder_cutbench --gpucmp, c = the CPU build, g = the GPU build). */
bool selEqual(const LadderLanesPack& c, const LadderLanesPack& g) {
    bool sel = c.ladderHash == g.ladderHash && c.nLevels == g.nLevels && std::memcmp(c.level, g.level, sizeof c.level) == 0 &&
               std::memcmp(c.prefixV, g.prefixV, sizeof c.prefixV) == 0 && std::memcmp(c.indexCount, g.indexCount, sizeof c.indexCount) == 0 &&
               c.slackM == g.slackM && c.curvePoints == g.curvePoints && c.curvePpm0 == g.curvePpm0 && c.curvePpmStep == g.curvePpmStep &&
               std::memcmp(c.curve, g.curve, sizeof c.curve) == 0;
    for (int k = 0; k < 2; ++k)
        for (int t = 0; t < 3; ++t)
            if (std::isfinite(c.dCert[k][t]) != std::isfinite(g.dCert[k][t])) sel = false;
    return sel;
}

/* [review #5] cert dominance, every level (c = the CPU build, g = the GPU build; the ladderHash matched, so the levels pair up) */
struct CertCmp { size_t vals = 0, drift = 0, down = 0; };
CertCmp certDominance(const ladder::View& c, const ladder::View& g) {
    CertCmp r;
    auto one = [&r](float cv, float gv) {
        ++r.vals;
        const bool cf = std::isfinite(cv), gf = std::isfinite(gv);
        if (cf != gf) { ++r.drift; if (gf) ++r.down; return; }   /* GPU legal where the CPU forbids it = down */
        if (!cf || cv == gv) return;
        ++r.drift;
        if (gv < cv) ++r.down;
    };
    const uint32_t n = std::min(c.hdr->nLevels, g.hdr->nLevels);
    for (uint32_t L = 0; L < n; ++L) {
        const ladder::LevelRec& a = c.levels[L];
        const ladder::LevelRec& b = g.levels[L];
        for (int t = 0; t < ladder::kNumTiers; ++t) one(a.dCert[t], b.dCert[t]);
        one(a.epsColor, b.epsColor); one(a.epsRest, b.epsRest); one(a.epsPosed, b.epsPosed);
    }
    return r;
}
bool permEqual(const ladder::View& c, const ladder::View& g) {
    if (c.hdr->srcVerts != g.hdr->srcVerts) return false;
    if (!c.perm || !g.perm) return c.perm == g.perm;
    return std::memcmp(c.perm, g.perm, (size_t)c.hdr->srcVerts * sizeof(uint16_t)) == 0;
}

}  // namespace

int main(int argc, char** argv) {
    std::string dirG, dirC, tsv; size_t minCommon = 100;
    for (int i = 1; i < argc; ++i) {
        if (!std::strcmp(argv[i], "--gpu") && i + 1 < argc) dirG = argv[++i];
        else if (!std::strcmp(argv[i], "--cpu") && i + 1 < argc) dirC = argv[++i];
        else if (!std::strcmp(argv[i], "--min") && i + 1 < argc) minCommon = (size_t)std::max(1, std::atoi(argv[++i]));
        else if (!std::strcmp(argv[i], "--tsv") && i + 1 < argc) tsv = argv[++i];
        else { std::fprintf(stderr, "usage: ladder-cachecmp --gpu <dir> --cpu <dir> [--min N] [--tsv <file>]\n"); return 2; }
    }
    if (dirG.empty() || dirC.empty()) { std::fprintf(stderr, "usage: ladder-cachecmp --gpu <dir> --cpu <dir> [--min N] [--tsv <file>]\n"); return 2; }
    namespace fs = std::filesystem;
    auto keysOf = [](const std::string& d, std::map<uint64_t, fs::path>& out) {
        std::error_code ec;
        for (const auto& de : fs::directory_iterator(d, ec)) {
            const fs::path& p = de.path();
            if (p.extension() != ".ldr") continue;
            const std::string stem = p.stem().string();
            if (stem.size() != 16) continue;
            char* end = nullptr;
            const uint64_t k = std::strtoull(stem.c_str(), &end, 16);
            if (end && *end == '\0') out[k] = p;
        }
        return !ec;
    };
    std::map<uint64_t, fs::path> kg, kc;
    if (!keysOf(dirG, kg) || !keysOf(dirC, kc)) { std::printf("CACHECMP VERDICT=REFUSED reason=unreadable dir\n"); return 3; }
    FILE* ft = tsv.empty() ? nullptr : std::fopen(tsv.c_str(), "w");
    if (ft) std::fprintf(ft, "key\thashEq\tselEq\tbyteEq\tfloatDrift\tdriftDown\trelMin\trelMax\tlevelsC\tlevelsG\tcertDown\tpermEq\n");

    size_t common = 0, onlyG = 0, onlyC = 0, unreadable = 0, hdrMismatch = 0;
    size_t hashDiff = 0, selDiff = 0, byteDiff = 0, floatDrift = 0, driftDown = 0;
    size_t certVals = 0, certDriftVals = 0, certDownVals = 0, certDownKeys = 0, permDiff = 0;   /* [review #5] */
    double relMin = 0, relMax = 0;
    std::vector<std::pair<LadderLanesPack, LadderLanesPack>> matched;   /* (cpu, gpu) lanes of the keys that matched, for the NEG */
    size_t negFile = 0, negFileHit = 0, negCert = 0, negCertHit = 0, negPerm = 0, negPermHit = 0;
    for (const auto& kv : kc) if (!kg.count(kv.first)) ++onlyC;
    for (const auto& kv : kg) {
        auto it = kc.find(kv.first);
        if (it == kc.end()) { ++onlyG; continue; }
        ++common;
        Entry eg, ec; const char* whyG = "-"; const char* whyC = "-";
        const bool okG = readEntry(kv.second, kv.first, eg, &whyG), okC = readEntry(it->second, kv.first, ec, &whyC);
        if (!okG || !okC) {
            ++unreadable;
            std::printf("CACHECMP UNREADABLE key=%016llx gpu=%s cpu=%s\n", (unsigned long long)kv.first, okG ? "ok" : whyG, okC ? "ok" : whyC);
            continue;
        }
        if (eg.fh.paramsHash != ec.fh.paramsHash || eg.fh.opVersion != ec.fh.opVersion || eg.fh.assetHash != ec.fh.assetHash ||
            eg.fh.assetLen != ec.fh.assetLen) {
            ++hdrMismatch;
            std::printf("CACHECMP HEADER key=%016llx params %016llx/%016llx op %u/%u\n", (unsigned long long)kv.first,
                        (unsigned long long)eg.fh.paramsHash, (unsigned long long)ec.fh.paramsHash, eg.fh.opVersion, ec.fh.opVersion);
            continue;
        }
        const LadderLanesPack& lc = ec.lanes; const LadderLanesPack& lg = eg.lanes;
        const bool hashEq = lc.ladderHash == lg.ladderHash;
        const bool sel = selEqual(lc, lg);
        const bool byteEq = eg.blob.size() == ec.blob.size() && std::memcmp(eg.blob.data(), ec.blob.data(), eg.blob.size()) == 0;
        bool drift = false, down = false; double kMin = 0, kMax = 0;
        auto d = [&](float c, float g) {
            if (c == g || (!std::isfinite(c) && !std::isfinite(g))) return;
            drift = true;
            if (g < c) down = true;
            const double rel = ((double)g - (double)c) / std::max(std::fabs((double)c), 1e-30);
            kMin = std::min(kMin, rel); kMax = std::max(kMax, rel);
        };
        for (int k = 0; k < 2; ++k) {
            for (int t = 0; t < 3; ++t)
                if (std::isfinite(lc.dCert[k][t]) && std::isfinite(lg.dCert[k][t])) d(lc.dCert[k][t], lg.dCert[k][t]);
            d(lc.epsColor[k], lg.epsColor[k]); d(lc.epsPosed[k], lg.epsPosed[k]);
        }
        hashDiff += !hashEq; selDiff += !sel; byteDiff += !byteEq; floatDrift += drift; driftDown += down;
        relMin = std::min(relMin, kMin); relMax = std::max(relMax, kMax);
        /* [review #5] readEntry validated both views; a failure here is still a diff (never a silent pass) */
        ladder::View vg, vc;
        const bool views = ladder::ladder_view(eg.blob.data(), eg.blob.size(), vg, nullptr) &&
                           ladder::ladder_view(ec.blob.data(), ec.blob.size(), vc, nullptr);
        const CertCmp cc = views ? certDominance(vc, vg) : CertCmp{};
        const bool certOk = views && cc.down == 0;
        const bool permEq = views && permEqual(vc, vg);
        certVals += cc.vals; certDriftVals += cc.drift; certDownVals += cc.down; certDownKeys += !certOk; permDiff += !permEq;
        if (!hashEq || !sel)
            std::printf("CACHECMP DIFF key=%016llx hashEq=%d selEq=%d levels=%u/%u lane=%u,%u/%u,%u\n", (unsigned long long)kv.first,
                        hashEq ? 1 : 0, sel ? 1 : 0, lc.nLevels, lg.nLevels, lc.level[0], lc.level[1], lg.level[0], lg.level[1]);
        if (!certOk || !permEq)
            std::printf("CACHECMP CERT key=%016llx views=%d certDown=%zu of %zu permEq=%d\n", (unsigned long long)kv.first, views ? 1 : 0,
                        cc.down, cc.vals, permEq ? 1 : 0);
        if (ft && (!hashEq || !sel || !byteEq || drift || !certOk || !permEq))
            std::fprintf(ft, "%016llx\t%d\t%d\t%d\t%d\t%d\t%.3e\t%.3e\t%u\t%u\t%zu\t%d\n", (unsigned long long)kv.first, hashEq ? 1 : 0, sel ? 1 : 0,
                         byteEq ? 1 : 0, drift ? 1 : 0, down ? 1 : 0, kMin, kMax, lc.nLevels, lg.nLevels, cc.down, permEq ? 1 : 0);
        if (hashEq && sel && certOk && permEq) {
            /* [review #5] cert NEG: one finite dCert of a level >= 1 set ONE float ulp below the CPU's in a copy of the GPU blob */
            if (matched.size() % 7 == 5) {
                std::vector<uint8_t> nb = eg.blob;
                ladder::View vv;
                if (ladder::ladder_view(nb.data(), nb.size(), vv, nullptr)) {
                    ladder::LevelRec* lr = const_cast<ladder::LevelRec*>(vv.levels);
                    bool done = false;
                    for (uint32_t L = 1; L < vv.hdr->nLevels && L < vc.hdr->nLevels && !done; ++L)
                        for (int t = 0; t < ladder::kNumTiers && !done; ++t) {
                            const float cpu = vc.levels[L].dCert[t];
                            if (std::isfinite(cpu) && cpu > 0.0f && std::isfinite(lr[L].dCert[t])) {
                                lr[L].dCert[t] = std::nextafter(cpu, 0.0f);
                                done = true;
                            }
                        }
                    if (done) { ++negCert; if (certDominance(vc, vv).down > 0) ++negCertHit; }
                }
            }
            /* [review #5] perm NEG: perm[0] / perm[1] swapped in a copy of the GPU blob (unequal entries only) */
            if (matched.size() % 7 == 6 && vg.perm && vg.hdr->srcVerts >= 2 && vg.perm[0] != vg.perm[1]) {
                std::vector<uint8_t> nb = eg.blob;
                ladder::View vv;
                if (ladder::ladder_view(nb.data(), nb.size(), vv, nullptr)) {
                    uint16_t* p = const_cast<uint16_t*>(vv.perm);
                    std::swap(p[0], p[1]);
                    ++negPerm;
                    if (!permEqual(vc, vv)) ++negPermHit;
                }
            }
        }
        if (hashEq && sel) {
            /* file-level NEG (every 7th matched key with a lane): the CPU blob's lane-0 level made illegal at every tier
             * (dCert = inf) in a copy, re-derived through ladder_lanes_from_view -> the selection must move. */
            if (matched.size() % 7 == 0 && lc.level[0] >= 1 && lc.level[0] < lc.nLevels) {
                std::vector<uint8_t> nb = ec.blob;
                ladder::View vv;
                if (ladder::ladder_view(nb.data(), nb.size(), vv, nullptr)) {
                    ladder::LevelRec* lr = const_cast<ladder::LevelRec*>(vv.levels);
                    for (int t = 0; t < ladder::kNumTiers; ++t) lr[lc.level[0]].dCert[t] = INFINITY;
                    LadderLanesPack pc; ladder_lanes_from_view(vv, pc);
                    ++negFile;
                    if (!selEqual(pc, lg)) ++negFileHit;
                }
            }
            matched.emplace_back(lc, lg);
        }
    }
    if (ft) std::fclose(ft);

    /* NEG: the same predicates on perturbed copies of keys that matched. */
    size_t negSel = 0, negSelHit = 0, negSelHashFalse = 0, negHash = 0, negHashHit = 0;
    for (size_t i = 0; i < matched.size(); ++i) {
        if (i % 7 == 0) {
            LadderLanesPack c = matched[i].first;
            c.level[1] = (uint8_t)(c.level[1] + 1);
            ++negSel;
            if (!selEqual(c, matched[i].second)) ++negSelHit;
            if (c.ladderHash != matched[i].second.ladderHash) ++negSelHashFalse;   /* a level move must not read as a hash diff */
        }
        if (i % 7 == 3) {
            const uint64_t h = matched[i].first.ladderHash ^ 1ull;
            ++negHash;
            if (h != matched[i].second.ladderHash) ++negHashHit;
        }
    }

    const char* verdict = "PASS"; int rc = 0;
    if (unreadable || hdrMismatch) { verdict = "REFUSED"; rc = 3; }
    else if (common < minCommon) { verdict = "REFUSED"; rc = 3; }
    else if (negSel == 0 || negSelHit != negSel || negSelHashFalse != 0 || negHash == 0 || negHashHit != negHash ||
             negFile == 0 || negFileHit != negFile || negCert == 0 || negCertHit != negCert || negPerm == 0 || negPermHit != negPerm) {
        verdict = "NEG-SILENT"; rc = 4;
    }
    else if (hashDiff || selDiff || certDownKeys || permDiff) { verdict = "DIFFS"; rc = 1; }
    std::printf("CACHECMP common=%zu onlyGpu=%zu onlyCpu=%zu unreadable=%zu headerMismatch=%zu min=%zu hashDiff=%zu selDiff=%zu"
                " byteDiff=%zu floatDrift=%zu driftDown=%zu relMin=%.3e relMax=%.3e certVals=%zu certDrift=%zu certDownVals=%zu"
                " certDownKeys=%zu permDiff=%zu negSel=%zu/%zu negHash=%zu/%zu negFile=%zu/%zu negCert=%zu/%zu negPerm=%zu/%zu VERDICT=%s\n",
                common, onlyG, onlyC, unreadable, hdrMismatch, minCommon, hashDiff, selDiff, byteDiff, floatDrift, driftDown, relMin, relMax,
                certVals, certDriftVals, certDownVals, certDownKeys, permDiff,
                negSelHit, negSel, negHashHit, negHash, negFileHit, negFile, negCertHit, negCert, negPermHit, negPerm, verdict);
    return rc;
}
