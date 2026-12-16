/* hyb_lod_census.cpp -- which creator LOD does the engine's decode ship, and why (Envy ruling 6bed943e item 4, 10-17).
 * [lane-OP 2026-10-17] decode_asset_to_cpu (LOD_FIRST_AVAILABLE: the viewer's mesh_buffers_create_from_asset_impl and
 * ladder_pool both call it) takes the first LOD that decodes AND passes the merge guard (MAX_MERGED_VERTS 65,536, the Word16
 * index ceiling, mesh_decode.cpp). A mesh whose HIGH has more vertices therefore draws its creator MEDIUM (or lower) at every
 * distance, and its ladder is built from that LOD. Per mesh this tool prints the LOD the decode took (the first EXACT level that
 * decodes, checked equal to FIRST_AVAILABLE's vertex count) and, for a fallback, the HIGH block's own vertex count: the
 * header's high_lod {offset, size} (binary LLSD), the block inflated, the sum over its submeshes of len(Position) / 6
 * (3 x u16 per vertex). So a fallback is classed `overflow` (HIGH > 65,536), `noHigh` (no high_lod / size 0) or `other`.
 *
 * Run: hyb-lod-census <dir of *.mesh | items.tsv: key TAB asset.mesh> <out.tsv> [--no-runs]
 *
 * [SPLIT65536 lane-OP 10-19] By default the decodes carry LOD_ALLOW_RUNS, as the viewer's create path now does, so an
 * overflow HIGH ships split (cause `split`) instead of falling back; --no-runs reproduces the old census. The split gate
 * (SPLIT / SPLIT-GATE lines, exit 3 on FAIL):
 *   ref       every index of every shipped LOD equals the plain u32 concatenation: rangeBase[f] + idx[i] == ref[i];
 *   identity  every unsplit mesh is byte-identical to the decode without LOD_ALLOW_RUNS (verts, indices, ranges, skin);
 *   neg       per split mesh, one planted wrong base (+1 on the last face that has indices) is caught as exactly 1 face
 *             mismatch;
 *   blob      per split mesh, pack_cpu_mesh_blob validates and carries the bases byte for byte;
 *   valneg    per split mesh, one planted corruption per v6 validator rule must be refused (MESH_CREATE_BLOB_CORRUPT):
 *             Z = base[0] != 0; X = the last face with indices (not face 0) gets base nVerts - its largest index, which
 *             keeps the order and range rules clean, so only "base + largest index < nVerts" can refuse it. The
 *             validator has no checksum, so nothing else can make a corrupted copy fail. */
#include "mesh_decode.h"
#include "fidelity_skeleton.h"
#include "vendor/stb/stb_image.h"   /* stbi_zlib_decode_malloc, as mesh_decode.cpp */

#include <algorithm>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <filesystem>
#include <fstream>
#include <iterator>
#include <sstream>
#include <string>
#include <vector>

namespace {

/* binary LLSD, just enough to find a map's integer fields and a binary field's length */
struct Rd {
    const uint8_t* p; size_t n, o = 0; bool ok = true;
    Rd(const uint8_t* p_, size_t n_) : p(p_), n(n_) {}
    bool need(size_t k) { if (o + k > n) ok = false; return ok; }
    uint32_t u32() { if (!need(4)) return 0; uint32_t v = (uint32_t)p[o] << 24 | (uint32_t)p[o + 1] << 16 | (uint32_t)p[o + 2] << 8 | p[o + 3]; o += 4; return v; }
    uint8_t ch() { if (!need(1)) return 0; return p[o++]; }
    std::string str(uint32_t len) { if (!need(len)) return ""; std::string s((const char*)p + o, len); o += len; return s; }
};
void skipValue(Rd& r, int depth = 0) {
    if (!r.ok || depth > 64) { r.ok = false; return; }
    const uint8_t t = r.ch();
    switch (t) {
        case '!': case '1': case '0': return;
        case 'i': r.need(4); r.o += 4; return;
        case 'r': case 'd': r.need(8); r.o += 8; return;
        case 'u': r.need(16); r.o += 16; return;
        case 'b': case 's': case 'l': { const uint32_t len = r.u32(); r.need(len); r.o += len; return; }
        case '[': { const uint32_t c = r.u32(); for (uint32_t i = 0; i < c && r.ok; ++i) skipValue(r, depth + 1); if (r.ch() != ']') r.ok = false; return; }
        case '{': {
            const uint32_t c = r.u32();
            for (uint32_t i = 0; i < c && r.ok; ++i) { if (r.ch() != 'k') { r.ok = false; return; } r.str(r.u32()); skipValue(r, depth + 1); }
            if (r.ch() != '}') r.ok = false;
            return;
        }
        default: r.ok = false; return;
    }
}
/* the top-level header map: high_lod {offset, size}; returns the header's end (bytes after the map) */
bool readHeader(const uint8_t* a, size_t len, size_t& headerSize, bool& hasHigh, int64_t& off, int64_t& size) {
    size_t prefix = 0;
    if (len >= 2 && a[0] == '<' && a[1] == '?') for (size_t k = 0; k < len; ++k) if (a[k] == '\n') { prefix = k + 1; break; }
    Rd r(a + prefix, len - prefix);
    hasHigh = false; off = size = -1;
    if (r.ch() != '{') return false;
    const uint32_t c = r.u32();
    for (uint32_t i = 0; i < c && r.ok; ++i) {
        if (r.ch() != 'k') return false;
        const std::string key = r.str(r.u32());
        if (key == "high_lod" && r.ok && r.o < r.n && r.p[r.o] == '{') {
            r.ch();
            const uint32_t m = r.u32();
            for (uint32_t j = 0; j < m && r.ok; ++j) {
                if (r.ch() != 'k') return false;
                const std::string k2 = r.str(r.u32());
                if ((k2 == "offset" || k2 == "size") && r.ok && r.o < r.n && r.p[r.o] == 'i') {
                    r.ch(); const int32_t v = (int32_t)r.u32();
                    (k2 == "offset" ? off : size) = v;
                } else skipValue(r);
            }
            if (r.ch() != '}') return false;
            hasHigh = size > 0 && off >= 0;
        } else skipValue(r);
    }
    if (r.ch() != '}' || !r.ok) return false;
    headerSize = prefix + r.o;
    return true;
}
/* the HIGH block's vertex count: sum of len(Position) / 6 over its submeshes; -1 = unreadable */
int64_t highVerts(const uint8_t* a, size_t len, size_t headerSize, int64_t off, int64_t size) {
    if (off < 0 || size <= 0 || headerSize + (size_t)off + (size_t)size > len) return -1;
    int decLen = 0;
    char* dec = stbi_zlib_decode_malloc((const char*)a + headerSize + off, (int)size, &decLen);
    if (!dec) return -1;
    Rd r((const uint8_t*)dec, (size_t)decLen);
    int64_t verts = 0;
    if (r.ch() != '[') { std::free(dec); return -1; }
    const uint32_t c = r.u32();
    for (uint32_t i = 0; i < c && r.ok; ++i) {
        if (r.o < r.n && r.p[r.o] != '{') { skipValue(r); continue; }
        r.ch();
        const uint32_t m = r.u32();
        for (uint32_t j = 0; j < m && r.ok; ++j) {
            if (r.ch() != 'k') { r.ok = false; break; }
            const std::string k = r.str(r.u32());
            if (k == "Position" && r.ok && r.o < r.n && r.p[r.o] == 'b') { r.ch(); const uint32_t bl = r.u32(); verts += bl / 6; r.need(bl); r.o += bl; }
            else skipValue(r);
        }
        if (r.ch() != '}') r.ok = false;
    }
    const bool ok = r.ok;
    std::free(dec);
    return ok ? verts : -1;
}
size_t nVerts(const CpuMesh& m) { return m.isRigged ? m.rigVerts.size() : m.staticVerts.size(); }

/* [SPLIT65536] faces whose indices disagree with the u32 reference (-1 = sizes differ) */
long faceMismatches(const CpuMesh& m, const std::vector<uint32_t>& ref) {
    if (ref.size() != m.idx.size()) return -1;
    long bad = 0;
    for (size_t f = 0; f < m.ranges.size(); ++f) {
        const uint32_t b = cpu_mesh_range_base(m, f);
        const size_t lo = (size_t)std::max(0, m.ranges[f].start_index);
        const size_t hi = std::min(m.idx.size(), lo + (size_t)std::max(0, m.ranges[f].index_count));
        for (size_t i = lo; i < hi; ++i) if (b + m.idx[i] != ref[i]) { ++bad; break; }
    }
    return bad;
}
template <class T> bool sameBytes(const std::vector<T>& a, const std::vector<T>& b) {
    return a.size() == b.size() && (a.empty() || std::memcmp(a.data(), b.data(), a.size() * sizeof(T)) == 0);
}
bool sameMesh(const CpuMesh& a, const CpuMesh& b) {
    return a.isRigged == b.isRigged && sameBytes(a.rigVerts, b.rigVerts) && sameBytes(a.staticVerts, b.staticVerts) &&
           sameBytes(a.idx, b.idx) && sameBytes(a.ranges, b.ranges) && sameBytes(a.rangeBase, b.rangeBase) &&
           a.jointNames == b.jointNames && sameBytes(a.invBind, b.invBind) && a.hasInvBind == b.hasInvBind &&
           sameBytes(a.altInvBind, b.altInvBind) && a.hasAlt == b.hasAlt;
}

}  // namespace

int main(int argc, char** argv) {
    if (argc < 3) { std::fprintf(stderr, "hyb-lod-census <dir | items.tsv> <out.tsv> [--no-runs]\n"); return 2; }
    const bool noRuns = argc >= 4 && std::strcmp(argv[3], "--no-runs") == 0;
    const int runsFlag = noRuns ? 0 : LOD_ALLOW_RUNS;   /* [SPLIT65536] the viewer's create path passes it */
    long split = 0, splitRigged = 0, splitRuns = 0, refBad = 0, identityChecked = 0, identityBad = 0, negFired = 0, negEligible = 0, blobBad = 0;
    long valNegZ = 0, valNegZFired = 0, valNegX = 0, valNegXFired = 0;   /* [review A2] planted v6 validator NEGs */
    std::vector<const char*> names;
    for (unsigned i = 0; i < kFgSkeletonCount; ++i) names.push_back(kFgSkeleton[i].name);
    mesh_decode_set_skeleton_impl(names.data(), (unsigned)names.size());
    std::vector<std::pair<std::string, std::string>> items;   /* key, path */
    const std::filesystem::path in(argv[1]);
    if (std::filesystem::is_directory(in)) {
        for (const auto& de : std::filesystem::directory_iterator(in))
            if (de.path().extension() == ".mesh") items.emplace_back(de.path().stem().string(), de.path().string());
        std::sort(items.begin(), items.end());
    } else {
        std::ifstream li(in); std::string line;
        while (std::getline(li, line)) {
            if (line.empty() || line[0] == '#') continue;
            std::stringstream ss(line); std::string k, p;
            std::getline(ss, k, '\t'); std::getline(ss, p, '\t');
            while (!p.empty() && (p.back() == '\r' || p.back() == ' ')) p.pop_back();
            items.emplace_back(k, p);
        }
    }
    std::ofstream out(argv[2], std::ios::binary);
    out << "key\tclass\tlod\tverts\thighVerts\tcause\truns\n";
    long n = 0, noAsset = 0, decodeFail = 0, exactBad = 0, fb = 0, fbOverflow = 0, fbNoHigh = 0, fbOther = 0, fbRigged = 0, bigHigh = 0;
    long long fbVertsHigh = 0, fbVertsShipped = 0;
    for (const auto& it : items) {
        ++n;
        std::ifstream af(it.second, std::ios::binary);
        if (it.second.empty() || !af) { ++noAsset; continue; }
        std::vector<unsigned char> a((std::istreambuf_iterator<char>(af)), std::istreambuf_iterator<char>());
        CpuMesh m;
        std::vector<uint32_t> ref;
        mesh_decode_set_u32_reference(&ref);   /* [SPLIT65536] the merge also writes the plain u32 concatenation */
        const bool decOk = decode_asset_to_cpu(a.data(), (unsigned)a.size(), LOD_FIRST_AVAILABLE | runsFlag, -1, m);
        mesh_decode_set_u32_reference(nullptr);
        if (!decOk) {
            ++decodeFail; out << it.first << "\t-\t-1\t0\t-1\tdecodeFail\t0\n"; continue;
        }
        if (faceMismatches(m, ref) != 0) ++refBad;
        uint32_t nRuns = 1;
        for (size_t r = 1; r < m.rangeBase.size(); ++r) nRuns += m.rangeBase[r] != m.rangeBase[r - 1];
        if (!m.rangeBase.empty()) {
            ++split; if (m.isRigged) ++splitRigged; splitRuns += nRuns;
            /* NEG: one wrong base on the last face that has indices must be caught as exactly one face */
            CpuMesh neg = m;
            size_t f = neg.ranges.size();
            while (f > 0 && neg.ranges[f - 1].index_count <= 0) --f;
            if (f > 0) { ++negEligible; neg.rangeBase[f - 1] += 1; if (faceMismatches(neg, ref) == 1) ++negFired; }
            /* blob: the bases travel byte for byte and the blob validates */
            uint32_t blen = 0, reason = 99;
            uint8_t* blob = pack_cpu_mesh_blob(m, 0, &blen);
            bool bOk = blob && validate_mesh_create_blob_structure_impl(blob, blen, &reason) == MESH_CREATE_BLOB_VALID;
            if (bOk) {
                MeshCreateBlobHeader h{}; std::memcpy(&h, blob, sizeof(h));
                bOk = h.rangeBases == (uint32_t)m.ranges.size() && h.rangeBasesOffset != 0 &&
                      std::memcmp(blob + h.rangeBasesOffset, m.rangeBase.data(), m.rangeBase.size() * sizeof(uint32_t)) == 0;
                if (bOk) {   /* [review A2] one planted corruption per v6 validator rule; each must be refused */
                    std::vector<uint8_t> bad(blob, blob + blen);
                    auto setBase = [&](size_t i, uint32_t v) {
                        std::memcpy(bad.data() + h.rangeBasesOffset + i * sizeof(uint32_t), &v, sizeof v);
                    };
                    uint32_t rs = 0;
                    ++valNegZ; setBase(0, 1u);   /* Z: base[0] != 0 */
                    if (validate_mesh_create_blob_structure_impl(bad.data(), blen, &rs) == MESH_CREATE_BLOB_CORRUPT) ++valNegZFired;
                    std::memcpy(bad.data(), blob, blen);
                    size_t f = m.ranges.size();
                    while (f > 0 && m.ranges[f - 1].index_count <= 0) --f;
                    if (f >= 2) {   /* X: the last face with indices, not face 0, so rule Z stays clean */
                        const auto& rg = m.ranges[f - 1];
                        uint32_t mx = 0;
                        for (int32_t k = 0; k < rg.index_count; ++k) mx = std::max<uint32_t>(mx, m.idx[(size_t)rg.start_index + k]);
                        const uint32_t nV = (uint32_t)nVerts(m);
                        if (mx >= 1 && mx < nV) {
                            /* the valid blob passed, so true base + mx < nV: nb is above the true base (order holds) and
                             * below nV (range holds); only base + mx < nV can refuse it */
                            const uint32_t nb = nV - mx;
                            for (size_t i = f - 1; i < m.ranges.size(); ++i) setBase(i, nb);
                            ++valNegX;
                            if (validate_mesh_create_blob_structure_impl(bad.data(), blen, &rs) == MESH_CREATE_BLOB_CORRUPT) ++valNegXFired;
                        }
                    }
                }
            }
            if (blob) mesh_create_blob_free_impl(blob);
            if (!bOk) ++blobBad;
        } else if (runsFlag) {
            /* identity: an unsplit mesh decodes byte for byte as without LOD_ALLOW_RUNS */
            CpuMesh m0;
            ++identityChecked;
            if (!decode_asset_to_cpu(a.data(), (unsigned)a.size(), LOD_FIRST_AVAILABLE, -1, m0) || !sameMesh(m, m0)) ++identityBad;
        }
        int lod = -1;
        for (int L = 0; L < 4 && lod < 0; ++L) { CpuMesh e; if (decode_asset_to_cpu(a.data(), (unsigned)a.size(), LOD_EXACT_LEVEL | runsFlag, L, e)) { lod = L; if (nVerts(e) != nVerts(m) || e.idx != m.idx || e.rangeBase != m.rangeBase) ++exactBad; } }
        size_t hs = 0; bool hasHigh = false; int64_t off = -1, size = -1, hv = -1;
        if (readHeader(a.data(), a.size(), hs, hasHigh, off, size) && hasHigh) hv = highVerts(a.data(), a.size(), hs, off, size);
        if (hv > 65536) ++bigHigh;
        const char* cause = m.rangeBase.empty() ? "high" : "split";
        if (lod > 0) {
            ++fb; if (m.isRigged) ++fbRigged;
            if (!hasHigh) { cause = "noHigh"; ++fbNoHigh; }
            else if (hv > 65536) { cause = "overflow"; ++fbOverflow; fbVertsHigh += hv; fbVertsShipped += (long long)nVerts(m); }
            else { cause = "other"; ++fbOther; }
        }
        out << it.first << '\t' << (m.isRigged ? "rigged" : "static") << '\t' << lod << '\t' << nVerts(m) << '\t' << hv << '\t' << cause << '\t' << nRuns << '\n';
    }
    std::printf("LOD-CENSUS meshes=%ld noAsset=%ld decodeFail=%ld exactMismatch=%ld highOver65536=%ld fallback=%ld (rigged %ld): overflow=%ld noHigh=%ld other=%ld\n",
                n, noAsset, decodeFail, exactBad, bigHigh, fb, fbRigged, fbOverflow, fbNoHigh, fbOther);
    std::printf("OVERFLOW verts: HIGH %lld -> shipped %lld (%.2f %%)\n", fbVertsHigh, fbVertsShipped, fbVertsHigh ? 100.0 * (double)fbVertsShipped / (double)fbVertsHigh : 0.0);
    const bool gateOk = refBad == 0 && identityBad == 0 && negFired == negEligible && (split == 0 || negEligible > 0) &&
                        blobBad == 0 &&   /* exactMismatch: reported above */
                        valNegZFired == valNegZ && valNegXFired == valNegX && (split == 0 || (valNegZ > 0 && valNegX > 0));
    std::printf("SPLIT runsFlag=%d split=%ld (rigged %ld) runs=%ld refBad=%ld identity=%ld checked/%ld bad negFired=%ld/%ld blobBad=%ld\n",
                runsFlag ? 1 : 0, split, splitRigged, splitRuns, refBad, identityChecked, identityBad, negFired, negEligible, blobBad);
    std::printf("SPLIT-VALNEG Z=%ld/%ld X=%ld/%ld (fired/planted)\n", valNegZFired, valNegZ, valNegXFired, valNegX);
    std::printf("SPLIT-GATE %s\n", gateOk ? "PASS" : "FAIL");
    if (n - noAsset <= 0) return 2;
    return gateOk ? 0 : 3;
}
