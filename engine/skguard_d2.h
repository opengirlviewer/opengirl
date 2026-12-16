#pragma once
/* MATNCUT F2 (lane-MAT 2026-10-29; ENVY_RULING_MATNCUT_F2_CASE 341B383D + the step-0 page): the G2 guard's
 * deferral test D2, as a pure core. Header-only so engine/tests/skguard_d2_selftest.cpp compiles it alone.
 *
 * D2 asks: is the fresh body record set of a skipped avatar equal to what it served, EXCEPT for faces whose
 * material differs by exactly the substitution of a numeric cut moved at THIS build? The counterfactual
 * re-keys each such face with the cut's PRE-build handle and looks the key up (lookup only: never a mint).
 * The re-keyed body hash must equal the served body sig. Anything else (a cut moved earlier, a TE swap, a
 * non-material field, a cache miss) fails D2, and the guard HITs as before. */
#include <cstdint>

namespace skguard {

/* The guard fold's per-record body hash (draw_builder.cpp, the [SKDIRTY] fold `h`), with each face's
 * material supplied by matOf(f). matOf = the record's own faceMaterial gives the fold's value exactly; the
 * production caller checks that equality live on every record it re-keys (hashDrift). */
template <class Rec, class MatOf>
inline uint64_t recSig(const Rec& rec, uint32_t maxFaces, MatOf matOf) {
    uint64_t h = 1469598103934665603ull;
    auto mix = [&h](uint64_t v) { h ^= v; h *= 1099511628211ull; };
    mix(rec.vb); mix(rec.ib);
    mix(((uint64_t)rec.renderLayer << 32) | rec.jointCount);
    mix(((uint64_t)rec.paletteId << 32) | rec.meshIdBase);
    mix(((uint64_t)rec.mode << 32) | rec.nFaces);
    for (uint32_t f = 0; f < rec.nFaces && f < maxFaces; ++f) {
        mix(((uint64_t)rec.faceStart[f] << 32) | rec.faceCount[f]);
        mix((uint64_t)matOf(f) ^ ((uint64_t)rec.faceVisible[f] << 63));
        if (rec.faceLegacyRoute[f]) mix(rec.faceLegacyRoute[f]);
    }
    return h;
}

/* One face's counterfactual. moved = the face keyed on >= 1 cut that moved this build; miss = the re-keyed
 * material is not in the cache (or cannot be trusted), so the counterfactual is unknown. */
template <class Mat>
struct Cf { bool moved = false; bool miss = false; Mat mat{}; };

/* The face's cut reads are (present, uuid, keyHandle) for the legacy normal and specular. moved(uuid, &old)
 * returns true with the pre-build handle when the uuid's cut moved this build. keyOf(normalKey, specKey)
 * composes the material cache key exactly as the resolve does; lookup(key, &mat) is a FIND (no mutation). */
template <class Mat, class Handle, class Moved, class KeyOf, class Lookup>
inline Cf<Mat> faceCf(bool nPresent, const uint8_t* nUuid, Handle nKey,
                      bool sPresent, const uint8_t* sUuid, Handle sKey,
                      Moved moved, KeyOf keyOf, Lookup lookup) {
    Cf<Mat> cf;
    Handle nk = nKey, sk = sKey, old{};
    if (nPresent && moved(nUuid, &old)) { nk = old; cf.moved = true; }
    if (sPresent && moved(sUuid, &old)) { sk = old; cf.moved = true; }
    if (!cf.moved) return cf;
    Mat m{};
    if (lookup(keyOf(nk, sk), &m)) cf.mat = m;
    else cf.miss = true;
    return cf;
}

enum D2 : uint8_t {
    D2_PASS = 0,
    D2_FAIL_NOCUT,      /* no cut moved this build (or the table was cleared): nothing can explain the drift */
    D2_FAIL_PARTIAL,    /* the avatar assembled partially this build: B cannot be compared at B+1 */
    D2_FAIL_HASHDRIFT,  /* recSig != the fold's hash on a re-keyed record: the copy drifted, trust nothing */
    D2_FAIL_CFMISS,     /* a moved face's pre-build material is not in the cache */
    D2_FAIL_NOMOVE,     /* no face of this avatar keyed on a moved cut */
    D2_FAIL_SIG,        /* the re-keyed body hash != the served body sig */
};

/* The verdict, in a fixed order (the first failing reason is the one counted). */
inline D2 verdict(bool cutMovedThisBuild, bool partial, bool hashDrift, bool cfMiss, bool anyMovedFace,
                  uint64_t cfBody, uint64_t servedBody) {
    if (!cutMovedThisBuild) return D2_FAIL_NOCUT;
    if (partial)            return D2_FAIL_PARTIAL;
    if (hashDrift)          return D2_FAIL_HASHDRIFT;
    if (cfMiss)             return D2_FAIL_CFMISS;
    if (!anyMovedFace)      return D2_FAIL_NOMOVE;
    if (cfBody != servedBody) return D2_FAIL_SIG;
    return D2_PASS;
}

}  // namespace skguard
