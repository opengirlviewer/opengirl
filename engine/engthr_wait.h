#pragma once
// ---------------------------------------------------------------------------
// [ENGTHR-WAIT] long-wait line (lane-HPSCENE, 2026-12-13; Envy rulings R1 + R2).
//
// One stdout line per engine-side wait that exceeds the threshold, so a user's
// Send-logs names the wait behind a freeze frame (the periodic [ENGTHR] /
// [ENGTHR-BARRIER] lines print only every 120 frames, so a freeze frame almost
// never shows in them).
//
//   [ENGTHR-WAIT] wait=<handoff|strandJoin|jobBarrier|vkWorkers|pendingAtlasMutex>
//                 site=<caller> ms=<x.xx> frame=<n|-> endEpochMs=<n>
//
// endEpochMs = wall clock (system_clock, ms since the Unix epoch) at the wait's
// END, so the line joins against an out-of-process sampler's timestamps.
//
// DEFAULT ON, PERMANENT. OPENGIRL_ENGTHR_WAIT_MS is a threshold TUNING knob
// (default 1000 ms; a value <= 0 or unparsable keeps 1000), NOT an on/off gate.
//
// PIN class: FREE (POD in, one stdout line out). Callers add clock reads only
// (PIN_ENGINE sites keep their node order); the system_clock read and the print
// happen only above the threshold. Callers print AFTER the wait has ended and
// after the lock they waited on is released.
// ---------------------------------------------------------------------------
#include "opengirl_env.h"  /* [NAME-SCRUB] og_getenv: OPENGIRL_* settings, pre-rename names still read */
#include <chrono>
#include <cstdio>
#include <cstdlib>

inline double engthrWaitThreshMs() {
    static const double thresh = [] {
        const char* e = og_getenv("OPENGIRL_ENGTHR_WAIT_MS");
        const double v = e ? std::atof(e) : 0.0;
        return v > 0.0 ? v : 1000.0;
    }();
    return thresh;
}

inline double engthrMsSince(std::chrono::steady_clock::time_point t0) {
    return std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - t0).count();
}

// tEnd = steady_clock time the wait ended; default (epoch 0) = "now". It only
// shifts endEpochMs back by the time between the wait's end and this call.
inline void engthrWaitNote(const char* wait, const char* site, double ms, long long frame = -1,
                           std::chrono::steady_clock::time_point tEnd = {}) {
    if (!(ms > engthrWaitThreshMs())) return;
    const auto sNow = std::chrono::steady_clock::now();
    const auto sysNow = std::chrono::system_clock::now();
    std::chrono::steady_clock::duration lag{0};
    if (tEnd.time_since_epoch().count() != 0 && tEnd <= sNow) lag = sNow - tEnd;
    const long long endEpochMs = static_cast<long long>(
        std::chrono::duration_cast<std::chrono::milliseconds>(sysNow.time_since_epoch()).count() -
        std::chrono::duration_cast<std::chrono::milliseconds>(lag).count());
    if (!wait) wait = "unknown";
    if (!site) site = "unknown";
    if (frame < 0)
        std::fprintf(stdout, "[ENGTHR-WAIT] wait=%s site=%s ms=%.2f frame=- endEpochMs=%lld\n",
                     wait, site, ms, endEpochMs);
    else
        std::fprintf(stdout, "[ENGTHR-WAIT] wait=%s site=%s ms=%.2f frame=%lld endEpochMs=%lld\n",
                     wait, site, ms, frame, endEpochMs);
    std::fflush(stdout);
}
