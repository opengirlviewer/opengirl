/* [RTSLOW-IO lane-HPFEED 2026-11-27] see proc_io.h. */
#include "proc_io.h"

#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#ifndef NOMINMAX
#define NOMINMAX
#endif
#include <windows.h>

bool proc_io_snap(ProcIo* out) {
    if (!out) return false;
    IO_COUNTERS c;
    if (!GetProcessIoCounters(GetCurrentProcess(), &c)) {
        *out = ProcIo{0, 0, 0, 0};
        return false;
    }
    out->rdBytes = (uint64_t)c.ReadTransferCount;
    out->wrBytes = (uint64_t)c.WriteTransferCount;
    out->rdOps = (uint64_t)c.ReadOperationCount;
    out->wrOps = (uint64_t)c.WriteOperationCount;
    return true;
}
