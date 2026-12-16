#pragma once
/* [RTSLOW-IO lane-HPFEED 2026-11-27] the process's cumulative I/O counters (Win32 GetProcessIoCounters), for the
 * [LADDER-RTSLOW] render-thread slow-frame witness in draw_builder.cpp: how many bytes / operations THIS process read and
 * wrote inside a > 1 s refeed gap (FB1S: do our own writes sit in the stall gaps?). Per the Win32 docs the counts cover all
 * of the process's I/O (file, network, device), counted at the call, not at the disk. Kept in its own TU so draw_builder
 * needs no windows.h (the page_faults pattern) and the selftest links this file alone. Any thread; one syscall; FREE.
 * NAMING (Envy GLANCE 11-0x): these are PROCESS I/O counts at the API (files incl. cached reads / writes, our own log writes
 * to fd 1, pipes, other devices), NEVER "disk bytes". A claim that the DRIVE was busy needs a device-side number. */
#include <cstdint>

struct ProcIo {
    uint64_t rdBytes;   /* ReadTransferCount */
    uint64_t wrBytes;   /* WriteTransferCount */
    uint64_t rdOps;     /* ReadOperationCount */
    uint64_t wrOps;     /* WriteOperationCount */
};

/* Fills *out with the counters since process start. Returns false (and zeroes *out) when the call fails. */
bool proc_io_snap(ProcIo* out);
