#pragma once

#include <cstdint>

enum class CrashAddressClass : std::uint8_t {
    GhcHeap,
    EngineArenaLineage,
    Other
};

/* Pure decision used by the VEH and by the injected-address unit check. GHC
 * wins if ranges ever overlap, matching the original production branch order. */
inline CrashAddressClass classify_crash_address(std::uint64_t fault_addr,
                                                std::uint64_t ghc_heap_lo,
                                                std::uint64_t ghc_heap_hi)
{
    if (ghc_heap_lo != 0 && ghc_heap_hi > ghc_heap_lo &&
        fault_addr >= ghc_heap_lo && fault_addr < ghc_heap_hi) {
        return CrashAddressClass::GhcHeap;
    }
    if (fault_addr >= UINT64_C(0x00007ff000000000)) {
        return CrashAddressClass::EngineArenaLineage;
    }
    return CrashAddressClass::Other;
}

inline const char *crash_address_class_name(CrashAddressClass address_class)
{
    switch (address_class) {
    case CrashAddressClass::GhcHeap:
        return "ghc-heap";
    case CrashAddressClass::EngineArenaLineage:
        return "engine-arena-lineage(0x7ffX)";
    case CrashAddressClass::Other:
        return "other";
    }
    return "other";
}

/* PAGE BUCKET (RESERVE-READ rider, f1NEG1 2026-12-02). The address-only class
 * above cannot tell a read of a reserved-but-uncommitted page from any other
 * fault: f1NEG1 read a RESERVE/PRIVATE page from inside a CRT memcpy and
 * printed class=engine-arena-lineage. The VEH passes the VirtualQuery State it
 * reads (raw Win32 values, so this header stays free of <windows.h>) and
 * ExceptionInformation[0] (0 read, 1 write, 8 exec). */
constexpr std::uint32_t kCrashMemCommit = 0x1000u;   // MEM_COMMIT
constexpr std::uint32_t kCrashMemReserve = 0x2000u;  // MEM_RESERVE
constexpr std::uint32_t kCrashMemFree = 0x10000u;    // MEM_FREE

enum class CrashPageBucket : std::uint8_t {
    QueryFail,
    FreeRead,
    FreeWrite,
    FreeExec,
    ReserveRead,
    ReserveWrite,
    ReserveExec,
    CommitRead,
    CommitWrite,
    CommitExec,
    UnknownState
};

inline CrashPageBucket classify_crash_page(bool queried, std::uint32_t state,
                                           std::uint64_t access_type)
{
    if (!queried) {
        return CrashPageBucket::QueryFail;
    }
    const int access = access_type == 1 ? 1 : (access_type == 8 ? 2 : 0);
    switch (state) {
    case kCrashMemFree:
        return access == 0 ? CrashPageBucket::FreeRead
             : access == 1 ? CrashPageBucket::FreeWrite : CrashPageBucket::FreeExec;
    case kCrashMemReserve:
        return access == 0 ? CrashPageBucket::ReserveRead
             : access == 1 ? CrashPageBucket::ReserveWrite : CrashPageBucket::ReserveExec;
    case kCrashMemCommit:
        return access == 0 ? CrashPageBucket::CommitRead
             : access == 1 ? CrashPageBucket::CommitWrite : CrashPageBucket::CommitExec;
    default:
        return CrashPageBucket::UnknownState;
    }
}

inline const char *crash_page_bucket_name(CrashPageBucket bucket)
{
    switch (bucket) {
    case CrashPageBucket::QueryFail:    return "query-fail";
    case CrashPageBucket::FreeRead:     return "free-read";
    case CrashPageBucket::FreeWrite:    return "free-write";
    case CrashPageBucket::FreeExec:     return "free-exec";
    case CrashPageBucket::ReserveRead:  return "reserve-read";
    case CrashPageBucket::ReserveWrite: return "reserve-write";
    case CrashPageBucket::ReserveExec:  return "reserve-exec";
    case CrashPageBucket::CommitRead:   return "commit-read";
    case CrashPageBucket::CommitWrite:  return "commit-write";
    case CrashPageBucket::CommitExec:   return "commit-exec";
    case CrashPageBucket::UnknownState: return "unknown-state";
    }
    return "unknown-state";
}

/* True when a module name (the PE export-directory name the VEH reads, e.g.
 * "ucrtbase.dll") is a C runtime that hosts memcpy / memmove. When the faulting
 * IP is in one of these, the CALLER frame owns the bad pointer, not the CRT. */
inline bool crash_module_is_crt(const char *name)
{
    if (name == nullptr) {
        return false;
    }
    static const char *const prefixes[] = {"ucrtbase", "msvcrt", "vcruntime"};
    for (const char *prefix : prefixes) {
        const char *n = name;
        const char *q = prefix;
        while (*q != '\0') {
            char c = *n;
            if (c >= 'A' && c <= 'Z') {
                c = static_cast<char>(c - 'A' + 'a');
            }
            if (c != *q) {
                break;
            }
            ++n;
            ++q;
        }
        if (*q == '\0') {
            return true;
        }
    }
    return false;
}
