#include "crash_address_classifier.h"

#include <cstddef>
#include <cstdint>
#include <cstdio>

namespace {

struct InjectedCase {
    const char *name;
    std::uint64_t address;
    std::uint64_t heap_lo;
    std::uint64_t heap_hi;
    CrashAddressClass expected;
};

struct PageCase {
    const char *name;
    bool queried;
    std::uint32_t state;
    std::uint64_t access;
    CrashPageBucket expected;
};

struct CrtCase {
    const char *module;
    bool expected;
};

} // namespace

int main()
{
    constexpr std::uint64_t lo = UINT64_C(0x0000001200000000);
    constexpr std::uint64_t hi = UINT64_C(0x0000001240000000);
    constexpr std::uint64_t late = UINT64_C(0x0000001280100000);
    constexpr std::uint64_t refreshed_hi = UINT64_C(0x0000001290000000);
    const InjectedCase cases[] = {
        {"dead-zero-range", lo, 0, 0, CrashAddressClass::Other},
        {"heap-low-inclusive", lo, lo, hi, CrashAddressClass::GhcHeap},
        {"heap-high-minus-one", hi - 1, lo, hi, CrashAddressClass::GhcHeap},
        {"below-heap", lo - 1, lo, hi, CrashAddressClass::Other},
        {"heap-high-exclusive", hi, lo, hi, CrashAddressClass::Other},
        {"engine-lineage", UINT64_C(0x00007ff000001234), lo, hi,
         CrashAddressClass::EngineArenaLineage},
        {"ghc-precedence", UINT64_C(0x00007ff000001234),
         UINT64_C(0x00007ff000000000), UINT64_C(0x00007ff100000000),
         CrashAddressClass::GhcHeap},
        {"reversed-range", lo, hi, lo, CrashAddressClass::Other},
        {"late-allocation-after-refresh", late, lo, refreshed_hi,
         CrashAddressClass::GhcHeap},
    };

    int failed = 0;
    if (classify_crash_address(late, lo, hi) != CrashAddressClass::Other) {
        std::fprintf(stderr,
                     "FAIL late-allocation precondition: startup range already covered it\n");
        failed++;
    }
    for (const InjectedCase &test : cases) {
        const CrashAddressClass actual =
            classify_crash_address(test.address, test.heap_lo, test.heap_hi);
        if (actual != test.expected) {
            std::fprintf(stderr, "FAIL %s: got=%s expected=%s\n", test.name,
                         crash_address_class_name(actual),
                         crash_address_class_name(test.expected));
            failed++;
        }
    }

    if (failed != 0) {
        std::fprintf(stderr, "[CRASH-CLASSIFIER-SELFTEST] failed=%d total=%zu\n",
                     failed, sizeof(cases) / sizeof(cases[0]));
    } else {
        std::printf("[CRASH-CLASSIFIER-SELFTEST] passed=%zu failed=0 injected-only=1\n",
                    sizeof(cases) / sizeof(cases[0]));
    }

    // RESERVE-READ rider: page bucket (state x access) + CRT module match.
    // Its own line, so the line above keeps its exact count.
    const PageCase pages[] = {
        {"f1NEG1-reserve-read", true, kCrashMemReserve, 0, CrashPageBucket::ReserveRead},
        {"reserve-write", true, kCrashMemReserve, 1, CrashPageBucket::ReserveWrite},
        {"reserve-exec", true, kCrashMemReserve, 8, CrashPageBucket::ReserveExec},
        {"free-read", true, kCrashMemFree, 0, CrashPageBucket::FreeRead},
        {"free-write", true, kCrashMemFree, 1, CrashPageBucket::FreeWrite},
        {"commit-read", true, kCrashMemCommit, 0, CrashPageBucket::CommitRead},
        {"commit-exec", true, kCrashMemCommit, 8, CrashPageBucket::CommitExec},
        {"query-fail-wins", false, kCrashMemReserve, 0, CrashPageBucket::QueryFail},
        {"unknown-state", true, 0x4000u, 0, CrashPageBucket::UnknownState},
        {"unknown-access-is-read", true, kCrashMemReserve, 3, CrashPageBucket::ReserveRead},
    };
    const CrtCase crts[] = {
        {"ucrtbase.dll", true},
        {"UCRTBASE.DLL", true},
        {"msvcrt.dll", true},
        {"vcruntime140.dll", true},
        {"ucrt", false},
        {"sl-engine-dll.dll", false},
        {"opengirl.exe", false},
        {"", false},
        {nullptr, false},
    };
    int page_failed = 0;
    for (const PageCase &test : pages) {
        const CrashPageBucket actual =
            classify_crash_page(test.queried, test.state, test.access);
        if (actual != test.expected) {
            std::fprintf(stderr, "FAIL page %s: got=%s expected=%s\n", test.name,
                         crash_page_bucket_name(actual),
                         crash_page_bucket_name(test.expected));
            page_failed++;
        }
    }
    for (const CrtCase &test : crts) {
        if (crash_module_is_crt(test.module) != test.expected) {
            std::fprintf(stderr, "FAIL crt %s: expected=%d\n",
                         test.module ? test.module : "(null)", test.expected ? 1 : 0);
            page_failed++;
        }
    }
    const std::size_t page_total = sizeof(pages) / sizeof(pages[0]) + sizeof(crts) / sizeof(crts[0]);
    if (page_failed != 0) {
        std::fprintf(stderr, "[CRASH-PAGE-BUCKET-SELFTEST] failed=%d total=%zu\n",
                     page_failed, page_total);
    } else {
        std::printf("[CRASH-PAGE-BUCKET-SELFTEST] passed=%zu failed=0 injected-only=1\n",
                    page_total);
    }
    return (failed != 0 || page_failed != 0) ? 1 : 0;
}
