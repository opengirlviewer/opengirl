/* skin_kept_list_selftest.cpp — [SKKEPT] item 167: is the kept list what a full rebuild gives, build after build?
 * No viewer, no GPU, no recordings.
 *
 * Runs the class the viewer runs (engine/skin_kept_list.h, skkl::List) over scripted cases with numbers worked out by hand,
 * and over seeded random streams of builds. After EVERY build the list is compared with a REFERENCE written here on its own:
 * append the records of every present avatar, look every record up in the snapshot, stable sort, hash, collect the mesh keys.
 * The reference does not use lo / hi / gen of the snapshot and does not call Traits::fold.
 *
 * Checked on every build: the sequence (key, generation, vb, ib, avatar, the record behind at()); per avatar six digests and
 * all counts; the two touch sets; usable() / seqOk() / icServed(); the list's own counters and the number of records it hashed,
 * against a model (a list that is right only because it builds everything again fails too); `ver`; rebind().
 * The store's map nodes sit on pages of their own and a freed node is unreadable, so a pointer the list kept too long ends the
 * run with FAIL.
 *
 * It must be able to fail. Every break of List::plant has to be seen in the build it was made in, and the compare has to name
 * exactly its avatar; the next build has to be right again. mock1 compares the reference with itself, mock2 never compares,
 * mock3 leaves out the rebind() after an avatar left the store (at() then reads the freed node): each mock must exit 1.
 *
 * Build: clang++ -O2 -std=c++17 -Wall -Wextra -I engine engine/tests/skin_kept_list_selftest.cpp -o klst
 * Run:   klst [scale [seed]] | klst mock1 | klst mock2 | klst mock3          last line PASS / FAIL, exit 0 / 1
 */
#include "skin_kept_list.h"

#include <chrono>
#include <csignal>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <functional>
#include <initializer_list>
#include <iterator>
#include <map>
#include <random>
#include <set>
#include <string>
#include <tuple>
#include <unordered_set>
#include <utility>
#include <vector>
#ifdef _WIN32
#ifndef NOMINMAX
#define NOMINMAX
#endif
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#else
#include <sys/mman.h>
#endif

namespace {

enum Mock { M_NONE, M_SELF, M_NEVER, M_NOREBIND };

const char* g_where = "start";      /* what runs now, for the fault line */

void lastLine(bool pass) { std::printf("SKIN-KEPT-LIST-SELFTEST: %s\n", pass ? "PASS" : "FAIL"); std::fflush(stdout); }

void onFault(int) {
    std::printf("[KLST] FAIL: memory that is not there was read (a store node that was given back?) in %s\n", g_where);
    lastLine(false);
    std::_Exit(1);
}

/* ---- the store: every map node on pages of its own; the pages of a freed node go away, its address is not used again soon ---- */
struct Pages { void* p; size_t n; };
constexpr size_t kHidden = 4096;
Pages  g_hidden[kHidden];
size_t g_hiddenAt = 0;

void* pageTake(size_t n) {
#ifdef _WIN32
    void* p = VirtualAlloc(nullptr, n, MEM_RESERVE | MEM_COMMIT, PAGE_READWRITE);
#else
    void* p = mmap(nullptr, n, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    if (p == MAP_FAILED) p = nullptr;
#endif
    if (!p) { std::printf("[KLST] FAIL: no memory\n"); lastLine(false); std::_Exit(1); }
    return p;
}
void pageDrop(void* p, size_t n) {
    Pages& h = g_hidden[g_hiddenAt++ % kHidden];
#ifdef _WIN32
    if (h.p) VirtualFree(h.p, 0, MEM_RELEASE);
    VirtualFree(p, n, MEM_DECOMMIT);
#else
    if (h.p) munmap(h.p, h.n);
    mprotect(p, n, PROT_NONE);
#endif
    h = Pages{ p, n };
}
template <class T> struct PageAlloc {
    using value_type = T;
    PageAlloc() = default;
    template <class U> PageAlloc(const PageAlloc<U>&) {}
    T*   allocate(size_t n) { return static_cast<T*>(pageTake(n * sizeof(T))); }
    void deallocate(T* p, size_t n) { pageDrop(p, n * sizeof(T)); }
};
template <class T, class U> bool operator==(const PageAlloc<T>&, const PageAlloc<U>&) { return true; }
template <class T, class U> bool operator!=(const PageAlloc<T>&, const PageAlloc<U>&) { return false; }

/* ---- the records, and the hash the list uses ---- */
struct MKey {
    uint64_t a = 0, b = 0;
    bool operator==(const MKey& o) const { return a == o.a && b == o.b; }
    bool operator<(const MKey& o) const { return a != o.a ? a < o.a : b < o.b; }
};
struct MHash { size_t operator()(const MKey& k) const { return (size_t)((k.a * 0x9E3779B97F4A7C15ull) ^ k.b); } };

struct Rec {
    uint32_t avatarLID = 0, meshIdBase = 0;
    uint64_t vb = 0, ib = 0, material = 0;
    uint32_t layer = 0, removeRange = 0;      /* removeRange != 0 = a body record */
    uint8_t  visible = 0, icMark = 0;
    MKey     mesh;
};

constexpr uint64_t kBasis = 0x243F6A8885A308D3ull, kSalt = 0x13198A2E03707344ull, kMul = 0x9E3779B97F4A7C15ull;
uint64_t g_hashed = 0;      /* records the list has hashed */

struct Traits {
    using StoreRec = Rec;
    using MeshKey  = MKey;
    using MeshHash = MHash;
    static uint32_t av(const Rec& r) { return r.avatarLID; }
    static uint32_t meshIdBase(const Rec& r) { return r.meshIdBase; }
    static uint64_t vb(const Rec& r) { return r.vb; }
    static uint64_t ib(const Rec& r) { return r.ib; }
    static const MKey& meshKey(const Rec& r) { return r.mesh; }
    static void fold(const Rec& r, skkl::Digest& o) {
        ++g_hashed;
        uint64_t all = kBasis, geo = kBasis, mat = kBasis, vis = kBasis, meta = kBasis;
        auto mix = [](uint64_t& h, uint64_t v) { h = (h + (v ^ kSalt)) * kMul; };
        mix(all, r.vb); mix(all, r.ib); mix(geo, r.vb); mix(geo, r.ib);
        mix(all, r.material); mix(mat, r.material);
        mix(all, r.visible); mix(vis, r.visible);
        mix(all, r.layer); mix(all, r.meshIdBase); mix(meta, r.layer); mix(meta, r.meshIdBase);
        o.d[skkl::D_FULL] ^= all | 1u; o.d[skkl::D_GEO] ^= geo | 1u; o.d[skkl::D_MAT] ^= mat | 1u;
        o.d[skkl::D_VIS] ^= vis | 1u;  o.d[skkl::D_META] ^= meta | 1u;
        if (r.removeRange) { o.d[skkl::D_BODY] ^= all | 1u; ++o.bodyN; if (r.meshIdBase >= 0xFF000000u) ++o.filtDrop; }
        else if (r.meshIdBase < 0xFF000000u) ++o.filtEl;
        if (r.icMark) ++o.icN;
    }
};
using KList = skkl::List<Traits>;
using Store = std::unordered_map<uint32_t, std::vector<Rec>, std::hash<uint32_t>, std::equal_to<uint32_t>,
                                 PageAlloc<std::pair<const uint32_t, std::vector<Rec>>>>;

/* Everything a build reads. */
struct World {
    Store store;                                     /* avatar -> its records */
    std::unordered_map<uint32_t, uint8_t>  avs;      /* this build: avatar -> non-zero = rebuilt by it */
    std::unordered_set<uint32_t>           state;    /* avatars with a skin state */
    std::unordered_map<uint32_t, uint64_t> gens;     /* avatar -> retention generation */
    std::unordered_map<uint32_t, uint32_t> idx;      /* the nearby snapshot: localId -> index */
    uint32_t count = 0;
    uint64_t snapGen = 0, genCtr = 0, build = 0;

    skkl::Snap snap() const {
        skkl::Snap s;
        s.idx = &idx; s.count = count; s.gen = snapGen; s.lo = 0xFFFFFFFFu; s.hi = 0u;
        for (const auto& kv : idx)
            if (kv.first < (1u << 24)) { s.lo = std::min(s.lo, kv.first); s.hi = std::max(s.hi, kv.first); }
        return s;
    }
};

/* ---- one side of the compare: what a build's output is ---- */
struct Ent { uint64_t key, gen, vb, ib; uint32_t av; const Rec* rec; };
struct AvOut {
    uint64_t d[skkl::D_N] = {}, gen = 0;
    uint32_t n = 0, bodyN = 0, icN = 0, drop = 0, el = 0;
    std::vector<MKey> mk;                            /* sorted */
    std::vector<uint64_t> keys;                      /* reference only: the key of every record, in record order */
};
struct InStore { uint32_t n = 0; std::vector<MKey> mk; };
struct Side {
    std::vector<Ent> seq;
    std::map<uint32_t, AvOut>   av;                  /* the avatars in the output */
    std::map<uint32_t, InStore> stored;              /* every avatar with records and a skin state */
    std::vector<MKey> servedSet, storedSet;          /* the two touch sets, sorted; a key that is in twice stays in twice */
    uint32_t ic = 0;
    bool seqOk = true, usable = false, twice = false;
    /* reference only, for the coverage */
    bool tie = false, prefix = false;
    uint32_t cut = 0;                                /* records whose stored index is not below the snapshot count */
    std::map<uint32_t, uint32_t> matched;            /* object id of a served record -> its snapshot index */
};

/* ---- the reference ---- */
/* The fold above in closed form: basis * m^n + sum of (word ^ salt) * m^(n - i), last word first. */
uint64_t refHash(std::initializer_list<uint64_t> w) {
    uint64_t sum = 0, power = 1;
    for (const uint64_t* q = w.end(); q != w.begin();) { --q; power *= kMul; sum += (*q ^ kSalt) * power; }
    return (sum + kBasis * power) | 1ull;
}
void refAdd(const Rec& r, AvOut& a) {
    const uint64_t vis = r.visible, layer = r.layer, id = r.meshIdBase;
    const uint64_t whole = refHash({ r.vb, r.ib, r.material, vis, layer, id });
    a.d[skkl::D_FULL] ^= whole;
    a.d[skkl::D_GEO]  ^= refHash({ r.vb, r.ib });
    a.d[skkl::D_MAT]  ^= refHash({ r.material });
    a.d[skkl::D_VIS]  ^= refHash({ vis });
    a.d[skkl::D_META] ^= refHash({ layer, id });
    if (r.removeRange != 0) { a.d[skkl::D_BODY] ^= whole; ++a.bodyN; }
    if (r.removeRange != 0 && id >= 0xFF000000ull) ++a.drop;
    if (r.removeRange == 0 && id < 0xFF000000ull) ++a.el;
    if (r.icMark != 0) ++a.icN;
    ++a.n;
}
Side reference(const World& w) {
    Side o;
    std::set<MKey> served, stored;
    for (const auto& kv : w.store) {
        if (kv.second.empty() || !w.state.count(kv.first)) continue;
        std::set<MKey> own;
        for (const Rec& r : kv.second) own.insert(r.mesh);
        stored.insert(own.begin(), own.end());
        InStore& s = o.stored[kv.first];
        s.n = (uint32_t)kv.second.size();
        s.mk.assign(own.begin(), own.end());
    }
    for (const auto& kv : w.avs) {
        const uint32_t av = kv.first;
        const auto it = w.store.find(av);
        if (it == w.store.end() || it->second.empty() || !w.state.count(av)) continue;
        AvOut& a = o.av[av];
        const auto g = w.gens.find(av);
        a.gen = g == w.gens.end() ? 0 : g->second;
        a.mk = o.stored.at(av).mk;
        served.insert(a.mk.begin(), a.mk.end());
        for (const Rec& r : it->second) {
            uint64_t index = 0xFFFFFFFFull;
            const auto s = w.idx.find(r.meshIdBase >> 8);
            if (s != w.idx.end()) {
                if (s->second < w.count) { index = s->second; o.matched[r.meshIdBase >> 8] = s->second; }
                else ++o.cut;
            }
            const uint64_t key = (index << 32) | r.meshIdBase;
            o.seq.push_back(Ent{ key, a.gen, r.vb, r.ib, av, &r });
            a.keys.push_back(key);
            refAdd(r, a);
        }
        o.ic += a.icN;
    }
    std::stable_sort(o.seq.begin(), o.seq.end(), [](const Ent& x, const Ent& y) { return x.key < y.key; });
    for (size_t i = 0; i < o.seq.size(); ++i) {
        if (i > 0 && o.seq[i].key == o.seq[i - 1].key) o.tie = true;
        if (o.seq[i].rec->meshIdBase == 0xFF000000u + o.seq[i].av * 4u) o.prefix = true;
    }
    o.seqOk = !o.tie && !o.prefix;
    o.usable = o.seqOk && !o.seq.empty();
    o.servedSet.assign(served.begin(), served.end());
    o.storedSet.assign(stored.begin(), stored.end());
    return o;
}

/* ---- the list, in the same form ---- */
std::vector<MKey> sorted(std::vector<MKey> v) { std::sort(v.begin(), v.end()); return v; }
Side listSide(const KList& L) {
    Side o;
    o.seq.reserve(L.size());
    for (size_t k = 0; k < L.size(); ++k) {
        const l1sk::VEnt& e = L.ent[k];
        o.seq.push_back(Ent{ e.key, e.gen, e.vb, e.ib, e.av, L.at(k) });
    }
    L.forServed([&](const KList::Slot& s) {
        AvOut a;
        std::memcpy(a.d, s.dig.d, sizeof a.d);
        a.gen = s.gen; a.n = s.n; a.bodyN = s.dig.bodyN; a.icN = s.dig.icN; a.drop = s.dig.filtDrop; a.el = s.dig.filtEl;
        a.mk = sorted(s.mk);
        if (!o.av.emplace(s.av, std::move(a)).second) o.twice = true;
    });
    for (const KList::Slot& s : L.slots) if (s.used) {
        InStore x; x.n = s.n; x.mk = sorted(s.mk);
        if (!o.stored.emplace(s.av, std::move(x)).second) o.twice = true;
    }
    o.servedSet = sorted(L.servedKeys.v);
    o.storedSet = sorted(L.storeKeys.v);
    o.ic = L.icServed(); o.seqOk = L.seqOk(); o.usable = L.usable();
    return o;
}

/* ---- the compare: what differs, and which avatars it names ---- */
struct Diff {
    uint64_t n = 0;
    std::string first;
    std::set<uint32_t> named;
    void add(const std::string& what) { if (!n++) first = what; }
    void name(uint32_t av, const std::string& what) { named.insert(av); add("avatar " + std::to_string(av) + ": " + what); }
};
const char* entDiff(const Ent& a, const Ent& b) {
    return a.av != b.av ? "avatar of an entry" : a.key != b.key ? "key" : a.gen != b.gen ? "generation of an entry"
         : a.vb != b.vb ? "vb" : a.ib != b.ib ? "ib" : a.rec != b.rec ? "record behind at()" : nullptr;
}
const char* avDiff(const AvOut& a, const AvOut& b) {
    return a.n != b.n ? "record count" : std::memcmp(a.d, b.d, sizeof a.d) ? "digest" : a.bodyN != b.bodyN ? "body count"
         : a.icN != b.icN ? "mark count" : (a.drop != b.drop || a.el != b.el) ? "filter count" : a.gen != b.gen ? "generation"
         : !(a.mk == b.mk) ? "mesh keys" : nullptr;
}
bool holds(const std::vector<MKey>& v, const MKey& k) { return std::binary_search(v.begin(), v.end(), k); }
template <class Users> void nameUsers(const Users& u, const MKey& k, const std::string& what, Diff& d) {
    bool any = false;
    for (const auto& kv : u) if (holds(kv.second.mk, k)) { d.name(kv.first, what); any = true; }
    if (!any) d.add(what + " of no avatar");
}
template <class Users> void setDiff(const std::vector<MKey>& list, const std::vector<MKey>& ref, const Users& lu, const Users& ru,
                                    const std::string& what, Diff& d) {
    for (const MKey& k : ref) if (!holds(list, k)) nameUsers(ru, k, what + ": a mesh key is missing", d);
    for (size_t i = 0; i < list.size(); ++i) {
        if (i > 0 && list[i] == list[i - 1]) d.add(what + ": a mesh key is in twice");
        if (!holds(ref, list[i])) nameUsers(lu, list[i], what + ": a mesh key too many", d);
    }
}
void compareSides(const Side& a, const Side& b, Diff& d) {      /* a = the list, b = the reference */
    std::vector<Ent> x = a.seq, y = b.seq;
    for (size_t i = 1; i < x.size(); ++i) if (x[i].key < x[i - 1].key) { d.add("the list is not in key order"); break; }
    if (!a.seqOk || !b.seqOk)      /* a tie: the list is not usable() and promises no order inside equal keys */
        for (std::vector<Ent>* v : { &x, &y })
            std::sort(v->begin(), v->end(), [](const Ent& p, const Ent& q) {
                return std::make_tuple(p.key, p.av, (uintptr_t)p.rec) < std::make_tuple(q.key, q.av, (uintptr_t)q.rec); });
    std::map<uint32_t, std::pair<std::vector<const Ent*>, std::vector<const Ent*>>> own;
    for (const Ent& e : x) own[e.av].first.push_back(&e);
    for (const Ent& e : y) own[e.av].second.push_back(&e);
    for (const auto& kv : own) {
        const auto& p = kv.second.first;
        const auto& q = kv.second.second;
        if (p.size() != q.size()) { d.name(kv.first, "entries " + std::to_string(p.size()) + ", must be " + std::to_string(q.size())); continue; }
        for (size_t i = 0; i < p.size(); ++i)
            if (const char* what = entDiff(*p[i], *q[i])) { d.name(kv.first, what); break; }
    }
    for (const auto& kv : b.av) {
        const auto it = a.av.find(kv.first);
        if (it == a.av.end()) d.name(kv.first, "is not in the list");
        else if (const char* what = avDiff(it->second, kv.second)) d.name(kv.first, what);
    }
    for (const auto& kv : a.av) if (!b.av.count(kv.first)) d.name(kv.first, "must not be in the list");
    for (const auto& kv : b.stored) {
        const auto it = a.stored.find(kv.first);
        if (it == a.stored.end()) d.name(kv.first, "is in the store, the list has no slot for it");
        else if (it->second.n != kv.second.n || !(it->second.mk == kv.second.mk)) d.name(kv.first, "its slot is not what the store has");
    }
    for (const auto& kv : a.stored) if (!b.stored.count(kv.first)) d.name(kv.first, "has a slot and nothing in the store");
    setDiff(a.servedSet, b.servedSet, a.av, b.av, "touch set served", d);
    setDiff(a.storedSet, b.storedSet, a.stored, b.stored, "touch set store", d);
    /* the order between avatars: everybody who is not named already has to stand at the same place */
    std::vector<const Ent*> p, q;
    for (const Ent& e : x) if (!d.named.count(e.av)) p.push_back(&e);
    for (const Ent& e : y) if (!d.named.count(e.av)) q.push_back(&e);
    if (p.size() != q.size()) d.add("length");
    else for (size_t i = 0; i < p.size(); ++i) if (entDiff(*p[i], *q[i])) { d.add("order at " + std::to_string(i)); break; }
    if (a.twice) d.add("an avatar has two slots");
    if (a.ic != b.ic) d.add("icServed() " + std::to_string(a.ic) + ", must be " + std::to_string(b.ic));
    if (a.seqOk != b.seqOk) d.add(std::string("seqOk() must be ") + (b.seqOk ? "true" : "false"));
    if (a.usable != b.usable) d.add(std::string("usable() must be ") + (b.usable ? "true" : "false"));
}

/* ---- totals ---- */
enum Cov { C_QUIET, C_ONE, C_MANYIN, C_MANYOUT, C_BACK, C_GROW, C_SHRINK, C_ZERO, C_LOST, C_REGAINED, C_REUSE, C_TP, C_ABANDON, C_INLINE,
           C_WOVEN, C_TIE, C_TIEGONE, C_PREFIX, C_PREFIXGONE, C_PREFIXOTHER, C_SA, C_SB, C_SC, C_SD, C_SE, C_SF, C_SG,
           C_MNEW, C_MSTAY, C_MGONE, C_MLEFT, C_MBACK, C_BENIGN, C_SILENT, C_ERASED, C_N };
const char* const kCov[C_N] = {
    "quiet", "one", "many-in", "many-out", "back-unchanged", "grow", "shrink", "zero", "state-lost", "state-back", "lid-reuse",
    "teleport", "abandoned", "inline", "interleaved", "tie", "tie-gone", "prefix", "prefix-gone", "prefix-of-other",
    "a", "b", "c", "d", "e", "f", "g", "mark-new", "mark-stays", "mark-gone", "mark-left", "mark-back", "benign-dirty",
    "silent-count", "erased+rebind" };
const char* const kPlant[skkl::P_KINDS] = { "none", "stale-avatar", "keep-left", "miss-entered", "stale-digest", "stale-meshkeys",
                                            "keep-old-key" };

struct Small { uint64_t build = 0, seed = 0, index = 0; int cls = 0, avatars = 0; std::string what; };
struct Totals {
    uint64_t builds = 0, updates = 0, due = 0, compares = 0, fails = 0, ties = 0, marks = 0;
    skkl::Stats st;                                  /* the counters of all lists, added up */
    uint64_t planted[skkl::P_KINDS] = {}, caught[skkl::P_KINDS] = {}, named[skkl::P_KINDS] = {}, healed[skkl::P_KINDS] = {};
    uint64_t cov[C_N] = {};
    std::map<std::string, Small> small;              /* per kind of failure: the smallest stream that shows it */
    int lines = 0;
};

void compareBuild(const KList& L, const Side& ref, Mock mock, Totals& t, Diff& d) {
    if (mock == M_NEVER) return;                     /* mock2 */
    ++t.compares;
    if (mock == M_SELF) compareSides(ref, ref, d);   /* mock1 */
    else compareSides(listSide(L), ref, d);
}

/* ---- one list and its world: runs a build, compares, checks the counters ---- */
struct Harness {
    World  w;
    KList  L;
    Totals& t;
    const Mock mock;
    std::string name;
    Small  id;                                       /* streams only: which one this is */
    Side   prev;                                     /* the last finished build, as the reference had it */
    skkl::Snap prevSnap;
    bool   valid = false, broken = false;            /* the list is valid / its last update was planted */
    int    lastPlant = 0;
    uint32_t why = skkl::W_FIRST;
    std::set<uint32_t> lost;                         /* avatars that lost their skin state while they were served */
    bool   dead = false;                            /* list and reference differ: this stream says nothing more */
    skkl::Stats s0; uint64_t hashed0 = 0, ver0 = 0;  /* before the last update */

    Harness(Totals& tt, Mock m, std::string n) : t(tt), mock(m), name(std::move(n)) {}
    ~Harness() {
        t.st.updates += L.st.updates; t.st.full += L.st.full; t.st.unchanged += L.st.unchanged; t.st.rebuilt += L.st.rebuilt;
        t.st.entered += L.st.entered; t.st.left += L.st.left; t.st.freed += L.st.freed; t.st.refills += L.st.refills;
        t.st.candidates += L.st.candidates; t.st.moved += L.st.moved;
    }
    uint64_t now(uint64_t skkl::Stats::* m) const { return L.st.*m - s0.*m; }

    void fail(const std::string& kind, const std::string& what, bool stop = true) {
        ++t.fails;
        if (stop) dead = true;
        if (mock == M_NONE && t.lines < 5) {
            ++t.lines;
            std::printf("[KLST] FAIL %s, build %llu: %s\n", name.c_str(), (unsigned long long)w.build, what.c_str());
        }
        if (id.avatars == 0) return;                 /* a scripted case names itself */
        Small mine = id;
        mine.build = w.build; mine.what = what;
        const auto it = t.small.find(kind);
        if (it == t.small.end() || std::make_tuple(mine.build, mine.avatars) < std::make_tuple(it->second.build, it->second.avatars))
            t.small[kind] = mine;
    }
    void invalidate(uint32_t reason) {
        L.invalidate(reason);
        if (valid) { valid = false; why = reason; }
        if (L.valid() || L.usable()) fail("invalidate", "valid() or usable() after invalidate()");
    }

    /* A finished build: the store is final. Then what the viewer does after it: the prune, and the hand-over's rebind(). */
    void finish(int want, bool touchAll) {
        ++w.build; ++t.builds; ++t.updates; ++t.due;
        for (const auto& kv : w.avs) if (kv.second) w.gens[kv.first] = ++w.genCtr;
        const bool full = !valid || broken;
        const uint32_t reason = valid ? (uint32_t)skkl::W_PLANT : why;
        const skkl::Snap sn = w.snap();
        const std::vector<l1sk::VEnt> ent0 = L.ent;
        s0 = L.st; hashed0 = g_hashed; ver0 = L.ver;
        L.plant.want = want;
        g_where = "update()";
        L.update(w.build, w.avs, w.store, sn, [this](uint32_t av) { return w.state.count(av) != 0; },
                 [this](uint32_t av) -> uint64_t { const auto g = w.gens.find(av); return g == w.gens.end() ? 0 : g->second; }, touchAll);
        const int done = L.plant.done;
        Side ref = reference(w);
        Diff d;
        g_where = "at() after update()";
        const uint64_t compared = t.compares;
        compareBuild(L, ref, mock, t, d);
        if (!L.valid()) fail("valid", "valid() is false after update()");
        if (done != skkl::P_NONE) {
            const std::string kind = std::string("plant ") + kPlant[done];
            ++t.planted[done];
            if (d.n) ++t.caught[done];
            const bool right = d.named.size() == 1 && *d.named.begin() == L.plant.av;
            if (right) ++t.named[done];
            if (!d.n) fail(kind + " not seen", kind + " on avatar " + std::to_string(L.plant.av) + ": the compare finds no difference", false);
            else if (!right) fail(kind + " names another", kind + " on avatar " + std::to_string(L.plant.av) + ", the compare: " + d.first, false);
            if (full) fail("plant in a full build", kind + " was made in a build that starts from the store");
            if (touchAll && done == skkl::P_STALE_MESHKEYS) fail("plant with touchAll", kind + " was made where the touch set is the whole store");
        } else {
            if (d.n) fail("compare", d.first + (full ? " (full build)" : "") + (d.n > 1 ? " (+" + std::to_string(d.n - 1) + ")" : ""));
            if (broken && !d.n && t.compares > compared) ++t.healed[lastPlant];
            model(full, reason, sn, ent0, ref);
        }
        std::vector<const Rec*> at0 = allAt();
        for (auto it = w.store.begin(); it != w.store.end();) if (w.state.count(it->first)) ++it; else it = w.store.erase(it);
        g_where = "at() after rebind()";
        const size_t bad = L.rebind(w.store);
        if (done == skkl::P_NONE) {
            if (bad != 0) fail("rebind", "rebind() after a finished build says " + std::to_string(bad));
            if (allAt() != at0) fail("rebind", "at() gives other records after rebind()");
        }
        valid = true; broken = done != skkl::P_NONE; lastPlant = done;
        prevSnap = sn;
        prev = std::move(ref);
    }
    std::vector<const Rec*> allAt() const { std::vector<const Rec*> v(L.size()); for (size_t k = 0; k < v.size(); ++k) v[k] = L.at(k); return v; }

    /* What the update had to do and nothing more: worked out from the build before, the store and the snapshot. */
    void model(bool full, uint32_t reason, const skkl::Snap& sn, const std::vector<l1sk::VEnt>& ent0, const Side& ref) {
        uint64_t entered = 0, rebuilt = 0, left = 0, freed = 0, cand = 0, moved = 0, fresh = 0, hashed = 0, unknown = 0;
        uint64_t dirtyN = 0, keptRecs = 0, edge = 0, outside = 0;
        const bool refill = !full && sn.gen != prevSnap.gen;
        const auto in = [](const skkl::Snap& s, uint32_t lid) { return lid >= s.lo && lid <= s.hi; };
        uint64_t* const c = t.cov;
        for (const auto& kv : w.avs) if (kv.second) ++dirtyN;
        for (const auto& kv : ref.av) {
            const AvOut& a = kv.second;
            const bool dirty = w.avs.at(kv.first) != 0;
            const auto was = full ? prev.av.end() : prev.av.find(kv.first);
            const auto had = full ? prev.stored.end() : prev.stored.find(kv.first);
            const bool served = was != prev.av.end(), known = had != prev.stored.end();
            const bool read = dirty || !known || had->second.n != a.n;
            for (const uint64_t k : a.keys) if (!in(sn, (uint32_t)k >> 8)) ++outside;
            if (lost.erase(kv.first)) ++c[C_REGAINED];
            if (read) hashed += a.n;
            if (read && !dirty && !full) ++unknown;
            if (!served) {
                ++entered; fresh += a.n;
                if (known && !read) { ++c[C_BACK]; if (a.icN) ++c[C_MBACK]; }
                continue;
            }
            const AvOut& b = was->second;
            if (read) {
                ++rebuilt; fresh += a.n;
                if (a.n > b.n) ++c[C_GROW];
                if (a.n < b.n) ++c[C_SHRINK];
                if (a.icN && !b.icN) ++c[C_MNEW];
                if (!a.icN && b.icN) ++c[C_MGONE];
                std::set<uint32_t> ids;
                bool shared = false;
                for (const uint64_t k : b.keys) ids.insert((uint32_t)k);
                for (const uint64_t k : a.keys) shared = shared || ids.count((uint32_t)k);
                if (!shared) ++c[C_REUSE];
                if (a.n == b.n && !std::memcmp(a.d, b.d, sizeof a.d) && a.mk == b.mk && a.icN == b.icN && a.bodyN == b.bodyN) ++c[C_BENIGN];
                continue;
            }
            keptRecs += a.n;
            if (a.icN) ++c[C_MSTAY];
            for (uint32_t i = 0; refill && i < a.n; ++i) {
                const uint32_t lid = (uint32_t)a.keys[i] >> 8;
                if (in(prevSnap, lid) != in(sn, lid)) ++edge;
                if (!in(prevSnap, lid) && !in(sn, lid)) continue;
                ++cand;
                if (a.keys[i] != b.keys[i]) { ++moved; ++fresh; }
            }
        }
        for (const auto& kv : ref.stored) if (!ref.av.count(kv.first)) {      /* waits in the store */
            const auto had = prev.stored.find(kv.first);
            const bool changed = !full && had != prev.stored.end() && had->second.n != kv.second.n;
            if (full || changed) hashed += kv.second.n;
            if (changed) ++unknown;
        }
        if (!full) for (const auto& kv : prev.av) if (!ref.av.count(kv.first)) {
            ++left;
            if (kv.second.icN) ++c[C_MLEFT];
            const auto s = w.store.find(kv.first);
            const bool has = s != w.store.end() && !s->second.empty(), state = w.state.count(kv.first) != 0;
            const auto cur = w.avs.find(kv.first);
            if (has && !state) { ++c[C_LOST]; lost.insert(kv.first); }
            if (!has && state && cur != w.avs.end() && cur->second) ++c[C_ZERO];
        }
        if (!full) for (const auto& kv : prev.stored) if (!ref.stored.count(kv.first)) ++freed;
        const bool same = !full && !left && !rebuilt && !fresh;
        uint64_t whys = 0;
        for (int i = 0; i < (int)skkl::W_N; ++i) whys += L.st.why[i] - s0.why[i];
        const struct { const char* what; uint64_t got, must; } row[] = {
            { "updates", now(&skkl::Stats::updates), 1 }, { "full", now(&skkl::Stats::full), full },
            { "why", L.st.why[reason] - s0.why[reason], full }, { "why (all)", whys, full },
            { "unchanged", now(&skkl::Stats::unchanged), same },
            { "entered", now(&skkl::Stats::entered), entered }, { "rebuilt", now(&skkl::Stats::rebuilt), rebuilt },
            { "left", now(&skkl::Stats::left), left }, { "freed", now(&skkl::Stats::freed), freed },
            { "refills", now(&skkl::Stats::refills), refill }, { "candidates", now(&skkl::Stats::candidates), cand },
            { "moved", now(&skkl::Stats::moved), moved }, { "freshRecs", now(&skkl::Stats::freshRecs), fresh },
            { "unknownClean", now(&skkl::Stats::unknownClean), unknown }, { "records hashed", g_hashed - hashed0, hashed } };
        for (const auto& r : row) if (r.got != r.must) {
            const std::string what = std::string("counter ") + r.what;
            fail(what, what + " = " + std::to_string(r.got) + ", must be " + std::to_string(r.must));
        }
        const auto eq = [](const l1sk::VEnt& x, const l1sk::VEnt& y) {
            return x.key == y.key && x.gen == y.gen && x.vb == y.vb && x.ib == y.ib && x.av == y.av; };
        const bool sameEnt = ent0.size() == L.ent.size() && std::equal(ent0.begin(), ent0.end(), L.ent.begin(), eq);
        if (L.ver == ver0 && !sameEnt) fail("ver", "the entries changed and ver did not");
        if (L.ver != ver0 && same) fail("ver", "ver changed in a build that changed nothing");

        t.ties += ref.tie; t.marks += ref.ic != 0;
        if (unknown) ++c[C_SILENT];
        if (full && reason == skkl::W_TPCLEAR) ++c[C_TP];
        if (full && reason == skkl::W_ABANDON) ++c[C_ABANDON];
        if (full && reason == skkl::W_INLINE) ++c[C_INLINE];
        if (!full && !refill && !dirtyN && !entered && !left && keptRecs) ++c[C_QUIET];
        if (!full && !refill && dirtyN == 1 && rebuilt == 1 && !entered && !left && keptRecs) ++c[C_ONE];
        if (!full && entered >= 3) ++c[C_MANYIN];
        if (left >= 3) ++c[C_MANYOUT];
        std::set<uint32_t> seen;
        bool woven = false, others = false;
        for (size_t i = 0; i < ref.seq.size(); ++i) {
            const Ent& e = ref.seq[i];
            if (!seen.insert(e.av).second && ref.seq[i - 1].av != e.av) woven = true;
            if (e.rec->meshIdBase >= 0xFF000000u)
                for (const auto& kv : ref.av) if (kv.first != e.av && e.rec->meshIdBase == 0xFF000000u + kv.first * 4u) others = true;
        }
        if (woven) ++c[C_WOVEN];
        if (ref.tie) ++c[C_TIE];
        if (ref.prefix) ++c[C_PREFIX];
        if (others && ref.seqOk) ++c[C_PREFIXOTHER];
        if (!full && prev.tie && ref.seqOk) ++c[C_TIEGONE];
        if (!full && prev.prefix && ref.seqOk) ++c[C_PREFIXGONE];
        if (ref.cut) ++c[C_SF];
        if (!refill || !keptRecs) return;
        const bool range = sn.lo <= sn.hi;
        if (!range) ++c[C_SA];
        if (range && ref.matched.empty() && outside) ++c[C_SB];
        if (range && ref.matched.empty() && !outside && cand == keptRecs && !moved) ++c[C_SC];
        bool sameIds = ref.matched.size() == 3 && prev.matched.size() == 3;
        for (const auto& kv : ref.matched) sameIds = sameIds && prev.matched.count(kv.first);
        if (sameIds && moved) ++c[C_SD];
        if (edge) ++c[C_SE];
        if (entered && left && rebuilt) ++c[C_SG];
    }

    /* After a build something happens to one served avatar in the store behind the list's back: it goes (GONE), it goes and comes
     * back at another address (AGAIN), it loses its last record (SHORT), its last record becomes another one (OTHER). */
    enum How { GONE, AGAIN, SHORT, OTHER };
    void disturb(uint32_t av, How how) {
        const std::vector<Rec> copy = w.store.at(av);
        const Rec* const lastRec = &w.store.at(av).back();
        const std::vector<const Rec*> at0 = allAt();
        const bool erased = how == GONE || how == AGAIN;
        if (erased) { w.store.erase(av); ++t.cov[C_ERASED]; }
        else if (how == SHORT) w.store.at(av).pop_back();
        else w.store.at(av).back().meshIdBase += 256u;
        g_where = "at() after one served avatar left the store";
        if (mock != M_NOREBIND) {                    /* mock3 goes on with the pointers of the build */
            const size_t bad = L.rebind(w.store), must = how == OTHER ? 0 : 1;
            if (bad != must) fail("rebind", "rebind() says " + std::to_string(bad) + " avatars, must be " + std::to_string(must));
        }
        const std::vector<const Rec*> at1 = allAt();
        for (size_t k = 0; k < at1.size(); ++k) {
            const bool gone = erased ? L.ent[k].av == av : at0[k] == lastRec;
            if (at1[k] == (gone ? nullptr : at0[k])) continue;
            fail("rebind", gone ? "at() gives a record the store does not have" : "at() gives another record for an untouched avatar");
            break;
        }
        if (how == GONE) return;                     /* the next build finds it gone */
        w.store[av] = copy;
        if (L.rebind(w.store) != 0) fail("rebind", "rebind() after the avatar came back is not 0");
        Diff d;
        ++t.due;
        compareBuild(L, reference(w), mock, t, d);
        if (d.n) fail("rebind", "after the avatar came back: " + d.first);
    }
};

/* ---- scripted cases: the numbers are worked out by hand, not by the model ---- */
struct Script : Harness {
    uint64_t tag = 0;
    Script(Totals& tt, Mock m, const char* n) : Harness(tt, m, std::string("case '") + n + "'") {}
    Rec rec(uint32_t av, uint32_t id) { Rec r; r.avatarLID = av; r.meshIdBase = id; r.vb = ++tag; r.ib = ++tag; r.mesh = MKey{ id, av }; return r; }
    void put(uint32_t av, std::initializer_list<uint32_t> objs) {      /* the build assembles av: one record per object id */
        std::vector<Rec>& v = w.store[av];
        v.clear();
        for (const uint32_t o : objs) v.push_back(rec(av, o << 8));
        w.state.insert(av);
    }
    void five() { put(1, { 10, 40 }); put(2, { 20 }); put(3, { 30, 50 }); }
    void snap(std::initializer_list<uint32_t> ids, uint32_t cut = 0xFFFFFFFFu) {
        w.idx.clear();
        uint32_t i = 0;
        for (const uint32_t x : ids) w.idx[x] = i++;
        w.count = std::min(i, cut);
        ++w.snapGen;
    }
    void go(std::initializer_list<uint32_t> clean, std::initializer_list<uint32_t> dirty = {}, int plant = 0) {
        w.avs.clear();
        for (const uint32_t av : clean) w.avs[av] = 0;
        for (const uint32_t av : dirty) w.avs[av] = 1;
        finish(plant, false);
    }
    void must(const char* what, uint64_t got, uint64_t want) {
        if (got != want) fail("scripted", std::string(what) + " = " + std::to_string(got) + ", must be " + std::to_string(want));
    }
    void counts(const char* what, uint64_t skkl::Stats::* m, uint64_t want) { must(what, now(m), want); }
    void order(const std::string& want) {
        std::string s;
        for (const l1sk::VEnt& e : L.ent) s += (s.empty() ? "" : " ") + std::to_string((uint32_t)e.key >> 8);
        if (s != want) fail("scripted", "order '" + s + "', must be '" + want + "'");
    }
};

int scripted(Totals& t, Mock m) {
    using S = skkl::Stats;
    int n = 0;
    { ++n; Script c(t, m, "nothing changes"); c.five(); c.go({}, { 1, 2, 3 });
      c.order("10 20 30 40 50"); c.must("full", c.L.st.full, 1); c.counts("entered", &S::entered, 3); c.must("usable", c.L.usable(), 1);
      c.go({ 1, 2, 3 });
      c.counts("unchanged", &S::unchanged, 1); c.must("records hashed", g_hashed - c.hashed0, 0); c.must("ver steps", c.L.ver - c.ver0, 0); }
    { ++n; Script c(t, m, "one avatar changes"); c.five(); c.go({}, { 1, 2, 3 });
      c.put(2, { 20, 25 }); c.go({ 1, 3 }, { 2 });
      c.order("10 20 25 30 40 50"); c.counts("rebuilt", &S::rebuilt, 1); c.counts("fresh", &S::freshRecs, 2);
      c.must("records hashed", g_hashed - c.hashed0, 2); }
    { ++n; Script c(t, m, "all leave and come back unchanged"); c.five(); c.go({}, { 1, 2, 3 });
      c.go({});
      c.counts("left", &S::left, 3); c.counts("freed", &S::freed, 0); c.must("size", c.L.size(), 0); c.must("usable", c.L.usable(), 0);
      c.must("seqOk", c.L.seqOk(), 1); c.must("store keys", c.L.storeKeys.v.size(), 5); c.must("served keys", c.L.servedKeys.v.size(), 0);
      c.go({ 1, 2, 3 });
      c.counts("entered", &S::entered, 3); c.must("records hashed", g_hashed - c.hashed0, 0); c.order("10 20 30 40 50"); }
    { ++n; Script c(t, m, "the record count goes to 0 and back"); c.five(); c.go({}, { 1, 2, 3 });
      c.put(2, {}); c.go({ 1, 3 }, { 2 }); c.order("10 30 40 50"); c.counts("left", &S::left, 1); c.counts("freed", &S::freed, 1);
      c.go({ 1, 2, 3 }); c.counts("unchanged", &S::unchanged, 1);
      c.put(2, { 20, 21, 22 }); c.go({ 1, 3 }, { 2 }); c.order("10 20 21 22 30 40 50"); c.counts("entered", &S::entered, 1);
      c.put(2, { 21 }); c.go({ 1, 3 }, { 2 }); c.order("10 21 30 40 50"); }
    { ++n; Script c(t, m, "the skin state goes while the avatar is served"); c.five(); c.go({}, { 1, 2, 3 });
      c.w.state.erase(2); c.go({ 1, 2, 3 });
      c.order("10 30 40 50"); c.counts("left", &S::left, 1); c.counts("freed", &S::freed, 1); c.must("in the store", c.w.store.count(2), 0);
      c.put(2, { 21 }); c.go({ 1, 3 }, { 2 }); c.order("10 21 30 40 50"); }
    { ++n; Script c(t, m, "an avatar LID is used again"); c.five(); c.go({}, { 1, 2, 3 });
      c.put(2, { 60, 5 }); c.go({ 1, 3 }, { 2 }); c.order("5 10 30 40 50 60");
      c.w.state.erase(2); c.go({ 1, 3 }); c.order("10 30 40 50");
      c.put(4, { 7 }); c.go({ 1, 3 }, { 4 }); c.put(2, { 8 }); c.go({ 1, 3, 4 }, { 2 }); c.order("7 8 10 30 40 50"); }
    { ++n; Script c(t, m, "teleport clear"); c.five(); c.go({}, { 1, 2, 3 });
      c.w.store.clear(); c.invalidate(skkl::W_TPCLEAR);
      c.put(1, { 9 }); c.go({}, { 1 }); c.order("9");
      c.must("why teleport", c.L.st.why[skkl::W_TPCLEAR], 1); c.must("store keys", c.L.storeKeys.v.size(), 1); }
    { ++n; Script c(t, m, "abandoned build"); c.five(); c.go({}, { 1, 2, 3 });
      c.w.store[2].clear(); c.w.store[3].clear(); c.invalidate(skkl::W_ABANDON); c.invalidate(skkl::W_INLINE);
      c.put(2, { 20 }); c.go({ 1 }, { 2 }); c.order("10 20 40");
      c.must("why abandoned", c.L.st.why[skkl::W_ABANDON], 1); c.must("why inline", c.L.st.why[skkl::W_INLINE], 0);
      c.put(3, { 30, 50 }); c.go({ 1, 2 }, { 3 }); c.order("10 20 30 40 50"); }
    { ++n; Script c(t, m, "inline build in between"); c.five(); c.go({}, { 1, 2, 3 });
      c.put(2, { 22 }); c.w.gens[2] = ++c.w.genCtr; c.invalidate(skkl::W_INLINE);
      c.go({ 1, 3 }); c.order("10 30 40 50"); c.must("store keys", c.L.storeKeys.v.size(), 5);
      c.go({ 1, 2, 3 }); c.order("10 22 30 40 50"); c.must("records hashed", g_hashed - c.hashed0, 0); }
    { ++n; Script c(t, m, "two avatars interleaved"); c.put(1, { 10, 30 }); c.put(2, { 40, 20 }); c.go({}, { 1, 2 }); c.order("10 20 30 40");
      std::string s; for (const l1sk::VEnt& e : c.L.ent) s += std::to_string(e.av);
      if (s != "1212") c.fail("scripted", "avatars " + s + ", must be 1212"); }
    { ++n; Script c(t, m, "equal keys"); c.put(1, { 10 }); c.put(2, { 10, 20 }); c.go({}, { 1, 2 });
      c.must("seqOk", c.L.seqOk(), 0); c.must("usable", c.L.usable(), 0);
      c.go({ 1, 2 }); c.must("seqOk", c.L.seqOk(), 0);
      c.go({ 2 }); c.must("seqOk", c.L.seqOk(), 1); c.must("usable", c.L.usable(), 1);
      c.go({ 1, 2 }); c.must("seqOk", c.L.seqOk(), 0);
      c.put(1, { 11 }); c.go({ 2 }, { 1 }); c.must("seqOk", c.L.seqOk(), 1);
      c.put(2, { 20, 20 }); c.go({ 1 }, { 2 }); c.must("seqOk", c.L.seqOk(), 0); }
    { ++n; Script c(t, m, "the prefix key"); c.put(1, { 10 }); c.put(5, { 20 }); c.w.store[5].push_back(c.rec(5, 0xFF000014u));
      c.go({}, { 1, 5 }); c.must("seqOk", c.L.seqOk(), 0); c.must("usable", c.L.usable(), 0);
      c.put(5, { 20 }); c.w.store[5].push_back(c.rec(5, 0xFF000004u));                      /* the prefix key of avatar 1, not its own */
      c.go({ 1 }, { 5 }); c.must("seqOk with the key of another avatar", c.L.seqOk(), 1);
      const uint32_t big = 0x40000001u;                                                    /* big * 4 = 4 in 32 bits */
      c.put(big, {}); c.w.store[big].push_back(c.rec(big, 0xFF000004u));
      c.go({ 1 }, { big }); c.must("seqOk with a big LID", c.L.seqOk(), 0);
      c.go({ 1 }); c.must("seqOk", c.L.seqOk(), 1); }
    { ++n; Script c(t, m, "snapshot a b c: nothing moves"); c.five(); c.snap({ 0x1000000u + 10u, 0x2000000u }); c.go({}, { 1, 2, 3 });
      c.snap({ 0x1000000u + 20u }); c.go({ 1, 2, 3 }); c.counts("candidates a", &S::candidates, 0); c.counts("unchanged a", &S::unchanged, 1);
      c.snap({ 15, 25 }); c.go({ 1, 2, 3 }); c.counts("candidates b", &S::candidates, 1); c.counts("moved b", &S::moved, 0);
      c.snap({ 1, 0xFFFFFFu }); c.go({ 1, 2, 3 }); c.counts("candidates c", &S::candidates, 5); c.counts("moved c", &S::moved, 0);
      c.snap({ 0xFFFFFFu, 1 }); c.go({ 1, 2, 3 }); c.counts("candidates c again", &S::candidates, 5);
      c.counts("unchanged c", &S::unchanged, 1); c.order("10 20 30 40 50"); }
    { ++n; Script c(t, m, "snapshot d: three records change places"); c.five(); c.snap({ 10, 20, 30 }); c.go({}, { 1, 2, 3 });
      c.order("10 20 30 40 50");
      c.snap({ 30, 20, 10 }); c.go({ 1, 2, 3 }); c.order("30 20 10 40 50");
      c.counts("candidates", &S::candidates, 3); c.counts("moved", &S::moved, 2); c.counts("fresh", &S::freshRecs, 2); }
    { ++n; Script c(t, m, "snapshot e: the upper end moves"); c.five(); c.snap({ 10, 20 }); c.go({}, { 1, 2, 3 });
      c.snap({ 10, 20, 40 }); c.go({ 1, 2, 3 }); c.order("10 20 40 30 50");
      c.counts("candidates", &S::candidates, 4); c.counts("moved", &S::moved, 1);
      c.snap({ 10, 20 }); c.go({ 1, 2, 3 }); c.order("10 20 30 40 50");
      c.counts("candidates", &S::candidates, 4); c.counts("moved", &S::moved, 1); }
    { ++n; Script c(t, m, "snapshot f: the count cuts an index off"); c.five(); c.snap({ 50, 30, 10 }); c.go({}, { 1, 2, 3 });
      c.order("50 30 10 20 40");
      c.snap({ 50, 30, 10 }, 2); c.go({ 1, 2, 3 }); c.order("50 30 10 20 40"); c.counts("moved", &S::moved, 1);
      c.snap({ 50, 30, 10 }, 1); c.go({ 1, 2, 3 }); c.order("50 10 20 30 40"); c.counts("moved", &S::moved, 1); }
    { ++n; Script c(t, m, "snapshot g: with enter, leave and change"); c.five(); c.snap({ 10, 20, 30 }); c.go({}, { 1, 2, 3 });
      c.put(2, { 20, 35 }); c.put(4, { 15 }); c.snap({ 35, 40, 15 }); c.go({ 1 }, { 2, 4 });
      c.order("35 40 15 10 20"); c.counts("entered", &S::entered, 1); c.counts("left", &S::left, 1); c.counts("rebuilt", &S::rebuilt, 1);
      c.counts("moved", &S::moved, 2); c.counts("fresh", &S::freshRecs, 5); }
    { ++n; Script c(t, m, "marks"); c.five(); c.go({}, { 1, 2, 3 });
      c.put(3, { 30, 50 }); c.w.store[3][0].icMark = c.w.store[3][1].icMark = 1; c.go({ 1, 2 }, { 3 });
      c.must("icServed", c.L.icServed(), 2); c.must("usable", c.L.usable(), 1); c.must("seqOk", c.L.seqOk(), 1);
      c.go({ 1, 2, 3 }); c.must("icServed stays", c.L.icServed(), 2);
      c.go({ 1, 2 }); c.must("icServed left", c.L.icServed(), 0); c.must("usable", c.L.usable(), 1);
      c.go({ 1, 2, 3 }); c.must("icServed back", c.L.icServed(), 2);
      c.put(3, { 30, 50 }); c.w.store[3][1].icMark = 1; c.go({ 1, 2 }, { 3 }); c.must("icServed", c.L.icServed(), 1);
      c.put(3, { 30, 50 }); c.go({ 1, 2 }, { 3 }); c.must("icServed gone", c.L.icServed(), 0); c.must("usable", c.L.usable(), 1); }
    { ++n; Script c(t, m, "rebind"); c.five(); c.go({}, { 1, 2, 3 });
      c.disturb(1, Harness::AGAIN); c.go({ 1, 2, 3 }); c.counts("unchanged", &S::unchanged, 1);
      c.disturb(3, Harness::SHORT); c.disturb(1, Harness::OTHER); c.disturb(3, Harness::GONE);
      c.go({ 1, 2, 3 }); c.order("10 20 40"); c.counts("freed", &S::freed, 1);
      c.put(3, { 30 }); c.go({ 1, 2 }, { 3 }); c.go({ 1, 2 }); c.w.store.erase(3);
      c.must("rebind() when a waiting avatar went", c.L.rebind(c.w.store), 0);
      c.w.store.clear(); c.must("rebind() on an empty store", c.L.rebind(c.w.store), 2);
      for (const Rec* r : c.allAt()) c.must("a record behind at()", r != nullptr, 0); }
    { ++n; Script c(t, m, "a build without a snapshot"); skkl::LidMemo memo;
      c.must("key", skkl::canonicalKey(skkl::Snap(), 10u << 8, memo), (0xFFFFFFFFull << 32) | (10u << 8)); }
    { ++n; Script c(t, m, "a record count changes without a rebuild"); c.five(); c.go({}, { 1, 2, 3 }); c.go({ 1, 2 });
      c.w.store[2].push_back(c.rec(2, 25 << 8)); c.w.store[3].push_back(c.rec(3, 35 << 8)); c.go({ 1, 2 });
      c.order("10 20 25 40"); c.counts("unknownClean", &S::unknownClean, 2); c.must("store keys", c.L.storeKeys.v.size(), 7); }
    for (int kind = 1; kind < skkl::P_KINDS; ++kind) {      /* avatar 2 is the only one each break can take */
        ++n; Script c(t, m, kPlant[kind]); c.five(); c.go({}, { 1, 2, 3 });
        if (kind == skkl::P_MISS_ENTERED || kind == skkl::P_STALE_MESHKEYS) { c.go({ 1, 3 }); c.go({ 1, 2, 3 }, {}, kind); }
        else if (kind == skkl::P_KEEP_LEFT) c.go({ 1, 3 }, {}, kind);
        else if (kind == skkl::P_KEEP_OLD_KEY) { c.snap({ 20 }); c.go({ 1, 2, 3 }, {}, kind); }
        else {
            c.go({ 1, 3 }, { 2 }, kind); c.must("a break without a difference", (uint64_t)c.L.plant.done, 0);      /* the same records again */
            c.put(2, { 20 }); c.go({ 1, 3 }, { 2 }, kind);
        }
        c.must("planted", (uint64_t)c.L.plant.done, (uint64_t)kind); c.must("on avatar", c.L.plant.av, 2);
        c.go({ 1, 2, 3 }); c.must("why plant", c.L.st.why[skkl::W_PLANT], 1);
        c.order(kind == skkl::P_KEEP_OLD_KEY ? "20 10 30 40 50" : "10 20 30 40 50");
    }
    { ++n; Script c(t, m, "stale-meshkeys, two avatars with one mesh enter together"); c.go({});
      c.put(1, { 10 }); c.put(2, { 20 }); c.w.store[1][0].mesh = c.w.store[2][0].mesh = MKey{ 7, 7 };
      c.go({}, { 1, 2 }, skkl::P_STALE_MESHKEYS); c.go({ 1, 2 }); }
    return n;
}

/* ---- random streams ---- */
struct Shape { int avatars = 0, recs = 0, builds = 0, objs = 0, meshes = 0, tie = 0, prefix = 0, mark = 0, plant = 0; };

struct Stream : Harness {
    std::mt19937_64 rng;
    Shape s;
    const bool trace;
    std::vector<uint32_t> avatars, objs, snapIds;
    std::set<uint32_t> view;                                 /* the avatars with candidates */
    std::map<uint32_t, std::vector<Rec>> wore;               /* what an avatar had on when its records left the store */
    uint32_t sub = 0;

    uint32_t r(size_t n) { return (uint32_t)(rng() % n); }
    int  in(int lo, int hi) { return lo + (int)r((size_t)(hi - lo + 1)); }
    bool p(int percent) { return in(0, 99) < percent; }
    template <class C> typename C::value_type pick(const C& c) { auto it = c.begin(); std::advance(it, r(c.size())); return *it; }
    template <class T> void shuffle(std::vector<T>& v) { for (size_t i = v.size(); i > 1; --i) std::swap(v[i - 1], v[r(i)]); }

    Stream(Totals& tt, Mock m, uint64_t seed, int cls, uint64_t index, bool tr)
        : Harness(tt, m, "stream " + std::to_string(cls) + "/" + std::to_string(index)),
          rng(seed * 1000003ull + (uint64_t)cls * 7919ull + index * 104729ull), trace(tr) {
        s.avatars = cls == 0 ? in(2, 3) : cls == 1 ? in(3, 9) : in(10, 28);
        s.recs    = cls == 0 ? in(1, 2) : cls == 1 ? in(1, 6) : in(2, 14);
        s.builds  = cls == 0 ? in(3, 7) : cls == 1 ? in(8, 24) : in(30, 70);
        s.objs    = cls == 0 ? in(3, 5) : cls == 1 ? in(4, 24) : in(10, 80);
        s.meshes  = cls == 0 ? in(1, 6) : cls == 1 ? in(2, 40) : in(4, 400);
        s.tie = p(30) ? 6 : 0; s.prefix = p(25) ? 5 : 0; s.mark = p(30) ? 8 : 0; s.plant = p(50) ? 25 : 0;
        id.seed = seed; id.index = index; id.cls = cls; id.avatars = s.avatars;
        while ((int)avatars.size() < s.avatars) {
            const uint32_t x = p(40) ? 1u + r(60) : p(50) ? (1u << 24) + r(1u << 26) : 0xC0000000u + r(1u << 20);
            if (std::find(avatars.begin(), avatars.end(), x) == avatars.end()) avatars.push_back(x);
        }
        while ((int)objs.size() < s.objs) {
            const uint32_t x = p(50) ? 1u + r(200) : p(70) ? 1u + r(0xFFFFFEu) : 0xFF0000u + r(64);
            if (std::find(objs.begin(), objs.end(), x) == objs.end()) objs.push_back(x);
        }
        for (const uint32_t av : avatars) { w.state.insert(av); if (p(60)) view.insert(av); }
    }
    void run(uint64_t until = ~0ull) { for (int b = 1; b <= s.builds && !dead && w.build < until; ++b) step(b == s.builds); }

    /* records */
    bool has(uint32_t av) const { const auto it = w.store.find(av); return it != w.store.end() && !it->second.empty(); }
    uint32_t newId(uint32_t av) {
        if (p(s.prefix)) return 0xFF000000u + (p(60) ? av : pick(avatars)) * 4u;
        std::set<uint32_t> used;
        for (const auto& kv : w.store) for (const Rec& x : kv.second) used.insert(x.meshIdBase);
        if (p(s.tie) && !used.empty()) return pick(used);
        for (;;) { const uint32_t x = (pick(objs) << 8) | (sub++ & 255u); if (!used.count(x)) return x; }
    }
    Rec newRec(uint32_t av) {
        Rec x;
        x.avatarLID = av; x.meshIdBase = newId(av); x.vb = 1u + r(1u << 20); x.ib = 1u + r(1u << 20); x.material = r(6);
        x.layer = r(3); x.removeRange = r(2); x.visible = (uint8_t)r(2); x.icMark = p(s.mark) ? 1 : 0; x.mesh = MKey{ r((size_t)s.meshes), 7u };
        return x;
    }
    /* A build assembles av again: the test clears its records and fills them in, changed in one of these ways or not at all. */
    enum Op { OP_SAME, OP_LOOK, OP_BUFFER, OP_GROW, OP_SHRINK, OP_ZERO, OP_NEW, OP_MARK, OP_MESH, OP_ORDER, OP_ID, OP_N };
    void refill(uint32_t av) {
        std::vector<Rec> v;
        int op = in(0, OP_N - 1);
        if (has(av)) v = w.store[av];
        else {
            const auto it = wore.find(av);
            op = p(4) ? OP_ZERO : OP_NEW;
            if (it != wore.end() && p(60)) { v = it->second; op = OP_SAME; }
        }
        if (op == OP_MARK && !s.mark) op = OP_LOOK;
        Rec* const one = v.empty() ? nullptr : &v[r(v.size())];
        switch (op) {
            case OP_LOOK:   { const int f = in(0, 3);
                              if (f == 0) one->material += 1;
                              if (f == 1) one->visible ^= 1;
                              if (f == 2) one->layer ^= 1;
                              if (f == 3) one->removeRange ^= 1; } break;
            case OP_BUFFER: if (p(50)) one->vb += 1u; else one->ib += 1u; break;
            case OP_GROW:   for (int k = in(1, 3); k > 0; --k) { const Rec x = newRec(av); v.insert(v.begin() + r(v.size() + 1), x); } break;
            case OP_SHRINK: for (int k = in(1, 3); k > 0 && v.size() > 1; --k) v.erase(v.begin() + r(v.size())); break;
            case OP_ZERO:   if (!v.empty()) wore[av] = v; v.clear(); break;
            case OP_NEW:    v.clear(); for (int k = in(1, s.recs); k > 0; --k) v.push_back(newRec(av)); break;
            case OP_MARK:   one->icMark ^= 1; break;
            case OP_MESH:   one->mesh = MKey{ r((size_t)s.meshes), 7u }; break;
            case OP_ORDER:  shuffle(v); break;
            case OP_ID:     one->meshIdBase = newId(av); break;
            default: break;
        }
        if (v.empty() && p(50)) { w.store.erase(av); return; }
        std::vector<Rec>& dst = w.store[av];
        dst.clear();
        for (const Rec& x : v) dst.push_back(x);
    }

    /* The nearby snapshot is written again. */
    void rewrite() {
        std::set<uint32_t> ids;                              /* object ids the stored records use */
        for (const auto& kv : w.store) for (const Rec& x : kv.second) ids.insert(x.meshIdBase >> 8);
        std::vector<uint32_t> old, v;                        /* the small ids of the snapshot, in order: before, now */
        for (const uint32_t x : snapIds) if (x < (1u << 24)) old.push_back(x);
        const auto add = [&](uint32_t x) { if (std::find(v.begin(), v.end(), x) == v.end()) v.push_back(x); };
        const int mode = ids.empty() ? in(0, 1) : in(0, 7);
        switch (mode) {
            case 0: break;                                                              /* (a) only big ids */
            case 1: for (int k = in(1, 3); k > 0;) {                                    /* (b) small ids of no record */
                        const uint32_t x = 1u + r(p(50) ? 256u : 0xFFFFFEu);
                        if (!ids.count(x)) { add(x); --k; }
                    }
                    break;
            case 2: add(0u); add(0xFFFFFFu); shuffle(v); break;                         /* (c) everybody inside, nobody in it */
            case 3: for (const uint32_t x : old) if (ids.count(x)) v.push_back(x);      /* (d) three, in another order */
                    if (v.size() != 3) { v.clear(); for (int k = 0; k < 3; ++k) add(pick(ids)); }
                    shuffle(v); break;
            case 4: { v = old;                                                          /* (e) the upper end moves */
                      const auto top = std::max_element(v.begin(), v.end());
                      if (top != v.end() && p(50)) { v.erase(top); break; }
                      const auto up = ids.upper_bound(top == v.end() ? 0u : *top);
                      if (up != ids.end()) add(p(60) ? *up : std::min(*up + 1u, 0xFFFFFFu));
                      break; }
            case 5: case 6: for (const uint32_t x : ids) if (p(40)) add(x); shuffle(v); break;      /* (f) with 5: the count below */
            default: v = old; break;                                                    /* the same again */
        }
        for (int k = in(v.empty() ? 1 : 0, 3); k > 0; --k) {                            /* big ids; half of them end like a record's id */
            const uint32_t low = ids.empty() || p(50) ? r(1u << 24) : pick(ids), x = ((1u + r(200)) << 24) | low;
            if (std::find(v.begin(), v.end(), x) == v.end()) v.insert(v.begin() + r(v.size() + 1), x);
        }
        snapIds = v;
        w.idx.clear();
        for (size_t i = 0; i < v.size(); ++i) w.idx[v[i]] = (uint32_t)i;
        w.count = (uint32_t)v.size();
        if (mode == 5 && v.size() > 1) w.count = 1u + r(v.size() - 1);
        ++w.snapGen;
    }

    void show(const char* kind) const {
        std::printf("[KLST]   build %llu %s: avatars", (unsigned long long)w.build + 1, kind);
        for (const auto& kv : std::map<uint32_t, uint8_t>(w.avs.begin(), w.avs.end())) std::printf(" %u%s", kv.first, kv.second ? "*" : "");
        std::printf(" | store");
        std::set<uint32_t> avs;
        for (const auto& kv : w.store) avs.insert(kv.first);
        for (const uint32_t av : avs) {
            std::printf(" %u%s{", av, w.state.count(av) ? "" : "(no state)");
            for (const Rec& x : w.store.at(av)) std::printf(" %08x/m%llu%s", x.meshIdBase, (unsigned long long)x.mesh.a, x.icMark ? "!" : "");
            std::printf(" }");
        }
        std::printf(" | snapshot %llu count %u:", (unsigned long long)w.snapGen, w.count);
        for (const uint32_t x : snapIds) std::printf(" %x", x);
        std::printf("\n");
    }

    void step(bool last) {
        enum { K_QUIET, K_ONE, K_CHURN, K_ALL, K_SNAP, K_MIX, K_LOSE, K_TP, K_ABANDON, K_INLINE };
        static const struct { const char* name; int weight, snap, flip, dirty; } kind[] = {
            { "quiet", 18, 0, 0, 0 },      { "one", 18, 8, 0, 0 },         { "churn", 14, 15, 35, 10 },    { "all", 10, 10, 0, 5 },
            { "snapshot", 12, 100, 0, 0 }, { "mix", 14, 70, 25, 25 },      { "lose-state", 6, 20, 10, 10 }, { "teleport", 2, 50, 30, 0 },
            { "abandoned", 3, 20, 15, 35 }, { "inline", 3, 20, 15, 35 } };      /* weights and chances in percent */
        int k = 0;
        for (int x = in(0, 99); x >= kind[k].weight; ++k) x -= kind[k].weight;
        if (last) k = K_MIX;
        for (const uint32_t av : avatars) if (!w.state.count(av) && p(30)) w.state.insert(av);
        if (k == K_TP) { w.store.clear(); wore.clear(); invalidate(skkl::W_TPCLEAR); }
        if (k == K_ALL) { if (p(50)) view.clear(); else view.insert(avatars.begin(), avatars.end()); }
        if (k == K_LOSE && !view.empty()) { const uint32_t av = pick(view); w.state.erase(av); if (p(30)) view.erase(av); }
        for (const uint32_t av : avatars) if (p(kind[k].flip) && !view.erase(av)) view.insert(av);
        std::set<uint32_t> dirty;
        if (k == K_ONE && !view.empty()) dirty.insert(pick(view));
        for (const uint32_t av : view) if (p(kind[k].dirty)) dirty.insert(av);
        for (const uint32_t av : view) if (!has(av) && p(85)) dirty.insert(av);      /* no records kept: the build assembles it */
        w.avs.clear();
        for (const uint32_t av : view) w.avs[av] = dirty.count(av) ? 1 : 0;

        if (k == K_ABANDON) {                                /* the front emptied its dirty avatars, then the build stopped */
            for (const uint32_t av : dirty) { if (has(av)) wore[av] = w.store[av]; w.store[av].clear(); }
            if (p(kind[k].snap)) rewrite();
            if (trace) show(kind[k].name);
            ++w.build; ++t.builds;
            invalidate(skkl::W_ABANDON);
            return;
        }
        for (const uint32_t av : dirty) refill(av);
        if (p(kind[k].snap)) rewrite();
        if (k == K_INLINE) {                                 /* a finished build that did not call update() */
            if (trace) show(kind[k].name);
            ++w.build; ++t.builds;
            for (const uint32_t av : dirty) w.gens[av] = ++w.genCtr;
            for (const uint32_t av : avatars) if (!w.state.count(av)) w.store.erase(av);
            invalidate(skkl::W_INLINE);
            return;
        }
        if (p(2)) {                                          /* never expected, but the list says it repairs it */
            std::vector<uint32_t> calm;
            for (const uint32_t av : avatars) if (has(av) && w.state.count(av) && !dirty.count(av)) calm.push_back(av);
            if (!calm.empty()) { const uint32_t av = pick(calm); const Rec x = newRec(av); w.store[av].push_back(x); }
        }
        int want = L.plant.want;
        if (want && p(30)) want = 0;
        if (!want && p(s.plant)) want = in(1, skkl::P_KINDS - 1);
        if (last) want = 0;
        const bool touchAll = p(25);
        if (trace) show(kind[k].name);
        finish(want, touchAll);
        if (trace && L.plant.done) std::printf("[KLST]     planted %s on avatar %u\n", kPlant[L.plant.done], L.plant.av);
        if (dead || last) return;

        if (broken) { if (p(30)) invalidate(skkl::W_ORACLE); return; }
        if (!prev.av.empty() && p(25)) {
            const uint32_t av = pick(prev.av).first;
            const How how = p(40) ? AGAIN : p(40) ? GONE : p(50) ? SHORT : OTHER;
            if (how == GONE) wore[av] = w.store.at(av);
            const char* const what = how == AGAIN ? "out, in again" : how == GONE ? "out" : "disturbed, put right";
            if (trace) std::printf("[KLST]     store: avatar %u %s\n", av, what);
            disturb(av, how);
        }
        if (p(6)) {                                          /* an avatar that is not served departs between two builds */
            std::vector<uint32_t> idle;
            for (const auto& kv : prev.stored) if (!prev.av.count(kv.first)) idle.push_back(kv.first);
            if (!idle.empty()) {
                const uint32_t av = pick(idle);
                w.state.erase(av); w.store.erase(av);
                if (trace) std::printf("[KLST]     avatar %u departed\n", av);
            }
        }
        if (p(1)) invalidate(p(50) ? skkl::W_G2OFF : skkl::W_OTHER);
    }
};

} /* namespace */

int main(int argc, char** argv) {
    std::signal(SIGSEGV, onFault);
    Mock mock = M_NONE;
    uint64_t scale = 1, seed = 1;
    if (argc > 1) {
        const std::string a = argv[1];
        if (a == "mock1") mock = M_SELF;
        else if (a == "mock2") mock = M_NEVER;
        else if (a == "mock3") mock = M_NOREBIND;
        else scale = std::strtoull(argv[1], nullptr, 10);
        if (argc > 2) seed = std::strtoull(argv[2], nullptr, 10);
        if (scale == 0) { std::printf("usage: klst [scale [seed]] | mock1 | mock2 | mock3\n"); lastLine(false); return 2; }
    }
    const auto t0 = std::chrono::steady_clock::now();
    Totals t;
    const int cases = scripted(t, mock);
    const uint64_t streams[3] = { 4000 * scale, 1500 * scale, 300 * scale };      /* small ones first: the first failure is a short one */
    for (int cls = 0; cls < 3; ++cls) for (uint64_t i = 0; i < streams[cls]; ++i) Stream(t, mock, seed, cls, i, false).run();
    if (mock == M_NONE) {      /* per kind of failure: the smallest stream that shows it, build by build */
        int shown = 0;
        const std::map<std::string, Small> small = t.small;
        for (const auto& kv : small) {
            if (++shown > 3) break;
            const Small& x = kv.second;
            std::printf("[KLST] smallest stream for '%s' (seed %llu, stream %d/%llu, %d avatars, build %llu): %s\n", kv.first.c_str(),
                        (unsigned long long)x.seed, x.cls, (unsigned long long)x.index, x.avatars, (unsigned long long)x.build, x.what.c_str());
            Totals again;
            again.lines = 5;
            Stream(again, mock, x.seed, x.cls, x.index, true).run(x.build);
        }
    }
    const double ms = std::chrono::duration<double, std::milli>(std::chrono::steady_clock::now() - t0).count();

    bool ok = t.fails == 0 && t.compares == t.due;
    std::printf("[KLST] %d scripted cases, %llu streams (seed %llu), compares %llu of %llu, failures %llu, %.0f ms\n", cases,
                (unsigned long long)(streams[0] + streams[1] + streams[2]), (unsigned long long)seed, (unsigned long long)t.compares,
                (unsigned long long)t.due, (unsigned long long)t.fails, ms);
    const int cut[4] = { 0, C_TIE, C_MNEW, C_N };
    const char* const head[3] = { "streams", "keys + snapshot", "marks + store" };
    for (int part = 0; part < 3; ++part) {
        std::printf("[KLST] %s:", head[part]);
        for (int i = cut[part]; i < cut[part + 1]; ++i) { std::printf(" %s=%llu", kCov[i], (unsigned long long)t.cov[i]); ok = ok && t.cov[i] > 0; }
        std::printf("\n");
    }
    for (int i = 1; i < skkl::P_KINDS; ++i) {
        const bool good = t.planted[i] > 0 && t.caught[i] == t.planted[i] && t.named[i] == t.planted[i] && t.healed[i] == t.planted[i];
        std::printf("[KLST] plant %s: planted=%llu caught=%llu named=%llu right-again=%llu -> %s\n", kPlant[i], (unsigned long long)t.planted[i],
                    (unsigned long long)t.caught[i], (unsigned long long)t.named[i], (unsigned long long)t.healed[i], good ? "ok" : "FAIL");
        ok = ok && good;
    }
    const struct { const char* what; uint64_t n; } witness[] = {
        { "builds", t.builds }, { "updates", t.st.updates }, { "unchanged", t.st.unchanged }, { "rebuilt", t.st.rebuilt },
        { "entered", t.st.entered }, { "left", t.st.left }, { "freed", t.st.freed }, { "refills", t.st.refills },
        { "candidates", t.st.candidates }, { "moved", t.st.moved }, { "ties", t.ties }, { "marks", t.marks } };
    std::printf("[KLST] coverage:");
    for (const auto& x : witness) { std::printf(" %s=%llu", x.what, (unsigned long long)x.n); ok = ok && x.n > 0; }
    std::printf("\n");
    lastLine(ok);
    return ok ? 0 : 1;
}
