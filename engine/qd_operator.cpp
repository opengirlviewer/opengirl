/* qd_operator.cpp -- see qd_operator.h. Transliterated from our qd.cpp b699ddac (lane-QD) on the QD_LEVER=1 path; the
 * qd.cpp line numbers in the comments are that file's. Keep the expression order: this TU is -ffp-contract=off and must
 * equal REF_L1_v3 bit for bit. */
#include "qd_operator.h"

#include <algorithm>
#include <cmath>
#include <cstring>
#include <limits>
#include <unordered_map>
#include <utility>

namespace qd_operator {

namespace {

const double kInf = std::numeric_limits<double>::infinity();

inline uint64_t mix64(uint64_t x) { x ^= x >> 33; x *= 0xff51afd7ed558ccdULL; x ^= x >> 33; x *= 0xc4ceb9fe1a85ec53ULL; x ^= x >> 33; return x; }
inline double dot3(const double* a, const double* b) { return a[0] * b[0] + a[1] * b[1] + a[2] * b[2]; }
inline void cross3(const double* a, const double* b, double* o) {
    o[0] = a[1] * b[2] - a[2] * b[1];
    o[1] = a[2] * b[0] - a[0] * b[2];
    o[2] = a[0] * b[1] - a[1] * b[0];
}

/* ---- quadric: plane + 5 attributes (nx ny nz u v), qd.cpp :123-147 ---- */
struct AQ { double a[6]; double b[3]; double c; double G[5][3]; double D[5]; double W[2]; };   /* 32 doubles */
inline void aqAdd(AQ& q, const AQ& r) { double* x = (double*)&q; const double* y = (const double*)&r; for (int i = 0; i < 32; ++i) x[i] += y[i]; }
inline void aqPlane(AQ& q, const double* n, double e, double w) {   /* w (n.p + e)^2 */
    q.a[0] += w * n[0] * n[0]; q.a[1] += w * n[0] * n[1]; q.a[2] += w * n[0] * n[2];
    q.a[3] += w * n[1] * n[1]; q.a[4] += w * n[1] * n[2]; q.a[5] += w * n[2] * n[2];
    q.b[0] += w * e * n[0]; q.b[1] += w * e * n[1]; q.b[2] += w * e * n[2]; q.c += w * e * e;
}
inline void aqAttr(AQ& q, int j, int grp, const double* g, double d, double w) {   /* w (s_j - g.p - d)^2 */
    q.a[0] += w * g[0] * g[0]; q.a[1] += w * g[0] * g[1]; q.a[2] += w * g[0] * g[2];
    q.a[3] += w * g[1] * g[1]; q.a[4] += w * g[1] * g[2]; q.a[5] += w * g[2] * g[2];
    q.b[0] += w * d * g[0]; q.b[1] += w * d * g[1]; q.b[2] += w * d * g[2]; q.c += w * d * d;
    q.G[j][0] += w * g[0]; q.G[j][1] += w * g[1]; q.G[j][2] += w * g[2]; q.D[j] += w * d;
    if (j == 0 || j == 3) q.W[grp] += w;   /* one s_j^2 weight per group: every attribute of a group shares w */
}
inline double aqEval(const AQ& q, const double* p, const float* s) {
    const double x = p[0], y = p[1], z = p[2];
    double r = q.a[0] * x * x + q.a[3] * y * y + q.a[5] * z * z + 2.0 * (q.a[1] * x * y + q.a[2] * x * z + q.a[4] * y * z) +
               2.0 * (q.b[0] * x + q.b[1] * y + q.b[2] * z) + q.c;
    for (int j = 0; j < 5; ++j) {
        const double sj = s[j];
        r += q.W[j < 3 ? 0 : 1] * sj * sj - 2.0 * sj * (q.G[j][0] * x + q.G[j][1] * y + q.G[j][2] * z + q.D[j]);
    }
    return r > 0.0 ? r : 0.0;
}

/* ---- indexed min-heap on (key, vertex id): the id tie is load-bearing (qd.cpp :149) ---- */
struct IHeap {
    std::vector<int> h, pos; std::vector<double> key;
    void init(int n) { h.clear(); pos.assign((size_t)n, -1); key.assign((size_t)n, kInf); }
    bool has(int v) const { return pos[(size_t)v] >= 0; }
    bool empty() const { return h.empty(); }
    int top() const { return h[0]; }
    void swp(int i, int j) { std::swap(h[(size_t)i], h[(size_t)j]); pos[(size_t)h[(size_t)i]] = i; pos[(size_t)h[(size_t)j]] = j; }
    bool less(int i, int j) const { const double a = key[(size_t)h[(size_t)i]], b = key[(size_t)h[(size_t)j]]; return a < b || (a == b && h[(size_t)i] < h[(size_t)j]); }
    void up(int i) { while (i > 0) { const int p = (i - 1) / 2; if (!less(i, p)) break; swp(i, p); i = p; } }
    void down(int i) { const int n = (int)h.size(); for (;;) { const int l = 2 * i + 1, r = l + 1; int m = i; if (l < n && less(l, m)) m = l; if (r < n && less(r, m)) m = r; if (m == i) break; swp(i, m); i = m; } }
    void set(int v, double k) {
        key[(size_t)v] = k;
        if (pos[(size_t)v] < 0) { pos[(size_t)v] = (int)h.size(); h.push_back(v); up((int)h.size() - 1); }
        else { up(pos[(size_t)v]); down(pos[(size_t)v]); }
    }
    void remove(int v) {
        const int i = pos[(size_t)v]; if (i < 0) return;
        const int last = (int)h.size() - 1;
        if (i != last) { swp(i, last); }
        h.pop_back(); pos[(size_t)v] = -1;
        if (i < (int)h.size()) { up(i); down(i); }
    }
};

/* open-addressing dedupe: id[i] = first index j <= i with eq(j, i) (hash-independent) */
template <class HashF, class EqF>
void dedupeFirst(int n, std::vector<int>& id, HashF hf, EqF eq) {
    size_t cap = 16; while (cap < 2 * (size_t)n + 16) cap <<= 1;
    std::vector<int> slot(cap, -1);
    id.resize((size_t)n);
    for (int i = 0; i < n; ++i) {
        size_t s = (size_t)hf(i) & (cap - 1);
        while (slot[s] >= 0 && !eq(slot[s], i)) s = (s + 1) & (cap - 1);
        if (slot[s] < 0) { slot[s] = i; id[(size_t)i] = i; } else id[(size_t)i] = slot[s];
    }
}

constexpr int kWedgeCap = 4;   /* qd.cpp wcap() with lever bit 4 off */
const uint8_t kNoJoint[4] = { 255, 255, 255, 255 };
const float kNoWeight[4] = { 0.0f, 0.0f, 0.0f, 0.0f };

struct Simp {
    enum { MANI = 0, SLIDE = 1, LOCK = 2 };
    const Mesh* M = nullptr; Params prm; double mx = 1.0;
    bool (*cancel)() = nullptr;           /* [ON1 A2] polled every 256 pops in run(); nullptr = never */
    int W = 0, NW = 0, NT = 0, nAlive = 0;
    std::vector<int> wid; std::vector<double> wp;
    std::vector<float> at;                /* 5 per wedge: nx ny nz u v */
    std::vector<AQ> q;
    std::vector<double> selfE;            /* per wedge: Q_b(p_b, s_b), the error already absorbed */
    std::vector<int16_t> amax;
    std::vector<int> tri; std::vector<char> alive; std::vector<double> nsrc;
    std::vector<uint8_t> kind; std::vector<int> snb;
    std::vector<char> dead, blocked, dirty;
    std::vector<double> bcost; std::vector<int> btgt;
    std::vector<int> head, tail, nextC;
    IHeap heap;
    std::vector<int> fT, fK, gT, gK, nb, opp, pw;
    struct CA { int r, n; int a[8], b[8]; bool bad; };
    std::vector<CA> ca;
    struct NB { int x, n; int a[8], b[8]; bool bad; };
    std::vector<NB> nbm;
    std::vector<uint8_t> nwed;            /* distinct wedges per welded vertex (static) */
    std::vector<int> trep;                /* lever bit 1: per triangle its topology representative */
    Stats st;

    struct Map { int a[8], b[8]; int n = 0; };

    const uint8_t* sjOf(int w) const { return M->sj ? &M->sj[4 * (size_t)w] : kNoJoint; }
    const float* swOf(int w) const { return M->sw ? &M->sw[4 * (size_t)w] : kNoWeight; }

    void fanOf(int P, std::vector<int>& T, std::vector<int>& K) {   /* :252 */
        T.clear(); K.clear();
        int prev = -1, c = head[(size_t)P];
        while (c >= 0) {
            const int nx = nextC[(size_t)c], t = c / 3;
            if (!alive[(size_t)t] || wid[(size_t)tri[(size_t)c]] != P) {
                if (prev < 0) head[(size_t)P] = nx; else nextC[(size_t)prev] = nx;
                if (tail[(size_t)P] == c) tail[(size_t)P] = prev;
                c = nx; continue;
            }
            T.push_back(t); K.push_back(c - 3 * t); prev = c; c = nx;
        }
    }
    /* wedge map for one target R from P's fan T/K: every wedge a at P maps to exactly one wedge b at R (:266) */
    bool mapFor(int R, const std::vector<int>& T, const std::vector<int>& K, Map& m) const {
        m.n = 0;
        for (size_t i = 0; i < T.size(); ++i) {
            const int t = T[i], k = K[i];
            const int a = tri[(size_t)(3 * t + k)], b1 = tri[(size_t)(3 * t + (k + 1) % 3)], b2 = tri[(size_t)(3 * t + (k + 2) % 3)];
            const int b = (wid[(size_t)b1] == R) ? b1 : ((wid[(size_t)b2] == R) ? b2 : -1);
            if (b < 0) continue;
            int j = 0;
            for (; j < m.n; ++j) if (m.a[j] == a) break;
            if (j < m.n) { if (m.b[j] != b) return false; continue; }
            if (m.n == kWedgeCap) return false;
            m.a[m.n] = a; m.b[m.n] = b; ++m.n;
        }
        if (m.n == 0) return false;
        for (size_t i = 0; i < T.size(); ++i) {
            const int a = tri[(size_t)(3 * T[i] + K[i])];
            bool f = false;
            for (int j = 0; j < m.n; ++j) if (m.a[j] == a) { f = true; break; }
            if (!f) return false;
        }
        return true;
    }
    bool skinPair(int a, int b) const {   /* :295 */
        if (amax[(size_t)a] != amax[(size_t)b]) return false;
        double l1 = 0.0;
        const uint8_t* ja = sjOf(a); const uint8_t* jb = sjOf(b);
        const float* wa = swOf(a); const float* wb = swOf(b);
        for (int x = 0; x < 4; ++x) {
            if (ja[x] == 255) continue;
            double o = 0.0;
            for (int y = 0; y < 4; ++y) if (jb[y] == ja[x]) o += wb[y];
            l1 += std::fabs((double)wa[x] - o);
        }
        for (int y = 0; y < 4; ++y) {
            if (jb[y] == 255) continue;
            bool inA = false;
            for (int x = 0; x < 4; ++x) if (ja[x] == jb[y]) inA = true;
            if (!inA) l1 += wb[y];
        }
        return l1 <= prm.skinL1;
    }
    bool skinOK(const int* a, const int* b, int n) const {
        if (!M->skin) return true;
        for (int i = 0; i < n; ++i) if (b[i] >= 0 && !skinPair(a[i], b[i])) return false;
        return true;
    }
    double costFor(int R, const int* a, const int* b, int n) const {   /* :319 */
        const double* p = &wp[3 * (size_t)R];
        double c = 0.0;
        for (int i = 0; i < n; ++i) {
            c += aqEval(q[(size_t)a[i]], p, &at[5 * (size_t)b[i]]);
            bool first = true;
            for (int j = 0; j < i; ++j) if (b[j] == b[i]) first = false;
            if (first) c += selfE[(size_t)b[i]];
        }
        return c;
    }
    bool allowed(int P, int R) const {
        if (R < 0 || dead[(size_t)R] || R == P) return false;
        if (kind[(size_t)P] == LOCK) return false;
        if (kind[(size_t)P] == SLIDE) return snb[2 * (size_t)P] == R || snb[2 * (size_t)P + 1] == R;
        return true;
    }
    /* one pass over P's fan (fT / fK): every allowed target with its wedge map (:337) */
    void gatherCands(int P) {
        ca.clear(); pw.clear();
        for (size_t i = 0; i < fT.size(); ++i) {
            const int t = fT[i], k = fK[i];
            const int a = tri[(size_t)(3 * t + k)];
            if (std::find(pw.begin(), pw.end(), a) == pw.end()) pw.push_back(a);
            for (int e = 1; e <= 2; ++e) {
                const int w = tri[(size_t)(3 * t + (k + e) % 3)], r = wid[(size_t)w];
                if (!allowed(P, r)) continue;
                CA* c = nullptr;
                for (auto& x : ca) if (x.r == r) { c = &x; break; }
                if (!c) { ca.push_back(CA{ r, 0, { 0, 0, 0, 0 }, { 0, 0, 0, 0 }, false }); c = &ca.back(); }
                if (c->bad) continue;
                int j = 0;
                for (; j < c->n; ++j) if (c->a[j] == a) break;
                if (j < c->n) { if (c->b[j] != w) c->bad = true; continue; }
                if (c->n == kWedgeCap) { c->bad = true; continue; }
                c->a[c->n] = a; c->b[c->n] = w; ++c->n;
            }
        }
    }
    /* a candidate's complete wedge map: every wedge of P mapped (:358) */
    bool fullMap(const CA& c, int* a, int* b, int& n) const {
        if (c.bad) return false;
        n = c.n;
        for (int i = 0; i < n; ++i) { a[i] = c.a[i]; b[i] = c.b[i]; }
        return n == (int)pw.size();
    }
    /* exact best candidate by cost (no geometric validation); clears dirty (:373) */
    void evalBest(int P) {
        double best = kInf; int bt = -1;
        if (!dead[(size_t)P] && kind[(size_t)P] != LOCK) {
            fanOf(P, fT, fK);
            gatherCands(P);
            for (auto& c : ca) {
                int a[8], b[8], n = 0;
                if (!fullMap(c, a, b, n) || !skinOK(a, b, n)) continue;
                const double v = costFor(c.r, a, b, n);
                if (v < best) { best = v; bt = c.r; }
            }
        }
        bcost[(size_t)P] = best; btgt[(size_t)P] = bt; dirty[(size_t)P] = 0;
        if (bt >= 0) { heap.set(P, best); blocked[(size_t)P] = 0; }
        else { heap.remove(P); blocked[(size_t)P] = 1; }
    }
    bool flipOK(int P, int R, const std::vector<int>& T, const std::vector<int>& K) const {   /* :389 */
        (void)P;
        const double* pr = &wp[3 * (size_t)R];
        for (size_t i = 0; i < T.size(); ++i) {
            const int t = T[i], k = K[i];
            const int v[3] = { wid[(size_t)tri[(size_t)(3 * t)]], wid[(size_t)tri[(size_t)(3 * t + 1)]], wid[(size_t)tri[(size_t)(3 * t + 2)]] };
            if (v[0] == R || v[1] == R || v[2] == R) continue;
            const double* p[3] = { &wp[3 * (size_t)v[0]], &wp[3 * (size_t)v[1]], &wp[3 * (size_t)v[2]] };
            double nc[3], nn[3];
            { const double u[3] = { p[1][0] - p[0][0], p[1][1] - p[0][1], p[1][2] - p[0][2] }, w[3] = { p[2][0] - p[0][0], p[2][1] - p[0][1], p[2][2] - p[0][2] }; cross3(u, w, nc); }
            p[k] = pr;
            { const double u[3] = { p[1][0] - p[0][0], p[1][1] - p[0][1], p[1][2] - p[0][2] }, w[3] = { p[2][0] - p[0][0], p[2][1] - p[0][1], p[2][2] - p[0][2] }; cross3(u, w, nn); }
            const double nn2 = dot3(nn, nn);
            if (!(nn2 > 0.0)) return false;
            if (dot3(nc, nc) > 0.0 && dot3(nn, nc) <= 0.0) return false;
            const double* ns = &nsrc[3 * (size_t)t];
            if (dot3(ns, ns) > 0.0 && dot3(nn, ns) <= 0.0) return false;
        }
        return true;
    }
    bool linkOK(int P, int R, const std::vector<int>& T) {   /* :409 */
        nb.clear(); opp.clear();
        for (size_t i = 0; i < T.size(); ++i) {
            const int t = T[i];
            if (trep[(size_t)t] != t) continue;   /* lever bit 1: a copy repeats its representative's link */
            const int v[3] = { wid[(size_t)tri[(size_t)(3 * t)]], wid[(size_t)tri[(size_t)(3 * t + 1)]], wid[(size_t)tri[(size_t)(3 * t + 2)]] };
            const bool hasR = v[0] == R || v[1] == R || v[2] == R;
            for (int e = 0; e < 3; ++e) {
                if (v[e] == P || v[e] == R) continue;
                if (hasR) opp.push_back(v[e]);
                else if (std::find(nb.begin(), nb.end(), v[e]) == nb.end()) nb.push_back(v[e]);
            }
        }
        if (opp.empty() || opp.size() > 2) return false;
        if (opp.size() == 2 && opp[0] == opp[1]) return false;
        fanOf(R, gT, gK);
        for (size_t i = 0; i < gT.size(); ++i) {
            const int t = gT[i];
            for (int e = 0; e < 3; ++e) {
                const int x = wid[(size_t)tri[(size_t)(3 * t + e)]];
                if (x == R || x == P) continue;
                if (std::find(opp.begin(), opp.end(), x) != opp.end()) continue;
                if (std::find(nb.begin(), nb.end(), x) != nb.end()) return false;
            }
        }
        if (kind[(size_t)P] == SLIDE && kind[(size_t)R] == SLIDE) {   /* never close a border / seam loop onto itself */
            const int y = (snb[2 * (size_t)P] == R) ? snb[2 * (size_t)P + 1] : snb[2 * (size_t)P];
            const int o = (snb[2 * (size_t)R] == P) ? snb[2 * (size_t)R + 1] : snb[2 * (size_t)R];
            if (y == o) return false;
        }
        return true;
    }
    bool valid(int P, int R, Map& m) {   /* :438 */
        if (!allowed(P, R)) return false;
        fanOf(P, fT, fK);
        if (!mapFor(R, fT, fK, m) || !skinOK(m.a, m.b, m.n)) return false;
        if (!flipOK(P, R, fT, fK)) return false;
        return linkOK(P, R, fT);
    }
    void collapse(int P, int R, const Map& m) {   /* :459; fT / fK = P's fan (valid() computed it) */
        for (size_t i = 0; i < fT.size(); ++i) {
            const int t = fT[i], k = fK[i];
            const int c0 = wid[(size_t)tri[(size_t)(3 * t)]], c1 = wid[(size_t)tri[(size_t)(3 * t + 1)]], c2 = wid[(size_t)tri[(size_t)(3 * t + 2)]];
            if (c0 == R || c1 == R || c2 == R) { alive[(size_t)t] = 0; --nAlive; continue; }
            const int a = tri[(size_t)(3 * t + k)];
            for (int j = 0; j < m.n; ++j) if (m.a[j] == a) { tri[(size_t)(3 * t + k)] = m.b[j]; break; }
        }
        if (head[(size_t)P] >= 0) {
            if (head[(size_t)R] < 0) { head[(size_t)R] = head[(size_t)P]; tail[(size_t)R] = tail[(size_t)P]; }
            else { nextC[(size_t)tail[(size_t)R]] = head[(size_t)P]; tail[(size_t)R] = tail[(size_t)P]; }
        }
        head[(size_t)P] = tail[(size_t)P] = -1;
        for (int i = 0; i < m.n; ++i) aqAdd(q[(size_t)m.b[i]], q[(size_t)m.a[i]]);
        const double* pr = &wp[3 * (size_t)R];
        for (int i = 0; i < m.n; ++i) selfE[(size_t)m.b[i]] = aqEval(q[(size_t)m.b[i]], pr, &at[5 * (size_t)m.b[i]]);
        if (kind[(size_t)P] == SLIDE) {
            const int y = (snb[2 * (size_t)P] == R) ? snb[2 * (size_t)P + 1] : snb[2 * (size_t)P];
            if (kind[(size_t)R] == SLIDE) { if (snb[2 * (size_t)R] == P) snb[2 * (size_t)R] = y; else if (snb[2 * (size_t)R + 1] == P) snb[2 * (size_t)R + 1] = y; }
            if (y >= 0 && kind[(size_t)y] == SLIDE) { if (snb[2 * (size_t)y] == P) snb[2 * (size_t)y] = R; else if (snb[2 * (size_t)y + 1] == P) snb[2 * (size_t)y + 1] = R; }
        }
        dead[(size_t)P] = 1; heap.remove(P); ++st.collapses;
    }
    /* After P->R: R exact; every neighbour X of R gets X->R priced from R's fan alone; a neighbour whose target was P or R
     * keeps its old key as a LOWER BOUND and is marked dirty (:519). */
    void recost(int R, int P) {
        evalBest(R);
        if (!dead[(size_t)R] && kind[(size_t)R] != LOCK) { gT = fT; gK = fK; }   /* evalBest just walked R's fan */
        else fanOf(R, gT, gK);
        nbm.clear();
        for (size_t i = 0; i < gT.size(); ++i) {
            const int t = gT[i], k = gK[i];
            const int r = tri[(size_t)(3 * t + k)];
            for (int e = 1; e <= 2; ++e) {
                const int w = tri[(size_t)(3 * t + (k + e) % 3)], X = wid[(size_t)w];
                NB* nbp = nullptr;
                for (auto& y : nbm) if (y.x == X) { nbp = &y; break; }
                if (!nbp) { nbm.push_back(NB{ X, 0, { 0, 0, 0, 0 }, { 0, 0, 0, 0 }, false }); nbp = &nbm.back(); }
                if (nbp->bad) continue;
                int j = 0;
                for (; j < nbp->n; ++j) if (nbp->a[j] == w) break;
                if (j < nbp->n) { if (nbp->b[j] != r) nbp->bad = true; continue; }
                if (nbp->n == kWedgeCap) { nbp->bad = true; continue; }
                nbp->a[nbp->n] = w; nbp->b[nbp->n] = r; ++nbp->n;
            }
        }
        for (auto& y : nbm) {
            const int X = y.x;
            if (dead[(size_t)X] || kind[(size_t)X] == LOCK) continue;
            if (blocked[(size_t)X] || !heap.has(X)) { evalBest(X); continue; }
            double c = kInf;
            if (allowed(X, R) && !y.bad && y.n == (int)nwed[(size_t)X] && skinOK(y.a, y.b, y.n)) c = costFor(R, y.a, y.b, y.n);
            const int bt = btgt[(size_t)X];
            if (c <= bcost[(size_t)X]) { bcost[(size_t)X] = c; btgt[(size_t)X] = R; dirty[(size_t)X] = 0; heap.set(X, c); }
            else if (bt == P || bt == R) dirty[(size_t)X] = 1;   /* key stays: a lower bound */
        }
    }
    void snapshot(Level& L) {   /* :550 */
        L.tris = nAlive; L.idx.clear(); L.face.clear();
        L.idx.reserve((size_t)nAlive * 3); L.face.reserve((size_t)nAlive);
        for (int t = 0; t < NT; ++t) {
            if (!alive[(size_t)t]) continue;
            L.idx.push_back(tri[(size_t)(3 * t)]); L.idx.push_back(tri[(size_t)(3 * t + 1)]); L.idx.push_back(tri[(size_t)(3 * t + 2)]);
            L.face.push_back(M->tface[(size_t)t]);
        }
    }

    /* ---- init: canonical wedges, weld, kinds, quadrics (:564) ---- */
    void init(const Mesh& mesh, const Params& p, double mxIn) {
        M = &mesh; prm = p; mx = mxIn;
        NW = mesh.nWedges; NT = mesh.nTris;
        tri.assign(mesh.tri, mesh.tri + 3 * (size_t)NT);
        /* canonical wedges: within one SL face, wedges with identical position / normal / UV / skin bits are one wedge; the
         * canonical id is the first occurrence (an original vertex id). A wedge's face = the face of the LAST triangle using it. */
        {
            std::vector<int> wface((size_t)NW, -1);
            for (int t = 0; t < NT; ++t) for (int k = 0; k < 3; ++k) wface[(size_t)tri[3 * (size_t)t + k]] = mesh.tface[(size_t)t];
            auto bitsOf = [&](int i, uint32_t* v) {
                v[0] = (uint32_t)wface[(size_t)i];
                std::memcpy(v + 1, &mesh.pos[3 * (size_t)i], 12); std::memcpy(v + 4, &mesh.nrm[3 * (size_t)i], 12);
                std::memcpy(v + 7, &mesh.uv[2 * (size_t)i], 8); std::memcpy(v + 9, sjOf(i), 4); std::memcpy(v + 10, swOf(i), 16);
            };
            std::vector<int> cw;
            dedupeFirst(NW, cw,
                [&](int i) { uint32_t v[14]; bitsOf(i, v); uint64_t h = 0x9E3779B97F4A7C15ull; for (int k = 0; k < 14; ++k) h = (h ^ v[k]) * 0x100000001B3ull; return mix64(h); },
                [&](int a, int b) { uint32_t x[14], y[14]; bitsOf(a, x); bitsOf(b, y); return std::memcmp(x, y, sizeof x) == 0; });
            for (auto& x : tri) x = cw[(size_t)x];
        }
        /* position weld (exact float bits) */
        {
            std::vector<int> rep;
            dedupeFirst(NW, rep,
                [&](int i) { uint32_t b[3]; std::memcpy(b, &mesh.pos[3 * (size_t)i], 12); return mix64(((uint64_t)b[0] << 32 | b[1]) ^ mix64(b[2] + 0x9E37ull)); },
                [&](int a, int b) { return std::memcmp(&mesh.pos[3 * (size_t)a], &mesh.pos[3 * (size_t)b], 12) == 0; });
            wid.assign((size_t)NW, -1); wp.clear(); W = 0;
            for (int i = 0; i < NW; ++i) {
                if (rep[(size_t)i] == i) { wid[(size_t)i] = W++; wp.push_back(mesh.pos[3 * (size_t)i]); wp.push_back(mesh.pos[3 * (size_t)i + 1]); wp.push_back(mesh.pos[3 * (size_t)i + 2]); }
                else wid[(size_t)i] = wid[(size_t)rep[(size_t)i]];
            }
        }
        at.resize((size_t)NW * 5);
        for (int i = 0; i < NW; ++i) {
            for (int e = 0; e < 3; ++e) at[5 * (size_t)i + e] = mesh.nrm[3 * (size_t)i + e];
            at[5 * (size_t)i + 3] = mesh.uv[2 * (size_t)i]; at[5 * (size_t)i + 4] = mesh.uv[2 * (size_t)i + 1];
        }
        amax.assign((size_t)NW, -1);
        if (mesh.skin)
            for (int i = 0; i < NW; ++i) {
                float bw = -1.0f; int bj = -1;
                const uint8_t* j = sjOf(i); const float* w = swOf(i);
                for (int x = 0; x < 4; ++x) if (j[x] != 255 && w[x] > bw) { bw = w[x]; bj = j[x]; }
                amax[(size_t)i] = (int16_t)bj;
            }
        alive.assign((size_t)NT, 0); nsrc.assign((size_t)NT * 3, 0.0);
        nAlive = 0;
        for (int t = 0; t < NT; ++t) {
            const int a = wid[(size_t)tri[3 * (size_t)t]], b = wid[(size_t)tri[3 * (size_t)t + 1]], c = wid[(size_t)tri[3 * (size_t)t + 2]];
            if (a == b || b == c || a == c) continue;
            alive[(size_t)t] = 1; ++nAlive;
            const double* pa = &wp[3 * (size_t)a]; const double* pb = &wp[3 * (size_t)b]; const double* pc = &wp[3 * (size_t)c];
            const double u[3] = { pb[0] - pa[0], pb[1] - pa[1], pb[2] - pa[2] }, w[3] = { pc[0] - pa[0], pc[1] - pa[1], pc[2] - pa[2] };
            cross3(u, w, &nsrc[3 * (size_t)t]);
        }
        /* lever bit 1: coincident-layer representatives (the first alive triangle with the same sorted welded triple) */
        trep.resize((size_t)NT); for (int t = 0; t < NT; ++t) trep[(size_t)t] = t;
        {
            std::unordered_map<uint64_t, int> g; g.reserve((size_t)NT * 2 + 16);
            for (int t = 0; t < NT; ++t) {
                if (!alive[(size_t)t]) continue;
                int x[3] = { wid[(size_t)tri[3 * (size_t)t]], wid[(size_t)tri[3 * (size_t)t + 1]], wid[(size_t)tri[3 * (size_t)t + 2]] };
                std::sort(x, x + 3);
                const uint64_t key = ((uint64_t)(uint32_t)x[0] << 42) ^ ((uint64_t)(uint32_t)x[1] << 21) ^ (uint64_t)(uint32_t)x[2];
                auto ins = g.emplace(key, t);
                if (!ins.second) {
                    const int r = ins.first->second;   /* the key can collide: a copy only if the welded triple is really equal */
                    int y[3] = { wid[(size_t)tri[3 * (size_t)r]], wid[(size_t)tri[3 * (size_t)r + 1]], wid[(size_t)tri[3 * (size_t)r + 2]] };
                    std::sort(y, y + 3);
                    if (x[0] == y[0] && x[1] == y[1] && x[2] == y[2]) trep[(size_t)t] = r;
                }
            }
        }
        st.nt0 = nAlive; st.W = W; st.NW = NW;
        head.assign((size_t)W, -1); tail.assign((size_t)W, -1); nextC.assign((size_t)NT * 3, -1);
        std::vector<int> triCnt((size_t)W, 0);
        for (int t = 0; t < NT; ++t) {
            if (!alive[(size_t)t]) continue;
            for (int k = 0; k < 3; ++k) {
                const int c = 3 * t + k, v = wid[(size_t)tri[(size_t)c]];
                if (head[(size_t)v] < 0) head[(size_t)v] = c; else nextC[(size_t)tail[(size_t)v]] = c;
                tail[(size_t)v] = c; if (trep[(size_t)t] == t) ++triCnt[(size_t)v];
            }
        }
        /* quadrics: planes + attributes, per WEDGE (:666) */
        q.assign((size_t)NW, AQ{});
        double lo[3] = { 1e300, 1e300, 1e300 }, hi[3] = { -1e300, -1e300, -1e300 };
        for (int v = 0; v < W; ++v) for (int e = 0; e < 3; ++e) { lo[e] = std::min(lo[e], wp[3 * (size_t)v + e]); hi[e] = std::max(hi[e], wp[3 * (size_t)v + e]); }
        const double diag = W ? std::sqrt((hi[0] - lo[0]) * (hi[0] - lo[0]) + (hi[1] - lo[1]) * (hi[1] - lo[1]) + (hi[2] - lo[2]) * (hi[2] - lo[2])) : 1.0;
        const double lamN = prm.lambdaN / mx;
        for (int t = 0; t < NT; ++t) {
            if (!alive[(size_t)t]) continue;
            const int w3[3] = { tri[3 * (size_t)t], tri[3 * (size_t)t + 1], tri[3 * (size_t)t + 2] };
            const double* p0 = &wp[3 * (size_t)wid[(size_t)w3[0]]]; const double* p1 = &wp[3 * (size_t)wid[(size_t)w3[1]]]; const double* p2 = &wp[3 * (size_t)wid[(size_t)w3[2]]];
            const double e1[3] = { p1[0] - p0[0], p1[1] - p0[1], p1[2] - p0[2] }, e2[3] = { p2[0] - p0[0], p2[1] - p0[1], p2[2] - p0[2] };
            const double* n = &nsrc[3 * (size_t)t];
            const double len = std::sqrt(dot3(n, n));
            if (!(len > 0.0)) continue;
            const double area = 0.5 * len;
            const double nh[3] = { n[0] / len, n[1] / len, n[2] / len };
            const double e = -dot3(nh, p0);
            const double g11 = dot3(e1, e1), g12 = dot3(e1, e2), g22 = dot3(e2, e2), det = g11 * g22 - g12 * g12;
            const float* u0 = &at[5 * (size_t)w3[0] + 3]; const float* u1 = &at[5 * (size_t)w3[1] + 3]; const float* u2 = &at[5 * (size_t)w3[2] + 3];
            const double auv = 0.5 * std::fabs(((double)u1[0] - u0[0]) * ((double)u2[1] - u0[1]) - ((double)u2[0] - u0[0]) * ((double)u1[1] - u0[1]));
            const double k2 = (auv > 0.0) ? std::min(area / auv, diag * diag) : diag * diag;   /* (world per uv)^2, capped */
            const double wN = area * lamN * lamN, wU = area * k2 * prm.uvW;
            AQ tq{};
            aqPlane(tq, nh, e, area);
            if (det > 0.0)
                for (int j = 0; j < 5; ++j) {
                    const double s0 = at[5 * (size_t)w3[0] + j], d1 = at[5 * (size_t)w3[1] + j] - s0, d2 = at[5 * (size_t)w3[2] + j] - s0;
                    const double al = (d1 * g22 - d2 * g12) / det, be = (d2 * g11 - d1 * g12) / det;
                    const double g[3] = { al * e1[0] + be * e2[0], al * e1[1] + be * e2[1], al * e1[2] + be * e2[2] };
                    aqAttr(tq, j, j < 3 ? 0 : 1, g, s0 - dot3(g, p0), j < 3 ? wN : wU);
                }
            for (int c = 0; c < 3; ++c) aqAdd(q[(size_t)w3[c]], tq);
        }
        /* edges, classified once at their lower endpoint: border / seam / complex; penalty planes; slide neighbours (:695) */
        std::vector<int> edgeCnt((size_t)W, 0), sb((size_t)W, 0), ss((size_t)W, 0);
        std::vector<char> cplx((size_t)W, 0);
        snb.assign((size_t)W * 2, -1);
        auto pen = [&](int c, double kw) {
            const int t = c / 3, k = c % 3;
            const int wa = tri[(size_t)c], wb = tri[(size_t)(3 * t + (k + 1) % 3)];
            const double* pa = &wp[3 * (size_t)wid[(size_t)wa]]; const double* pb = &wp[3 * (size_t)wid[(size_t)wb]];
            const double ev[3] = { pb[0] - pa[0], pb[1] - pa[1], pb[2] - pa[2] };
            const double* ns = &nsrc[3 * (size_t)t];
            double m[3]; cross3(ev, ns, m);
            const double ml = std::sqrt(dot3(m, m));
            if (!(ml > 0.0)) return;
            m[0] /= ml; m[1] /= ml; m[2] /= ml;
            const double off = -dot3(m, pa), w = kw * dot3(ev, ev);
            aqPlane(q[(size_t)wa], m, off, w); aqPlane(q[(size_t)wb], m, off, w);
        };
        auto addSnb = [&](int v, int o) { if (snb[2 * (size_t)v] < 0) snb[2 * (size_t)v] = o; else if (snb[2 * (size_t)v + 1] < 0) snb[2 * (size_t)v + 1] = o; };
        {
            struct HE { int q, c; };   /* other endpoint, half-edge start corner */
            std::vector<HE> hl;
            for (int P = 0; P < W; ++P) {
                if (head[(size_t)P] < 0) continue;
                hl.clear();
                for (int c = head[(size_t)P]; c >= 0; c = nextC[(size_t)c]) {
                    const int t = c / 3, k = c % 3;
                    if (trep[(size_t)t] != t) continue;   /* lever bit 1: a copy has no topology of its own */
                    const int cn = 3 * t + (k + 1) % 3, cp = 3 * t + (k + 2) % 3;
                    hl.push_back({ wid[(size_t)tri[(size_t)cn]], c });    /* P -> next */
                    hl.push_back({ wid[(size_t)tri[(size_t)cp]], cp });   /* prev -> P */
                }
                std::sort(hl.begin(), hl.end(), [](const HE& x, const HE& y) { return x.q < y.q || (x.q == y.q && x.c < y.c); });
                for (size_t i = 0; i < hl.size();) {
                    size_t j = i; while (j < hl.size() && hl[j].q == hl[i].q) ++j;
                    ++edgeCnt[(size_t)P];
                    const int Q = hl[i].q;
                    if (Q > P) {
                        const size_t n = j - i;
                        if (n == 1) { ++sb[(size_t)P]; ++sb[(size_t)Q]; addSnb(P, Q); addSnb(Q, P); pen(hl[i].c, prm.kBorder); }
                        else if (n == 2) {
                            const int c1 = hl[i].c, c2 = hl[i + 1].c;
                            const int a1 = tri[(size_t)c1], b1 = tri[(size_t)(3 * (c1 / 3) + (c1 % 3 + 1) % 3)];
                            const int a2 = tri[(size_t)c2], b2 = tri[(size_t)(3 * (c2 / 3) + (c2 % 3 + 1) % 3)];
                            if (wid[(size_t)a1] == wid[(size_t)a2]) { cplx[(size_t)P] = cplx[(size_t)Q] = 1; }
                            else if (!(a1 == b2 && b1 == a2)) { ++ss[(size_t)P]; ++ss[(size_t)Q]; addSnb(P, Q); addSnb(Q, P); pen(c1, prm.kSeam); pen(c2, prm.kSeam); }   /* tw = identity */
                        } else { cplx[(size_t)P] = cplx[(size_t)Q] = 1; }
                    }
                    i = j;
                }
            }
        }
        nwed.assign((size_t)W, 0);
        {
            std::vector<int> tmp;
            for (int v = 0; v < W; ++v) {
                if (head[(size_t)v] < 0) continue;
                tmp.clear();
                for (int c = head[(size_t)v]; c >= 0; c = nextC[(size_t)c]) {
                    if (trep[(size_t)(c / 3)] != c / 3) continue;
                    const int x = tri[(size_t)c];   /* tw = identity */
                    if (std::find(tmp.begin(), tmp.end(), x) == tmp.end()) tmp.push_back(x);
                }
                nwed[(size_t)v] = (uint8_t)std::min<size_t>(255, tmp.size());
            }
        }
        kind.assign((size_t)W, LOCK);
        for (int v = 0; v < W; ++v) {   /* :760 */
            if (head[(size_t)v] < 0) continue;
            uint8_t k = LOCK;
            const int spec = sb[(size_t)v] + ss[(size_t)v];
            if (cplx[(size_t)v]) k = LOCK;
            else if (spec == 0) k = (edgeCnt[(size_t)v] == triCnt[(size_t)v] && nwed[(size_t)v] == 1) ? MANI : LOCK;
            else if (spec == 2 && sb[(size_t)v] == 2) k = (edgeCnt[(size_t)v] == triCnt[(size_t)v] + 1 && nwed[(size_t)v] == 1) ? SLIDE : LOCK;
            else if (spec == 2 && ss[(size_t)v] == 2) k = (edgeCnt[(size_t)v] == triCnt[(size_t)v] && nwed[(size_t)v] <= 2) ? SLIDE : LOCK;
            kind[(size_t)v] = k;
            if (k == MANI) ++st.mani; else if (k == SLIDE) ++st.slide; else ++st.lock;
        }
        selfE.assign((size_t)NW, 0.0);
        for (int i = 0; i < NW; ++i) if (wid[(size_t)i] >= 0) selfE[(size_t)i] = aqEval(q[(size_t)i], &wp[3 * (size_t)wid[(size_t)i]], &at[5 * (size_t)i]);
        dead.assign((size_t)W, 0); blocked.assign((size_t)W, 0); dirty.assign((size_t)W, 0);
        for (int v = 0; v < W; ++v) if (head[(size_t)v] < 0) dead[(size_t)v] = 1;
        bcost.assign((size_t)W, kInf); btgt.assign((size_t)W, -1);
        heap.init(W);
        for (int v = 0; v < W; ++v) if (!dead[(size_t)v] && kind[(size_t)v] != LOCK) evalBest(v);
    }

    /* ---- run to the level targets (:810) ---- */
    void run(std::vector<Level>& L) {
        size_t li = 0;
        auto emit = [&]() { while (li < L.size() && nAlive <= L[li].target) snapshot(L[li++]); };
        emit();
        const int lastT = L.empty() ? 0 : L.back().target;
        Map m;
        std::vector<std::pair<double, int>> cs;
        while (!heap.empty() && nAlive > lastT && li < L.size()) {
            const int P = heap.top();
            ++st.pops;
            if ((st.pops & 255) == 0 && cancel != nullptr && cancel()) { st.cancelled = 1; return; }   /* no trailing snapshots */
            if (dirty[(size_t)P]) { ++st.dirtyPops; evalBest(P); continue; }
            const int R = btgt[(size_t)P];
            if (!valid(P, R, m)) {
                ++st.invalid;
                fanOf(P, fT, fK);
                gatherCands(P);
                cs.clear();
                for (auto& c : ca) { int a[8], b[8], n = 0; if (c.r != R && fullMap(c, a, b, n) && skinOK(a, b, n)) cs.push_back({ costFor(c.r, a, b, n), c.r }); }
                std::sort(cs.begin(), cs.end());
                bool found = false;
                for (auto& x : cs) {
                    Map mm;
                    if (valid(P, x.second, mm)) { bcost[(size_t)P] = x.first; btgt[(size_t)P] = x.second; heap.set(P, x.first); found = true; break; }
                }
                if (!found) { heap.remove(P); blocked[(size_t)P] = 1; btgt[(size_t)P] = -1; bcost[(size_t)P] = kInf; ++st.blocked; }
                continue;
            }
            collapse(P, R, m);
            emit();
            recost(R, P);
        }
        while (li < L.size()) { L[li].floor = true; snapshot(L[li++]); }
    }
};

}  // namespace

void build_ladder(const Mesh& m, double mx, const double* fracs, int nFracs, std::vector<Level>& out, const Params& p, Stats* st,
                  bool (*cancel)()) {
    const int T = m.nTris;
    out.clear();
    for (int i = 0; i < nFracs; ++i) { Level lo; lo.frac = fracs[i]; lo.target = (int)std::floor(fracs[i] * T + 0.5); out.push_back(lo); }
    std::stable_sort(out.begin(), out.end(), [](const Level& a, const Level& b) { return a.target > b.target; });
    Simp S;
    S.cancel = cancel;
    S.init(m, p, mx);
    S.run(out);
    if (st) *st = S.st;
}

uint64_t level_content_hash(const Level& lv) {   /* qd.cpp :904 */
    uint64_t sum = 0;
    for (int t = 0; t < lv.tris; ++t) {
        int w[3] = { lv.idx[3 * (size_t)t], lv.idx[3 * (size_t)t + 1], lv.idx[3 * (size_t)t + 2] };
        int mi = 0; if (w[1] < w[mi]) mi = 1; if (w[2] < w[mi]) mi = 2;
        const uint64_t w0 = (uint64_t)(uint32_t)w[mi], w1 = (uint64_t)(uint32_t)w[(mi + 1) % 3], w2 = (uint64_t)(uint32_t)w[(mi + 2) % 3];
        const uint64_t f = (uint64_t)(uint32_t)lv.face[(size_t)t];
        uint64_t tk = mix64((f << 32) ^ 0x51ED27F3ull);
        tk = mix64(tk ^ w0);
        tk = mix64(tk ^ w1);
        tk = mix64(tk ^ w2);
        sum += mix64(tk ^ 0x9E3779B97F4A7C15ull);
    }
    return sum;
}

}  // namespace qd_operator
