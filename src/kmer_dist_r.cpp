/*
 * kmer_dist_r.cpp -- pairwise distances of unaligned sequences: a k-mer
 * estimate for every pair, replaced by an exact banded alignment for the
 * pairs that the k-mers place close together.  Used by kmer_dist().
 *
 * kmer_dist_call(seqs, k, threshold, band, scores, indels, model, counts)
 *   seqs       character  upper-case sequences without gaps
 *   k          integer    k-mer length (1..32)
 *   threshold  double     pairs whose k-mer estimate is <= threshold are
 *                         aligned (Inf: every pair)
 *   band       integer    half-width of the alignment band around the
 *                         offset given by the shared k-mers
 *   scores     integer[4] match, mismatch, gap opening, gap extension
 *                         (mismatch and gaps negative)
 *   indels     integer    0: gap columns are ignored; 1: each internal gap
 *                         column is a difference (raw and JC69 only)
 *   model      integer    0 raw, 1 JC69, 2 K80, 3 TN93
 *   counts     integer    1: also return diff, sites, gaps, transitions and
 *                         containment
 *
 * Returns a list whose vectors hold the lower triangle in the order of an R
 * `dist` object: `d` (the distance under `model`), `p` (the uncorrected
 * distance), `aligned` and, with counts, `diff`, `sites`, `gaps`,
 * `transitions` (NA for pairs not aligned) and `containment`; and
 * `kmer_classes`, the proportions of A<->G, C<->T and transversions used
 * for the k-mer pairs.
 *
 * Models.  JC69: -3/4 ln(1 - 4p/3).  K80, Kimura's (1980) closed form,
 * -1/2 ln(1 - 2P - Q) - 1/4 ln(1 - 2Q), the two logarithms taken
 * separately.  TN93: Tamura and Nei (1993), with the base frequencies of
 * the two sequences at the compared sites (as the ABGD engine does).  For
 * an aligned pair, P (P1, P2) and Q are its transitions and transversions
 * over its compared sites.  A k-mer pair has only p: it is split in the
 * proportions of A<->G, C<->T and transversions pooled over all aligned
 * pairs, and TN93 uses the base frequencies of the two whole sequences.  A
 * pair too divergent for the model gets NaN.
 *
 * k-mer step.  The k-mers of a sequence are those with only A, C, G and T
 * (a k-mer holding any other code is skipped), kept as a sorted set of
 * 2-bit integers with the position of their first copy.  The most common
 * offset of the shared k-mers (position in one sequence minus position in
 * the other) places the two sequences against each other, which gives
 * their overlap.  The containment C, the fraction of the k-mers within the
 * overlap that are shared (of the sequence with fewer there), estimates the
 * chance that a k-mer escaped mutation, (1 - p)^k, so p = 1 - C^(1/k) (the
 * Poisson form -ln(C)/k of Mash is close to it for small p).  Counting only
 * the overlap makes partial or offset sequences comparable, like pairwise
 * deletion in an alignment.  Pairs that share no k-mer get p = 1.
 *
 * Alignment step.  Global alignment with affine gaps (Gotoh) in which the
 * end gaps are free, so either sequence may overhang the other, restricted
 * to the diagonals within `band` of the offset of the shared k-mers (of the
 * span of the two lengths when a sequence is too short for a k-mer).
 * Over the aligned columns between the first and last column where both
 * sequences have a base: `sites` counts the columns where both have A, C,
 * G or T and `diff` those that differ; `gaps` counts the columns with a gap
 * in one of them.  Columns with an ambiguity code are not counted (they
 * score 0 when compatible with the other base, as a mismatch otherwise).
 * p = diff / sites, or (diff + gaps) / (sites + gaps) with indels = 1.
 */

#include "shared_r.h"

#include <algorithm>
#include <array>
#include <cmath>
#include <cstdlib>
#include <cstddef>
#include <cstdint>
#include <limits>
#include <string>
#include <utility>
#include <vector>

using namespace delimtools;

namespace {

/* IUPAC code -> 4-bit set of bases (A 1, C 2, G 4, T 8); 0 for anything else */
inline unsigned char base_mask(char c)
{
  switch (c) {
  case 'A': return 1; case 'C': return 2; case 'G': return 4; case 'T': case 'U': return 8;
  case 'R': return 1 | 4; case 'Y': return 2 | 8; case 'S': return 2 | 4; case 'W': return 1 | 8;
  case 'K': return 4 | 8; case 'M': return 1 | 2;
  case 'B': return 2 | 4 | 8; case 'D': return 1 | 4 | 8; case 'H': return 1 | 2 | 8; case 'V': return 1 | 2 | 4;
  case 'N': case '?': return 15;
  default: return 15;   /* unknown symbols are read as N */
  }
}

inline bool single_base(unsigned char m) { return m == 1 || m == 2 || m == 4 || m == 8; }

/* the k-mers of a sequence that contain only A, C, G, T: `km` sorted, with
 * `pos` the first position of each; `starts` the same positions, sorted */
struct KmerSet {
  std::vector<uint64_t> km;
  std::vector<int> pos;
  std::vector<int> starts;
};

KmerSet kmer_set(const std::vector<unsigned char>& s, int k)
{
  KmerSet out;
  if ((int)s.size() < k) return out;
  std::vector<std::pair<uint64_t, int>> all;
  all.reserve(s.size());
  const uint64_t mask = (k == 32) ? ~(uint64_t)0 : (((uint64_t)1 << (2 * k)) - 1);
  uint64_t h = 0;
  int valid = 0;
  for (size_t i = 0; i < s.size(); i++) {
    int code;
    switch (s[i]) {
    case 1: code = 0; break; case 2: code = 1; break; case 4: code = 2; break; case 8: code = 3; break;
    default: code = -1;
    }
    if (code < 0) { valid = 0; h = 0; continue; }
    h = ((h << 2) | (uint64_t)code) & mask;
    if (++valid >= k) all.emplace_back(h, (int)i - k + 1);
  }
  std::sort(all.begin(), all.end());
  for (size_t i = 0; i < all.size(); i++) {
    if (i > 0 && all[i].first == all[i - 1].first) continue;   /* keep the first copy */
    out.km.push_back(all[i].first);
    out.pos.push_back(all[i].second);
  }
  out.starts = out.pos;
  std::sort(out.starts.begin(), out.starts.end());
  return out;
}

/* number of values of the sorted vector v within [lo, hi] */
size_t count_in(const std::vector<int>& v, int lo, int hi)
{
  if (hi < lo) return 0;
  return (size_t)(std::upper_bound(v.begin(), v.end(), hi) - std::lower_bound(v.begin(), v.end(), lo));
}

struct KmerCompare {
  bool any = false;      /* at least one shared k-mer */
  int offset = 0;        /* position in b minus position in a */
  int support = 0;       /* shared k-mers at that offset */
  double containment = 0;
};

/*
 * Shared k-mers of a and b.  Their most common offset (position in b minus
 * position in a; the one nearest 0 if tied) places the sequences against
 * each other; the containment is the fraction of the k-mers within their
 * overlap that are shared, out of the sequence with fewer k-mers there.
 */
KmerCompare compare_kmers(const KmerSet& A, const KmerSet& B, int la, int lb, int k,
                          std::vector<std::pair<int, int>>& buf, std::vector<int>& cnt)
{
  KmerCompare out;
  buf.clear();
  size_t i = 0, j = 0;
  while (i < A.km.size() && j < B.km.size()) {
    if (A.km[i] < B.km[j]) i++;
    else if (B.km[j] < A.km[i]) j++;
    else { buf.emplace_back(B.pos[j] - A.pos[i], A.pos[i]); i++; j++; }
  }
  if (buf.empty()) return out;
  out.any = true;
  /* count the k-mers of each offset (off + la indexes cnt, as an offset
   * lies in [1 - la, lb - 1]); the most common wins, then the one nearest
   * 0, then the smaller (negative) one */
  if ((int)cnt.size() < la + lb + 1) cnt.assign((size_t)(la + lb + 1), 0);
  int best = 0, best_n = 0;
  for (const auto& x : buf) {
    const int off = x.first, c = ++cnt[(size_t)(off + la)];
    if (c > best_n || (c == best_n && (std::abs(off) < std::abs(best) ||
                                       (std::abs(off) == std::abs(best) && off < best)))) {
      best = off;
      best_n = c;
    }
  }
  for (const auto& x : buf) cnt[(size_t)(x.first + la)] = 0;
  out.offset = best;
  out.support = best_n;
  /* the overlap, in the coordinates of a, and the k-mers starting in it */
  const int a0 = std::max(0, -best), a1 = std::min(la, lb - best);
  const size_t na = count_in(A.starts, a0, a1 - k);
  const size_t nb = count_in(B.starts, a0 + best, a1 + best - k);
  const size_t den = std::min(na, nb);
  size_t shared = 0;
  for (const auto& x : buf) if (x.second >= a0 && x.second <= a1 - k) shared++;
  out.containment = den > 0 ? std::min(1.0, (double)shared / (double)den) : 0.0;
  return out;
}

struct AlnCounts {
  int diff = 0, sites = 0, gaps = 0;
  int a0 = 0, a1 = 0, b0 = 0, b1 = 0; /* a[a0, a1) aligned with b[b0, b1) (0-based) */
  int ag = 0, ct = 0;                 /* A<->G and C<->T transitions */
  long base[4] = {0, 0, 0, 0};        /* A, C, G, T of both sequences at the compared sites */
};

inline int base_index(unsigned char m) { return m == 1 ? 0 : m == 2 ? 1 : m == 4 ? 2 : 3; }

/* ------------------------------------------------------------ distance models */

enum Model { RAW = 0, JC69 = 1, K80 = 2, TN93 = 3 };

double jc69(double p)
{
  const double a = 1.0 - 4.0 * p / 3.0;
  return a > 0 ? -0.75 * std::log(a) : R_NaN;
}

/* Kimura (1980): P transitions, Q transversions (proportions of sites) */
double k80(double P, double Q)
{
  const double a1 = 1.0 - 2.0 * P - Q, a2 = 1.0 - 2.0 * Q;
  if (a1 <= 0 || a2 <= 0) return R_NaN;
  return -0.5 * std::log(a1) - 0.25 * std::log(a2);
}

/* Tamura & Nei (1993): P1 A<->G, P2 C<->T, Q transversions, g base
 * frequencies (A, C, G, T); a term whose base-frequency product is 0 cannot
 * have substitutions of its class and contributes its limit, 0 */
double tn93(double P1, double P2, double Q, const double g[4])
{
  const double gR = g[0] + g[2], gY = g[1] + g[3];
  const double AG = g[0] * g[2], CT = g[1] * g[3];
  double d = 0;
  if (AG > 0) {
    const double a = 1.0 - gR * P1 / (2.0 * AG) - Q / (2.0 * gR);
    if (a <= 0) return R_NaN;
    d -= (2.0 * AG / gR) * std::log(a);
  } else if (P1 > 0) return R_NaN;
  if (CT > 0) {
    const double a = 1.0 - gY * P2 / (2.0 * CT) - Q / (2.0 * gY);
    if (a <= 0) return R_NaN;
    d -= (2.0 * CT / gY) * std::log(a);
  } else if (P2 > 0) return R_NaN;
  if (gR > 0 && gY > 0) {
    const double a = 1.0 - Q / (2.0 * gR * gY);
    if (a <= 0) return R_NaN;
    d -= 2.0 * (gR * gY - AG * gY / gR - CT * gR / gY) * std::log(a);
  } else if (Q > 0) return R_NaN;
  return d == 0 ? 0.0 : d;
}

/*
 * Banded overlap alignment (affine gaps, free end gaps) of a and b, and the
 * counts along its traceback.  Cell (i, j) pairs a[i-1] with b[j-1]; cells
 * whose diagonal j - i is outside [lo, hi] are not computed.
 */
class Aligner {
public:
  Aligner(int match, int mismatch, int gap_open, int gap_extend)
      : ma_(match), mm_(mismatch), go_(gap_open), ge_(gap_extend) {}

  AlnCounts align(const std::vector<unsigned char>& a, const std::vector<unsigned char>& b,
                  int lo, int hi)
  {
    const int la = (int)a.size(), lb = (int)b.size();
    /* cell (i, j) is stored in row i, column c = j - i - lo; its left
     * neighbour (i, j-1) is column c-1 of the same row, the one above
     * (i-1, j) column c+1 of row i-1 and the diagonal (i-1, j-1) column c */
    lo = std::max(lo, -la);
    hi = std::min(hi, lb);
    if (lo > hi) return AlnCounts();
    const int w = hi - lo + 1;
    const size_t cells = (size_t)(la + 1) * (size_t)w;
    if (H_.size() < cells) { H_.resize(cells); E_.resize(cells); F_.resize(cells); tb_.resize(cells); }
    std::fill(H_.begin(), H_.begin() + (std::ptrdiff_t)cells, NEG);
    std::fill(E_.begin(), E_.begin() + (std::ptrdiff_t)cells, NEG);
    std::fill(F_.begin(), F_.begin() + (std::ptrdiff_t)cells, NEG);
    int* H = H_.data();
    int* E = E_.data();
    int* F = F_.data();
    unsigned char* tb = tb_.data();
    const int gof = go_ + ge_;

    /* free leading end gaps: start anywhere on the top row or left column */
    for (int j = std::max(0, lo); j <= std::min(lb, hi); j++) H[j - lo] = 0;
    for (int i = std::max(1, -hi); i <= std::min(la, -lo); i++) H[(size_t)i * w + (size_t)(-i - lo)] = 0;

    for (int i = 1; i <= la; i++) {
      const int j0 = std::max(1, i + lo), j1 = std::min(lb, i + hi);
      int* Hr = H + (size_t)i * w;
      int* Er = E + (size_t)i * w;
      int* Fr = F + (size_t)i * w;
      const int* Hu = Hr - w;
      const int* Fu = Fr - w;
      unsigned char* tr = tb + (size_t)i * w;
      const unsigned char ai = a[(size_t)i - 1];
      for (int j = j0; j <= j1; j++) {
        const int c = j - i - lo;
        unsigned char t = 0;
        int e = NEG, f = NEG;
        if (c > 0) {                          /* gap in a: b[j-1] against a gap */
          const int ext = Er[c - 1] + ge_, opn = Hr[c - 1] + gof;
          if (ext >= opn) { e = ext; t |= 4; } else e = opn;
        }
        if (c + 1 < w) {                      /* gap in b: a[i-1] against a gap */
          const int ext = Fu[c + 1] + ge_, opn = Hu[c + 1] + gof;
          if (ext >= opn) { f = ext; t |= 8; } else f = opn;
        }
        int h = Hu[c] + score(ai, b[(size_t)j - 1]);
        unsigned char src = 0;
        if (e > h) { h = e; src = 1; }
        if (f > h) { h = f; src = 2; }
        if (h < NEG) h = NEG;                 /* keep unreachable cells from drifting */
        Hr[c] = h;
        Er[c] = e < NEG ? NEG : e;
        Fr[c] = f < NEG ? NEG : f;
        tr[c] = (unsigned char)(t | src);
      }
    }
    auto at = [&](int i, int j) { return (size_t)i * w + (size_t)(j - i - lo); };
    auto in_band = [&](int i, int j) { return j >= 0 && j <= lb && j - i >= lo && j - i <= hi; };

    /* free trailing end gaps: end anywhere on the bottom row or right column */
    int best = NEG, bi = 0, bj = 0;
    for (int j = std::max(0, la + lo); j <= std::min(lb, la + hi); j++) {
      const int v = H[at(la, j)];
      if (v > best) { best = v; bi = la; bj = j; }
    }
    for (int i = 0; i <= la; i++) {
      if (!in_band(i, lb)) continue;
      const int v = H[at(i, lb)];
      if (v > best) { best = v; bi = i; bj = lb; }
    }

    AlnCounts out;
    out.a1 = bi;
    out.b1 = bj;
    int i = bi, j = bj, state = 0;            /* 0 H, 1 E, 2 F */
    while (i > 0 && j > 0) {
      const unsigned char t = tb[at(i, j)];
      if (state == 0) {
        const int src = t & 3;
        if (src == 0) {
          const unsigned char x = a[(size_t)i - 1], y = b[(size_t)j - 1];
          if (single_base(x) && single_base(y)) {
            out.sites++;
            out.base[base_index(x)]++;
            out.base[base_index(y)]++;
            if (x != y) {
              out.diff++;
              if ((x | y) == (1 | 4)) out.ag++;
              else if ((x | y) == (2 | 8)) out.ct++;
            }
          }
          i--; j--;
        } else {
          state = src;
        }
      } else if (state == 1) {                /* b[j-1] against a gap */
        out.gaps++;
        const bool ext = t & 4;
        j--;
        if (!ext) state = 0;
      } else {                                /* a[i-1] against a gap */
        out.gaps++;
        const bool ext = t & 8;
        i--;
        if (!ext) state = 0;
      }
    }
    out.a0 = i;
    out.b0 = j;
    return out;
  }

private:
  static constexpr int NEG = std::numeric_limits<int>::min() / 4;
  int ma_, mm_, go_, ge_;
  std::vector<int> H_, E_, F_;
  std::vector<unsigned char> tb_;

  int score(unsigned char x, unsigned char y) const
  {
    if (single_base(x) && single_base(y)) return x == y ? ma_ : mm_;
    return (x & y) ? 0 : mm_;
  }
};

SEXP kmer_dist(SEXP seqs_r, SEXP k_r, SEXP threshold_r, SEXP band_r, SEXP scores_r,
               SEXP indels_r, SEXP model_r, SEXP counts_r)
{
  const R_xlen_t n = Rf_xlength(seqs_r);
  const int k = Rf_asInteger(k_r);
  const double threshold = Rf_asReal(threshold_r);
  const int band = Rf_asInteger(band_r);
  const int indels = Rf_asInteger(indels_r);
  const int model = Rf_asInteger(model_r);
  const bool counts = Rf_asInteger(counts_r) != 0;
  if (k < 1 || k > 32) throw RError("kmer_dist_call: k must be between 1 and 32");
  if (band < 0) throw RError("kmer_dist_call: band must be non-negative");
  if (Rf_xlength(scores_r) != 4) throw RError("kmer_dist_call: scores must have 4 values");
  if (model < RAW || model > TN93) throw RError("kmer_dist_call: unknown model");
  if (indels && model > JC69) throw RError("kmer_dist_call: indels can be counted only with raw or JC69");
  const int* sc = INTEGER(scores_r);

  std::vector<std::vector<unsigned char>> seqs((size_t)n);
  std::vector<KmerSet> kmers((size_t)n);
  std::vector<std::array<long, 4>> comp((size_t)n);      /* A, C, G, T of each sequence */
  for (R_xlen_t i = 0; i < n; i++) {
    const char* s = CHAR(STRING_ELT(seqs_r, i));
    std::vector<unsigned char>& v = seqs[(size_t)i];
    comp[(size_t)i].fill(0);
    for (; *s; s++) {
      const unsigned char m = base_mask(*s);
      v.push_back(m);
      if (single_base(m)) comp[(size_t)i][(size_t)base_index(m)]++;
    }
    kmers[(size_t)i] = kmer_set(v, k);
  }

  const R_xlen_t np = n * (n - 1) / 2;
  SEXP result = PROTECT(alloc_named_list({"d", "p", "aligned", "diff", "sites", "gaps",
                                          "transitions", "containment", "kmer_classes"}));
  SEXP d_r = Rf_allocVector(REALSXP, np);
  SET_VECTOR_ELT(result, 0, d_r);
  SEXP p_r = Rf_allocVector(REALSXP, np);
  SET_VECTOR_ELT(result, 1, p_r);
  SEXP al_r = Rf_allocVector(LGLSXP, np);
  SET_VECTOR_ELT(result, 2, al_r);
  double* dist = REAL(d_r);
  double* p = REAL(p_r);
  int* al = LOGICAL(al_r);
  int *df = nullptr, *st = nullptr, *gp = nullptr, *ts = nullptr;
  double* cn = nullptr;
  if (counts) {
    SEXP x;
    x = Rf_allocVector(INTSXP, np); SET_VECTOR_ELT(result, 3, x); df = INTEGER(x);
    x = Rf_allocVector(INTSXP, np); SET_VECTOR_ELT(result, 4, x); st = INTEGER(x);
    x = Rf_allocVector(INTSXP, np); SET_VECTOR_ELT(result, 5, x); gp = INTEGER(x);
    x = Rf_allocVector(INTSXP, np); SET_VECTOR_ELT(result, 6, x); ts = INTEGER(x);
    x = Rf_allocVector(REALSXP, np); SET_VECTOR_ELT(result, 7, x); cn = REAL(x);
  }

  /* pass 1: every pair; the aligned ones get their model distance from
   * their own counts, and their substitutions are pooled */
  double pool[3] = {0, 0, 0};                 /* A<->G, C<->T, transversions */
  Aligner aligner(sc[0], sc[1], sc[2], sc[3]);
  std::vector<std::pair<int, int>> buf;
  std::vector<int> cnt;
  R_xlen_t pos = 0;
  for (R_xlen_t j = 0; j < n; j++) {           /* dist order: column j, rows j+1..n-1 */
    check_user_interrupt();
    for (R_xlen_t i = j + 1; i < n; i++, pos++) {
      const std::vector<unsigned char>& a = seqs[(size_t)i];
      const std::vector<unsigned char>& b = seqs[(size_t)j];
      const int la = (int)a.size(), lb = (int)b.size();
      const KmerSet& A = kmers[(size_t)i];
      const KmerSet& B = kmers[(size_t)j];
      const bool short_seq = A.km.empty() || B.km.empty();   /* too short for a k-mer */
      double c = NA_REAL, pk = 1.0;
      int lo = std::min(0, lb - la) - band, hi = std::max(0, lb - la) + band;
      if (!short_seq) {
        const KmerCompare kc = compare_kmers(A, B, la, lb, k, buf, cnt);
        c = kc.containment;
        pk = c > 0 ? 1.0 - std::pow(c, 1.0 / k) : 1.0;
        if (kc.any) { lo = kc.offset - band; hi = kc.offset + band; }
      }
      double pp = pk, dd = NA_REAL;
      int d = NA_INTEGER, s = NA_INTEGER, g = NA_INTEGER, t = NA_INTEGER;
      bool aligned = false;
      if (short_seq || pk <= threshold) {
        const AlnCounts ac = aligner.align(a, b, lo, hi);
        const double num = ac.diff + (indels ? ac.gaps : 0);
        const double den = ac.sites + (indels ? ac.gaps : 0);
        if (den > 0) {
          pp = num / den;
          aligned = true;
          d = ac.diff; s = ac.sites; g = ac.gaps; t = ac.ag + ac.ct;
          const int tv = ac.diff - ac.ag - ac.ct;
          pool[0] += ac.ag; pool[1] += ac.ct; pool[2] += tv;
          switch (model) {
          case RAW: dd = pp; break;
          case JC69: dd = jc69(pp); break;
          case K80:
            dd = ac.sites > 0 ? k80((double)(ac.ag + ac.ct) / ac.sites, (double)tv / ac.sites) : R_NaN;
            break;
          case TN93: {
            double fr[4];
            for (int q = 0; q < 4; q++) fr[q] = ac.base[q] / (2.0 * ac.sites);
            dd = tn93((double)ac.ag / ac.sites, (double)ac.ct / ac.sites, (double)tv / ac.sites, fr);
            break;
          }
          }
        } else if (short_seq) {
          pp = NA_REAL;                        /* nothing to compare */
        }
      }
      p[pos] = pp;
      dist[pos] = dd;
      al[pos] = aligned ? 1 : 0;
      if (counts) { df[pos] = d; st[pos] = s; gp[pos] = g; ts[pos] = t; cn[pos] = c; }
    }
  }

  /* pass 2: the k-mer pairs.  Their distance p is split into A<->G, C<->T
   * and transversions in the proportions pooled over the aligned pairs (the
   * Jukes-Cantor proportions, 1/6, 1/6 and 2/3, if they have none), with the
   * base frequencies of the two sequences */
  const double tot = pool[0] + pool[1] + pool[2];
  double frac[3] = {1.0 / 6.0, 1.0 / 6.0, 2.0 / 3.0};
  if (tot > 0) for (int q = 0; q < 3; q++) frac[q] = pool[q] / tot;
  pos = 0;
  for (R_xlen_t j = 0; j < n; j++) {
    for (R_xlen_t i = j + 1; i < n; i++, pos++) {
      if (al[pos] || ISNA(p[pos])) continue;
      const double pp = p[pos];
      switch (model) {
      case RAW: dist[pos] = pp; break;
      case JC69: dist[pos] = jc69(pp); break;
      case K80: dist[pos] = k80(pp * (frac[0] + frac[1]), pp * frac[2]); break;
      case TN93: {
        double fr[4];
        double sum = 0;
        for (int q = 0; q < 4; q++) sum += (double)(comp[(size_t)i][(size_t)q] + comp[(size_t)j][(size_t)q]);
        for (int q = 0; q < 4; q++)
          fr[q] = sum > 0 ? (double)(comp[(size_t)i][(size_t)q] + comp[(size_t)j][(size_t)q]) / sum : 0.25;
        dist[pos] = tn93(pp * frac[0], pp * frac[1], pp * frac[2], fr);
        break;
      }
      }
    }
  }
  SEXP kc_r = Rf_allocVector(REALSXP, 3);
  SET_VECTOR_ELT(result, 8, kc_r);
  for (int q = 0; q < 3; q++) REAL(kc_r)[q] = frac[q];

  UNPROTECT(1);
  return result;
}

/* a sequence as 4-bit base sets (see base_mask) */
std::vector<unsigned char> encode(const char* s)
{
  std::vector<unsigned char> v;
  for (; *s; s++) v.push_back(base_mask(*s));
  return v;
}

/* the reverse complement of a sequence of base sets */
std::vector<unsigned char> revcomp(const std::vector<unsigned char>& v)
{
  std::vector<unsigned char> r(v.rbegin(), v.rend());
  for (auto& m : r)                           /* A 1 <-> T 8, C 2 <-> G 4 */
    m = (unsigned char)(((m & 1) << 3) | ((m & 2) << 1) | ((m & 4) >> 1) | ((m & 8) >> 3));
  return r;
}

/*
 * kmer_offsets_call(seqs, k): for every pair, in `dist` order (sequence a
 * = row i, b = column j, i > j), the most common offset of their shared
 * k-mers (position in b minus position in a; NA if they share none), its
 * support (the number of shared k-mers at that offset), and support_rc,
 * the same support with a reverse-complemented (equal to that with b
 * reverse-complemented).
 */
SEXP kmer_offsets(SEXP seqs_r, SEXP k_r)
{
  const R_xlen_t n = Rf_xlength(seqs_r);
  const int k = Rf_asInteger(k_r);
  if (k < 1 || k > 32) throw RError("kmer_offsets_call: k must be between 1 and 32");
  std::vector<std::vector<unsigned char>> seqs((size_t)n);
  std::vector<KmerSet> kmers((size_t)n), kmers_rc((size_t)n);
  for (R_xlen_t i = 0; i < n; i++) {
    seqs[(size_t)i] = encode(CHAR(STRING_ELT(seqs_r, i)));
    kmers[(size_t)i] = kmer_set(seqs[(size_t)i], k);
    kmers_rc[(size_t)i] = kmer_set(revcomp(seqs[(size_t)i]), k);
  }
  const R_xlen_t np = n * (n - 1) / 2;
  SEXP result = PROTECT(alloc_named_list({"offset", "support", "support_rc"}));
  SEXP off_r = Rf_allocVector(INTSXP, np);
  SET_VECTOR_ELT(result, 0, off_r);
  SEXP sup_r = Rf_allocVector(INTSXP, np);
  SET_VECTOR_ELT(result, 1, sup_r);
  SEXP rc_r = Rf_allocVector(INTSXP, np);
  SET_VECTOR_ELT(result, 2, rc_r);
  int* off = INTEGER(off_r);
  int* sup = INTEGER(sup_r);
  int* suprc = INTEGER(rc_r);
  std::vector<std::pair<int, int>> buf;
  std::vector<int> cnt;
  R_xlen_t pos = 0;
  for (R_xlen_t j = 0; j < n; j++) {
    check_user_interrupt();
    for (R_xlen_t i = j + 1; i < n; i++, pos++) {
      const KmerSet& A = kmers[(size_t)i];
      const KmerSet& B = kmers[(size_t)j];
      off[pos] = NA_INTEGER; sup[pos] = 0; suprc[pos] = 0;
      if (A.km.empty() || B.km.empty()) continue;
      const int la = (int)seqs[(size_t)i].size(), lb = (int)seqs[(size_t)j].size();
      const KmerCompare kc = compare_kmers(A, B, la, lb, k, buf, cnt);
      if (kc.any) { off[pos] = kc.offset; sup[pos] = kc.support; }
      const KmerCompare kr = compare_kmers(kmers_rc[(size_t)i], B, la, lb, k, buf, cnt);
      if (kr.any) suprc[pos] = kr.support;
    }
  }
  UNPROTECT(1);
  return result;
}

/*
 * kmer_align_call(a, b, scores): overlap alignment of two sequences over
 * every diagonal (no band).  Returns the integer vector offset (position
 * in b minus position in a at the start of the alignment), sites, diff,
 * gaps, a0, a1, b0, b1 (a[a0, a1) aligned with b[b0, b1), 0-based).
 */
SEXP kmer_align(SEXP a_r, SEXP b_r, SEXP scores_r)
{
  if (Rf_xlength(scores_r) != 4) throw RError("kmer_align_call: scores must have 4 values");
  const int* sc = INTEGER(scores_r);
  const std::vector<unsigned char> a = encode(CHAR(STRING_ELT(a_r, 0)));
  const std::vector<unsigned char> b = encode(CHAR(STRING_ELT(b_r, 0)));
  Aligner aligner(sc[0], sc[1], sc[2], sc[3]);
  const AlnCounts ac = aligner.align(a, b, -(int)a.size(), (int)b.size());
  SEXP out = PROTECT(Rf_allocVector(INTSXP, 8));
  int* o = INTEGER(out);
  o[0] = ac.b0 - ac.a0; o[1] = ac.sites; o[2] = ac.diff; o[3] = ac.gaps;
  o[4] = ac.a0; o[5] = ac.a1; o[6] = ac.b0; o[7] = ac.b1;
  UNPROTECT(1);
  return out;
}

} // namespace

extern "C" SEXP kmer_dist_call(SEXP seqs_r, SEXP k_r, SEXP threshold_r, SEXP band_r,
                               SEXP scores_r, SEXP indels_r, SEXP model_r, SEXP counts_r)
{
  return guarded_call([&] {
    return kmer_dist(seqs_r, k_r, threshold_r, band_r, scores_r, indels_r, model_r, counts_r);
  });
}

extern "C" SEXP kmer_offsets_call(SEXP seqs_r, SEXP k_r)
{
  return guarded_call([&] { return kmer_offsets(seqs_r, k_r); });
}

extern "C" SEXP kmer_align_call(SEXP a_r, SEXP b_r, SEXP scores_r)
{
  return guarded_call([&] { return kmer_align(a_r, b_r, scores_r); });
}
