/*
 * abgd_core.cpp -- ABGD core algorithm, C++ port of abgdCore.c.
 *
 *   Copyright (C) 2008-2013 G Achaz (original C code)
 *
 *   This program is free software; you can redistribute it and/or
 *   modify it under the terms of the GNU Lesser General Public License
 *   as published by the Free Software Foundation; either version 2.1
 *   of the License, or (at your option) any later version.
 *
 *   This program is distributed in the hope that it will be useful,
 *   but WITHOUT ANY WARRANTY; without even the implied warranty of
 *   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 *   GNU Lesser General Public License for more details.
 *
 * Rank pairwise distances and find a gap in their density, devised to find
 * the limit between population and species (with/for N. Puillandre).
 *
 * Floating-point expressions are kept exactly as in the original so that
 * results are bit-identical.
 */

#include "abgd.h"
#include "shared_seqbits.h"
#include "shared_r.h"

#include <cmath>
#include <cstdlib>
#include <cstdio>
#include <cstring>
#include <functional>
#include <unordered_map>
#include <utility>

namespace delimtools {
namespace abgd {

void DistanceMatrix::resize(long nseq)
{
  n = nseq;
  names.assign(static_cast<size_t>(nseq), std::string());
  dist.assign(static_cast<size_t>(nseq),
              std::vector<double>(static_cast<size_t>(nseq), 0.0));
}

namespace {

[[noreturn]] void fatal(int code)
{
  char buf[64];
  std::snprintf(buf, sizeof(buf), "abgd: fatal error (code %d)", code);
  throw RError(buf);
}

/* qsort comparator of the original (SIGN of the difference; NaN -> -1). */
int increase(const void* v1, const void* v2)
{
  const double d = *static_cast<const double*>(v1) - *static_cast<const double*>(v2);
  return (d > 0) ? 1 : ((d == 0) ? 0 : -1);
}

/* The original ABS(x) macro was (((x)>0)?(x):(-x)); applied to `i-top` the
 * unparenthesised -x expands to -i-top.  Kept verbatim. */
inline long abs_i_minus_top(long i, long top)
{
  return ((i - top) > 0) ? (i - top) : (-i - top);
}

/*
 * Compute the derivative using window `winsiz` and find its maximal value:
 * scan for a peak and find its summit using both sides.
 */
Peak find_first_peak(const double* Array, long N, int winsiz, short output_slope,
                     const double* Pi, double PriorDist, double minSlopeIncrease)
{
  long i, top = 0;
  double SlopeMax;
  double Mean_dist = 0.0;
  Peak my_abgd;
  long wt, ct;

  my_abgd.Dist = -1;
  my_abgd.Rank = -1;
  my_abgd.theta_hat = 0;

  std::vector<double> Slope(static_cast<size_t>(N - winsiz + 1));

  for (i = 0; i <= N - winsiz; i++)
    Slope[i] = (Array[i + winsiz - 1] - Array[i]) / (double)(winsiz - 1);

  for (i = 1; i < N && Array[i] <= PriorDist; i++) {}
  my_abgd.theta_hat = Pi[i - 1];

  if (output_slope)
    for (i = 0; i <= N - winsiz; i++)
      Rprintf("slope %ld %.10f ; dist %ld %f\n", i, Slope[i], i, Array[i]);

  i = 0;
  top = 0;
  my_abgd.Dist = -1;
  my_abgd.Rank = -1;

  SlopeMax = Slope[0];
  for (i = 1; i < N - winsiz && Array[i + winsiz] <= PriorDist; i++) {
    if (Slope[i] > SlopeMax) SlopeMax = Slope[i];
  }

  while (i < N - winsiz) {
    while (i < N - winsiz && Slope[i + 1] >= Slope[i]) /* local maximum */
      i++;

    top = i;
    while (i < N - winsiz && abs_i_minus_top(i, top) <= winsiz / 10) {
      /* explore winsiz/10 from slope[top] on the right */
      if (Slope[i] > Slope[top]) top = i;
      i++;
    }

    Mean_dist = 0;
    ct = top;

    for (wt = winsiz - 1; wt >= 2; wt--) {
      if (Array[ct + wt - 1] - Array[ct] < Array[ct + 1 + wt - 1] - Array[ct + 1] &&
          ct < N - wt - 1)
        ct++;
    }
    Mean_dist = (Array[ct] + Array[ct + 1]) / 2.0;

    if (Mean_dist > 2.581 * 2 * my_abgd.theta_hat &&
        Slope[top] > minSlopeIncrease * SlopeMax) {

      my_abgd.Dist = Mean_dist;
      my_abgd.Rank = ct + 0.5;
      my_abgd.theta_hat = Pi[ct];

      if (Pi[ct] <= my_abgd.theta_hat && my_abgd.Rank == -1) {
        SlopeMax = 0;
        i = 0;
        top = 0;
      } else {
        break;
      }
    } else {
      SlopeMax = (Slope[top] > SlopeMax && Pi[ct] <= my_abgd.theta_hat) ? Slope[top]
                                                                        : SlopeMax;
      i = (top > ct) ? top + 1 : ct + 1;
      while (i < N - winsiz && Slope[i + 1] <= Slope[i]) /* go downhill */
        i++;
    }
  }

  return my_abgd;
}

/* ---------------------------------------------------------------- distances */

[[noreturn]] void no_common_site(const DistanceMatrix& m, int a, int b)
{
  char buf[1024];
  std::snprintf(buf, sizeof(buf),
                "Sequence %s and %s have no common site. Distance can't be computed. Bye",
                m.names[a].c_str(), m.names[b].c_str());
  throw RError(buf);
}

void distance_simple(const SeqBits& bits, DistanceMatrix& m)
{
  const int nseq = (int)m.n;
  const long l = bits.length();
  for (int a = 0; a < nseq - 1; a++) {
    m.dist[a][a] = 0;
    for (int b = a + 1; b < nseq; b++) {
      const SeqBits::DiffCounts c = bits.diff_counts((size_t)a, (size_t)b);
      if (l - c.gap == 0) no_common_site(m, a, b);
      const double v = ((double)c.diff + 1) / (double)(l - c.gap_or_n + 1);
      m.dist[a][b] = m.dist[b][a] = v;
    }
  }
}

/* Jukes-Cantor; gaps and N are not taken into account. */
void distance_jc69(const SeqBits& bits, DistanceMatrix& m)
{
  const int nseq = (int)m.n;
  const long l = bits.length();
  for (int a = 0; a < nseq - 1; a++) {
    m.dist[a][a] = 0;
    for (int b = a + 1; b < nseq; b++) {
      const SeqBits::DiffCounts c = bits.diff_counts((size_t)a, (size_t)b);
      if (l - c.gap == 0) no_common_site(m, a, b);
      const long newl = l - c.gap_or_n; /* sites where neither is '-' or 'N' */
      double v = (double)c.diff, h;
      if (newl != 0) v = v / (double)newl;
      if (v > 0.74) v = 0.74;
      h = (-3.0 / 4.0) * std::log(1.0 - ((4.0 / 3.0) * v));
      if (h == -0) h = 0;
      m.dist[a][b] = m.dist[b][a] = h;
    }
  }
  Rprintf("doneJC\n");
}

double P_given_t_R(double t, double R)
{
  return 0.25 - 0.5 * std::exp(-t * (2 * R + 1) / (R + 1)) + 0.25 * std::exp(-2 * t / (R + 1));
}
double Q_given_t_R(double t, double R)
{
  return 0.5 - 0.5 * std::exp(-2 * t / (R + 1));
}
double logL_given_t_R(long nsites, long n_tsv, long n_tsi, double t, double R)
{
  return nsites * std::log(0.25) +
         (nsites - n_tsv - n_tsi) * std::log(1.00 - P_given_t_R(t, R) - Q_given_t_R(t, R)) +
         n_tsi * std::log(P_given_t_R(t, R)) +
         n_tsv * std::log(Q_given_t_R(t, R));
}

double compute_k80(long nsites, long n_tsv, long n_tsi)
{
  double Q = n_tsv / (double)nsites, P = n_tsi / (double)nsites;
  return -0.25 * std::log((1 - 2 * Q) * (1 - 2 * P - Q) * (1 - 2 * P - Q));
}

double find_ML_t_given_R(double R, long nsites, long n_tsv, long n_tsi)
{
  double t = compute_k80(nsites, n_tsv, n_tsi);
  const double epsilon = 1e-7;
  double eps = 1e-3;

  while (eps >= epsilon) {
    while (logL_given_t_R(nsites, n_tsv, n_tsi, t + eps, R) >
           logL_given_t_R(nsites, n_tsv, n_tsi, t, R))
      t += eps;
    while (logL_given_t_R(nsites, n_tsv, n_tsi, t - eps, R) >
           logL_given_t_R(nsites, n_tsv, n_tsi, t, R))
      t -= eps;
    eps *= 0.1;
  }
  return t;
}

/*
 * K80 by maximum likelihood with the transition/transversion ratio fixed at
 * m.ratio_ts_tv (the original -d 0).  The stepwise search depends only on
 * (compared sites, transversions, transitions), so each distinct triple is
 * searched once and reused: the result is bit-identical to searching every
 * pair.
 */
struct K80Key {
  long nsites, tsv, tsi;
  bool operator==(const K80Key& o) const
  {
    return nsites == o.nsites && tsv == o.tsv && tsi == o.tsi;
  }
};
struct K80KeyHash {
  size_t operator()(const K80Key& k) const
  {
    size_t h = std::hash<long>()(k.nsites);
    h ^= std::hash<long>()(k.tsv) + 0x9e3779b97f4a7c15ULL + (h << 6) + (h >> 2);
    h ^= std::hash<long>()(k.tsi) + 0x9e3779b97f4a7c15ULL + (h << 6) + (h >> 2);
    return h;
  }
};

void distance_k80(const SeqBits& bits, DistanceMatrix& m)
{
  const int nseq = (int)m.n;
  const long l = bits.length();
  std::unordered_map<K80Key, double, K80KeyHash> cache;
  for (int i = 0; i < nseq; i++) {
    Rprintf("seq:%d\n", i);
    m.dist[i][i] = 0;
    for (int j = i + 1; j < nseq; j++) {
      const SeqBits::K80Counts c = bits.k80_counts((size_t)i, (size_t)j);
      if (l - c.gap == 0) no_common_site(m, i, j);
      const K80Key key{l - c.gap, c.tsv, c.tsi};
      auto it = cache.find(key);
      if (it == cache.end())
        it = cache.emplace(key, find_ML_t_given_R(m.ratio_ts_tv, key.nsites, key.tsv, key.tsi))
                 .first;
      m.dist[i][j] = m.dist[j][i] = it->second;
      if (m.dist[i][j] == -0) m.dist[i][j] = m.dist[j][i] = 0;
    }
  }
}

/*
 * K80 by Kimura's (1980) closed form, d = -1/2 ln(1 - 2P - Q) - 1/4 ln(1 - 2Q),
 * with the ratio estimated from each pair (as in ape::dist.dna and MEGA);
 * m.ratio_ts_tv is not used.  The counts are those of the likelihood
 * version: P and Q are transitions and transversions over the sites where
 * neither sequence has a gap.  A pair for which the formula is undefined
 * (2P + Q >= 1 or Q >= 1/2) is an error.  The two logarithms are taken
 * separately, as in ape::dist.dna.
 */
void distance_k80_formula(const SeqBits& bits, DistanceMatrix& m)
{
  const int nseq = (int)m.n;
  const long l = bits.length();
  for (int i = 0; i < nseq; i++) m.dist[i][i] = 0;
  for (int i = 0; i < nseq - 1; i++) {
    for (int j = i + 1; j < nseq; j++) {
      const SeqBits::K80Counts c = bits.k80_counts((size_t)i, (size_t)j);
      if (l - c.gap == 0) no_common_site(m, i, j);
      const double nsites = (double)(l - c.gap);
      const double P = c.tsi / nsites, Q = c.tsv / nsites;
      const double a1 = 1.0 - 2.0 * P - Q, a2 = 1.0 - 2.0 * Q;
      /* both arguments must be checked: compute_k80() squares a1, so a
         negative a1 would give a finite but meaningless value */
      double d = (a1 > 0 && a2 > 0) ? -0.5 * std::log(a1) - 0.25 * std::log(a2)
                                    : HUGE_VAL;
      if (!std::isfinite(d)) {
        char buf[1024];
        std::snprintf(buf, sizeof(buf),
                      "K80 distance between %s and %s cannot be computed (sequences too "
                      "divergent for the model). Use another model.",
                      m.names[i].c_str(), m.names[j].c_str());
        throw RError(buf);
      }
      if (d == -0) d = 0;
      m.dist[i][j] = m.dist[j][i] = d;
    }
  }
}

/*
 * Tamura & Nei (1993) distance, computed pair by pair.
 *
 * Only sites where both sequences carry an unambiguous base (A, C, G, T) are
 * compared; gaps, N and other IUPAC ambiguity codes are skipped for that
 * pair.  P1 and P2 are the proportions of A<->G and C<->T transitions, Q the
 * proportion of transversions, and the base frequencies are those of the two
 * sequences over the compared sites.  A term whose base-frequency product is
 * zero (e.g. no G in either sequence) cannot have any substitution of its own
 * class and contributes 0, its limit.
 *
 * The original never incremented the site count nor reset the transition
 * counters between pairs, so every distance came out NaN.
 */
void distance_tn93(const SeqBits& bits, DistanceMatrix& m)
{
  const int nseq = (int)m.n;
  const long l = bits.length();

  for (int a = 0; a < nseq; a++) m.dist[a][a] = 0;

  for (int a = 0; a < nseq - 1; a++) {
    for (int b = a + 1; b < nseq; b++) {
      const SeqBits::TN93Counts c = bits.tn93_counts((size_t)a, (size_t)b);
      if (l - c.gap == 0) no_common_site(m, a, b);
      const long nsites = c.nsites;
      if (nsites == 0) no_common_site(m, a, b);

      const double P1 = c.ag / (double)nsites;
      const double P2 = c.ct / (double)nsites;
      const double Q = c.tv / (double)nsites;
      const double gA = (double)c.base[0] / (2.0 * nsites), gC = (double)c.base[1] / (2.0 * nsites);
      const double gG = (double)c.base[2] / (2.0 * nsites), gT = (double)c.base[3] / (2.0 * nsites);
      const double gR = gA + gG, gY = gC + gT;

      const double AG = gA * gG, CT = gC * gT;
      double d = 0;
      if (AG > 0) d -= (2.0 * AG / gR) * std::log(1.0 - gR * P1 / (2.0 * AG) - Q / (2.0 * gR));
      if (CT > 0) d -= (2.0 * CT / gY) * std::log(1.0 - gY * P2 / (2.0 * CT) - Q / (2.0 * gY));
      if (gR > 0 && gY > 0)
        d -= 2.0 * (gR * gY - AG * gY / gR - CT * gR / gY) *
             std::log(1.0 - Q / (2.0 * gR * gY));

      if (!std::isfinite(d)) {
        char buf[1024];
        std::snprintf(buf, sizeof(buf),
                      "TN93 distance between %s and %s cannot be computed (sequences too "
                      "divergent for the model). Use another model.",
                      m.names[a].c_str(), m.names[b].c_str());
        throw RError(buf);
      }
      if (d == -0) d = 0;
      m.dist[a][b] = m.dist[b][a] = d;
    }
  }
}

} // namespace

/* Fasta alignment -> distance matrix using `method`. */
DistanceMatrix get_dist_mat(const std::vector<FastaSeq>& seqs, int method, float ts_tv)
{
  void (*distance)(const SeqBits&, DistanceMatrix&) = nullptr;

  switch (method) {
  case K80:    distance = distance_k80;    Rprintf("Kimura distance\n");       break;
  case K80_FORMULA:
    distance = distance_k80_formula;
    Rprintf("Kimura distance (closed form)\n");
    break;
  case JC69:   distance = distance_jc69;   Rprintf("Jukes Cantor distance\n"); break;
  case TN93:   distance = distance_tn93;   Rprintf("Tamura-Nei distance\n");  break;
  case SIMPLE: distance = distance_simple; Rprintf("Simple distance\n");       break;
  default: throw RError("abgd: unknown distance model");
  }

  DistanceMatrix m;
  m.resize((long)seqs.size());
  m.ratio_ts_tv = ts_tv;
  for (size_t a = 0; a < seqs.size(); a++) m.names[a] = seqs[a].name;

  /* every sequence must have as many sites as the first one: the per-site
     loops of the original read past the end of shorter sequences */
  const long length = (long)std::strlen(seqs[0].seq.c_str());
  std::vector<const std::string*> seq_ptrs(seqs.size());
  for (size_t a = 0; a < seqs.size(); a++) {
    if ((long)seqs[a].seq.size() != length) {
      char buf[1024];
      std::snprintf(buf, sizeof(buf),
                    "abgd: sequences are not aligned (%s has %ld sites, %s has %ld)",
                    seqs[0].name.c_str(), length, seqs[a].name.c_str(),
                    (long)seqs[a].seq.size());
      throw RError(buf);
    }
    seq_ptrs[a] = &seqs[a].seq;
  }

  try {
    const SeqBits bits(seq_ptrs, length);
    distance(bits, m);
  } catch (const std::invalid_argument& e) {
    throw RError(std::string("abgd: ") + e.what());
  }
  return m;
}

/* Check that names are unique and not prefixes followed by a space. */
bool check_names(const std::vector<FastaSeq>& seqs)
{
  const int nbseq = (int)seqs.size();
  for (int i = 0; i < nbseq - 1; i++)
    for (int j = i + 1; j < nbseq; j++) {
      const char* ni = seqs[i].name.c_str();
      const char* nj = seqs[j].name.c_str();
      if (std::strcmp(ni, nj) == 0) {
        Rprintf("seq %d: %s and seq %d: %s have same name\n", i + 1, ni, j + 1, nj);
        return false;
      }
      if (std::strstr(ni, nj) != nullptr) { /* name j included in i */
        size_t c = std::strlen(nj);
        if (ni[c] == ' ') {
          Rprintf("seq %d: %s has a name included in seq %d: %s . ABGD can't deal with "
                  "that; change at least one of the names\n", i + 1, ni, j + 1, nj);
          return false;
        }
      }
      if (std::strstr(nj, ni) != nullptr) {
        size_t c = std::strlen(ni);
        if (nj[c] == ' ') {
          Rprintf("seq %d: %s has a name included in seq %d: %s . ABGD can't deal with "
                  "that; change at least one of the names\n\n", i + 1, ni, j + 1, nj);
          return false;
        }
      }
    }
  return true;
}

/* -------------------------------------------------------------- peak search */

Peak find_abgd(const double* Array, long N, long windsize_min, long windsize_max,
               short output_slope, double PriorDist, double minSlopeIncrease)
{
  int c, i;
  int stable = 0;
  int windsize_step = (windsize_min > 10) ? (int)(windsize_min / 10) : 1;
  Peak my_abgd;
  double stable_dist = -1;

  my_abgd.Dist = -1;
  my_abgd.Rank = -1;
  my_abgd.theta_hat = -1;

  if (N <= 0) { /* no pair at all: nothing to split */
    my_abgd.Dist = 0;
    my_abgd.Rank = N + 0.5;
    return my_abgd;
  }

  std::vector<double> Pi(static_cast<size_t>(N)); /* mean of array[0..i] */
  for (Pi[0] = Array[0], i = 1; i < N; i++)
    Pi[i] = (Array[i] + Pi[i - 1] * i) / (i + 1.0);

  for (c = (int)windsize_min; c <= windsize_max && stable < 3; c += windsize_step) {
    my_abgd = find_first_peak(Array, N, c, output_slope, Pi.data(), PriorDist,
                              minSlopeIncrease);

    if (my_abgd.Dist != -1 && std::fabs(my_abgd.Dist - stable_dist) < 0.1 * stable_dist) {
      stable++;
    } else {
      stable = 1;
      stable_dist = my_abgd.Dist;
    }
  }

  if (my_abgd.Dist == -1) {
    my_abgd.Dist = Array[N - 1];
    my_abgd.Rank = N + 0.5;
  }
  return my_abgd;
}

/* heuristic for a minimum window size */
long min_ws(long nval)
{
  if (nval > 10000) return 1000;
  return (nval / 10 > 1) ? nval / 10 : 1;
}

void sort_increasing(std::vector<double>& v)
{
  if (!v.empty()) std::qsort(v.data(), v.size(), sizeof(double), increase);
}

/* Upper-triangle distances among unmasked sequences (mask: 1 = use it). */
std::vector<double> matrix2list(const DistanceMatrix& distmat, const std::vector<char>& mask)
{
  int nseq = 0;
  for (long i = 0; i < distmat.n; i++) nseq += mask[i];

  std::vector<double> pairs;
  pairs.reserve(static_cast<size_t>((nseq * (nseq - 1)) / 2));
  for (long i = 0; i < distmat.n; i++) {
    if (mask[i] == 0) continue;
    for (long j = i + 1; j < distmat.n; j++)
      if (mask[j]) pairs.push_back(distmat.dist[i][j]);
  }
  return pairs;
}

/* ------------------------------------------------- graph component extraction */

namespace {

/*
 * Iterative form of the original recursive setcomp(): depth-first, visiting
 * neighbours in exactly the same order, so ids (and the diagnostic message
 * of the "should not happen" branch) are identical.
 */
void setcomp(int start, int compid, std::vector<int>& node_compid,
             const DistanceMatrix& matrix, double max_dist, const std::vector<char>& mask)
{
  struct Frame { int node; long j; };
  std::vector<Frame> stack;
  node_compid[start] = compid;
  stack.push_back({start, 0});

  while (!stack.empty()) {
    Frame& fr = stack.back();
    if (fr.j >= matrix.n) { stack.pop_back(); continue; }
    const long j = fr.j++;
    const int node = fr.node;

    if (mask[j] == 0) continue;
    if (matrix.dist[node][j] < max_dist) {
      if (node_compid[j] == 0) {
        node_compid[j] = compid;
        stack.push_back({(int)j, 0}); /* invalidates fr; not used afterwards */
      } else if (node_compid[j] != compid) {
        Rprintf("setcomp: really strange ??? This should not happen %d in comp %d && %d in comp %d\n",
                node, compid, (int)j, node_compid[j]);
        fatal(1);
      }
    }
  }
}

/* Composante id of each sequence for a maximum distance (all links followed). */
Composante compute_node_compid(const DistanceMatrix& matrix, double max_dist,
                               const std::vector<char>& mask)
{
  Composante my_comp;
  my_comp.nm = 0;
  for (long i = 0; i < matrix.n; i++)
    if (mask[i] == 0) my_comp.nm++;

  my_comp.nc = 1;
  my_comp.nn = (int)matrix.n - my_comp.nm;
  my_comp.node_compid.assign(static_cast<size_t>(matrix.n), 0);

  for (long row = 0; row < matrix.n; row++) {
    if (my_comp.node_compid[row] > 0 || mask[row] == 0) continue;
    setcomp((int)row, my_comp.nc, my_comp.node_compid, matrix, max_dist, mask);
    my_comp.nc++;
  }

  my_comp.nc--;
  for (long i = 0; i < matrix.n; i++) my_comp.node_compid[i]--;
  return my_comp;
}

} // namespace

Composante extract_composante(const DistanceMatrix& matrix, double max_dist,
                              const std::vector<char>& mask)
{
  Composante my_comp = compute_node_compid(matrix, max_dist, mask);

  my_comp.n_in_comp.assign(static_cast<size_t>(my_comp.nc), 0);
  for (long i = 0; i < matrix.n; i++) {
    if (my_comp.node_compid[i] == -1) continue;
    my_comp.n_in_comp[my_comp.node_compid[i]]++;
  }

  my_comp.comp.resize(static_cast<size_t>(my_comp.nc));
  for (int i = 0; i < my_comp.nc; i++) {
    my_comp.comp[i].assign(static_cast<size_t>(my_comp.n_in_comp[i]), 0);
    my_comp.n_in_comp[i] = 0;
  }

  for (long i = 0; i < matrix.n; i++) {
    const int id = my_comp.node_compid[i];
    if (id == -1) continue;
    my_comp.comp[id][my_comp.n_in_comp[id]] = (int)i;
    my_comp.n_in_comp[id]++;
  }
  return my_comp;
}

/*
 * Split component `id` of main_comp into the components of sub_comp.
 * Sub-component 0 keeps id `id`; sub-component k > 0 is appended as
 * component main_comp.nc + k - 1, and its nodes get that id.  (The original
 * labelled those nodes main_comp.nc + k, one more than the slot holding
 * them, which left gaps in the group numbers of recursive partitions.)
 */
void update_composante(Composante& main_comp, int id, Composante& sub_comp)
{
  if (main_comp.n_in_comp[id] != sub_comp.nn) {
    REprintf("update_composante: make sure the size of the composante to split equals "
             "the number of nodes in the splitted one\n");
    fatal(1);
  }

  const size_t new_nc = static_cast<size_t>(main_comp.nc + sub_comp.nc - 1);
  main_comp.n_in_comp.resize(new_nc);
  main_comp.comp.resize(new_nc);

  for (int i = 0; i < main_comp.nn + main_comp.nm; i++)
    if (sub_comp.node_compid[i] > 0)
      main_comp.node_compid[i] = main_comp.nc + sub_comp.node_compid[i] - 1;

  main_comp.n_in_comp[id] = sub_comp.n_in_comp[0];
  for (int i = 1; i < sub_comp.nc; i++)
    main_comp.n_in_comp[main_comp.nc + i - 1] = sub_comp.n_in_comp[i];

  main_comp.comp[id] = std::move(sub_comp.comp[0]);
  for (int i = 1; i < sub_comp.nc; i++)
    main_comp.comp[main_comp.nc + i - 1] = std::move(sub_comp.comp[i]);

  main_comp.nc = main_comp.nc + sub_comp.nc - 1;
}

} // namespace abgd
} // namespace delimtools
