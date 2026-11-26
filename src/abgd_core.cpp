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
#include "shared_dna.h"
#include "shared_r.h"

#include <cctype>
#include <cmath>
#include <cstdlib>
#include <cstring>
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

int check_compat(const std::string& s1, const std::string& s2, int l)
{
  int newl = 0;
  for (int i = 0; i < l; i++) {
    char c1 = (char)std::toupper(s1[i]);
    char c2 = (char)std::toupper(s2[i]);
    if ((c1 == '-' && c2 != '-') || (c2 == '-' && c1 != '-') || (c2 == '-' && c1 == '-'))
      newl++;
  }
  return l - newl;
}

[[noreturn]] void no_common_site(const DistanceMatrix& m, int a, int b)
{
  char buf[1024];
  std::snprintf(buf, sizeof(buf),
                "Sequence %s and %s have no common site. Distance can't be computed. Bye",
                m.names[a].c_str(), m.names[b].c_str());
  throw RError(buf);
}

void distance_simple(const std::vector<FastaSeq>& seqs, int l, DistanceMatrix& m)
{
  const int nseq = (int)m.n;
  for (int a = 0; a < nseq - 1; a++) {
    const std::string& s1 = seqs[a].seq;
    m.dist[a][a] = 0;
    for (int b = a + 1; b < nseq; b++) {
      double v = 0;
      int ncor = 0;
      const std::string& s2 = seqs[b].seq;
      if (check_compat(s1, s2, l) == 0) no_common_site(m, a, b);

      for (int i = 0; i < l; i++) {
        char c1 = (char)std::toupper(s1[i]);
        char c2 = (char)std::toupper(s2[i]);
        if (compare_dna(c1, c2) == 0) v = v + 1;
        if (s1[i] == '-' || s2[i] == '-' || s1[i] == 'N' || s2[i] == 'N') ncor++;
      }
      v = ((v + 1) / (double)(l - ncor + 1));
      m.dist[a][b] = m.dist[b][a] = v;
    }
  }
}

/* Jukes-Cantor; gaps and N are not taken into account. */
void distance_jc69(const std::vector<FastaSeq>& seqs, int l, DistanceMatrix& m)
{
  const int nseq = (int)m.n;
  for (int a = 0; a < nseq - 1; a++) {
    const std::string& s1 = seqs[a].seq;
    m.dist[a][a] = 0;
    for (int b = a + 1; b < nseq; b++) {
      const std::string& s2 = seqs[b].seq;
      int newl = 0;
      double v = 0, h;
      if (check_compat(s1, s2, l) == 0) no_common_site(m, a, b);
      for (int i = 0; i < l; i++) {
        char c1 = (char)std::toupper(s1[i]);
        char c2 = (char)std::toupper(s2[i]);
        if (c1 != '-' && c1 != 'N' && c2 != '-' && c2 != 'N') newl++;
        if (compare_dna(c1, c2) == 0) v = v + 1;
      }
      if (newl != 0) v = v / (double)newl;
      if (v > 0.74) v = 0.74;
      h = (-3.0 / 4.0) * std::log(1.0 - ((4.0 / 3.0) * v));
      if (h == -0) h = 0;
      m.dist[a][b] = m.dist[b][a] = h;
    }
  }
  Rprintf("doneJC\n");
}

long del_sequences(const std::string& s1, const std::string& s2, long L)
{
  long del = 0;
  for (long i = 0; i < L; i++)
    if (s1[i] == '-' || s2[i] == '-') del++;
  return del;
}

char is_transition(char nt1, char nt2)
{
  if (nt1 == 'T') return (nt2 == 'C' || nt2 == 'S' || nt2 == 'M' || nt2 == 'V') ? 1 : 0;
  if (nt1 == 'C') return (nt2 == 'T' || nt2 == 'W' || nt2 == 'K' || nt2 == 'D') ? 1 : 0;
  if (nt1 == 'A') return (nt2 == 'G' || nt2 == 'S' || nt2 == 'K' || nt2 == 'B') ? 1 : 0;
  if (nt1 == 'G') return (nt2 == 'A' || nt2 == 'W' || nt2 == 'M' || nt2 == 'H') ? 1 : 0;
  return 0;
}

void transition_transversion(const std::string& s1, const std::string& s2, long L,
                             long* tsi, long* tsv)
{
  *tsi = *tsv = 0;
  for (long i = 0; i < L; i++)
    if (compare_dna(s1[i], s2[i]) == 0) {
      if (is_transition(s1[i], s2[i]) == 1) (*tsi)++;
      else (*tsv)++;
    }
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

void distance_k80(const std::vector<FastaSeq>& seqs, int l, DistanceMatrix& m)
{
  const int nseq = (int)m.n;
  long tsi, tsv, del;
  for (int i = 0; i < nseq; i++) {
    Rprintf("seq:%d\n", i);
    m.dist[i][i] = 0;
    for (int j = i + 1; j < nseq; j++) {
      if (check_compat(seqs[i].seq, seqs[j].seq, l) == 0) no_common_site(m, i, j);
      transition_transversion(seqs[i].seq, seqs[j].seq, l, &tsi, &tsv);
      del = del_sequences(seqs[i].seq, seqs[j].seq, l);
      m.dist[i][j] = m.dist[j][i] = find_ML_t_given_R(m.ratio_ts_tv, l - del, tsv, tsi);
      if (m.dist[i][j] == -0) m.dist[i][j] = m.dist[j][i] = 0;
    }
  }
}

/*
 * Tamura-Nei.  Kept exactly as the original, which never increments `newl`
 * nor `transitions` and never resets the per-pair transition counters, so
 * the resulting distances are not finite.  Preserved for output fidelity.
 */
void distance_tn93(const std::vector<FastaSeq>& seqs, int l, DistanceMatrix& m)
{
  double v = 0;
  double transitions = 0, transversions = 0, p, q, p1, p2, ga, gg, gc, gt, gr, gy;
  double transitionsag = 0, transitionsct = 0;
  double f[5];
  static const char nuc[] = "ACGT-";
  int newl = 0;
  const int nseq = (int)m.n;
  (void)p;

  for (int a = 0; a < nseq - 1; a++) {
    const std::string& s1 = seqs[a].seq;
    m.dist[a][a] = 0;
    for (int b = a + 1; b < nseq; b++) {
      const std::string& s2 = seqs[b].seq;
      if (check_compat(s1, s2, l) == 0) no_common_site(m, a, b);
      newl = 0;
      v = 0;
      for (int i = 0; i < 5; i++) f[i] = 0;
      for (int i = 0; i < l; i++) {
        char c1 = (char)std::toupper(s1[i]);
        char c2 = (char)std::toupper(s2[i]);
        const char* p1c = c1 ? std::strchr(nuc, c1) : nullptr;
        const char* p2c = c2 ? std::strchr(nuc, c2) : nullptr;
        if (p1c && p2c) {
          f[(int)(p1c - nuc)]++;
          f[(int)(p2c - nuc)]++;
        }
        if (compare_dna(c1, c2) == 0) {
          v++;
          if ((c1 == 'A' && c2 == 'G') || (c2 == 'A' && c1 == 'G')) transitionsag++;
          else if ((c1 == 'C' && c2 == 'T') || (c2 == 'C' && c1 == 'T')) transitionsct++;
        }
      }

      transversions = v - transitions;
      q = transversions / (double)newl;
      p = transitions / (double)newl;
      p1 = transitionsag / (double)newl;
      p2 = transitionsct / (double)newl;
      ga = f[0] / (2.0 * newl);
      gc = f[1] / (2.0 * newl);
      gg = f[2] / (2.0 * newl);
      gt = f[3] / (2.0 * newl);
      gr = ga + gg;
      gy = gc + gt;
      v = ((-2 * ga * gg / gr) * std::log(1.0 - ((gr / (2.0 * ga * gg)) * p1) - ((1 / (2 * gr)) * q))) -
          (((2 * gt * gc) / gy) * std::log(1.0 - ((gy / (2.0 * gt * gc)) * p2) - ((1 / (2 * gy)) * q))) -
          ((2.0 * ((gr * gy) - ((ga * gg * gy) / gr) - ((gt * gc * gr) / gy))) *
           std::log(1.0 - ((1.0 / (2.0 * gr * gy)) * q)));
      if (v == -0) v = 0;
      m.dist[a][b] = m.dist[b][a] = v;
    }
  }
}

} // namespace

/* Fasta alignment -> distance matrix using `method`. */
DistanceMatrix get_dist_mat(const std::vector<FastaSeq>& seqs, int method, float ts_tv)
{
  void (*distance)(const std::vector<FastaSeq>&, int, DistanceMatrix&) = nullptr;

  switch (method) {
  case K80:    distance = distance_k80;    Rprintf("Kimura distance\n");       break;
  case JC69:   distance = distance_jc69;   Rprintf("Jukes Cantor distance\n"); break;
  case TN93:   distance = distance_tn93;                                       break;
  case SIMPLE: distance = distance_simple; Rprintf("Simple distance\n");       break;
  default: throw RError("abgd: unknown distance model");
  }

  DistanceMatrix m;
  m.resize((long)seqs.size());
  m.ratio_ts_tv = ts_tv;
  for (size_t a = 0; a < seqs.size(); a++) m.names[a] = seqs[a].name;

  const int length = (int)std::strlen(seqs[0].seq.c_str());
  distance(seqs, length, m);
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
 * Node ids of the new components are main_comp.nc + sub id, exactly as in
 * the original (the resulting labels are what the R side receives).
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
      main_comp.node_compid[i] = main_comp.nc + sub_comp.node_compid[i];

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
