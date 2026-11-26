/*
 * abgd.h -- ABGD (Automatic Barcode Gap Discovery), C++ port.
 *
 * Original C implementation: Copyright (C) 2008-2013 G Achaz,
 * distributed under the GNU Lesser General Public License 2.1 or later.
 * Puillandre N, Lambert A, Brouillet S, Achaz G (2012) Mol. Ecol. 21:1864.
 *
 * This port reproduces the numerical behaviour of abgdCore.c / main_abgd.c
 * exactly (including their known quirks); only memory management, error
 * handling and the CGI/HTML leftovers were changed.
 */
#ifndef DELIMTOOLS_ABGD_H
#define DELIMTOOLS_ABGD_H

#include <cstdio>
#include <string>
#include <vector>

namespace delimtools {
namespace abgd {

constexpr int SIZE_NAME_DIST = 100; /* phylip names keep at most 99 chars */

struct Peak {
  double Dist;
  double Rank;
  double theta_hat;
};

struct DistanceMatrix {
  long n = 0;                              /* number of sequences */
  std::vector<std::string> names;
  std::vector<std::vector<double>> dist;   /* n x n, [0, inf] */
  double ratio_ts_tv = 0.0;                /* transition/transversion rate */

  void resize(long nseq);
};

/* Groups (connected components of the "distance < threshold" graph). */
struct Composante {
  int nc = 0;                      /* number of components */
  int nn = 0;                      /* number of unmasked nodes */
  int nm = 0;                      /* number of masked nodes (compid -1) */
  std::vector<int> node_compid;    /* component id of each node */
  std::vector<int> n_in_comp;      /* size of each component */
  std::vector<std::vector<int>> comp; /* node ids of each component */
};

struct FastaSeq {
  std::string name;
  std::string seq;
};

/* distance models (the `method` argument) */
/* K80 is the original -d 0 (likelihood, ts/tv fixed); K80_FORMULA is
   Kimura's closed form, which has no counterpart in the original */
enum Method { K80 = 0, JC69 = 1, TN93 = 2, SIMPLE = 3, K80_FORMULA = 4 };

/* ---- core algorithm (abgd_core.cpp) ---- */
Peak find_abgd(const double* Array, long N, long windsize_min, long windsize_max,
               short output_slope, double PriorDist, double minSlopeIncrease);
long min_ws(long nval);
std::vector<double> matrix2list(const DistanceMatrix& distmat,
                                const std::vector<char>& mask);
Composante extract_composante(const DistanceMatrix& matrix, double max_dist,
                              const std::vector<char>& mask);
void update_composante(Composante& main_comp, int id, Composante& sub_comp);
void sort_increasing(std::vector<double>& v);
DistanceMatrix get_dist_mat(const std::vector<FastaSeq>& seqs, int method,
                            float ts_tv);
bool check_names(const std::vector<FastaSeq>& seqs);

/* ---- input (abgd_io.cpp) ---- */
DistanceMatrix compute_dis(std::FILE* f, int method, float ts_tv);
DistanceMatrix read_distmat(std::FILE* f, float ts_tv);
std::vector<double> compute_my_dist(double minDist, double MaxDist, int nbSteps);

} // namespace abgd
} // namespace delimtools

#endif
