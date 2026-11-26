/*
 * abgd_r.cpp -- .Call() interface to the ABGD engine.
 *
 * abgd_run_call(file, prior_min, prior_max, steps, method, slope, ts_tv)
 *   file      character  aligned FASTA file, or a Phylip/MEGA distance matrix
 *   method    integer    0 = K80 (likelihood), 1 = JC69, 2 = TN93, 3 = simple,
 *                        4 = K80 (closed form)
 *
 * Returns list(names, dist_matrix, initial, recursive, priors, n_init, n_rec)
 * where `initial`/`recursive` hold one integer partition per prior.
 * The main loop mirrors main() of the original main_abgd.c.
 */

#include "abgd.h"
#include "shared_r.h"

#include <algorithm>
#include <cstdio>
#include <memory>
#include <vector>

using namespace delimtools;
using namespace delimtools::abgd;

namespace {

struct FileCloser {
  void operator()(std::FILE* f) const { if (f) std::fclose(f); }
};

SEXP abgd_run(SEXP file_r, SEXP pmin_r, SEXP pmax_r, SEXP steps_r, SEXP method_r,
              SEXP slope_r, SEXP tstv_r)
{
  const char* file = CHAR(STRING_ELT(file_r, 0));
  const double minDist = REAL(pmin_r)[0];
  const double MaxDistGlob = REAL(pmax_r)[0];
  const int nbSteps = INTEGER(steps_r)[0];
  const int imethode = INTEGER(method_r)[0];
  const double minSlope = REAL(slope_r)[0];
  const float ts_tv = (float)REAL(tstv_r)[0];

  DistanceMatrix distmat;
  {
    std::unique_ptr<std::FILE, FileCloser> f(std::fopen(file, "r"));
    if (!f) {
      char buf[1200];
      std::snprintf(buf, sizeof(buf), "abgd: cannot open file '%s'", file);
      throw RError(buf);
    }
    const int first = std::fgetc(f.get());
    std::rewind(f.get());
    distmat = (first == '>') ? compute_dis(f.get(), imethode, ts_tv)
                             : read_distmat(f.get(), ts_tv);
  }

  const int n = (int)distmat.n;
  const std::vector<double> myDist = compute_my_dist(minDist, MaxDistGlob, nbSteps);

  const size_t nsteps = nbSteps > 0 ? (size_t)nbSteps : 0;
  std::vector<char> mask((size_t)n);
  std::vector<int> specInit(nsteps), specRec(nsteps);
  std::vector<std::vector<int>> part_init(nsteps, std::vector<int>((size_t)n, 0));
  std::vector<std::vector<int>> part_rec(nsteps, std::vector<int>((size_t)n, 0));

  int nStepsDone = 0;

  for (int myD = 0; myD < nbSteps; myD++) {
    const double MaxDist = myDist[myD];

    for (int j = 0; j < n; j++) mask[j] = 1;
    std::vector<double> ValArray = matrix2list(distmat, mask);
    sort_increasing(ValArray);
    const long NVal = (long)ValArray.size();

    const long ws_min = min_ws(NVal);
    const long ws_max = NVal - 1;
    const Peak my_abgd = find_abgd(ValArray.data(), NVal, ws_min, ws_max, 0, MaxDist, minSlope);

    if (my_abgd.Rank == NVal + 0.5) {
      specInit[myD] = 1;
      specRec[myD] = 1;
      for (int i = 0; i < n; i++) {
        part_init[myD][i] = 1;
        part_rec[myD][i] = 1;
      }
      nStepsDone = myD + 1;
      break;
    }

    /* initial partition */
    Composante comp = extract_composante(distmat, my_abgd.Dist, mask);
    specInit[myD] = comp.nc;
    for (int i = 0; i < n; i++) part_init[myD][i] = comp.node_compid[i] + 1;

    /* recursive partition */
    bool flag = true;
    while (flag) {
      flag = false;
      const int nc = comp.nc;

      for (int a = 0; a < nc; a++) {
        std::fill(mask.begin(), mask.end(), 0);
        for (int b = 0; b < comp.n_in_comp[a]; b++) mask[comp.comp[a][b]] = 1;

        std::vector<double> vals = matrix2list(distmat, mask);
        sort_increasing(vals);
        const long nval = (long)vals.size();

        if (nval > 2) {
          const Peak rec = find_abgd(vals.data(), nval, min_ws(nval), nval - 1, 0, MaxDist,
                                     minSlope);
          if (rec.Rank != nval + 0.5) {
            Composante recursive_comp = extract_composante(distmat, rec.Dist, mask);
            if (recursive_comp.nc > 1) {
              update_composante(comp, a, recursive_comp);
              flag = true;
            }
          }
        }
      }
    }

    specRec[myD] = comp.nc;
    for (int i = 0; i < n; i++) part_rec[myD][i] = comp.node_compid[i] + 1;

    nStepsDone = myD + 1;
    if (specRec[myD] == 1) break;
  }

  /* ---- result ---- */
  const int np = nStepsDone;
  SEXP result = PROTECT(alloc_named_list(
      {"names", "dist_matrix", "initial", "recursive", "priors", "n_init", "n_rec"}));

  SEXP names_r = Rf_allocVector(STRSXP, n);
  SET_VECTOR_ELT(result, 0, names_r);
  for (int i = 0; i < n; i++) SET_STRING_ELT(names_r, i, Rf_mkChar(distmat.names[i].c_str()));

  SEXP dist_r = Rf_allocMatrix(REALSXP, n, n);
  SET_VECTOR_ELT(result, 1, dist_r);
  double* dptr = REAL(dist_r);
  for (int i = 0; i < n; i++)
    for (int j = 0; j < n; j++) dptr[(size_t)j * n + i] = distmat.dist[i][j];

  SEXP init_list = Rf_allocVector(VECSXP, np);
  SET_VECTOR_ELT(result, 2, init_list);
  SEXP rec_list = Rf_allocVector(VECSXP, np);
  SET_VECTOR_ELT(result, 3, rec_list);
  for (int s = 0; s < np; s++) {
    SEXP vi = Rf_allocVector(INTSXP, n);
    SET_VECTOR_ELT(init_list, s, vi);
    SEXP vr = Rf_allocVector(INTSXP, n);
    SET_VECTOR_ELT(rec_list, s, vr);
    for (int i = 0; i < n; i++) {
      INTEGER(vi)[i] = part_init[s][i];
      INTEGER(vr)[i] = part_rec[s][i];
    }
  }

  SEXP priors_r = Rf_allocVector(REALSXP, np);
  SET_VECTOR_ELT(result, 4, priors_r);
  SEXP n_init_r = Rf_allocVector(INTSXP, np);
  SET_VECTOR_ELT(result, 5, n_init_r);
  SEXP n_rec_r = Rf_allocVector(INTSXP, np);
  SET_VECTOR_ELT(result, 6, n_rec_r);
  for (int s = 0; s < np; s++) {
    REAL(priors_r)[s] = myDist[s];
    INTEGER(n_init_r)[s] = specInit[s];
    INTEGER(n_rec_r)[s] = specRec[s];
  }

  UNPROTECT(1);
  return result;
}

} // namespace

extern "C" SEXP abgd_run_call(SEXP file_r, SEXP pmin_r, SEXP pmax_r, SEXP steps_r,
                              SEXP method_r, SEXP slope_r, SEXP tstv_r)
{
  return guarded_call([&] {
    return abgd_run(file_r, pmin_r, pmax_r, steps_r, method_r, slope_r, tstv_r);
  });
}
