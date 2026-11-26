/*
 * asap_r.cpp -- .Call() interface to the ASAP engine.
 *
 * asap_dist_call(seq_ints, nseq, L)
 *   "simple" p-distance of ASAP (distancesimple() of the original oldfns.c,
 *   d = v / (L - ncor), no Laplace correction) from a row-major matrix of
 *   ASCII codes.  Returns the nseq*(nseq-1)/2 lower-triangle distances.
 *
 * asap_run_call(dist_vec, n, len_seq, replicates, seuil_pvalue, pond_pente,
 *               pond_score)
 *   Runs ASAP on a lower-triangular distance vector and returns one row per
 *   partition, sorted by ASAP score: rank, nbgroups, nbspecRec, dist, d_jump,
 *   proba, intra, inter, slope, asap_score.  Uses R's RNG (set.seed()).
 */

#include "asap.h"
#include "shared_dna.h"
#include "shared_r.h"

#include <cctype>
#include <vector>

using namespace delimtools;
using namespace delimtools::asap;

extern "C" SEXP asap_dist_call(SEXP seq_ints_r, SEXP nseq_r, SEXP L_r)
{
  const int n = INTEGER(nseq_r)[0];
  const int L = INTEGER(L_r)[0];
  const int* seq = INTEGER(seq_ints_r);

  const R_xlen_t npairs = (R_xlen_t)n * (n - 1) / 2;
  SEXP dist_r = PROTECT(Rf_allocVector(REALSXP, npairs));
  double* dist = REAL(dist_r);

  R_xlen_t k = 0;
  for (int a = 1; a < n; a++) {
    for (int b = 0; b < a; b++) {
      double v = 0.0;
      int ncor = 0;
      for (int i = 0; i < L; i++) {
        const char c1 = (char)std::toupper(seq[(size_t)a * L + i]);
        const char c2 = (char)std::toupper(seq[(size_t)b * L + i]);
        if (compare_dna(c1, c2) == 0) v += 1.0;
        if (c1 == '-' || c2 == '-' || c1 == 'N' || c2 == 'N' || c1 == '+' || c2 == '+') ncor++;
      }
      const int denom = L - ncor;
      dist[k++] = (denom > 0) ? v / (double)denom : 1.0;
    }
  }

  UNPROTECT(1);
  return dist_r;
}

namespace {

SEXP asap_run(SEXP dist_vec_r, SEXP n_r, SEXP len_seq_r, SEXP replicates_r, SEXP seuil_r,
              SEXP pond_pente_r, SEXP pond_score_r)
{
  const int n = INTEGER(n_r)[0];
  const double pond_score = REAL(pond_score_r)[0];

  Parameter param;
  param.lenSeq = INTEGER(len_seq_r)[0];
  param.replicates = INTEGER(replicates_r)[0];
  param.seuil_pvalue = (float)REAL(seuil_r)[0];
  param.pond_pente = (float)REAL(pond_pente_r)[0];
  param.pond_score = (float)pond_score;
  param.nbpairs = n * (n - 1) / 2;

  GetRNGstate();
  std::vector<Results> scores;
  try {
    scores = run_asap(REAL(dist_vec_r), n, param);
  } catch (...) {
    PutRNGstate();
    throw;
  }
  PutRNGstate();

  rank_partitions(scores, pond_score);

  const int nb = (int)scores.size();
  SEXP out = PROTECT(alloc_named_list({"rank", "nbgroups", "nbspecRec", "dist", "d_jump",
                                       "proba", "intra", "inter", "slope", "asap_score"}));
  SEXP rank_r = Rf_allocVector(INTSXP, nb);   SET_VECTOR_ELT(out, 0, rank_r);
  SEXP nbg_r = Rf_allocVector(INTSXP, nb);    SET_VECTOR_ELT(out, 1, nbg_r);
  SEXP nbrec_r = Rf_allocVector(INTSXP, nb);  SET_VECTOR_ELT(out, 2, nbrec_r);
  SEXP dist_r = Rf_allocVector(REALSXP, nb);  SET_VECTOR_ELT(out, 3, dist_r);
  SEXP djump_r = Rf_allocVector(REALSXP, nb); SET_VECTOR_ELT(out, 4, djump_r);
  SEXP proba_r = Rf_allocVector(REALSXP, nb); SET_VECTOR_ELT(out, 5, proba_r);
  SEXP intra_r = Rf_allocVector(REALSXP, nb); SET_VECTOR_ELT(out, 6, intra_r);
  SEXP inter_r = Rf_allocVector(REALSXP, nb); SET_VECTOR_ELT(out, 7, inter_r);
  SEXP slope_r = Rf_allocVector(REALSXP, nb); SET_VECTOR_ELT(out, 8, slope_r);
  SEXP score_r = Rf_allocVector(REALSXP, nb); SET_VECTOR_ELT(out, 9, score_r);

  for (int i = 0; i < nb; i++) {
    const Results& s = scores[i];
    INTEGER(rank_r)[i] = s.rank_general;
    INTEGER(nbg_r)[i] = s.nbgroups;
    INTEGER(nbrec_r)[i] = s.nbspecRec;
    REAL(dist_r)[i] = s.d;
    REAL(djump_r)[i] = s.d_jump;
    REAL(proba_r)[i] = s.proba;
    REAL(intra_r)[i] = s.intra;
    REAL(inter_r)[i] = s.inter;
    REAL(slope_r)[i] = s.other_parameter;
    REAL(score_r)[i] = s.score;
  }

  UNPROTECT(1);
  return out;
}

} // namespace

extern "C" SEXP asap_run_call(SEXP dist_vec_r, SEXP n_r, SEXP len_seq_r, SEXP replicates_r,
                              SEXP seuil_r, SEXP pond_pente_r, SEXP pond_score_r)
{
  return guarded_call([&] {
    return asap_run(dist_vec_r, n_r, len_seq_r, replicates_r, seuil_r, pond_pente_r,
                    pond_score_r);
  });
}
