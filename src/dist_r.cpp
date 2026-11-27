/*
 * dist_r.cpp -- pairwise distances and site counts of an alignment held in
 * R, for the delimitation methods implemented in R (tcs(), kot(), resl(),
 * ...) through .dna_dist().
 *
 * dist_call(seqs, names, method, ts_tv, counts)
 *   seqs      character  upper-case aligned sequences
 *   method    integer    distance model, as for abgd_run_call (0 = K80
 *                        likelihood, 1 = JC69, 2 = TN93, 3 = simple,
 *                        4 = K80 closed form)
 *   counts    integer    0: distances only; 1: also diff, sites, gap_base;
 *                        2: also acgt_sites, acgt_diff
 *
 * The distance models are those of the ABGD engine (abgd_core.cpp), which
 * is used unchanged; the counts come from shared_seqbits.h.  Nothing here
 * is called by abgd() itself.
 */

#include "abgd.h"
#include "shared_r.h"
#include "shared_seqbits.h"

#include <string>
#include <vector>

using namespace delimtools;
using namespace delimtools::abgd;

namespace {

/*
 * Pairwise distances (and optionally the raw counts) of an alignment given
 * as a character vector of upper-case sequences: distances from the
 * distance models of the ABGD engine (get_dist_mat), counts from the
 * bit-parallel counter (shared_seqbits.h).  `diff` is the number of sites
 * counted as a difference and `sites` the number of sites where neither sequence has a gap or N: the
 * counts of the "simple" and JC69 models, whatever `method` is.
 * `gap_base` is the number of sites where one sequence has a gap and the
 * other a base (A, C, G, T or an IUPAC code), for gaps as a fifth state.
 * `acgt_sites` is the number of sites where both sequences have an
 * unambiguous base and `acgt_diff` the number of those that differ: the
 * counts of a raw p-distance with pairwise deletion of everything else.
 */
SEXP dist(SEXP seqs_r, SEXP names_r, SEXP method_r, SEXP tstv_r, SEXP counts_r)
{
  const R_xlen_t n = Rf_xlength(seqs_r);
  if (n < 1) throw RError("dist_call: no sequences");
  std::vector<FastaSeq> seqs((size_t)n);
  for (R_xlen_t i = 0; i < n; i++) {
    seqs[(size_t)i].name = CHAR(STRING_ELT(names_r, i));
    seqs[(size_t)i].seq = CHAR(STRING_ELT(seqs_r, i));
  }
  const DistanceMatrix m =
      get_dist_mat(seqs, INTEGER(method_r)[0], (float)REAL(tstv_r)[0]);
  /* 0: distances only; 1: also diff, sites, gap_base; 2: also the ACGT counts */
  const int counts = Rf_asInteger(counts_r);

  SEXP result = PROTECT(alloc_named_list({"dist", "diff", "sites", "gap_base", "acgt_sites", "acgt_diff"}));
  SEXP dist_r = Rf_allocMatrix(REALSXP, (int)n, (int)n);
  SET_VECTOR_ELT(result, 0, dist_r);
  double* d = REAL(dist_r);
  for (R_xlen_t i = 0; i < n; i++)
    for (R_xlen_t j = 0; j < n; j++) d[j * n + i] = m.dist[(size_t)i][(size_t)j];

  if (counts > 0) {
    std::vector<const std::string*> ptrs((size_t)n);
    for (R_xlen_t i = 0; i < n; i++) ptrs[(size_t)i] = &seqs[(size_t)i].seq;
    const SeqBits bits(ptrs, (long)seqs[0].seq.size());
    SEXP diff_r = Rf_allocMatrix(INTSXP, (int)n, (int)n);
    SET_VECTOR_ELT(result, 1, diff_r);
    SEXP sites_r = Rf_allocMatrix(INTSXP, (int)n, (int)n);
    SET_VECTOR_ELT(result, 2, sites_r);
    SEXP gb_r = Rf_allocMatrix(INTSXP, (int)n, (int)n);
    SET_VECTOR_ELT(result, 3, gb_r);
    int* df = INTEGER(diff_r);
    int* st = INTEGER(sites_r);
    int* gb = INTEGER(gb_r);
    const bool acgt = counts >= 2;
    int* as = nullptr;
    int* ad = nullptr;
    if (acgt) {
      SEXP as_r = Rf_allocMatrix(INTSXP, (int)n, (int)n);
      SET_VECTOR_ELT(result, 4, as_r);
      SEXP ad_r = Rf_allocMatrix(INTSXP, (int)n, (int)n);
      SET_VECTOR_ELT(result, 5, ad_r);
      as = INTEGER(as_r);
      ad = INTEGER(ad_r);
    }
    for (R_xlen_t i = 0; i < n; i++) {
      df[i * n + i] = 0;
      st[i * n + i] = 0;
      gb[i * n + i] = 0;
      if (acgt) {
        as[i * n + i] = (int)bits.tn93_counts((size_t)i, (size_t)i).nsites;
        ad[i * n + i] = 0;
      }
      for (R_xlen_t j = i + 1; j < n; j++) {
        const SeqBits::DiffCounts c = bits.diff_counts((size_t)i, (size_t)j);
        df[j * n + i] = df[i * n + j] = (int)c.diff;
        st[j * n + i] = st[i * n + j] = (int)(bits.length() - c.gap_or_n);
        gb[j * n + i] = gb[i * n + j] = (int)bits.gap_base_count((size_t)i, (size_t)j);
        if (acgt) {
          const SeqBits::TN93Counts t = bits.tn93_counts((size_t)i, (size_t)j);
          as[j * n + i] = as[i * n + j] = (int)t.nsites;
          ad[j * n + i] = ad[i * n + j] = (int)(t.ag + t.ct + t.tv);
        }
      }
    }
    /* the diagonal of `sites`: sites of the sequence without gap or N */
    for (R_xlen_t i = 0; i < n; i++)
      st[i * n + i] = (int)(bits.length() - bits.diff_counts((size_t)i, (size_t)i).gap_or_n);
  }

  UNPROTECT(1);
  return result;
}

} // namespace

extern "C" SEXP dist_call(SEXP seqs_r, SEXP names_r, SEXP method_r, SEXP tstv_r,
                          SEXP counts_r)
{
  return guarded_call(
      [&] { return dist(seqs_r, names_r, method_r, tstv_r, counts_r); });
}
