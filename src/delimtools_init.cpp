/*
 * delimtools_init.cpp -- registration of the .Call() entry points.
 *
 * Each delimitation engine is self-contained (abgd_*, asap_*, gmyc_*,
 * mptp_*, delineate_*); shared_*.h hold the only code they have in common.
 * dist_r.cpp, kmer_dist_r.cpp and graph_r.cpp are generic helpers (distances
 * and counts, distances of unaligned sequences, connected components) for
 * the methods implemented in R.
 */

#define R_NO_REMAP
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>

extern "C" {

/* abgd_r.cpp */
SEXP abgd_run_call(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);

/* dist_r.cpp */
SEXP dist_call(SEXP, SEXP, SEXP, SEXP, SEXP);

/* graph_r.cpp */
SEXP components_call(SEXP, SEXP, SEXP);

/* kmer_dist_r.cpp */
SEXP kmer_dist_call(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
SEXP kmer_offsets_call(SEXP, SEXP);
SEXP kmer_align_call(SEXP, SEXP, SEXP);

/* delineate_r.cpp */
SEXP delineate_loglik_call(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
SEXP delineate_marginal_call(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
SEXP delineate_enum_call(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);

/* asap_r.cpp */
SEXP asap_run_call(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
SEXP asap_dist_call(SEXP, SEXP, SEXP);

/* gmyc_r.cpp */
SEXP C_gmyc(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
SEXP C_gmyc_setup(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
SEXP C_gmyc_loglik(SEXP, SEXP, SEXP);
SEXP C_gmyc_loglik_params(SEXP, SEXP, SEXP);
SEXP C_gmyc_clusters(SEXP, SEXP);
SEXP C_gmyc_threshold_data(SEXP, SEXP);
SEXP C_bgmyc_mcmc(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);

/* mptp_r.cpp */
SEXP rmptp_ml(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
SEXP rmptp_mcmc(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP,
                SEXP, SEXP, SEXP, SEXP);

static const R_CallMethodDef CallEntries[] = {
    {"abgd_run_call",         (DL_FUNC)&abgd_run_call,          7},
    {"dist_call",             (DL_FUNC)&dist_call,              5},
    {"components_call",       (DL_FUNC)&components_call,        3},
    {"kmer_dist_call",        (DL_FUNC)&kmer_dist_call,         8},
    {"kmer_offsets_call",     (DL_FUNC)&kmer_offsets_call,      2},
    {"kmer_align_call",       (DL_FUNC)&kmer_align_call,        3},
    {"delineate_loglik_call",   (DL_FUNC)&delineate_loglik_call,   7},
    {"delineate_marginal_call", (DL_FUNC)&delineate_marginal_call, 7},
    {"delineate_enum_call",     (DL_FUNC)&delineate_enum_call,     9},
    {"asap_run_call",         (DL_FUNC)&asap_run_call,          7},
    {"asap_dist_call",        (DL_FUNC)&asap_dist_call,         3},
    {"C_gmyc",                (DL_FUNC)&C_gmyc,                 6},
    {"C_gmyc_setup",          (DL_FUNC)&C_gmyc_setup,           7},
    {"C_gmyc_loglik",         (DL_FUNC)&C_gmyc_loglik,          3},
    {"C_gmyc_loglik_params",  (DL_FUNC)&C_gmyc_loglik_params,   3},
    {"C_gmyc_clusters",       (DL_FUNC)&C_gmyc_clusters,        2},
    {"C_gmyc_threshold_data", (DL_FUNC)&C_gmyc_threshold_data,  2},
    {"C_bgmyc_mcmc",          (DL_FUNC)&C_bgmyc_mcmc,           8},
    {"rmptp_ml",              (DL_FUNC)&rmptp_ml,               9},
    {"rmptp_mcmc",            (DL_FUNC)&rmptp_mcmc,            17},
    {NULL, NULL, 0}};

void R_init_delimtools(DllInfo* dll)
{
  R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
  R_forceSymbols(dll, TRUE);
}

} // extern "C"
