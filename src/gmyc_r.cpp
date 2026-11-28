/*
 * gmyc_r.cpp -- .Call() interface to the GMYC engine, and the bGMYC sampler.
 *
 *   C_gmyc_setup          parse tree, precompute per-threshold state and the
 *                         null model; returns an external pointer + metadata
 *   C_gmyc_loglik         GMYC log-likelihood at (threshold, spe_p, coa_p)
 *   C_gmyc_loglik_params  same, plus lambda.div / lambda.coal
 *   C_gmyc_clusters       per-tip cluster ids at a threshold
 *   C_gmyc_threshold_data per-event state at a threshold
 *   C_gmyc                legacy single-call analysis (C++ Nelder-Mead)
 *   C_bgmyc_mcmc          Bayesian GMYC Metropolis-within-Gibbs sampler
 */

#include "gmyc.h"
#include "shared_r.h"

#include <Rmath.h>

#include <cmath>
#include <cstring>
#include <memory>
#include <string>
#include <vector>

using namespace delimtools;
using namespace delimtools::gmyc;

namespace {

void check_tree_args(int n_tips, int n_nodes, int n_bt)
{
  if (n_tips < 3) Rf_error("gmyc: need at least 3 tips.");
  if (n_bt != n_nodes - n_tips)
    Rf_error("gmyc: bt length %d != n_internal %d.", n_bt, n_nodes - n_tips);
}

void parse_ape_tree(SEXP r_edge, SEXP r_edge_len, SEXP r_tip_label, int n_tips, int n_nodes,
                    SEXP r_bt, GTree& tree)
{
  const int n_edge = Rf_length(r_edge_len);
  std::vector<std::string> tip_label((size_t)n_tips);
  for (int i = 0; i < n_tips; i++) tip_label[i] = CHAR(STRING_ELT(r_tip_label, i));

  if (!gtree_from_ape(INTEGER(r_edge), REAL(r_edge_len), n_edge, tip_label, n_tips, n_nodes,
                      REAL(r_bt), Rf_length(r_bt), tree))
    throw RError("gmyc: failed to parse tree.");
}

void gmyc_prep_finalize(SEXP xptr)
{
  GMYCPrep* p = static_cast<GMYCPrep*>(R_ExternalPtrAddr(xptr));
  if (p) {
    delete p;
    R_ClearExternalPtr(xptr);
  }
}

GMYCPrep* get_prep(SEXP r_setup, const char* fn)
{
  if (TYPEOF(r_setup) != EXTPTRSXP) Rf_error("%s: expected external pointer.", fn);
  GMYCPrep* prep = static_cast<GMYCPrep*>(R_ExternalPtrAddr(r_setup));
  if (!prep) Rf_error("%s: null pointer (already freed?).", fn);
  return prep;
}

} // namespace

/* ── C_gmyc_setup ───────────────────────────────────────────────── */
extern "C" SEXP C_gmyc_setup(SEXP r_edge, SEXP r_edge_len, SEXP r_tip_label, SEXP r_n_tips,
                             SEXP r_n_nodes, SEXP r_bt, SEXP r_interval)
{
  const int n_tips = Rf_asInteger(r_n_tips);
  const int n_nodes = Rf_asInteger(r_n_nodes);
  check_tree_args(n_tips, n_nodes, Rf_length(r_bt));
  if (!Rf_isReal(r_interval) || Rf_length(r_interval) != 2)
    Rf_error("C_gmyc_setup: interval must be a numeric vector of length 2.");
  const double lo = REAL(r_interval)[0], hi = REAL(r_interval)[1];

  return guarded_call([&] {
    std::unique_ptr<GMYCPrep> prep(new GMYCPrep());
    {
      GTree tmp;
      parse_ape_tree(r_edge, r_edge_len, r_tip_label, n_tips, n_nodes, r_bt, tmp);
      gmyc_prep_init(*prep, tmp, lo, hi);
    }

    SEXP xptr = PROTECT(R_MakeExternalPtr(prep.get(), R_NilValue, R_NilValue));
    GMYCPrep* p = prep.release();
    R_RegisterCFinalizerEx(xptr, gmyc_prep_finalize, TRUE);

    auto set_attr = [xptr](const char* name, SEXP value) {
      PROTECT(value);
      Rf_setAttrib(xptr, Rf_install(name), value);
      UNPROTECT(1);
    };
    set_attr("n_thresh", Rf_ScalarInteger(p->m));
    set_attr("stthresh_c", Rf_ScalarInteger(p->stthresh_c));
    set_attr("null_ll", Rf_ScalarReal(p->null_ll));
    set_attr("null_p", Rf_ScalarReal(p->null_p));
    set_attr("null_lam", Rf_ScalarReal(p->null_lam));

    /* sorted event times (= threshold times, oldest first) */
    SEXP r_ev = PROTECT(Rf_allocVector(REALSXP, p->m));
    for (int i = 0; i < p->m; i++) REAL(r_ev)[i] = p->ev[i].time;
    set_attr("ev_times", r_ev);

    /* clusters per threshold */
    SEXP r_K = PROTECT(Rf_allocVector(INTSXP, p->m));
    for (int i = 0; i < p->m; i++) INTEGER(r_K)[i] = p->thresh_K[i];
    set_attr("thresh_K", r_K);

    UNPROTECT(3);
    return xptr;
  });
}

/* ── C_gmyc_loglik ──────────────────────────────────────────────── */
/* r_T_idx: 0-based threshold index; r_pq = c(spe_p, coa_p). */
extern "C" SEXP C_gmyc_loglik(SEXP r_setup, SEXP r_T_idx, SEXP r_pq)
{
  const GMYCPrep* prep = get_prep(r_setup, "C_gmyc_loglik");
  const int T_idx = Rf_asInteger(r_T_idx);
  const double ll = gmyc_loglik_at(*prep, T_idx, REAL(r_pq)[0], REAL(r_pq)[1], nullptr, nullptr);
  return Rf_ScalarReal(ll);
}

/* ── C_gmyc_loglik_params ───────────────────────────────────────── */
/* Returns c(ll, lam_spe, lam_coa). */
extern "C" SEXP C_gmyc_loglik_params(SEXP r_setup, SEXP r_T_idx, SEXP r_pq)
{
  const GMYCPrep* prep = get_prep(r_setup, "C_gmyc_loglik_params");
  const int T_idx = Rf_asInteger(r_T_idx);
  double lam_spe = 0.0, lam_coa = 0.0;
  const double ll = gmyc_loglik_at(*prep, T_idx, REAL(r_pq)[0], REAL(r_pq)[1], &lam_spe, &lam_coa);
  SEXP res = PROTECT(Rf_allocVector(REALSXP, 3));
  REAL(res)[0] = ll;
  REAL(res)[1] = lam_spe;
  REAL(res)[2] = lam_coa;
  UNPROTECT(1);
  return res;
}

/* ── C_gmyc_clusters ────────────────────────────────────────────── */
/* Per-tip cluster ids (1-based); singletons are numbered after clusters. */
extern "C" SEXP C_gmyc_clusters(SEXP r_setup, SEXP r_T_idx)
{
  const GMYCPrep* prep = get_prep(r_setup, "C_gmyc_clusters");
  const int T_idx = Rf_asInteger(r_T_idx);
  const int n_taxa = prep->tree.n_taxa;
  const int* node_cid = prep->node_cid.data() + (size_t)T_idx * prep->tree.n_nodes;
  const int K = prep->thresh_K[T_idx];

  SEXP res = PROTECT(Rf_allocVector(INTSXP, n_taxa));
  int singleton = K + 1;
  for (int i = 0; i < n_taxa; i++) {
    const int cid = node_cid[i];
    INTEGER(res)[i] = (cid > 0) ? cid : singleton++;
  }
  UNPROTECT(1);
  return res;
}

/* ── C_gmyc_threshold_data ──────────────────────────────────────── */
/* list(n_spe = int[m], jc_mat = int m x K, x = real[m], numSpe, numCoa, K) */
extern "C" SEXP C_gmyc_threshold_data(SEXP r_setup, SEXP r_T_idx)
{
  const GMYCPrep* prep = get_prep(r_setup, "C_gmyc_threshold_data");
  const int T_idx = Rf_asInteger(r_T_idx);
  const int m = prep->m;
  const int K = prep->thresh_K[T_idx];
  const int numSpe = prep->thresh_numSpe[T_idx];
  const int numCoa = m - numSpe;
  const int* nod_type = prep->nod_type.data() + (size_t)T_idx * m;
  const int* node_cid = prep->node_cid.data() + (size_t)T_idx * prep->tree.n_nodes;
  const int ncol = K > 0 ? K : 1;

  SEXP res = PROTECT(alloc_named_list({"n_spe", "jc_mat", "x", "numSpe", "numCoa", "K"}));
  SEXP r_nspe = Rf_allocVector(INTSXP, m);
  SET_VECTOR_ELT(res, 0, r_nspe);
  SEXP r_jcmat = Rf_allocMatrix(INTSXP, m, ncol);
  SET_VECTOR_ELT(res, 1, r_jcmat);
  SEXP r_x = Rf_allocVector(REALSXP, m);
  SET_VECTOR_ELT(res, 2, r_x);
  SET_VECTOR_ELT(res, 3, Rf_ScalarInteger(numSpe));
  SET_VECTOR_ELT(res, 4, Rf_ScalarInteger(numCoa));
  SET_VECTOR_ELT(res, 5, Rf_ScalarInteger(K));

  int* nspe_p = INTEGER(r_nspe);
  int* jcmat_p = INTEGER(r_jcmat);
  double* xp = REAL(r_x);
  std::memset(jcmat_p, 0, (size_t)m * ncol * sizeof(int));

  /* same state machine as the likelihood (pass 1) */
  int* jc = prep->jc.data();
  std::memset(jc, 0, (size_t)(K + 1) * sizeof(int));
  int n_spe = 1;
  for (int i = 0; i < m; i++) {
    const int nt = nod_type[i];
    const int nid = prep->ev[i].node_id;
    if (nt == 0) {
      n_spe++;
    } else if (nt == 2) {
      n_spe--;
      const int c = node_cid[nid];
      if (c > 0 && c <= K) jc[c] = 2;
    } else {
      const int c = node_cid[nid];
      if (c > 0 && c <= K) jc[c]++;
    }
    nspe_p[i] = n_spe;
    xp[i] = prep->x[i];
    for (int c = 1; c <= K; c++) jcmat_p[i + (size_t)(c - 1) * m] = jc[c]; /* col-major */
  }

  UNPROTECT(1);
  return res;
}

/* ── C_gmyc (legacy all-C++ path) ───────────────────────────────── */
extern "C" SEXP C_gmyc(SEXP r_edge, SEXP r_edge_len, SEXP r_tip_label, SEXP r_n_tips,
                       SEXP r_n_nodes, SEXP r_bt)
{
  const int n_tips = Rf_asInteger(r_n_tips);
  const int n_nodes = Rf_asInteger(r_n_nodes);
  const int n_bt = Rf_length(r_bt);
  check_tree_args(n_tips, n_nodes, n_bt);

  /* per-threshold arrays live in R memory, pre-filled with NA */
  double* t_ll = (double*)R_alloc((size_t)n_bt, sizeof(double));
  int* t_K = (int*)R_alloc((size_t)n_bt, sizeof(int));
  double* t_ld = (double*)R_alloc((size_t)n_bt, sizeof(double));
  double* t_lc = (double*)R_alloc((size_t)n_bt, sizeof(double));
  double* t_pd = (double*)R_alloc((size_t)n_bt, sizeof(double));
  double* t_pc = (double*)R_alloc((size_t)n_bt, sizeof(double));
  for (int i = 0; i < n_bt; i++) {
    t_ll[i] = NA_REAL;
    t_K[i] = NA_INTEGER;
    t_ld[i] = NA_REAL;
    t_lc[i] = NA_REAL;
    t_pd[i] = NA_REAL;
    t_pc[i] = NA_REAL;
  }

  return guarded_call([&] {
    GTree tree;
    parse_ape_tree(r_edge, r_edge_len, r_tip_label, n_tips, n_nodes, r_bt, tree);

    GResult res;
    res.thresh_ll = t_ll;
    res.thresh_K = t_K;
    res.thresh_lam_div = t_ld;
    res.thresh_lam_coa = t_lc;
    res.thresh_p_div = t_pd;
    res.thresh_p_coa = t_pc;
    if (gmyc_core(tree, res) != 0) throw RError("gmyc: analysis failed.");

    SEXP result = PROTECT(alloc_named_list(
        {"likelihood.null", "likelihood.gmyc", "likelihood.ratio", "p.value", "threshold",
         "clusters", "entities", "cluster.tips", "tip.label", "thresh_ll", "thresh_K",
         "stthresh", "n_thresh", "method", "thresh_lam_div", "thresh_lam_coa", "thresh_p_div",
         "thresh_p_coa"}));
    int fi = 0;
    SET_VECTOR_ELT(result, fi++, Rf_ScalarReal(res.log_lik_null));
    SET_VECTOR_ELT(result, fi++, Rf_ScalarReal(res.log_lik_gmyc));
    SET_VECTOR_ELT(result, fi++, Rf_ScalarReal(res.lr_stat));
    SET_VECTOR_ELT(result, fi++, Rf_ScalarReal(res.p_value));
    SET_VECTOR_ELT(result, fi++, Rf_ScalarReal(res.threshold));
    SET_VECTOR_ELT(result, fi++, Rf_ScalarInteger(res.n_clusters));
    SET_VECTOR_ELT(result, fi++, Rf_ScalarInteger(res.n_entities));

    SEXP s = Rf_allocVector(INTSXP, n_tips);
    SET_VECTOR_ELT(result, fi++, s);
    for (int i = 0; i < n_tips; i++) INTEGER(s)[i] = res.cluster[i];

    s = Rf_allocVector(STRSXP, n_tips);
    SET_VECTOR_ELT(result, fi++, s);
    for (int i = 0; i < n_tips; i++) SET_STRING_ELT(s, i, Rf_mkChar(res.tip_labels[i].c_str()));

    auto real_vec = [&](const double* src) {
      SEXP v = Rf_allocVector(REALSXP, n_bt);
      SET_VECTOR_ELT(result, fi++, v);
      for (int i = 0; i < n_bt; i++) REAL(v)[i] = src[i];
    };
    real_vec(t_ll);
    s = Rf_allocVector(INTSXP, n_bt);
    SET_VECTOR_ELT(result, fi++, s);
    for (int i = 0; i < n_bt; i++) INTEGER(s)[i] = t_K[i];
    SET_VECTOR_ELT(result, fi++, Rf_ScalarInteger(res.stthresh_c));
    SET_VECTOR_ELT(result, fi++, Rf_ScalarInteger(res.n_thresh));
    SET_VECTOR_ELT(result, fi++, Rf_mkString("single"));
    real_vec(t_ld);
    real_vec(t_lc);
    real_vec(t_pd);
    real_vec(t_pc);

    Rf_classgets(result, PROTECT(Rf_mkString("gmyc_raw")));
    UNPROTECT(2);
    return result;
  });
}

/* ── bGMYC ──────────────────────────────────────────────────────── */

namespace {

/*
 * Cache the GMYC state machine for threshold T_idx:
 *   n_spe_arr[i]    speciation lineage count after event i
 *   log_n[i]        log(n_spe_arr[i])  (-HUGE_VAL when 0)
 *   log_jj[i*m + c] log(jc[c+1]*(jc[c+1]-1)) for cluster c+1 (-HUGE_VAL when 0)
 * `jc` is scratch space of at least m + 2 ints.
 */
void bgmyc_rebuild_cache(const GMYCPrep* prep, int T_idx, int* n_spe_arr, double* log_n,
                         double* log_jj, int* jc)
{
  const int m = prep->m;
  const int K = prep->thresh_K[T_idx];
  const int* nod_type = prep->nod_type.data() + (size_t)T_idx * m;
  const int* node_cid = prep->node_cid.data() + (size_t)T_idx * prep->tree.n_nodes;

  std::memset(jc, 0, (size_t)(K + 2) * sizeof(int));
  int n_spe = 1;

  for (int i = 0; i < m; i++) {
    const int nt = nod_type[i], nid = prep->ev[i].node_id;
    if (nt == 0) {
      n_spe++;
    } else if (nt == 2) {
      n_spe--;
      const int c = node_cid[nid];
      if (c > 0 && c <= K) jc[c] = 2;
    } else {
      const int c = node_cid[nid];
      if (c > 0 && c <= K) jc[c]++;
    }

    n_spe_arr[i] = n_spe;
    log_n[i] = (n_spe > 0) ? std::log((double)n_spe) : -HUGE_VAL;

    double* row = log_jj + (size_t)i * m;
    for (int c = 1; c <= K; c++) {
      const int jj = jc[c] * (jc[c] - 1);
      row[c - 1] = (jj > 0) ? std::log((double)jj) : -HUGE_VAL;
    }
  }
}

/* GMYC log-likelihood from the cached logs (exp(p*log x) instead of pow) */
double bgmyc_fast_loglik(const GMYCPrep* prep, int T_idx, double spe_p, double coa_p,
                         const int* n_spe_arr, const double* log_n, const double* log_jj)
{
  const int m = prep->m;
  const int K = prep->thresh_K[T_idx];
  const int numSpe = prep->thresh_numSpe[T_idx];
  const int numCoa = m - numSpe;
  if (K <= 0 || numCoa <= 0) return -INFINITY;
  const double* x = prep->x.data();

  double Ty = 0.0, Tc = 0.0;
  for (int i = 0; i < m; i++) {
    const int n = n_spe_arr[i];
    const double Bspe = (n > 0) ? std::exp(spe_p * log_n[i]) : 0.0;
    Ty += Bspe * x[i];

    const double* row = log_jj + (size_t)i * m;
    double Bcoa = 0.0;
    for (int c = 0; c < K; c++)
      if (row[c] > -HUGE_VAL / 2.0) Bcoa += std::exp(coa_p * row[c]);
    if (!std::isfinite(Bcoa)) return -INFINITY;
    Tc += Bcoa * x[i];
  }
  if (!std::isfinite(Ty) || !std::isfinite(Tc)) return -INFINITY;

  const double lam_spe = (numSpe > 0 && Ty > 0.0) ? (double)numSpe / Ty : 0.0;
  const double lam_coa = (numCoa > 0 && Tc > 0.0) ? (double)numCoa / Tc : 0.0;

  double logl = 0.0;
  for (int i = 0; i < m; i++) {
    const int n = n_spe_arr[i];
    double b = 0.0;
    if (lam_spe > 0.0 && n > 0) b += lam_spe * std::exp(spe_p * log_n[i]);
    if (lam_coa > 0.0) {
      const double* row = log_jj + (size_t)i * m;
      for (int c = 0; c < K; c++)
        if (row[c] > -HUGE_VAL / 2.0) b += lam_coa * std::exp(coa_p * row[c]);
    }
    if (b <= 0.0 || !std::isfinite(b)) return -INFINITY;
    logl += std::log(b) - b * x[i];
  }
  return logl;
}

} // namespace

/*
 * C_bgmyc_mcmc(setup, mcmc, burnin, thinning, prior, scale, start, quiet)
 *   prior = c(py1, py2, pc1, pc2, t1, t2)  uniform prior bounds
 *   scale = c(scale_py, scale_pc, scale_t) proposal widths
 *   start = c(start_py, start_pc, start_t)
 * Returns list(par = matrix(n_keep x 4: py, pc, t, loglik), accept = numeric(3)).
 *
 * Progress goes through r_printf() (reported by cli); an interrupt during
 * sampling becomes an "interrupted" error after the RNG state is saved.
 */
static SEXP bgmyc_mcmc(SEXP r_setup, SEXP r_mcmc, SEXP r_burnin, SEXP r_thinning,
                       SEXP r_prior, SEXP r_scale, SEXP r_start, SEXP r_quiet)
{
  if (TYPEOF(r_setup) != EXTPTRSXP)
    throw RError("C_bgmyc_mcmc: expected external pointer from C_gmyc_setup.");
  const GMYCPrep* prep = static_cast<const GMYCPrep*>(R_ExternalPtrAddr(r_setup));
  if (!prep) throw RError("C_bgmyc_mcmc: null pointer (already freed?).");

  const int mcmc = Rf_asInteger(r_mcmc);
  const int burnin = Rf_asInteger(r_burnin);
  const int thinning = Rf_asInteger(r_thinning);
  const int quiet = Rf_asInteger(r_quiet);

  const double* pr = REAL(r_prior);
  const double py1_b = pr[0], py2_b = pr[1];
  const double pc1_b = pr[2], pc2_b = pr[3];
  const int t1_b = (int)pr[4], t2_b = (int)pr[5];

  const double* sc = REAL(r_scale);
  const double sc_py = sc[0], sc_pc = sc[1], sc_t = sc[2];

  const double* st = REAL(r_start);
  double py = st[0], pc = st[1];
  int t = (int)st[2];

  const int NNodes = prep->m; /* number of threshold positions */

  int n_keep = (mcmc - burnin) / thinning;
  if (n_keep < 0) n_keep = 0;

  SEXP r_par = PROTECT(Rf_allocMatrix(REALSXP, n_keep, 4));
  double* col_py = REAL(r_par);
  double* col_pc = col_py + n_keep;
  double* col_t = col_pc + n_keep;
  double* col_ll = col_t + n_keep;

  int acc_py = 0, acc_pc = 0, acc_t = 0;

  /* log-value cache for the current threshold (fast py/pc updates) */
  int* n_spe_arr = (int*)R_alloc((size_t)NNodes, sizeof(int));
  double* log_n = (double*)R_alloc((size_t)NNodes, sizeof(double));
  double* log_jj = (double*)R_alloc((size_t)NNodes * NNodes, sizeof(double));
  int* jc = (int*)R_alloc((size_t)NNodes + 2, sizeof(int));
  bgmyc_rebuild_cache(prep, t - 1, n_spe_arr, log_n, log_jj, jc);

  double f0 = bgmyc_fast_loglik(prep, t - 1, py, pc, n_spe_arr, log_n, log_jj);

  int pct_step = mcmc / 10; /* progress at 10%, 20%, ... */
  if (pct_step < 1) pct_step = 1;
  const int check_step = 10000;

  GetRNGstate();

  int ki = 0;
  for (int i = 0; i < mcmc; i++) {

    /* py (Yule rate-change exponent): gamma proposal, cached likelihood */
    {
      const double py_n = Rf_rgamma(sc_py, py / sc_py);
      if (py_n > py1_b && py_n < py2_b) {
        const double f1 = bgmyc_fast_loglik(prep, t - 1, py_n, pc, n_spe_arr, log_n, log_jj);
        /* MH correction for the asymmetric gamma proposal */
        const double log_q = Rf_dgamma(py, sc_py, py_n / sc_py, 1) -
                             Rf_dgamma(py_n, sc_py, py / sc_py, 1);
        if (R_finite(f1) && unif_rand() < std::exp(f1 - f0 + log_q)) {
          py = py_n;
          f0 = f1;
          acc_py++;
        }
      }
    }

    /* pc (coalescent rate-change exponent) */
    {
      const double pc_n = Rf_rgamma(sc_pc, pc / sc_pc);
      if (pc_n > pc1_b && pc_n < pc2_b) {
        const double f1 = bgmyc_fast_loglik(prep, t - 1, py, pc_n, n_spe_arr, log_n, log_jj);
        const double log_q = Rf_dgamma(pc, sc_pc, pc_n / sc_pc, 1) -
                             Rf_dgamma(pc_n, sc_pc, pc / sc_pc, 1);
        if (R_finite(f1) && unif_rand() < std::exp(f1 - f0 + log_q)) {
          pc = pc_n;
          f0 = f1;
          acc_pc++;
        }
      }
    }

    /* t (threshold): integer random walk; symmetric, no MH correction.
       Proposals use the uncached likelihood; the cache is rebuilt only on
       acceptance. */
    {
      const int t_n = (int)std::round((double)t + norm_rand() * sc_t);
      if (t_n >= t1_b && t_n <= t2_b && t_n >= 2 && t_n < NNodes) {
        const double f1 = gmyc_loglik_at(*prep, t_n - 1, py, pc, nullptr, nullptr);
        if (R_finite(f1) && unif_rand() < std::exp(f1 - f0)) {
          t = t_n;
          acc_t++;
          bgmyc_rebuild_cache(prep, t - 1, n_spe_arr, log_n, log_jj, jc);
          f0 = bgmyc_fast_loglik(prep, t - 1, py, pc, n_spe_arr, log_n, log_jj);
        }
      }
    }

    /* keep sample: R's `i > burnin && (i - burnin) %% thinning == 0`, 1-based i */
    const int r_i = i + 1;
    if (r_i > burnin && (r_i - burnin) % thinning == 0 && ki < n_keep) {
      col_py[ki] = py;
      col_pc[ki] = pc;
      col_t[ki] = (double)t;
      col_ll[ki] = f0;
      ki++;
    }

    if ((i + 1) % pct_step == 0)
      if (!quiet) r_printf("%.0f%%\n", 100.0 * (i + 1) / mcmc);
    if ((i + 1) % check_step == 0) {
      try {
        check_user_interrupt();
      } catch (...) {
        PutRNGstate();
        UNPROTECT(1);
        throw;
      }
    }
  }

  PutRNGstate();

  if (!quiet) {
    r_printf("Acceptance rates (py / pc / t):\n");
    r_printf("%.4f  %.4f  %.4f\n", (double)acc_py / mcmc, (double)acc_pc / mcmc,
            (double)acc_t / mcmc);
  }

  SEXP r_dn = PROTECT(Rf_allocVector(VECSXP, 2));
  SEXP r_cnms = Rf_allocVector(STRSXP, 4);
  SET_VECTOR_ELT(r_dn, 1, r_cnms);
  SET_STRING_ELT(r_cnms, 0, Rf_mkChar("py"));
  SET_STRING_ELT(r_cnms, 1, Rf_mkChar("pc"));
  SET_STRING_ELT(r_cnms, 2, Rf_mkChar("t"));
  SET_STRING_ELT(r_cnms, 3, Rf_mkChar("loglik"));
  Rf_setAttrib(r_par, R_DimNamesSymbol, r_dn);

  SEXP r_res = PROTECT(alloc_named_list({"par", "accept"}));
  SET_VECTOR_ELT(r_res, 0, r_par);
  SEXP r_acc = Rf_allocVector(REALSXP, 3);
  SET_VECTOR_ELT(r_res, 1, r_acc);
  REAL(r_acc)[0] = (double)acc_py / mcmc;
  REAL(r_acc)[1] = (double)acc_pc / mcmc;
  REAL(r_acc)[2] = (double)acc_t / mcmc;

  UNPROTECT(3);
  return r_res;
}

extern "C" SEXP C_bgmyc_mcmc(SEXP r_setup, SEXP r_mcmc, SEXP r_burnin, SEXP r_thinning,
                             SEXP r_prior, SEXP r_scale, SEXP r_start, SEXP r_quiet)
{
  return guarded_call([&] {
    return bgmyc_mcmc(r_setup, r_mcmc, r_burnin, r_thinning, r_prior, r_scale, r_start, r_quiet);
  });
}
