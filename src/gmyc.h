/*
 * gmyc.h -- GMYC single-threshold likelihood engine (C++).
 *
 * Translation of the GMYC model of the R package `splits`
 * (Fujisawa & Barraclough 2013, Syst. Biol. 62:707; Pons et al. 2006):
 *   l.null()      -> null_loglik_p()   (golden-section over p in [0, 5])
 *   l.min2()      -> gmyc_loglik_pq()  (Nelder-Mead over spe_p, coa_p)
 *   gmyc.single() -> gmyc_core()       (threshold scan)
 *
 * Interval layout: m internal nodes give events ev[0..m-1] (oldest first)
 * and intervals x[i] = ev[i+1].time - ev[i].time, x[m-1] = -ev[m-1].time.
 */
#ifndef DELIMTOOLS_GMYC_H
#define DELIMTOOLS_GMYC_H

#include <string>
#include <vector>

namespace delimtools {
namespace gmyc {

constexpr int MAX_LABEL = 256; /* tip labels are reported truncated to 255 chars */

struct GNode {
  int id = 0;
  int parent = -1;
  int left = -1;
  int right = -1;
  double branch_len = 0.0;
  double height = 0.0; /* negative: root most negative, tips ~ 0 */
  int is_tip = 0;
  std::string label;
};

struct GTree {
  std::vector<GNode> nodes;
  int n_nodes = 0;
  int n_taxa = 0;
  int root = 0;
  int n_internal = 0;
};

/* sorted branching event (trivially copyable: sorted with qsort) */
struct BEvent {
  double time;
  int node_id;
};

/* Per-threshold state precomputed for fast evaluation from R's optim(). */
struct GMYCPrep {
  GTree tree;
  int m = 0;                     /* number of internal events */
  std::vector<BEvent> ev;        /* sorted events, length m */
  std::vector<double> x;         /* inter-event intervals, length m */
  int stthresh_c = 0;            /* 0-based first valid threshold */
  std::vector<int> nod_type;     /* [m * m]: row = threshold, col = event */
  std::vector<int> node_cid;     /* [m * n_nodes]: row = threshold */
  std::vector<int> thresh_K;     /* clusters per threshold */
  std::vector<int> thresh_numSpe;/* speciation events per threshold */
  double null_ll = 0, null_p = 0, null_lam = 0;
  mutable std::vector<int> jc;   /* scratch lineage counts, size m + 2 */
};

/* Full single-threshold analysis (legacy all-C++ path). */
struct GResult {
  double log_lik_null = 0;
  double log_lik_gmyc = 0;
  double lr_stat = 0;
  double p_value = 0;
  double threshold = 0;
  int n_clusters = 0;
  int n_entities = 0;
  std::vector<int> cluster;
  std::vector<std::string> tip_labels;
  int n_tips = 0;
  int n_thresh = 0;
  int stthresh_c = 0;
  /* per-threshold output, pre-filled with NA by the caller */
  double* thresh_ll = nullptr;
  int* thresh_K = nullptr;
  double* thresh_lam_div = nullptr;
  double* thresh_lam_coa = nullptr;
  double* thresh_p_div = nullptr;
  double* thresh_p_coa = nullptr;
};

/* Build a tree from an ape edge matrix (column-major, 1-based) and branching
 * times bt[j] of internal node n_tips + j.  Returns false on a bad edge. */
bool gtree_from_ape(const int* edge, const double* edge_len, int n_edge,
                    const std::vector<std::string>& tip_label, int n_tips,
                    int n_nodes_total, const double* bt, int n_bt, GTree& tree);

int gmyc_core(const GTree& tree, GResult& result);
double chi2_sf(double x, double df);

/* lo, hi: interval searched for the null model's scaling exponent p */
void gmyc_prep_init(GMYCPrep& prep, const GTree& tree, double lo = 0.0, double hi = 5.0);
double gmyc_loglik_at(const GMYCPrep& prep, int T_idx, double spe_p, double coa_p,
                      double* lam_spe_out, double* lam_coa_out);

} // namespace gmyc
} // namespace delimtools

#endif
