/*
 * gmyc_core.cpp -- GMYC single-threshold likelihood engine (C++).
 *
 * NULL MODEL (splits l.null(p), optimised over p in [0,5])
 *   S_i = ((i+2)*(i+1))^p,  lambda_p = m / sum(S_i * x_i)
 *   logl(p) = m*(log(m)-log(sum S_i*x_i)) + p*sum(log((i+2)*(i+1))) - m
 *
 * GMYC MODEL (splits l.min2(q), q = (spe_p, coa_p), Nelder-Mead)
 *   After event ev[i]: n_spe +1 before the threshold, -1 at an MRCA,
 *   unchanged at a coalescence; jc[c] = 2 at the MRCA of cluster c, +1 at
 *   each coalescence inside it.
 *   B_spe_i = n_spe_i ^ spe_p,  B_coa_i = sum_c (jc*(jc-1))^coa_p
 *   lambda_spe = numSpeEvents / sum(B_spe_i x_i), same for coalescence,
 *   b_i = lambda_spe B_spe_i + lambda_coa B_coa_i,
 *   logl = sum[ log(b_i) - b_i x_i ]
 *
 * splits optimises the scaling exponents (they are NOT fixed at 1).
 */

#include "gmyc.h"
#include "shared_r.h"

#include <cmath>
#include <cstdlib>
#include <cstring>

namespace delimtools {
namespace gmyc {

namespace {

/* ---------------------------------------------------------- chi-square tail */

double gamma_series(double a, double x)
{
  double ap = a, s = 1.0 / a, d = s;
  for (int n = 1; n <= 300; n++) {
    ap += 1.0;
    d *= x / ap;
    s += d;
    if (std::fabs(d) < std::fabs(s) * 1e-14) break;
  }
  return s * std::exp(-x + a * std::log(x) - std::lgamma(a));
}

double gamma_cf(double a, double x)
{
  const double fp = 1e-300;
  double b = x + 1.0 - a, c = 1.0 / fp, d = 1.0 / b, h = d;
  for (int i = 1; i <= 300; i++) {
    double an = -i * (i - a);
    b += 2.0;
    d = an * d + b;
    if (std::fabs(d) < fp) d = fp;
    c = b + an / c;
    if (std::fabs(c) < fp) c = fp;
    d = 1.0 / d;
    h *= d * c;
    if (std::fabs(d * c - 1.0) < 1e-14) break;
  }
  return std::exp(-x + a * std::log(x) - std::lgamma(a)) * h;
}

/* ---------------------------------------------------------- events */

int cmp_bev(const void* a, const void* b)
{
  const double ta = static_cast<const BEvent*>(a)->time;
  const double tb = static_cast<const BEvent*>(b)->time;
  return (ta > tb) - (ta < tb);
}

int collect_events(const GTree& tree, std::vector<BEvent>& ev)
{
  ev.clear();
  for (int i = 0; i < tree.n_nodes; i++)
    if (!tree.nodes[i].is_tip) ev.push_back(BEvent{tree.nodes[i].height, i});
  if (!ev.empty()) std::qsort(ev.data(), ev.size(), sizeof(BEvent), cmp_bev);
  return (int)ev.size();
}

void make_intervals(const std::vector<BEvent>& ev, int m, std::vector<double>& x)
{
  x.assign((size_t)m, 0.0);
  for (int i = 0; i < m - 1; i++) x[i] = ev[i + 1].time - ev[i].time;
  x[m - 1] = 0.0 - ev[m - 1].time;
}

/* nod_type: 0 = pre-threshold, 2 = MRCA, 1 = coalescent */
void classify_nodes(const GTree& tree, const std::vector<BEvent>& ev, int m, double T,
                    int* nod_type, int* K_out)
{
  int K = 0;
  for (int i = 0; i < m; i++) {
    const int nid = ev[i].node_id;
    const double h = tree.nodes[nid].height;
    const int par = tree.nodes[nid].parent;
    const double hp = (par >= 0) ? tree.nodes[par].height : -1e300;
    if (h < T) {
      nod_type[i] = 0;
    } else if (hp < T) {
      nod_type[i] = 2;
      K++;
    } else {
      nod_type[i] = 1;
    }
  }
  *K_out = K;
}

/* cluster id of every node (0 = not in a cluster); returns the count */
int assign_clusters(const GTree& tree, double T, int* node_cid)
{
  struct SE { int id; int cid; };
  std::vector<SE> stk((size_t)tree.n_nodes > 0 ? (size_t)tree.n_nodes : 1);
  for (int i = 0; i < tree.n_nodes; i++) node_cid[i] = 0;
  int top = 0, next = 1;
  const int rc = (tree.nodes[tree.root].height >= T) ? next++ : 0;
  stk[0].id = tree.root;
  stk[0].cid = rc;
  top++;
  while (top > 0) {
    top--;
    const int id = stk[top].id, cid = stk[top].cid;
    node_cid[id] = cid;
    const GNode& n = tree.nodes[id];
    if (n.is_tip) continue;
    const int ch[2] = {n.left, n.right};
    for (int ci = 1; ci >= 0; ci--) {
      const int c = ch[ci];
      if (c < 0) continue;
      int cc = cid;
      /* only start a new cluster at an internal MRCA -- tips are singletons */
      if (cid == 0 && !tree.nodes[c].is_tip && tree.nodes[c].height >= T) cc = next++;
      stk[top].id = c;
      stk[top].cid = cc;
      top++;
    }
  }
  return next - 1;
}

/* ---------------------------------------------------------- null model */

double null_loglik_p(const double* x, int m, double p)
{
  double sum_Sx = 0.0, sum_logS = 0.0;
  for (int i = 0; i < m; i++) {
    const double S_base = (double)((i + 2) * (i + 1));
    const double Sp = (p == 1.0) ? S_base : std::pow(S_base, p);
    sum_Sx += Sp * x[i];
    sum_logS += (p == 1.0) ? std::log(S_base) : p * std::log(S_base);
  }
  if (sum_Sx <= 0.0) return -INFINITY;
  return (double)m * (std::log((double)m) - std::log(sum_Sx)) + sum_logS - (double)m;
}

/* golden-section search maximising null_loglik_p on [a, b] */
double golden_section_null(const double* x, int m, double a, double b, double tol)
{
  const double gr = (std::sqrt(5.0) + 1.0) / 2.0;
  double c = b - (b - a) / gr;
  double d = a + (b - a) / gr;
  double fc = null_loglik_p(x, m, c), fd = null_loglik_p(x, m, d);
  while (std::fabs(b - a) > tol) {
    if (fc > fd) {
      b = d; d = c; fd = fc;
      c = b - (b - a) / gr;
      fc = null_loglik_p(x, m, c);
    } else {
      a = c; c = d; fc = fd;
      d = a + (b - a) / gr;
      fd = null_loglik_p(x, m, d);
    }
  }
  return (a + b) / 2.0;
}

double null_lambda(const double* x, int m, double p_null)
{
  double sum_Sx = 0.0;
  for (int i = 0; i < m; i++) {
    const double Sp = std::pow((double)((i + 2) * (i + 1)), p_null);
    sum_Sx += Sp * x[i];
  }
  return (sum_Sx > 0.0) ? (double)m / sum_Sx : 0.0;
}

/* ---------------------------------------------------------- GMYC model */

struct GMYCCtx {
  const GTree* tree;
  const BEvent* ev;
  const double* x;
  int m;
  const int* nod_type; /* size m */
  const int* node_cid; /* size n_nodes */
  int* jc;             /* size K + 1 */
  int K;
  int numSpeEvents;
  int numCoaEvents;
};

double gmyc_loglik_pq(const GMYCCtx& ctx, double spe_p, double coa_p, double* lam_spe_out,
                      double* lam_coa_out)
{
  const int m = ctx.m, K = ctx.K;
  const double* x = ctx.x;

  /* pass 1: MLE denominators.  Zero states are included: with a negative
     exponent pow(0, p) = Inf and the corresponding lambda collapses to 0,
     exactly like splits' i.mat^p. */
  int n_spe = 1;
  std::memset(ctx.jc, 0, (size_t)(K + 1) * sizeof(int));
  double Ty = 0.0, Tc = 0.0;

  for (int i = 0; i < m; i++) {
    const int nt = ctx.nod_type[i], nid = ctx.ev[i].node_id;
    if (nt == 0) {
      n_spe++;
    } else if (nt == 2) {
      n_spe--;
      const int c = ctx.node_cid[nid];
      if (c > 0 && c <= K) ctx.jc[c] = 2;
    } else {
      const int c = ctx.node_cid[nid];
      if (c > 0 && c <= K) ctx.jc[c]++;
    }

    const double Bspe = (spe_p == 1.0) ? (double)n_spe : std::pow((double)n_spe, spe_p);
    double Bcoa = 0.0;
    for (int c = 1; c <= K; c++) {
      const double jj = (double)(ctx.jc[c] * (ctx.jc[c] - 1));
      const double term = (coa_p == 1.0) ? jj : std::pow(jj, coa_p);
      if (!std::isfinite(term)) {
        Bcoa = INFINITY;
        break;
      }
      Bcoa += term;
    }
    Ty += Bspe * x[i];
    Tc += Bcoa * x[i];
  }

  const double lam_spe = (ctx.numSpeEvents > 0 && Ty > 0.0 && std::isfinite(Ty))
                             ? (double)ctx.numSpeEvents / Ty : 0.0;
  const double lam_coa = (ctx.numCoaEvents > 0 && Tc > 0.0 && std::isfinite(Tc))
                             ? (double)ctx.numCoaEvents / Tc : 0.0;

  /* splits computes 0*Inf = NaN here, which optim treats as a rejected move */
  if (!std::isfinite(Tc) && ctx.numCoaEvents > 0) return -INFINITY;

  if (lam_spe_out) *lam_spe_out = lam_spe;
  if (lam_coa_out) *lam_coa_out = lam_coa;

  /* pass 2: log-likelihood */
  n_spe = 1;
  std::memset(ctx.jc, 0, (size_t)(K + 1) * sizeof(int));
  double logl = 0.0;

  for (int i = 0; i < m; i++) {
    const int nt = ctx.nod_type[i], nid = ctx.ev[i].node_id;
    if (nt == 0) {
      n_spe++;
    } else if (nt == 2) {
      n_spe--;
      const int c = ctx.node_cid[nid];
      if (c > 0 && c <= K) ctx.jc[c] = 2;
    } else {
      const int c = ctx.node_cid[nid];
      if (c > 0 && c <= K) ctx.jc[c]++;
    }

    double b = 0.0; /* skip zero-lambda components to avoid 0*Inf = NaN */
    if (lam_spe > 0.0) {
      const double Bspe = (spe_p == 1.0) ? (double)n_spe : std::pow((double)n_spe, spe_p);
      b += lam_spe * Bspe;
    }
    if (lam_coa > 0.0) {
      double Bcoa = 0.0;
      for (int c = 1; c <= K; c++) {
        const double jj = (double)(ctx.jc[c] * (ctx.jc[c] - 1));
        Bcoa += (coa_p == 1.0) ? jj : std::pow(jj, coa_p);
      }
      b += lam_coa * Bcoa;
    }
    if (b <= 0.0 || !std::isfinite(b)) return -INFINITY;
    logl += std::log(b) - b * x[i];
  }
  return logl;
}

/*
 * 2-D Nelder-Mead maximising the GMYC log-likelihood, matching R's
 * optim(method = "Nelder-Mead"): rho = 1, chi = 2, psi = 0.5, sigma = 0.5,
 * maxit = 500, reltol = sqrt(DBL_EPSILON).
 */
double nm_run(const GMYCCtx& ctx, double p0, double q0, double* best_p, double* best_q)
{
  auto f = [&ctx](double a, double b) { return gmyc_loglik_pq(ctx, a, b, nullptr, nullptr); };
  double v[3][2], fv[3];
  const double step_p = (p0 != 0.0) ? 0.05 * std::fabs(p0) : 0.00025;
  const double step_q = (q0 != 0.0) ? 0.05 * std::fabs(q0) : 0.00025;
  v[0][0] = p0;          v[0][1] = q0;
  v[1][0] = p0 + step_p; v[1][1] = q0;
  v[2][0] = p0;          v[2][1] = q0 + step_q;
  for (int i = 0; i < 3; i++) fv[i] = -f(v[i][0], v[i][1]); /* minimise */

  const double rho = 1.0, chi = 2.0, psi = 0.5, sigma = 0.5;
  const int maxit = 500;
  const double reltol = 1.490116119384766e-8;

  auto sort3 = [&]() {
    for (int i = 0; i < 2; i++)
      for (int j = i + 1; j < 3; j++)
        if (fv[j] < fv[i]) {
          double tmp;
          tmp = fv[i]; fv[i] = fv[j]; fv[j] = tmp;
          tmp = v[i][0]; v[i][0] = v[j][0]; v[j][0] = tmp;
          tmp = v[i][1]; v[i][1] = v[j][1]; v[j][1] = tmp;
        }
  };

  for (int iter = 0; iter < maxit; iter++) {
    sort3(); /* v[0] best, v[2] worst */

    const double conv = 2.0 * std::fabs(fv[2] - fv[0]) / (std::fabs(fv[0]) + std::fabs(fv[2]) + reltol);
    if (conv <= reltol) break;

    const double cx = (v[0][0] + v[1][0]) / 2.0;
    const double cy = (v[0][1] + v[1][1]) / 2.0;

    const double rx = cx + rho * (cx - v[2][0]);
    const double ry = cy + rho * (cy - v[2][1]);
    const double fr = -f(rx, ry);

    if (fr < fv[0]) {
      const double ex = cx + chi * (rx - cx);
      const double ey = cy + chi * (ry - cy);
      const double fe = -f(ex, ey);
      if (fe < fr) { v[2][0] = ex; v[2][1] = ey; fv[2] = fe; }
      else         { v[2][0] = rx; v[2][1] = ry; fv[2] = fr; }
    } else if (fr < fv[1]) {
      v[2][0] = rx; v[2][1] = ry; fv[2] = fr;
    } else {
      const int use_r = (fr < fv[2]);
      const double cx2 = cx + psi * (use_r ? rx - cx : v[2][0] - cx);
      const double cy2 = cy + psi * (use_r ? ry - cy : v[2][1] - cy);
      const double fc2 = -f(cx2, cy2);
      if (fc2 < (use_r ? fr : fv[2])) {
        v[2][0] = cx2; v[2][1] = cy2; fv[2] = fc2;
      } else { /* shrink */
        for (int i = 1; i < 3; i++) {
          v[i][0] = v[0][0] + sigma * (v[i][0] - v[0][0]);
          v[i][1] = v[0][1] + sigma * (v[i][1] - v[0][1]);
          fv[i] = -f(v[i][0], v[i][1]);
        }
      }
    }
  }
  sort3();
  *best_p = v[0][0];
  *best_q = v[0][1];
  return -fv[0];
}

/* GMYC log-likelihood at one threshold, optimised over (spe_p, coa_p) */
double gmyc_loglik_at_opt(const GTree& tree, const std::vector<BEvent>& ev,
                          const std::vector<double>& x, int m, int T_idx, double* prev_sp,
                          double* prev_cp, int* K_out, double* lam_spe_out,
                          double* lam_coa_out, double* sp_opt_out, double* cp_opt_out)
{
  const double T = ev[T_idx].time;

  std::vector<int> nod_type((size_t)m);
  int K = 0;
  classify_nodes(tree, ev, m, T, nod_type.data(), &K);
  if (K_out) *K_out = K;
  if (K <= 0) return -INFINITY;

  int numSpe = 0;
  for (int i = 0; i < m; i++)
    if (nod_type[i] == 0) numSpe++;
  const int numCoa = m - numSpe; /* splits: sum(s.nod[1:n,]) */
  if (numCoa <= 0) return -INFINITY;

  std::vector<int> node_cid((size_t)tree.n_nodes);
  assign_clusters(tree, T, node_cid.data());
  std::vector<int> jc((size_t)K + 1, 0);

  const GMYCCtx ctx = {&tree, ev.data(), x.data(), m, nod_type.data(), node_cid.data(),
                       jc.data(), K, numSpe, numCoa};

  /* warm start from the previous threshold's optimum, as splits does */
  double sp_opt, cp_opt;
  const double ll = nm_run(ctx, *prev_sp, *prev_cp, &sp_opt, &cp_opt);
  *prev_sp = sp_opt;
  *prev_cp = cp_opt;

  double lam_spe_f = 0.0, lam_coa_f = 0.0;
  gmyc_loglik_pq(ctx, sp_opt, cp_opt, &lam_spe_f, &lam_coa_f);
  if (lam_spe_out) *lam_spe_out = lam_spe_f;
  if (lam_coa_out) *lam_coa_out = lam_coa_f;
  if (sp_opt_out) *sp_opt_out = sp_opt;
  if (cp_opt_out) *cp_opt_out = cp_opt;
  return ll;
}

} // namespace

double chi2_sf(double x, double df)
{
  if (x <= 0.0) return 1.0;
  const double a = df / 2.0;
  return (x < a + 1.0) ? 1.0 - gamma_series(a, x / 2.0) : gamma_cf(a, x / 2.0);
}

bool gtree_from_ape(const int* edge, const double* edge_len, int n_edge,
                    const std::vector<std::string>& tip_label, int n_tips,
                    int n_nodes_total, const double* bt, int n_bt, GTree& tree)
{
  tree = GTree();
  tree.n_nodes = n_nodes_total;
  tree.n_taxa = n_tips;
  tree.root = n_tips;
  tree.nodes.assign((size_t)(n_nodes_total > 0 ? n_nodes_total : 0), GNode());
  for (int i = 0; i < n_nodes_total; i++) {
    tree.nodes[i].id = i;
    tree.nodes[i].is_tip = (i < n_tips) ? 1 : 0;
  }
  for (int k = 0; k < n_edge; k++) {
    const int par = edge[k] - 1, child = edge[k + n_edge] - 1;
    if (par < 0 || par >= n_nodes_total || child < 0 || child >= n_nodes_total) return false;
    tree.nodes[child].parent = par;
    tree.nodes[child].branch_len = edge_len[k];
    if (tree.nodes[par].left < 0) tree.nodes[par].left = child;
    else tree.nodes[par].right = child;
  }
  for (int i = 0; i < n_tips && i < n_nodes_total; i++)
    tree.nodes[i].label = tip_label[i].substr(0, MAX_LABEL - 1);

  for (int j = 0; j < n_bt; j++) tree.nodes[n_tips + j].height = bt[j];
  tree.n_internal = n_bt;
  return true;
}

int gmyc_core(const GTree& tree, GResult& result)
{
  if (tree.n_taxa < 3) return -1;
  result.n_tips = tree.n_taxa;

  std::vector<BEvent> ev;
  const int m = collect_events(tree, ev);
  if (m <= 0) return -1;
  std::vector<double> x;
  make_intervals(ev, m, x);

  /* null model: optimise p in [0, 5] */
  const double p_null = golden_section_null(x.data(), m, 0.0, 5.0, 1e-8);
  result.log_lik_null = null_loglik_p(x.data(), m, p_null);
  {
    const double lam_null = null_lambda(x.data(), m, p_null);
    if (result.thresh_lam_div) result.thresh_lam_div[0] = lam_null;
    if (result.thresh_p_div) result.thresh_p_div[0] = p_null;
    /* thresh_lam_coa[0] / thresh_p_coa[0] stay NA (no coalescent part) */
  }

  /* GMYC threshold scan */
  int stthresh = 1;
  while (stthresh < m && ev[stthresh].time == ev[0].time) stthresh++;

  result.n_thresh = m;
  result.stthresh_c = stthresh;
  if (result.thresh_ll) result.thresh_ll[0] = result.log_lik_null;
  if (result.thresh_K) result.thresh_K[0] = 1;

  double best_ll = -INFINITY;
  int best_t = stthresh;
  double prev_sp = 1.0, prev_cp = 1.0;

  for (int t = stthresh; t < m; t++) {
    int K_t = 0;
    double lam_spe_t = 0.0, lam_coa_t = 0.0, sp_t = 0.0, cp_t = 0.0;
    const double ll = gmyc_loglik_at_opt(tree, ev, x, m, t, &prev_sp, &prev_cp, &K_t,
                                         &lam_spe_t, &lam_coa_t, &sp_t, &cp_t);
    if (result.thresh_ll) result.thresh_ll[t] = ll;
    if (result.thresh_K) result.thresh_K[t] = K_t;
    if (result.thresh_lam_div) result.thresh_lam_div[t] = lam_spe_t;
    if (result.thresh_lam_coa) result.thresh_lam_coa[t] = lam_coa_t;
    if (result.thresh_p_div) result.thresh_p_div[t] = sp_t;
    if (result.thresh_p_coa) result.thresh_p_coa[t] = cp_t;
    if (ll > best_ll) {
      best_ll = ll;
      best_t = t;
    }
  }

  result.log_lik_gmyc = best_ll;
  result.lr_stat = 2.0 * (best_ll - result.log_lik_null);
  if (result.lr_stat < 0.0) result.lr_stat = 0.0;
  result.p_value = chi2_sf(result.lr_stat, 2.0);
  result.threshold = ev[best_t].time;

  /* cluster assignments: clusters first, then singletons */
  std::vector<int> node_cid((size_t)tree.n_nodes);
  const int K = assign_clusters(tree, result.threshold, node_cid.data());
  result.n_clusters = K;

  int singleton = K + 1;
  result.cluster.assign((size_t)tree.n_taxa, 0);
  result.tip_labels.assign((size_t)tree.n_taxa, std::string());
  for (int i = 0; i < tree.n_taxa; i++) {
    const int cid = node_cid[i];
    result.cluster[i] = (cid > 0) ? cid : singleton++;
    result.tip_labels[i] = tree.nodes[i].label;
  }
  result.n_entities = singleton - 1;
  return 0;
}

/* ---------------------------------------------------------- GMYCPrep */

void gmyc_prep_init(GMYCPrep& prep, const GTree& src_tree, double lo, double hi)
{
  prep = GMYCPrep();
  prep.tree = src_tree;

  if (src_tree.n_internal <= 0) throw RError("gmyc_setup: precomputation failed.");

  prep.m = collect_events(prep.tree, prep.ev);
  if (prep.m <= 0) throw RError("gmyc_setup: precomputation failed.");
  make_intervals(prep.ev, prep.m, prep.x);

  prep.stthresh_c = 1;
  while (prep.stthresh_c < prep.m && prep.ev[prep.stthresh_c].time == prep.ev[0].time)
    prep.stthresh_c++;

  const int m = prep.m, n_nodes = prep.tree.n_nodes;
  prep.nod_type.assign((size_t)m * m, 0);
  prep.node_cid.assign((size_t)m * n_nodes, 0);
  prep.thresh_K.assign((size_t)m, 0);
  prep.thresh_numSpe.assign((size_t)m, 0);
  prep.jc.assign((size_t)m + 2, 0);

  for (int t = prep.stthresh_c; t < m; t++) {
    const double T = prep.ev[t].time;
    int* nt = prep.nod_type.data() + (size_t)t * m;
    int K = 0;
    classify_nodes(prep.tree, prep.ev, m, T, nt, &K);
    prep.thresh_K[t] = K;
    int numSpe = 0;
    for (int i = 0; i < m; i++)
      if (nt[i] == 0) numSpe++;
    prep.thresh_numSpe[t] = numSpe;
    assign_clusters(prep.tree, T, prep.node_cid.data() + (size_t)t * n_nodes);
  }

  /* null model: golden-section over p in [lo, hi] (splits' `interval`) */
  const double p_null = golden_section_null(prep.x.data(), m, lo, hi, 1e-8);
  prep.null_ll = null_loglik_p(prep.x.data(), m, p_null);
  prep.null_p = p_null;
  prep.null_lam = null_lambda(prep.x.data(), m, p_null);
}

double gmyc_loglik_at(const GMYCPrep& prep, int T_idx, double spe_p, double coa_p,
                      double* lam_spe_out, double* lam_coa_out)
{
  const int m = prep.m, K = prep.thresh_K[T_idx];
  if (K <= 0) return -INFINITY;

  const int numSpe = prep.thresh_numSpe[T_idx];
  const int numCoa = m - numSpe;
  if (numCoa <= 0) return -INFINITY;

  const GMYCCtx ctx = {&prep.tree, prep.ev.data(), prep.x.data(), m,
                       prep.nod_type.data() + (size_t)T_idx * m,
                       prep.node_cid.data() + (size_t)T_idx * prep.tree.n_nodes,
                       prep.jc.data(), K, numSpe, numCoa};
  return gmyc_loglik_pq(ctx, spe_p, coa_p, lam_spe_out, lam_coa_out);
}

} // namespace gmyc
} // namespace delimtools
