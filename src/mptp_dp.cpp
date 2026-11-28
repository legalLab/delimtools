/*
 * mptp_dp.cpp -- mPTP likelihoods and ML delimitation (dynamic programme).
 * C++ port of likelihood.c and dp.c of mPTP.
 *
 *   Copyright (C) 2015 Tomas Flouri, Sarah Lutteropp (original C code)
 *
 *   This program is free software: you can redistribute it and/or modify
 *   it under the terms of the GNU Affero General Public License as
 *   published by the Free Software Foundation, either version 3 of the
 *   License, or (at your option) any later version.
 *
 *   This program is distributed in the hope that it will be useful,
 *   but WITHOUT ANY WARRANTY; without even the implied warranty of
 *   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 *   GNU Affero General Public License for more details.
 *
 *   You should have received a copy of the GNU Affero General Public License
 *   along with this program.  If not, see <http://www.gnu.org/licenses/>.
 */

#include "mptp.h"
#include "shared_r.h"

#include <cfloat>
#include <cmath>

namespace delimtools {
namespace mptp {

namespace {

/*
 * Incomplete gamma ratio I(x, alpha); x is the upper limit of integration
 * and alpha the shape.  Returns -1 on error.  ln_gamma_alpha = ln(Gamma(alpha)).
 *   (1) series expansion     if (alpha > x || x <= 1)
 *   (2) continued fraction   otherwise
 * Bhattacharjee GP (1970) Applied Statistics 19:285-287 (AS32).
 */
double incomplete_gamma(double x, double alpha, double ln_gamma_alpha)
{
  int i;
  const double p = alpha, g = ln_gamma_alpha;
  const double accurate = 1e-10, overflow = 1e60;
  double factor, gin = 0, rn = 0, a = 0, b = 0, an = 0, dif = 0, term = 0, pn[6];

  if (x == 0) return 0;
  if (x < 0 || p <= 0) return -1;

  factor = std::exp(p * std::log(x) - x - g);

  if (!(x > 1 && x >= p)) {
    /* (1) series expansion */
    gin = 1;
    term = 1;
    rn = p;
    do {
      rn++;
      term *= x / rn;
      gin += term;
    } while (term > accurate);
    gin *= factor / p;
    return gin;
  }

  /* (2) continued fraction */
  a = 1 - p;
  b = a + x + 1;
  term = 0;
  pn[0] = 1;
  pn[1] = x;
  pn[2] = x + 1;
  pn[3] = x * b;
  gin = pn[2] / pn[3];
  for (;;) {
    a++;
    b += 2;
    term++;
    an = a * term;
    for (i = 0; i < 2; i++) pn[i + 4] = b * pn[i + 2] - an * pn[i];
    if (pn[5] != 0) {
      rn = pn[4] / pn[5];
      dif = std::fabs(gin - rn);
      if (dif <= accurate && dif <= accurate * rn) return 1 - factor * gin;
      gin = rn;
    }
    for (i = 0; i < 4; i++) pn[i] = pn[i + 2];
    if (std::fabs(pn[4]) >= overflow)
      for (i = 0; i < 4; i++) pn[i] /= overflow;
  }
}

/* CDF of the chi-square distribution with v degrees of freedom */
double cdf_chi2(double x, double v)
{
  return incomplete_gamma((0.5) * (x), (v) / 2.0, std::lgamma((v) / 2.0));
}

void backtrack(RNode* node, int index, bool* warning_minbr, unsigned int* species_iter,
               double minbr)
{
  const DPVector* vec = node->vector.data();

  if ((vec[index].vec_left != -1) && (vec[index].vec_right != -1)) {
    node->event = EVENT_SPECIATION;
    if (node->length <= minbr && node->parent) *warning_minbr = true;
    backtrack(node->left, vec[index].vec_left, warning_minbr, species_iter, minbr);
    backtrack(node->right, vec[index].vec_right, warning_minbr, species_iter, minbr);
  } else {
    (*species_iter)++;
    node->event = EVENT_COALESCENT;
  }
}

long multi_coalpopedgecount(const RNode* node, double minbr)
{
  long edges = 0;
  if (node->left) {
    if (node->left->length > minbr) ++edges;
    edges += multi_coalpopedgecount(node->left, minbr);
  }
  if (node->right) {
    if (node->right->length > minbr) ++edges;
    edges += multi_coalpopedgecount(node->right, minbr);
  }
  return edges;
}

/* sets events along the best path and counts coalescent rate parameters */
void multi_getcoalparamscount(RNode* node, int index, unsigned int* coal_param_count,
                              double minbr)
{
  const DPVector* vec = node->vector.data();

  if ((vec[index].vec_left != -1) && (vec[index].vec_right != -1)) {
    node->event = EVENT_SPECIATION;
    multi_getcoalparamscount(node->left, vec[index].vec_left, coal_param_count, minbr);
    multi_getcoalparamscount(node->right, vec[index].vec_right, coal_param_count, minbr);
  } else {
    node->event = EVENT_COALESCENT;
    if (multi_coalpopedgecount(node, minbr)) (*coal_param_count)++;
  }
}

/* best entry of the root DP table (ML for single, AICc for multi) */
int best_root_entry(const RNode* tree, long method, double* max_out)
{
  const DPVector* vec = tree->vector.data();
  int best_index = 0;
  double max;

  if (method == PTP_METHOD_MULTI) {
    double min_aic_score = aic(vec[0].score_multi, vec[0].species_count, tree->leaves + 2);
    for (int i = 1; i < tree->edge_count; i++) {
      if (vec[i].filled) {
        const double aic_score = aic(vec[i].score_multi, vec[i].species_count, tree->leaves + 2);
        if (aic_score < min_aic_score) {
          min_aic_score = aic_score;
          best_index = i;
        }
      }
    }
    max = vec[best_index].score_multi;
  } else {
    max = vec[0].score_single;
    for (int i = 1; i < tree->edge_count; i++) {
      if (max < vec[i].score_single && vec[i].filled) {
        max = vec[i].score_single;
        best_index = i;
      }
    }
  }
  *max_out = max;
  return best_index;
}

} // namespace

double loglikelihood(long edge_count, double edgelen_sum)
{
  if (edge_count < 0) fatal("Negative edge count in likelihood computation");
  if (edge_count == 0 || edgelen_sum < DBL_MIN) return 0;
  return edge_count * (std::log(edge_count) - 1 - std::log(edgelen_sum));
}

int lrt(double nullmodel_logl, double ptp_logl, unsigned int df, double* pvalue,
        double pvalue_threshold)
{
  const double diff = 2 * (ptp_logl - nullmodel_logl);
  *pvalue = 1 - cdf_chi2(diff, df);
  if ((*pvalue) > pvalue_threshold) return 0;
  return 1;
}

double aic(double logl, long k, long n)
{
  if (k > 1) k++;
  return -2 * logl + 2 * k + (double)(2 * k * (k + 1)) / (double)(n - k - 1);
}

void dp_recurse(RNode* node, long method, double minbr)
{
  /* bottom-up */
  if (node->left) dp_recurse(node->left, method, minbr);
  if (node->right) dp_recurse(node->right, method, minbr);

  /*            u_vec
                  *
                 / \
         v_vec  *   *  w_vec    */
  DPVector* u_vec = node->vector.data();

  double spec_logl = loglikelihood(node->spec_edge_count, node->spec_edgelen_sum);

  u_vec[0].spec_edgelen_sum = 0;
  u_vec[0].score_multi = node->coal_logl + spec_logl;
  u_vec[0].score_single = node->coal_logl + spec_logl;
  u_vec[0].coal_multi_logl = node->coal_logl;
  u_vec[0].species_count = 1;
  u_vec[0].filled = 1;

  if (!node->left) return;

  const DPVector* v_vec = node->left->vector.data();
  const DPVector* w_vec = node->right->vector.data();

  if (node->spec_edge_count < 0) fatal("Negative speciation edge count");

  int u_edge_count = 0;
  double u_edgelen_sum = 0;

  /* are edges (u,v) and (u,w) longer than the minimum branch length? */
  if (node->left->length > minbr) {
    u_edge_count++;
    u_edgelen_sum += node->left->length;
  }
  if (node->right->length > minbr) {
    u_edge_count++;
    u_edgelen_sum += node->right->length;
  }

  for (int j = 0; j <= node->left->edge_count; ++j) {
    for (int k = 0; k <= node->right->edge_count; ++k) {
      if (!v_vec[j].filled || !w_vec[k].filled) continue;

      const int i = j + k + u_edge_count;

      const unsigned int species_count = v_vec[j].species_count + w_vec[k].species_count;

      /* multi-rate coalescent log-likelihood */
      const double coal_multi_logl = v_vec[j].coal_multi_logl + w_vec[k].coal_multi_logl;

      /* coalescent edge count and length sum of subtree u */
      const double u_spec_edgelen_sum =
          v_vec[j].spec_edgelen_sum + w_vec[k].spec_edgelen_sum + u_edgelen_sum;
      const int coal_edge_count = node->edge_count - i;
      const double coal_edgelen_sum = node->edgelen_sum - u_spec_edgelen_sum;

      /* single-rate coalescent log-likelihood */
      const double coal_single_logl = loglikelihood(coal_edge_count, coal_edgelen_sum);

      /* total speciation log-likelihood */
      const double spec_edgelen_sum = node->spec_edgelen_sum + u_edgelen_sum +
                                      v_vec[j].spec_edgelen_sum + w_vec[k].spec_edgelen_sum;
      const int spec_edge_count = node->spec_edge_count + i;
      if (species_count == 0) fatal("Invalid species count in DP table");
      spec_logl = loglikelihood(spec_edge_count, spec_edgelen_sum);

      const double score_multi = coal_multi_logl + spec_logl;
      const double score_single = coal_single_logl + spec_logl;
      double score = score_multi;
      double best_score = u_vec[i].score_multi;

      if (method == PTP_METHOD_SINGLE) {
        score = score_single;
        best_score = u_vec[i].score_single;
      }

      if (!u_vec[i].filled || score > best_score) {
        u_vec[i].score_multi = score_multi;
        u_vec[i].score_single = score_single;
        u_vec[i].spec_edgelen_sum = u_spec_edgelen_sum;
        u_vec[i].coal_multi_logl = coal_multi_logl;
        u_vec[i].vec_left = j;
        u_vec[i].vec_right = k;
        u_vec[i].species_count = species_count;
        u_vec[i].filled = 1;
      }
    }
  }
}

void dp_ptp(RNode* tree, long method, const Options& opt)
{
  unsigned int species_iter = 0;
  unsigned int coal_param_count = 0;
  double max = 0;
  double pvalue = -1;

  dp_recurse(tree, method, opt.minbr);

  const int best_index = best_root_entry(tree, method, &max);
  const DPVector* vec = tree->vector.data();

  if (!opt.quiet) r_printf("Score Null Model: %.6f\n", tree->coal_logl);

  /* number of coalescent rate parameters along the best path */
  multi_getcoalparamscount(tree, best_index, &coal_param_count, opt.minbr);
  (void)vec;

  /* likelihood ratio test */
  const unsigned int df = (method == PTP_METHOD_SINGLE) ? 1 : coal_param_count;
  const int lrt_pass = lrt(tree->coal_logl, max, df, &pvalue, opt.pvalue);

  if (lrt_pass) {
    bool warning_minbr = false;
    backtrack(tree, best_index, &warning_minbr, &species_iter, opt.minbr);
  } else {
    species_iter = 1; /* null model is preferred */
  }

  if (!opt.quiet) r_printf("Number of delimited species: %d\n", species_iter);
}

void dp_init(RNode* tree)
{
  if (tree->left) dp_init(tree->left);
  if (tree->right) dp_init(tree->right);

  if (tree->edge_count < 0) fatal("Negative edge count");
  tree->vector.assign((size_t)(tree->edge_count + 1), DPVector());
  tree->coal_logl = loglikelihood(tree->edge_count, tree->edgelen_sum);
}

void dp_free(RNode* tree)
{
  if (tree->left) dp_free(tree->left);
  if (tree->right) dp_free(tree->right);
  std::vector<DPVector>().swap(tree->vector);
}

/*
 * spec_edge_count / spec_edgelen_sum of each node: count / sum of the direct
 * child edges (longer than minbr) of all nodes on the path to the root,
 * excluding the node itself.
 */
void dp_set_pernode_spec_edges(RNode* node, double minbr)
{
  if (!node) return;

  node->spec_edge_count = 0;
  node->spec_edgelen_sum = 0;

  if (node->parent) {
    node->spec_edge_count = node->parent->spec_edge_count;
    node->spec_edgelen_sum = node->parent->spec_edgelen_sum;

    double len = node->parent->left->length;
    if (len > minbr) {
      node->spec_edge_count++;
      node->spec_edgelen_sum += len;
    }
    len = node->parent->right->length;
    if (len > minbr) {
      node->spec_edge_count++;
      node->spec_edgelen_sum += len;
    }
  }

  dp_set_pernode_spec_edges(node->left, minbr);
  dp_set_pernode_spec_edges(node->right, minbr);
}

/* Re-derive best logl, p-value and LRT outcome from the filled DP table. */
void dp_get_stats(RNode* tree, long method, const Options& opt, double* best_logl_out,
                  double* pvalue_out, int* lrt_pass_out, unsigned int* n_species_out)
{
  double max = 0;
  const int best_index = best_root_entry(tree, method, &max);

  unsigned int coal_param_count = 0;
  multi_getcoalparamscount(tree, best_index, &coal_param_count, opt.minbr);
  const unsigned int df = (method == PTP_METHOD_SINGLE) ? 1 : coal_param_count;

  double pv = -1;
  const int lrt_pass = lrt(tree->coal_logl, max, df, &pv, opt.pvalue);

  *best_logl_out = max;
  *pvalue_out = pv;
  *lrt_pass_out = lrt_pass;
  *n_species_out = tree->vector[best_index].species_count;
}

} // namespace mptp
} // namespace delimtools
