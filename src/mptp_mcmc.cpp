/*
 * mptp_mcmc.cpp -- mPTP MCMC sampling of delimitations.
 * C++ port of aic.c, random.c and multirun.c of mPTP.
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

#include <array>
#include <cmath>
#include <cstdlib>
#include <cstring>

namespace delimtools {
namespace mptp {

namespace {

/* ===================================================== random delimitation */

struct RandomSelect {
  long min_species;
  long max_species;
  long species_count;
  unsigned short* rstate;

  /* returns 1 to descend into the node, 0 to make it a coalescent root */
  int operator()(RNode* node)
  {
    if (!node->edge_count) return 0;

    if (min_species + 1 > species_count) { /* we must select the node */
      node->event = EVENT_COALESCENT;
      max_species = max_species - node->max_species_count + 1;
      return 0;
    }

    if (max_species - node->max_species_count + 1 < species_count) { /* must NOT select */
      node->event = EVENT_SPECIATION;
      min_species = min_species + 1;
      return 1;
    }

    /* otherwise throw a coin */
    if (mptp_erand48(rstate) >= 0.5) {
      node->event = EVENT_SPECIATION;
      min_species = min_species + 1;
      return 1;
    }
    node->event = EVENT_COALESCENT;
    max_species = max_species - node->max_species_count + 1;
    return 0;
  }
};

/* random preorder traversal collecting the nodes where cb returns 0 */
void rtree_traverse_recursive(RNode* node, RandomSelect& cb, std::vector<RNode*>& out)
{
  if (!node->left) {
    if (!cb(node)) out.push_back(node);
    return;
  }
  if (!cb(node)) {
    out.push_back(node);
    return;
  }
  if (mptp_erand48(cb.rstate) >= 0.5) {
    rtree_traverse_recursive(node->left, cb, out);
    rtree_traverse_recursive(node->right, cb, out);
  } else {
    rtree_traverse_recursive(node->right, cb, out);
    rtree_traverse_recursive(node->left, cb, out);
  }
}

double random_delimitation(RNode* root, long method, long* delimited_species,
                           long* coal_edge_count, double* coal_edgelen_sum,
                           long* spec_edge_count, double* spec_edgelen_sum,
                           double* coal_score, unsigned short* rstate)
{
  int edge_count = 0;
  double logl = 0;
  double edgelen_sum = 0;

  RandomSelect cb;
  cb.min_species = 1;
  cb.max_species = root->max_species_count;
  cb.rstate = rstate;

  const long rand_long = mptp_nrand48(rstate);
  if (!root->max_species_count) cb.species_count = (rand_long % root->leaves) + 1;
  else cb.species_count = (rand_long % root->max_species_count) + 1;

  std::vector<RNode*> inner_node_list;
  if (root->left) rtree_traverse_recursive(root, cb, inner_node_list);
  const long count = root->left ? (long)inner_node_list.size() : -1;

  for (long i = 0; i < count; ++i) {
    logl += inner_node_list[i]->coal_logl;
    edge_count += inner_node_list[i]->edge_count;
    edgelen_sum += inner_node_list[i]->edgelen_sum;
  }
  *coal_score = logl;

  /* single-rate PTP log-likelihood differs */
  if (method == PTP_METHOD_SINGLE) logl = loglikelihood(edge_count, edgelen_sum);

  /* speciation part */
  logl += loglikelihood(root->edge_count - edge_count, root->edgelen_sum - edgelen_sum);

  if (count > cb.species_count) fatal("Random delimitation exceeded the species count");
  if (count < cb.species_count) cb.species_count = count; /* fixes mPTP issue #82 */

  *delimited_species = cb.species_count;
  *coal_edge_count = edge_count;
  *coal_edgelen_sum = edgelen_sum;
  *spec_edge_count = root->edge_count - edge_count;
  *spec_edgelen_sum = root->edgelen_sum - edgelen_sum;
  return logl;
}

/* ===================================================== AIC-weighted MCMC */

struct Density {
  double logl;
  long species_count;
};

int cb_desc(const void* va, const void* vb)
{
  const Density* a = static_cast<const Density*>(va);
  const Density* b = static_cast<const Density*>(vb);
  if (a->logl - b->logl < 0) return 1;
  if (a->logl - b->logl > 0) return -1;
  return 0;
}

double aic_weight_nominator(double aic_score) { return std::exp(-0.5 * aic_score); }

class AicMcmc {
public:
  AicMcmc(const Options& opt) : opt_(opt) {}

  void run(RNode* tree, long method, unsigned short* rstate, double* mcmc_min_logl,
           double* mcmc_max_logl);

private:
  void init(RNode* root)
  {
    crnodes_.assign((size_t)root->leaves, nullptr);
    snodes_.assign((size_t)root->leaves, nullptr);
    crnodes_count_ = 0;
    snodes_count_ = 0;
    accept_count_ = 0;
    densities_.assign((size_t)root->leaves + 1, Density{0, 0});
    for (long i = 0; i < root->leaves + 1; ++i) densities_[i].species_count = i;
  }

  static void init_null(RNode* root)
  {
    std::vector<RNode*> inner;
    rtree_query_innernodes(root, inner);
    for (int i = 0; i < root->leaves - 1; ++i) inner[i]->event = EVENT_COALESCENT;
  }

  void stats_init(RNode* root) const
  {
    std::vector<RNode*> inner;
    rtree_query_innernodes(root, inner);
    for (int i = 0; i < root->leaves - 1; ++i) {
      if (inner[i]->event == EVENT_COALESCENT) {
        inner[i]->speciation_start = -1;
        inner[i]->aic_weight_start = 0;
      } else {
        inner[i]->speciation_start = opt_.mcmc_burnin - 1;
        inner[i]->aic_weight_start = 0;
      }
      inner[i]->speciation_count = 0;
    }
  }

  void hpd(long n) const
  {
    double densities_sum = 0, acc_sum = 0;
    std::vector<long> indices((size_t)(n + 2), 0);

    for (long i = 1; i <= n; ++i) densities_sum += densities_[i].logl;

    long max = 0, min = n + 1;
    for (long i = 1; i <= n; ++i) {
      acc_sum += densities_[i].logl;
      indices[densities_[i].species_count] = 1;
      if (densities_[i].species_count < min) min = densities_[i].species_count;
      if (densities_[i].species_count > max) max = densities_[i].species_count;
      if (acc_sum / densities_sum >= opt_.mcmc_credible) break;
    }

    if (!opt_.quiet) r_printf("HPD ");
    for (long i = 1; i <= n + 1; ++i) {
      if (indices[i] == 1 && indices[i - 1] == 0)
        if (!opt_.quiet) r_printf("(%ld,", i);
      if (indices[i] == 0 && indices[i - 1] == 1)
        if (!opt_.quiet) r_printf("%ld) ", i - 1);
    }
    if (!opt_.quiet) r_printf("\n");
  }

  void finalize(RNode* root, double mcmc_min_logl, double mcmc_max_logl,
                double aic_weight_prefix_sum)
  {
    if (!opt_.quiet) {
      r_printf("Minimum log-likelihood observed in mcmc run: %f\n", mcmc_min_logl);
      r_printf("Maximum log-likelihood observed in mcmc run: %f\n", mcmc_max_logl);
    }

    /* support values of all inner nodes */
    std::vector<RNode*> inner;
    rtree_query_innernodes(root, inner);
    for (long i = 0; i < root->leaves - 1; ++i) {
      RNode* nd = inner[i];
      if (nd->speciation_start != -1) {
        nd->speciation_count = nd->speciation_count + opt_.mcmc_steps - nd->speciation_start;
        nd->aic_support += aic_weight_prefix_sum - nd->aic_weight_start;
      }
      nd->aic_support /= aic_weight_prefix_sum;
      nd->support = nd->aic_support;
    }

    /* highest posterior density of the number of species */
    std::qsort(densities_.data() + 1, (size_t)(root->leaves), sizeof(Density), cb_desc);
    hpd(root->leaves);
  }

  void add_cr(RNode* node)
  {
    node->mcmc_slot = crnodes_count_;
    crnodes_[crnodes_count_++] = node;
  }
  void add_s(RNode* node)
  {
    node->mcmc_slot = snodes_count_;
    snodes_[snodes_count_++] = node;
  }

  /* ML starting delimitation (also collects coalescent roots / speciation nodes) */
  void backtrack(RNode* node, long index, bool* warning_minbr)
  {
    const DPVector* vec = node->vector.data();
    node->mcmc_slot = -1;

    if ((vec[index].vec_left != -1) && (vec[index].vec_right != -1)) {
      node->event = EVENT_SPECIATION;
      if (node->length <= opt_.minbr && node->parent) *warning_minbr = true;
      backtrack(node->left, vec[index].vec_left, warning_minbr);
      backtrack(node->right, vec[index].vec_right, warning_minbr);
      /* speciation node whose two children are coalescent roots */
      if ((node->left->event == EVENT_COALESCENT) && (node->right->event == EVENT_COALESCENT) &&
          (node->edge_count))
        add_s(node);
    } else {
      node->event = EVENT_COALESCENT;
      if (node->edge_count) add_cr(node); /* coalescent root, unless a tip */
    }
  }

  void backtrack_random(RNode* node, bool* warning_minbr)
  {
    node->mcmc_slot = -1;
    if (node->event == EVENT_SPECIATION) {
      if (node->length <= opt_.minbr && node->parent) *warning_minbr = true;
      backtrack_random(node->left, warning_minbr);
      backtrack_random(node->right, warning_minbr);
      if ((node->left->event == EVENT_COALESCENT) && (node->right->event == EVENT_COALESCENT) &&
          (node->edge_count))
        add_s(node);
    } else {
      node->event = EVENT_COALESCENT;
      if (node->edge_count) add_cr(node);
    }
  }

  /* coalescent root r -> speciation node with two coalescent-root children */
  void speciate(long r)
  {
    RNode* node = crnodes_[r];

    if (r != (crnodes_count_ - 1)) {
      crnodes_[r] = crnodes_[crnodes_count_ - 1];
      crnodes_[r]->mcmc_slot = r;
    }
    --crnodes_count_;

    /* the parent leaves snodes if both its children were coalescent roots */
    if (node->parent && node->parent->left->event == EVENT_COALESCENT &&
        node->parent->right->event == EVENT_COALESCENT) {
      if (node->parent->mcmc_slot == -1 || !node->edge_count)
        fatal("Inconsistent MCMC state (speciate)");
      if (node->parent->mcmc_slot != snodes_count_ - 1) {
        snodes_[snodes_count_ - 1]->mcmc_slot = node->parent->mcmc_slot;
        snodes_[node->parent->mcmc_slot] = snodes_[snodes_count_ - 1];
      }
      node->parent->mcmc_slot = -1;
      --snodes_count_;
    }

    add_s(node);
    node->event = EVENT_SPECIATION;

    if (node->left->edge_count) {
      crnodes_[crnodes_count_] = node->left;
      node->left->mcmc_slot = crnodes_count_++;
    }
    if (node->right->edge_count) {
      crnodes_[crnodes_count_] = node->right;
      node->right->mcmc_slot = crnodes_count_++;
    }
  }

  void remove_cr(RNode* child)
  {
    if (child->mcmc_slot != crnodes_count_ - 1) {
      crnodes_[crnodes_count_ - 1]->mcmc_slot = child->mcmc_slot;
      crnodes_[child->mcmc_slot] = crnodes_[crnodes_count_ - 1];
    }
    child->mcmc_slot = -1;
    crnodes_count_--;
  }

  /* speciation node r -> coalescent root */
  void coalesce(long r)
  {
    RNode* node = snodes_[r];

    if (r != (snodes_count_ - 1)) {
      snodes_[r] = snodes_[snodes_count_ - 1];
      snodes_[r]->mcmc_slot = r;
    }
    --snodes_count_;

    add_cr(node);
    node->event = EVENT_COALESCENT;

    if (node->left->edge_count) remove_cr(node->left);
    if (node->right->edge_count) remove_cr(node->right);

    /* the parent may now have two coalescent-root children */
    if (node->parent && node->parent->left->event == EVENT_COALESCENT &&
        node->parent->right->event == EVENT_COALESCENT) {
      if (node->parent->mcmc_slot != -1) fatal("Inconsistent MCMC state (coalesce)");
      node->parent->mcmc_slot = snodes_count_;
      snodes_[snodes_count_++] = node->parent;
    }
  }

  const Options& opt_;
  std::vector<RNode*> crnodes_;
  std::vector<RNode*> snodes_;
  long crnodes_count_ = 0;
  long snodes_count_ = 0;
  long accept_count_ = 0;
  long species_count_ = 0;
  std::vector<Density> densities_;
};

void AicMcmc::run(RNode* tree, long method, unsigned short* rstate, double* mcmc_min_logl,
                  double* mcmc_max_logl)
{
  long best_index = 0;
  double max = 0;
  double logl = 0;
  double aic_weight_prefix_sum = 0.0;

  *mcmc_max_logl = 0;
  *mcmc_min_logl = 0;

  /* all branch lengths <= minbr: the delimitation is the null model */
  if (!tree->edge_count) {
    tree->support = 1;
    tree->aic_support = 1;
    tree->event = EVENT_COALESCENT;
    return;
  }

  init(tree);
  dp_recurse(tree, method, opt_.minbr);

  /* best entry of the root DP table (maximum likelihood) */
  const DPVector* vec = tree->vector.data();
  if (method == PTP_METHOD_MULTI) {
    max = vec[0].score_multi;
    for (long i = 1; i < tree->edge_count; i++)
      if (max < vec[i].score_multi && vec[i].filled) {
        max = vec[i].score_multi;
        best_index = i;
      }
  } else {
    max = vec[0].score_single;
    for (long i = 1; i < tree->edge_count; i++)
      if (max < vec[i].score_single && vec[i].filled) {
        max = vec[i].score_single;
        best_index = i;
      }
  }
  species_count_ = vec[best_index].species_count;

  const double max_logl_aic =
      (method == PTP_METHOD_MULTI) ? vec[best_index].score_multi : vec[best_index].score_single;
  const double max_aic = aic(max_logl_aic, species_count_, tree->leaves + 2);

  long coal_edge_count = 0;
  long spec_edge_count = 0;
  double spec_edgelen_sum = 0;
  double coal_edgelen_sum = 0;
  double coal_score = 0;

  if (opt_.mcmc_startnull && opt_.mcmc_startrandom) {
    fatal("Cannot specify --mcmc_startnull and --mcmc_startrandom together");
  } else if (opt_.mcmc_startnull) {
    tree->event = EVENT_COALESCENT;
    crnodes_[crnodes_count_++] = tree;
    logl = tree->coal_logl;
    best_index = 0;
    species_count_ = 1;
    coal_edge_count = tree->edge_count;
    spec_edge_count = 0;
    spec_edgelen_sum = 0;
    coal_edgelen_sum = tree->edgelen_sum;
    coal_score = tree->coal_logl;
    init_null(tree); /* all nodes coalescent */
  } else if (opt_.mcmc_startrandom) {
    bool warning_minbr = false;
    logl = random_delimitation(tree, opt_.method, &species_count_, &coal_edge_count,
                               &coal_edgelen_sum, &spec_edge_count, &spec_edgelen_sum,
                               &coal_score, rstate);
    backtrack_random(tree, &warning_minbr);
  } else {
    bool warning_minbr = false;
    backtrack(tree, best_index, &warning_minbr);
    logl = (method == PTP_METHOD_MULTI) ? vec[best_index].score_multi
                                        : vec[best_index].score_single;
  }

  if (!opt_.mcmc_startnull && !opt_.mcmc_startrandom) {
    if (method == PTP_METHOD_SINGLE) {
      coal_edge_count = tree->edge_count - best_index;
      spec_edge_count = best_index;
      spec_edgelen_sum = tree->vector[best_index].spec_edgelen_sum;
      coal_edgelen_sum = tree->edgelen_sum - spec_edgelen_sum;
    } else {
      spec_edge_count = best_index;
      spec_edgelen_sum = tree->vector[best_index].spec_edgelen_sum;
      coal_score = tree->vector[best_index].score_multi -
                   loglikelihood(spec_edge_count, spec_edgelen_sum);
    }
  }

  *mcmc_max_logl = logl;
  *mcmc_min_logl = logl;

  if (opt_.mcmc_burnin == 1)
    densities_[species_count_].logl += -aic(logl, species_count_, tree->leaves + 2);

  if (opt_.mcmc_sample == 1)
    if (!opt_.quiet) r_printf("1 Log-L: %f\n", logl);

  stats_init(tree);

  for (long i = 1; i < opt_.mcmc_steps; ++i) {
    /* coin: coalescent root -> speciation, or the other way round */
    double rand_double = mptp_erand48(rstate);
    const int speciation = (rand_double >= 0.5) ? 1 : 0;

    if ((speciation && crnodes_count_) || (snodes_count_ == 0)) {
      /* select a coalescent root and split it into two */
      const long rand_long = mptp_nrand48(rstate);
      const long r = rand_long % crnodes_count_;
      RNode* node = crnodes_[r];

      const double old_crnodes_count = crnodes_count_; /* Hastings ratio */
      speciate(r);
      const double new_snodes_count = snodes_count_;

      /* move the two child edges from the coalescent to the speciation process */
      unsigned int edge_count_diff = 0;
      double edgelen_sum_diff = 0;
      if (node->left->length > opt_.minbr) {
        ++edge_count_diff;
        edgelen_sum_diff += node->left->length;
      }
      if (node->right->length > opt_.minbr) {
        ++edge_count_diff;
        edgelen_sum_diff += node->right->length;
      }

      if (method == PTP_METHOD_SINGLE) {
        coal_edgelen_sum -= edgelen_sum_diff;
        coal_edge_count -= edge_count_diff;
      }
      spec_edgelen_sum += edgelen_sum_diff;
      spec_edge_count += edge_count_diff;

      double new_logl;
      if (spec_edge_count == 0 || (method == PTP_METHOD_SINGLE && coal_edge_count == 0)) {
        new_logl = tree->coal_logl;
      } else {
        if (method == PTP_METHOD_SINGLE)
          new_logl = loglikelihood(coal_edge_count, coal_edgelen_sum) +
                     loglikelihood(spec_edge_count, spec_edgelen_sum);
        else
          new_logl = coal_score - node->coal_logl + node->left->coal_logl +
                     node->right->coal_logl + loglikelihood(spec_edge_count, spec_edgelen_sum);
      }

      if (new_logl > *mcmc_max_logl) *mcmc_max_logl = new_logl;
      if (i + 1 < opt_.mcmc_burnin) *mcmc_min_logl = *mcmc_max_logl;
      else if (new_logl < *mcmc_min_logl) *mcmc_min_logl = new_logl;

      const double aic_new_logl = -aic(new_logl, species_count_ + 1, tree->leaves + 2);
      const double aic_logl = -aic(logl, species_count_, tree->leaves + 2);

      const double a = std::exp(aic_new_logl - aic_logl) * (old_crnodes_count / new_snodes_count);

      if (i + 1 >= opt_.mcmc_burnin) densities_[species_count_ + 1].logl += aic_new_logl;

      rand_double = mptp_erand48(rstate);
      if (rand_double <= a) { /* accept */
        if ((i + 1) % opt_.mcmc_sample == 0)
          if (!opt_.quiet) r_printf("%ld Log-L: %f\n", i + 1, new_logl);

        if (i + 1 >= opt_.mcmc_burnin) {
          node->speciation_start = i;
          aic_weight_prefix_sum += aic_weight_nominator(-aic_new_logl / max_aic);
          node->aic_weight_start = aic_weight_prefix_sum;
        } else {
          node->speciation_start = opt_.mcmc_burnin;
        }

        accept_count_++;
        species_count_++;
        logl = new_logl;
        if (method == PTP_METHOD_MULTI)
          coal_score = coal_score - node->coal_logl + node->left->coal_logl + node->right->coal_logl;
        continue;
      }

      /* reject */
      if ((i + 1) % opt_.mcmc_sample == 0)
        if (!opt_.quiet) r_printf("%ld Log-L: %f\n", i + 1, new_logl);

      if (i + 1 >= opt_.mcmc_burnin) node->speciation_count++;

      if (method == PTP_METHOD_SINGLE) {
        coal_edgelen_sum += edgelen_sum_diff;
        coal_edge_count += edge_count_diff;
      }
      spec_edgelen_sum -= edgelen_sum_diff;
      spec_edge_count -= edge_count_diff;
      coalesce(node->mcmc_slot);
    } else {
      /* select a speciation node and turn it into a coalescent root */
      const long rand_long = mptp_nrand48(rstate);
      const long r = rand_long % snodes_count_;
      RNode* node = snodes_[r];

      const double old_snodes_count = snodes_count_;
      coalesce(r);
      const double new_crnodes_count = crnodes_count_;

      int edge_count_diff = 0;
      double edgelen_sum_diff = 0;
      if (node->left->length > opt_.minbr) {
        ++edge_count_diff;
        edgelen_sum_diff += node->left->length;
      }
      if (node->right->length > opt_.minbr) {
        ++edge_count_diff;
        edgelen_sum_diff += node->right->length;
      }
      if (method == PTP_METHOD_SINGLE) {
        coal_edgelen_sum += edgelen_sum_diff;
        coal_edge_count += edge_count_diff;
      }
      spec_edgelen_sum -= edgelen_sum_diff;
      spec_edge_count -= edge_count_diff;

      double new_logl;
      if (spec_edge_count == 0 || (method == PTP_METHOD_SINGLE && coal_edge_count == 0)) {
        new_logl = tree->coal_logl;
      } else {
        if (method == PTP_METHOD_SINGLE)
          new_logl = loglikelihood(coal_edge_count, coal_edgelen_sum) +
                     loglikelihood(spec_edge_count, spec_edgelen_sum);
        else
          new_logl = coal_score - node->left->coal_logl - node->right->coal_logl +
                     node->coal_logl + loglikelihood(spec_edge_count, spec_edgelen_sum);
      }

      if (new_logl > *mcmc_max_logl) *mcmc_max_logl = new_logl;
      if (i + 1 < opt_.mcmc_burnin) *mcmc_min_logl = *mcmc_max_logl;
      else if (new_logl < *mcmc_min_logl) *mcmc_min_logl = new_logl;

      const double aic_new_logl = -aic(new_logl, species_count_ - 1, tree->leaves + 2);
      const double aic_logl = -aic(logl, species_count_, tree->leaves + 2);

      const double a = std::exp(aic_new_logl - aic_logl) * (old_snodes_count / new_crnodes_count);

      if (i + 1 >= opt_.mcmc_burnin) densities_[species_count_ - 1].logl += aic_new_logl;

      rand_double = mptp_erand48(rstate);
      if (rand_double <= a) { /* accept */
        if ((i + 1) % opt_.mcmc_sample == 0)
          if (!opt_.quiet) r_printf("%ld Log-L: %f\n", i + 1, new_logl);

        if (i + 1 >= opt_.mcmc_burnin) {
          node->speciation_count = node->speciation_count + i - node->speciation_start;
          aic_weight_prefix_sum += aic_weight_nominator(-aic_new_logl / max_aic);
          node->aic_support += aic_weight_prefix_sum - node->aic_weight_start;
        }
        node->speciation_start = -1;

        accept_count_++;
        species_count_--;
        logl = new_logl;
        if (method == PTP_METHOD_MULTI)
          coal_score = coal_score - node->left->coal_logl - node->right->coal_logl + node->coal_logl;
        continue;
      }

      /* reject */
      if ((i + 1) % opt_.mcmc_sample == 0)
        if (!opt_.quiet) r_printf("%ld Log-L: %f\n", i + 1, new_logl);
      if (method == PTP_METHOD_SINGLE) {
        coal_edgelen_sum -= edgelen_sum_diff;
        coal_edge_count -= edge_count_diff;
      }
      spec_edgelen_sum += edgelen_sum_diff;
      spec_edge_count += edge_count_diff;
      speciate(node->mcmc_slot);
      if (i + 1 >= opt_.mcmc_burnin) node->speciation_count--;
    }
  }

  finalize(tree, *mcmc_min_logl, *mcmc_max_logl, aic_weight_prefix_sum);
}

/* ===================================================== multiple runs */

constexpr int MPTP_INNER_CROOT = 1;
constexpr int MPTP_TIP_CROOT = 2;

/* average support value of the ML delimitation */
double asv(const std::vector<int>& mlcroots, const std::vector<double>& support, int count)
{
  double sum = 0;
  int croots_count = 0;
  for (int i = 0; i < count; ++i) {
    if (mlcroots[i] == MPTP_INNER_CROOT) {
      sum += (1 - support[i]);
      croots_count++;
    } else if (mlcroots[i] == MPTP_TIP_CROOT) {
      sum += support[i];
      croots_count++;
    }
  }
  return sum / croots_count;
}

void extract_croots_recursive(const RNode* node, std::vector<int>& out)
{
  if (!node->edge_count) return;

  int v = 0;
  if (node->parent) {
    if (node->event == EVENT_COALESCENT && node->parent->event == EVENT_SPECIATION)
      v = MPTP_INNER_CROOT;
    else if ((node->event == EVENT_SPECIATION) &&
             (node->left->edge_count == 0 || node->right->edge_count == 0))
      v = MPTP_TIP_CROOT;
  } else if (node->event == EVENT_COALESCENT) {
    v = MPTP_INNER_CROOT;
  }
  out.push_back(v);

  extract_croots_recursive(node->left, out);
  extract_croots_recursive(node->right, out);
}

/* preorder coalescent-root codes; returns the number of nonzero codes, -1 if no edge */
int extract_croots(const RNode* root, std::vector<int>& out)
{
  out.clear();
  if (!root->edge_count) return -1;
  extract_croots_recursive(root, out);
  int count = 0;
  for (int v : out)
    if (v) ++count;
  return count;
}

void extract_support_recursive(const RNode* node, std::vector<double>& out)
{
  if (!node->edge_count) return;
  out.push_back(node->support);
  extract_support_recursive(node->left, out);
  extract_support_recursive(node->right, out);
}

int extract_support(const RNode* root, std::vector<double>& out)
{
  out.clear();
  if (!root->edge_count) return -1;
  extract_support_recursive(root, out);
  return (int)out.size();
}

} // namespace

void multirun(RTree& tree, long method, Options& opt)
{
  RNode* root = tree.root;
  const long runs = opt.mcmc_runs;

  /* one independent tree per run (run 0 uses the caller's tree) */
  std::vector<std::unique_ptr<RTree>> clones;
  std::vector<RNode*> trees((size_t)runs, nullptr);
  if (runs > 0) trees[0] = root;
  for (long i = 1; i < runs; ++i) {
    clones.push_back(tree.clone());
    trees[i] = clones.back()->root;
  }
  std::unique_ptr<RTree> mltree = tree.clone();

  std::vector<double> mcmc_min_logl((size_t)runs, 0.0), mcmc_max_logl((size_t)runs, 0.0);

  /* one seed and PRNG state per run */
  std::vector<long> seeds((size_t)runs);
  for (long i = 0; i < runs; ++i) seeds[i] = mptp_nrand48(opt.global_xsubi);
  if (runs == 1) seeds[0] = opt.seed;

  std::vector<std::array<unsigned short, 3>> rstates((size_t)runs);
  for (long i = 0; i < runs; ++i) random_init(rstates[i].data(), seeds[i]);

  /* sum of the support values of each inner node across runs */
  std::vector<double> combined_val((size_t)(root->leaves - 1), 0.0);
  std::vector<RNode*> inner_node_list;

  AicMcmc mcmc(opt);
  for (long i = 0; i < runs; ++i) {
    dp_init(trees[i]);
    dp_set_pernode_spec_edges(trees[i], opt.minbr);
    mcmc.run(trees[i], method, rstates[i].data(), &mcmc_min_logl[i], &mcmc_max_logl[i]);
    dp_free(trees[i]);

    rtree_query_innernodes(trees[i], inner_node_list);
    for (long j = 0; j < trees[i]->leaves - 1; ++j) combined_val[j] += inner_node_list[j]->support;
  }

  std::vector<std::vector<double>> support((size_t)runs);
  int support_count = 0;
  for (long i = 0; i < runs; ++i) support_count = extract_support(trees[i], support[i]);
  clones.clear();

  /* ML delimitation */
  dp_init(mltree->root);
  dp_set_pernode_spec_edges(mltree->root, opt.minbr);
  dp_ptp(mltree->root, method, opt);
  std::vector<int> mlcroots;
  const int croots_count = extract_croots(mltree->root, mlcroots);

  /* croots_count 0 (n species) or -1 (one species): the ML solution is the
     null model and the average support value is not informative */
  if (croots_count != 0 && croots_count != -1) {
    for (long i = 0; i < runs; ++i)
      r_printf("ML average support based on run with seed %ld : %.17f\n", seeds[i],
              asv(mlcroots, support[i], support_count));
  }
  mltree.reset();

  /* average standard deviation of the support values among runs */
  double mean, var, stdev, avg_stdev = 0;
  for (int i = 0; i < support_count; ++i) {
    mean = var = stdev = 0;
    for (long j = 0; j < runs; ++j) mean += support[j][i];
    mean /= runs;
    for (long j = 0; j < runs; ++j) var += (mean - support[j][i]) * (mean - support[j][i]);
    var /= runs;
    stdev = std::sqrt(var);
    avg_stdev += stdev;
  }
  avg_stdev /= support_count;

  if (!opt.quiet)
    r_printf("Average standard deviation of support values among runs: %f\n", avg_stdev);

  /* combined support values written back to the caller's tree */
  for (long j = 0; j < root->leaves - 1; ++j) combined_val[j] /= runs;
  rtree_query_innernodes(root, inner_node_list);
  for (long j = 0; j < root->leaves - 1; ++j) inner_node_list[j]->support = combined_val[j];
}

} // namespace mptp
} // namespace delimtools
