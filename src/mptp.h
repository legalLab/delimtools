/*
 * mptp.h -- mPTP (multi-rate Poisson Tree Processes), C++ port.
 *
 *   Copyright (C) 2015-2017 Tomas Flouri, Sarah Lutteropp (original C code)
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
 *
 * Kapli P, Lutteropp S, Zhang J, Kobert K, Pavlidis P, Stamatakis A,
 * Flouri T (2017) Bioinformatics 33:1630.
 *
 * Ported: Newick parsing (rooted and unrooted, replacing the flex/bison
 * scanners/parsers with an equivalent hand-written one), rooting and
 * outgroup cropping, the ML dynamic programme with likelihood-ratio test,
 * and the MCMC sampler with multiple runs.  SVG/ASCII/Newick output and the
 * command line front end of the original are not included.
 */
#ifndef DELIMTOOLS_MPTP_H
#define DELIMTOOLS_MPTP_H

#include <deque>
#include <memory>
#include <string>
#include <vector>

namespace delimtools {
namespace mptp {

constexpr int EVENT_SPECIATION = 0;
constexpr int EVENT_COALESCENT = 1;
constexpr long PTP_METHOD_SINGLE = 0;
constexpr long PTP_METHOD_MULTI = 1;

/* run-time options (the opt_* globals of the original) */
struct Options {
  int quiet = 0;
  long method = PTP_METHOD_MULTI;
  double minbr = 0.0001;
  double pvalue = 0.001;
  long seed = 0;
  int crop = 0;
  bool has_outgroup = false;
  std::string outgroup;
  long mcmc_steps = 0;
  long mcmc_sample = 0;
  long mcmc_burnin = 0;
  long mcmc_runs = 1;
  double mcmc_credible = 0.95;
  long mcmc_startnull = 0;
  long mcmc_startrandom = 0;
  long mcmc_startml = 0;
  unsigned short global_xsubi[3] = {0, 0, 0}; /* global 48-bit PRNG state */
};

struct DPVector {
  double spec_edgelen_sum = 0;  /* sum of speciation edge lengths of subtree */
  double coal_multi_logl = 0;   /* coalescent logl of subtree, multi rate */
  double score_multi = 0;       /* best multi-rate logl for subtree */
  double score_single = 0;      /* best single-rate logl for subtree */
  int vec_left = -1;            /* back-tracking information */
  int vec_right = -1;
  unsigned int species_count = 0;
  int filled = 0;
};

/* rooted binary tree node */
struct RNode {
  std::string label; /* empty = no label */
  double length = 0;
  RNode* left = nullptr;
  RNode* right = nullptr;
  RNode* parent = nullptr;
  int leaves = 0;

  /* edges in the subtree longer than minbr, and their total length */
  int edge_count = 0;
  double edgelen_sum = 0;
  double coal_logl = 0;

  /* speciation edges above the node, if it starts a coalescent */
  int spec_edge_count = 0;
  double spec_edgelen_sum = 0;

  int event = EVENT_SPECIATION;

  /* MCMC bookkeeping */
  long mcmc_slot = 0;
  long speciation_start = 0;
  long speciation_count = 0;
  double aic_weight_start = 0;
  double aic_support = 0;
  double support = 0;

  std::vector<DPVector> vector; /* dynamic programming table */
  int max_species_count = 0;
  int mark = 0;
};

/* A rooted tree owning its nodes. */
class RTree {
public:
  RNode* root = nullptr;
  RNode* new_node()
  {
    pool_.emplace_back();
    return &pool_.back();
  }
  /* deep copy (all per-node fields, except the DP table) */
  std::unique_ptr<RTree> clone() const;

private:
  std::deque<RNode> pool_;
};

/* unrooted tree node: inner nodes are rings of three records */
struct UNode {
  std::string label;
  double length = 0;
  int height = 0;
  UNode* next = nullptr;
  UNode* back = nullptr;
  int mark = 0;
};

class UTree {
public:
  UNode* root = nullptr;
  unsigned int tip_count = 0;
  UNode* new_node()
  {
    pool_.emplace_back();
    return &pool_.back();
  }

private:
  std::deque<UNode> pool_;
};

/* ---- errors ---- */
[[noreturn]] void fatal(const char* format, ...);

/* ---- random numbers (erand48/nrand48 emulation) ---- */
void random_init(unsigned short* rstate, long seedval);
double mptp_erand48(unsigned short* rstate);
long mptp_nrand48(unsigned short* rstate);

/* ---- trees (mptp_tree.cpp) ---- */
std::unique_ptr<RTree> rtree_parse_newick(const char* filename, double minbr);
std::unique_ptr<UTree> utree_parse_newick(const char* filename);

int rtree_query_tipnodes(RNode* root, std::vector<RNode*>& node_list);
int rtree_query_innernodes(RNode* root, std::vector<RNode*>& node_list);
void rtree_reset_info(RNode* root, double minbr);
void rtree_check_unique_tips(RNode* root);
RNode* get_outgroup_lca(RNode* root, const std::string& outgroup);
RNode* rtree_crop(RTree& tree, RNode* crop_root, double minbr);

void utree_check_unique_tips(UNode* root);
UNode* utree_longest_branchtip(UNode* node, unsigned int tip_count);
UNode* utree_outgroup_lca(UNode* root, unsigned int tip_count, const std::string& outgroup);
std::unique_ptr<RTree> utree_convert_rtree(UNode* outgroup, double minbr);
std::unique_ptr<RTree> utree_crop(UNode* lca, double minbr);

/* ---- likelihood and ML delimitation (mptp_dp.cpp) ---- */
double loglikelihood(long edge_count, double edgelen_sum);
int lrt(double nullmodel_logl, double ptp_logl, unsigned int df, double* pvalue,
        double pvalue_threshold);
double aic(double logl, long k, long n);

void dp_init(RNode* tree);
void dp_free(RNode* tree);
void dp_set_pernode_spec_edges(RNode* node, double minbr);
void dp_recurse(RNode* node, long method, double minbr);
void dp_ptp(RNode* tree, long method, const Options& opt);
void dp_get_stats(RNode* tree, long method, const Options& opt, double* best_logl_out,
                  double* pvalue_out, int* lrt_pass_out, unsigned int* n_species_out);

/* ---- MCMC (mptp_mcmc.cpp) ---- */
void multirun(RTree& tree, long method, Options& opt);

} // namespace mptp
} // namespace delimtools

#endif
