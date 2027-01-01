/*
 * mptp_r.cpp -- .Call() interface to the mPTP engine.
 *
 *   rmptp_ml(tree_file, outfile, outgroup, method, minbr, pvalue, quiet,
 *            seed, crop)
 *   rmptp_mcmc(<same>, mcmc_steps, mcmc_sample, mcmc_burnin, mcmc_runs,
 *              mcmc_credible, mcmc_startnull, mcmc_startrandom, mcmc_startml)
 *
 * method: 0 = single, 1 = multi.  Results are read from the in-memory tree;
 * no files are written (`outfile` is accepted for compatibility only).
 * Progress messages that mPTP printed on stdout via printf() are reported
 * as R messages (through cli, see r_printf() in shared_r.h) unless quiet;
 * its fprintf(stdout/stderr) diagnostics are dropped, as in the original R
 * build.
 */

#include "mptp.h"
#include "shared_r.h"

#include <cstdio>
#include <memory>
#include <unordered_map>
#include <vector>

using namespace delimtools;
using namespace delimtools::mptp;

namespace {

Options make_options(SEXP outgroup_r, SEXP method_r, SEXP minbr_r, SEXP pvalue_r, SEXP quiet_r,
                     SEXP seed_r, SEXP crop_r)
{
  Options opt;
  opt.has_outgroup = !(Rf_isNull(outgroup_r) || !Rf_length(outgroup_r));
  if (opt.has_outgroup) opt.outgroup = CHAR(STRING_ELT(outgroup_r, 0));
  opt.method = INTEGER(method_r)[0];
  opt.minbr = REAL(minbr_r)[0];
  opt.pvalue = REAL(pvalue_r)[0];
  opt.quiet = INTEGER(quiet_r)[0];
  opt.seed = (long)REAL(seed_r)[0];
  opt.crop = INTEGER(crop_r)[0];
  opt.mcmc_runs = 1;
  opt.mcmc_credible = 0.95;
  random_init(opt.global_xsubi, opt.seed);
  return opt;
}

/* load_tree() of mptp.c: rooted Newick, else unrooted Newick rooted on the
   outgroup (or on the tip with the longest branch) */
std::unique_ptr<RTree> load_tree(const char* treefile, const Options& opt)
{
  std::unique_ptr<RTree> rtree = rtree_parse_newick(treefile, opt.minbr);

  if (rtree) rtree_check_unique_tips(rtree->root);

  if (!rtree) {
    std::unique_ptr<UTree> utree = utree_parse_newick(treefile);
    if (!utree) throw RError("mPTP: tree is neither rooted nor unrooted Newick.");
    utree_check_unique_tips(utree->root);

    UNode* og_root = nullptr;
    if (!opt.has_outgroup) {
      og_root = utree_longest_branchtip(utree->root, utree->tip_count);
    } else {
      og_root = utree_outgroup_lca(utree->root, utree->tip_count, opt.outgroup);
      if (!og_root)
        throw RError("mPTP: outgroup not found or is not a monophyletic tip set.");
    }

    rtree = opt.crop ? utree_crop(og_root, opt.minbr) : utree_convert_rtree(og_root, opt.minbr);
    if (!rtree) throw RError("mPTP: cropping the outgroup leaves fewer than 2 tips.");
  } else if (opt.crop) {
    if (!opt.has_outgroup) throw RError("mPTP: --outgroup must be specified with outgroup_crop.");
    RNode* og_root = get_outgroup_lca(rtree->root, opt.outgroup);
    if (!rtree_crop(*rtree, og_root, opt.minbr))
      throw RError("mPTP: cropping the outgroup leaves fewer than 2 tips.");
  }
  return rtree;
}

/*
 * Species assignment of every tip from node->event: a new species starts
 * whenever a coalescent subtree is entered from a speciation node (or the
 * root); a coalescent tip below a speciation node is a singleton species.
 * Events below a coalescent node are ignored: the ML delimitation does not set
 * them, and after an MCMC they are those of its last state.
 */
SEXP build_assignments(RNode* root)
{
  const int n_tips = root->leaves;
  SEXP lst = PROTECT(alloc_named_list({"taxon", "species"}));
  SEXP taxon_vec = Rf_allocVector(STRSXP, n_tips);
  SET_VECTOR_ELT(lst, 0, taxon_vec);
  SEXP species_vec = Rf_allocVector(INTSXP, n_tips);
  SET_VECTOR_ELT(lst, 1, species_vec);

  struct Frame { RNode* node; int sp_id; int in_coal; };
  std::vector<Frame> stack;
  stack.reserve((size_t)(2 * n_tips));
  stack.push_back(Frame{root, 0, 0});
  int pos = 0, sp_counter = 0;

  while (!stack.empty()) {
    const Frame f = stack.back();
    stack.pop_back();
    RNode* node = f.node;

    if (!node->left && !node->right) {
      int tip_sp = f.sp_id;
      if (node->event == EVENT_COALESCENT && !f.in_coal) tip_sp = ++sp_counter;
      SET_STRING_ELT(taxon_vec, pos, Rf_mkChar(node->label.c_str()));
      INTEGER(species_vec)[pos] = tip_sp;
      pos++;
      continue;
    }

    int cur_sp = f.sp_id;
    int in_coal = f.in_coal;
    if (node->event == EVENT_COALESCENT && !in_coal) { /* entering a coalescent subtree */
      cur_sp = ++sp_counter;
      in_coal = 1;
    }

    stack.push_back(Frame{node->right, cur_sp, in_coal});
    stack.push_back(Frame{node->left, cur_sp, in_coal});
  }

  UNPROTECT(1);
  return lst;
}

/* list(node_label, support, first, last) of all inner nodes, in postorder.
   first and last are the positions (from 1) of the tips below the node, which
   are consecutive in the order of build_assignments() (left to right) */
SEXP build_support(RNode* root)
{
  std::vector<RNode*> node_list;
  const int count = rtree_query_innernodes(root, node_list);

  SEXP lst = PROTECT(alloc_named_list({"node_label", "support", "first", "last"}));
  SEXP label_vec = Rf_allocVector(STRSXP, count);
  SET_VECTOR_ELT(lst, 0, label_vec);
  SEXP support_vec = Rf_allocVector(REALSXP, count);
  SET_VECTOR_ELT(lst, 1, support_vec);
  SEXP first_vec = Rf_allocVector(INTSXP, count);
  SET_VECTOR_ELT(lst, 2, first_vec);
  SEXP last_vec = Rf_allocVector(INTSXP, count);
  SET_VECTOR_ELT(lst, 3, last_vec);

  std::vector<RNode*> tip_list;
  rtree_query_tipnodes(root, tip_list);
  std::unordered_map<const RNode*, int> position;
  for (size_t i = 0; i < tip_list.size(); i++) position[tip_list[i]] = (int)i + 1;

  char fallback[32];
  for (int i = 0; i < count; i++) {
    const RNode* tip = node_list[i];
    while (tip->left) tip = tip->left;
    INTEGER(first_vec)[i] = position[tip];
    tip = node_list[i];
    while (tip->right) tip = tip->right;
    INTEGER(last_vec)[i] = position[tip];

    const char* lbl = node_list[i]->label.c_str();
    if (!*lbl) {
      std::snprintf(fallback, sizeof(fallback), "Inner_%d", i + 1);
      lbl = fallback;
    }
    SET_STRING_ELT(label_vec, i, Rf_mkChar(lbl));
    REAL(support_vec)[i] = node_list[i]->support;
  }

  UNPROTECT(1);
  return lst;
}

/* ML delimitation of `tree` plus the summary statistics, into `result[0..7]` */
void ml_results(RNode* root, const Options& opt, SEXP result)
{
  dp_init(root);
  dp_set_pernode_spec_edges(root, opt.minbr);
  dp_ptp(root, opt.method, opt);

  double best_logl = 0, pvalue_res = -1;
  int lrt_pass = 0;
  unsigned int n_sp = 0;
  dp_get_stats(root, opt.method, opt, &best_logl, &pvalue_res, &lrt_pass, &n_sp);
  /* when the LRT fails the null model (one species) is reported */
  if (!lrt_pass) n_sp = 1;

  SET_VECTOR_ELT(result, 0, build_assignments(root));
  SET_VECTOR_ELT(result, 1, Rf_ScalarInteger((int)n_sp));
  SET_VECTOR_ELT(result, 2, Rf_ScalarReal(root->coal_logl));
  SET_VECTOR_ELT(result, 3, Rf_ScalarReal(best_logl));
  SET_VECTOR_ELT(result, 4, Rf_ScalarReal(pvalue_res));
  SET_VECTOR_ELT(result, 5, Rf_ScalarLogical(lrt_pass));
  SET_VECTOR_ELT(result, 6, Rf_ScalarInteger(root->edge_count));
  SET_VECTOR_ELT(result, 7, Rf_ScalarInteger(2 * root->leaves - 2));

  dp_free(root);
}

} // namespace

extern "C" SEXP rmptp_ml(SEXP tree_file_r, SEXP outfile_r, SEXP outgroup_r, SEXP method_r,
                         SEXP minbr_r, SEXP pvalue_r, SEXP quiet_r, SEXP seed_r, SEXP crop_r)
{
  (void)outfile_r;
  return guarded_call([&] {
    const Options opt =
        make_options(outgroup_r, method_r, minbr_r, pvalue_r, quiet_r, seed_r, crop_r);
    std::unique_ptr<RTree> rtree = load_tree(CHAR(STRING_ELT(tree_file_r, 0)), opt);

    SEXP result = PROTECT(alloc_named_list({"assignments", "n_species", "null_logl",
                                            "best_logl", "pvalue", "lrt_passed", "edge_count",
                                            "total_edges"}));
    ml_results(rtree->root, opt, result);
    UNPROTECT(1);
    return result;
  });
}

extern "C" SEXP rmptp_mcmc(SEXP tree_file_r, SEXP outfile_r, SEXP outgroup_r, SEXP method_r,
                           SEXP minbr_r, SEXP pvalue_r, SEXP quiet_r, SEXP seed_r, SEXP crop_r,
                           SEXP mcmc_steps_r, SEXP mcmc_sample_r, SEXP mcmc_burnin_r,
                           SEXP mcmc_runs_r, SEXP mcmc_credible_r, SEXP mcmc_startnull_r,
                           SEXP mcmc_startrandom_r, SEXP mcmc_startml_r)
{
  (void)outfile_r;
  return guarded_call([&] {
    Options opt = make_options(outgroup_r, method_r, minbr_r, pvalue_r, quiet_r, seed_r, crop_r);
    opt.mcmc_steps = (long)REAL(mcmc_steps_r)[0];
    opt.mcmc_sample = (long)INTEGER(mcmc_sample_r)[0];
    opt.mcmc_burnin = (long)REAL(mcmc_burnin_r)[0];
    opt.mcmc_runs = (long)INTEGER(mcmc_runs_r)[0];
    opt.mcmc_credible = REAL(mcmc_credible_r)[0];
    opt.mcmc_startnull = INTEGER(mcmc_startnull_r)[0];
    opt.mcmc_startrandom = INTEGER(mcmc_startrandom_r)[0];
    opt.mcmc_startml = INTEGER(mcmc_startml_r)[0];

    std::unique_ptr<RTree> rtree = load_tree(CHAR(STRING_ELT(tree_file_r, 0)), opt);

    multirun(*rtree, opt.method, opt);

    SEXP result = PROTECT(alloc_named_list({"assignments", "n_species", "null_logl",
                                            "best_logl", "pvalue", "lrt_passed", "edge_count",
                                            "total_edges", "support", "seed"}));
    /* support values (set by multirun), then the ML delimitation */
    SET_VECTOR_ELT(result, 8, build_support(rtree->root));
    ml_results(rtree->root, opt, result);
    SET_VECTOR_ELT(result, 9, Rf_ScalarReal((double)opt.seed));
    UNPROTECT(1);
    return result;
  });
}
