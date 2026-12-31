#' Posterior Confidence and Group Support for GMYC and bGMYC
#'
#' @description
#' `gmyc_ci()` and `bgmyc_ci()` delimit species by GMYC ([gmyc()]) and bGMYC
#' ([bgmyc()]) on every tree of a posterior sample of ultrametric trees, and
#' summarise the delimitations as [mptp_ci()] does for bootstrap phylograms:
#' the number of groups with its interval, the consensus
#' ([delim_consensus()]), and the support of each group. With `tree`, the
#' point estimate, such as the maximum clade credibility tree, is delimited
#' too, and compared with the posterior.
#'
#' @param posterior The posterior trees: the path to a NEXUS or Newick file
#'   with all of them, or a [multiPhylo][ape::multiphylo] object or list of
#'   `phylo` or `treedata` objects, such as the `treedataList` that
#'   `treeio::read.beast()` gives for a file with several trees. Remove the
#'   burn-in first.
#' @param tree Optional. The point-estimate tree, with the same tips: the path
#'   to a NEXUS or Newick file, a `phylo` or a `treedata` object. Default
#'   `NULL`: only the posterior trees are analysed, and the support is that
#'   of the groups of the consensus.
#' @param method Analysis method of [gmyc()]: only `"single"` is implemented.
#'   Not to be confused with `method` of [locmin_ci()], which here is
#'   `consensus`.
#' @param pvalue Significance level of the likelihood ratio test of GMYC
#'   against the null model of one coalescent process (default 0.05). A tree
#'   whose test is not significant is taken as one group. Use 1 to keep the
#'   groups of every tree.
#' @param interval,tol See [gmyc()].
#' @param n_trees Largest number of posterior trees to analyse. Default `Inf`:
#'   all of them. If `posterior` has more than `n_trees`, this number of them,
#'   regularly spaced along it, is used: with 100, every 10th of 1000 trees.
#' @param consensus,level The consensus of the posterior delimitations
#'   (`method` of [delim_consensus()]), and how nested groups are resolved.
#'   Default to `"frequency"` and `"support"`, as there.
#' @param n_match For `consensus = "majority"`: number of posterior
#'   delimitations in which a group must be found to be in the consensus.
#'   Default `NULL`: more than half of them. Giving `n_match` without
#'   `consensus` selects `"majority"`.
#' @param delimname Character. Name of the delimitation column; the
#'   consensus is named `"{delimname}_consensus"`. Default to `"gmyc"` or
#'   `"bgmyc"`.
#' @inheritParams mptp_ci
#'
#' @details
#' The numbers of groups, the consensus, the support and the mean Jaccard
#' similarity of the groups, and the figure, are those of [locmin_ci()],
#' whose help page explains them; the replicates here are the posterior
#' trees, estimated outside R, instead of resampled alignments. The support of
#' a group is thus the proportion of the posterior trees analysed in whose
#' delimitation it is found.
#'
#' **Sampling.** All the posterior trees are analysed by default. If there are
#' more than `n_trees`, a regularly spaced sample is, with a message. It
#' covers the whole posterior, and its trees are less autocorrelated than
#' consecutive ones. With 1000 trees and `n_trees = 100`, they are trees 10,
#' 20, ..., 1000; if the number of trees is not a multiple of `n_trees`, the
#' spacing is as even as possible.
#' The trees left out are not checked.
#'
#' **Trees.** They must be ultrametric, rooted, with branch lengths, of the
#' same tips, and without polytomies (see [multi2di][ape::multi2di]); if not,
#' the function stops and says which trees are concerned. bGMYC does not
#' accept tips on branches of length zero. As advised for [gmyc()], use
#' unique haplotypes.
#'
#' **Threshold.** GMYC finds the threshold time again for each tree. bGMYC
#' samples it for each tree by MCMC, and `ppcutoff`, the same for every tree,
#' is the posterior probability from which two tips are joined.
#'
#' **Significance.** `gmyc_ci()` takes a tree whose likelihood ratio test is
#' not significant at `pvalue` as one group, and gives the number of such
#' posterior trees in a message. [gmyc_tbl()] does not look at the test, and
#' gives the groups of the best threshold also for such a tree. bGMYC has no
#' such test.
#'
#' **Random numbers.** The MCMC of bGMYC draws random numbers, so use
#' [set.seed()] to repeat a result. `tree` is analysed first, so its
#' delimitation is that of [bgmyc()] after the same seed. A run in parallel
#' draws other numbers than one that is not.
#'
#' **Time.** For the 136 tips of [geophagus_beast_posterior], 100 trees take about
#' 1 min by GMYC, and about 2 min by bGMYC with the default MCMC. With the
#' packages \pkg{furrr} and \pkg{future}, choose a [plan][future::plan], such
#' as `future::plan("multisession")`, to analyse the trees in parallel.
#'
#' @return
#' An object of class `delim_ci`, a [tbl_df][tibble::tbl_df] with the
#' columns `labels`, `delimname` (the delimitation of `tree`, if given) and
#' `"{delimname}_consensus"`, and the attributes described in [locmin_ci()],
#' except `block` and `discarded`: `counts` (its value `observed` is that of
#' `tree`), `count_summary`, `group_support`, `sample_support`, `replicates`,
#' `threshold` (the threshold times for `gmyc_ci()`, `ppcutoff` for
#' `bgmyc_ci()`), `method` (that of the consensus), `n_match`, `reps` and
#' `plot`. The posterior trees are named `post_1`, `post_2`, ..., by their
#' position in `posterior`, also when they are a sample of it. Without `tree`, `observed` is missing from `counts` and `threshold`, and is `NA`
#' in `count_summary`; the groups of `group_support` and `sample_support` are
#' those of the consensus.
#'
#' Before, the first argument was the point estimate, `tr`, and the functions
#' returned only the vector now in `counts`.
#'
#' @author
#' Pedro S. Bittencourt, Rupert A. Collins, Tomas Hrbek.
#'
#' @references
#' Fujisawa T., Barraclough T.G. 2013. Delimiting species using single-locus
#' data and the Generalized Mixed Yule Coalescent approach: a revised method
#' and evaluation on simulated data sets. Systematic Biology 62(5): 707-724.
#'
#' Reid N.M., Carstens B.C. 2012. Phylogenetic estimation error can decrease
#' the accuracy of species delimitation: a Bayesian implementation of the
#' general mixed Yule-coalescent model. BMC Evolutionary Biology 12: 196.
#'
#' @seealso [gmyc()], [bgmyc()], [delim_consensus()], [delim_autoplot()];
#'   [mptp_ci()] for PTP and mPTP, [locmin_ci()] and [distance_ci] for
#'   distance-based methods.
#'
#' @examples
#' \donttest{
#' # a few of the posterior trees, to be quick, and the maximum clade
#' # credibility tree; use all of them in an analysis
#' ci <- gmyc_ci(geophagus_beast_posterior[1:3], tree = geophagus_beast, plot = FALSE)
#' ci
#' attr(ci, "count_summary")
#' attr(ci, "group_support")
#'
#' # bGMYC, from the posterior trees only
#' set.seed(1)
#' bgmyc_ci(geophagus_beast_posterior[1:2], mcmc = 3000, burnin = 1000, plot = FALSE)
#' }
#'
#' @export
gmyc_ci <- function(posterior, tree = NULL, method = "single", pvalue = 0.05,
                    interval = c(0, 5), tol = 1e-6, n_trees = Inf, haps = NULL,
                    consensus = c("frequency", "majority", "loose", "greedy", "adams"),
                    level = c("support", "fine", "coarse"),
                    n_match = NULL, conf_level = 0.95, plot = TRUE,
                    delimname = "gmyc", plot_file = NULL) {
  if (!is.numeric(pvalue) || length(pvalue) != 1L || is.na(pvalue) || pvalue <= 0 || pvalue > 1) {
    cli::cli_abort("{.arg pvalue} must be one number above 0 and up to 1.")
  }
  if (missing(consensus)) consensus <- NULL
  fit <- function(tr) {
    g <- gmyc(tr, method = method, interval = interval, tol = tol)
    best <- which.max(g$likelihood)
    # the test of summary.gmyc(); the first likelihood is that of the null model
    p <- stats::pchisq(2 * (g$likelihood[[best]] - g$likelihood[[1L]]), df = 2, lower.tail = FALSE)
    passed <- best > 1L && p <= pvalue
    group <- if (best > 1L) {
      tab <- gmyc_tbl(g)
      stats::setNames(tab[[2L]], tab$labels)
    } else {
      stats::setNames(rep(1L, length(g$tree$tip.label)), g$tree$tip.label)
    }
    if (!passed) group[] <- 1L
    list(group = group, threshold = g$threshold.time[[best]], passed = passed)
  }
  .posterior_ci(posterior, tree, fit, n_trees, haps, consensus, level, n_match, conf_level,
                plot, delimname, plot_file, title = "GMYC", thr_name = "time",
                refit = TRUE, tol = tol)
}
