#' Posterior Confidence and Group Support for bGMYC
#'
#' @description
#' `bgmyc_ci()` delimits species by bGMYC ([bgmyc()]) on every tree of a
#' posterior sample of ultrametric trees, and summarises the delimitations as
#' [mptp_ci()] does for bootstrap phylograms:
#' the number of groups with its interval, the consensus
#' ([delim_consensus()]), and the support of each group. With `tree`, the
#' point estimate, such as the maximum clade credibility tree, is delimited
#' too, and compared with the posterior.
#'
#' @inheritParams gmyc_ci
#' @param ppcutoff Posterior probability from which two tips are joined; see
#'   [bgmyc()] and [bgmyc_tbl()]. Default 0.05.
#' @param mcmc,burnin,thinning,py1,py2,pc1,pc2,t1,t2,scale,start The MCMC of
#'   each tree, its priors, proposals and starting values, with the defaults
#'   of [bgmyc()].
#' @param delimname Character. Name of the delimitation column; the
#'   consensus is named `"{delimname}_consensus"`. Default to `"bgmyc"`.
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
#' accept tips on branches of length zero. Use unique
#' haplotypes.
#'
#' **Threshold.** bGMYC samples the threshold time for each tree by MCMC, and
#' `ppcutoff`, the same for every tree, is the posterior probability from
#' which two tips are joined.
#'
#' **Significance.** bGMYC has no test against the null model of one
#' coalescent process, unlike [gmyc_ci()].
#'
#' **Random numbers.** The MCMC of bGMYC draws random numbers, so use
#' [set.seed()] to repeat a result. `tree` is analysed first, so its
#' delimitation is that of [bgmyc()] after the same seed. A run in parallel
#' draws other numbers than one that is not.
#'
#' **Time.** For the 136 tips of [geophagus_beast_posterior], 100 trees take about
#' 2 min with the default MCMC. With the
#' packages \pkg{furrr} and \pkg{future}, choose a [plan][future::plan], such
#' as `future::plan("multisession")`, to analyse the trees in parallel.
#'
#' @return
#' An object of class `delim_ci`, a [tbl_df][tibble::tbl_df] with the
#' columns `labels`, `delimname` (the delimitation of `tree`, if given) and
#' `"{delimname}_consensus"`, and the attributes described in [locmin_ci()],
#' except `block` and `discarded`: `counts` (its value `observed` is that of
#' `tree`), `count_summary`, `group_support`, `sample_support`, `replicates`,
#' `threshold` (`ppcutoff`), `method` (that of the consensus), `n_match`, `reps` and
#' `plot`. The posterior trees are named `post_1`, `post_2`, ..., by their
#' position in `posterior`, also when they are a sample of it. Without `tree`,
#' `observed` is missing from `counts` and `threshold`, and is `NA` in
#' `count_summary`; the groups of `group_support` and `sample_support` are
#' those of the consensus.
#'
#' Before, the first argument was the point estimate, `tr`, and the function
#' returned only the vector now in `counts`.
#'
#' @author
#' Pedro S. Bittencourt, Rupert A. Collins, Tomas Hrbek.
#'
#' @references
#' Reid N.M., Carstens B.C. 2012. Phylogenetic estimation error can decrease
#' the accuracy of species delimitation: a Bayesian implementation of the
#' general mixed Yule-coalescent model. BMC Evolutionary Biology 12: 196.
#'
#' @seealso [gmyc()], [bgmyc()], [gmyc_ci()], [delim_consensus()], [delim_autoplot()];
#'   [mptp_ci()] and [ptp_ci()] for mPTP and PTP, [locmin_ci()],
#'   [abgd_ci()], [asap_ci()], [tcs_ci()], [kot_ci()] and [resl_ci()]
#'   for distance-based methods.
#'
#' @examples
#' \donttest{
#' # a few of the posterior trees and a short MCMC, to be quick; use all the
#' # trees in an analysis
#' set.seed(1)
#' bgmyc_ci(geophagus_beast_posterior[1:2], mcmc = 3000, burnin = 1000, plot = FALSE)
#' }
#'
#' @export
bgmyc_ci <- function(posterior, tree = NULL, ppcutoff = 0.05,
                     mcmc = 11000L, burnin = 1000L, thinning = 100L,
                     py1 = 0, py2 = 2, pc1 = 0, pc2 = 2, t1 = 2L, t2 = NULL,
                     scale = c(20, 10, 5), start = c(1, 0.5, 50), n_trees = Inf, haps = NULL,
                     consensus = c("frequency", "majority", "loose", "greedy", "adams"),
                     level = c("support", "fine", "coarse"),
                     n_match = NULL, conf_level = 0.95, plot = TRUE,
                     delimname = "bgmyc", plot_file = NULL) {
  if (!is.numeric(ppcutoff) || length(ppcutoff) != 1L || is.na(ppcutoff) || ppcutoff <= 0 || ppcutoff > 1) {
    cli::cli_abort("{.arg ppcutoff} must be one number above 0 and up to 1.")
  }
  mcmc <- .check_count(mcmc, "mcmc")
  burnin <- .check_count(burnin, "burnin", min = 0L)
  thinning <- .check_count(thinning, "thinning")
  if (mcmc - burnin < thinning) {
    cli::cli_abort(c("No sample of the MCMC is kept.",
                     "i" = "{.arg mcmc} must be at least {.arg burnin} + {.arg thinning}."))
  }
  if (missing(consensus)) consensus <- NULL
  fit <- function(tr) {
    b <- bgmyc(tr, mcmc = mcmc, burnin = burnin, thinning = thinning,
               py1 = py1, py2 = py2, pc1 = pc1, pc2 = pc2, t1 = t1, t2 = t2,
               scale = scale, start = start, ppcutoff = ppcutoff, quiet = TRUE)
    list(group = stats::setNames(b$assignments[[2L]], b$assignments$labels),
         threshold = ppcutoff, passed = TRUE)
  }
  .posterior_ci(posterior, tree, fit, n_trees, haps, consensus, level, n_match, conf_level,
                plot, delimname, plot_file, title = "bGMYC",
                thr_name = "posterior probability", refit = FALSE,
                tol = .Machine$double.eps^0.5, tips = TRUE)
}
