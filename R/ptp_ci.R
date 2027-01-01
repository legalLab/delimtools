#' Bootstrap Confidence and Group Support for PTP
#'
#' @description
#' `ptp_ci()` delimits species by PTP ([ptp()]) on every tree of a set of
#' bootstrap phylograms, and summarises the delimitations as [locmin_ci()]
#' does for bootstrap alignments: the number of groups with its interval,
#' the consensus ([delim_consensus()]), and the support of each group. With
#' `tree`, the maximum likelihood phylogram of the same sequences is
#' delimited too, and compared with the bootstrap.
#'
#' It is the same function as [mptp_ci()], with the single-rate PTP model as
#' default (`method = "single"`), as [ptp()] is of [mptp()].
#'
#' @inheritParams mptp_ci
#' @param method The model of [mptp()]: `"single"` (single-rate, PTP; the
#'   default) or `"multi"` (multi-rate, mPTP). Not to be confused with `method`
#'   of [locmin_ci()], which here is `consensus`.
#' @param delimname Character. Name of the delimitation column; the
#'   consensus is named `"{delimname}_consensus"`. Default to `"ptp"`.
#'
#' @details
#' The numbers of groups, the consensus, the support and the mean Jaccard
#' similarity of the groups, and the figure, are those of [locmin_ci()],
#' whose help page explains them; the replicates here are the bootstrap
#' trees, estimated outside R, instead of resampled alignments. All the
#' trees given are used, or the first `n_trees`, with a message: bootstrap
#' trees are independent of each other, so the first are as good a sample as
#' any. The trees left out are not checked.
#'
#' **Trees.** They must be phylograms, with branch lengths in substitutions
#' per site, of the same tips, and without polytomies (see
#' [multi2di][ape::multi2di]); if not, the function stops and says which
#' trees are concerned. As advised for [mptp()], use unique haplotypes.
#'
#' **Rooting.** The delimitation depends on the root, so trees rooted in
#' different places give different groups for that reason alone, and wider
#' intervals. Give `outgroup`, one tip or several that form a clade in every
#' tree: all the trees, also those already rooted, are then rooted on it.
#' Without it, rooted trees keep their root, with a warning if the roots
#' differ, and mPTP roots each unrooted tree on its longest terminal branch,
#' which can be another in each, also with a warning.
#'
#' **Significance.** When the likelihood ratio test of a tree is not
#' significant at `pvalue`, its delimitation is one group, as in [mptp()].
#' The number of such bootstrap trees is reported in a message.
#'
#' @return
#' An object of class `delim_ci`, a [tbl_df][tibble::tbl_df] with the
#' columns `labels`, `delimname` (the delimitation of `tree`, if given) and
#' `"{delimname}_consensus"`, and the attributes described in [locmin_ci()],
#' except `block` and `discarded`: `counts` (its value `observed` is that of
#' `tree`), `count_summary`, `group_support`, `sample_support`, `replicates`,
#' `threshold` (the values of `minbr`), `method` (that of the consensus),
#' `n_match`, `reps` and `plot`. Without `tree`, `observed` is missing from
#' `counts` and `threshold`, and is `NA` in `count_summary`; the groups of
#' `group_support` and `sample_support` are those of the consensus.
#'
#' @author
#' Pedro S. Bittencourt, Rupert A. Collins, Tomas Hrbek.
#'
#' @inherit mptp references
#'
#' @seealso [mptp()], [ptp()], [mptp_ci()], [delim_consensus()], [delim_autoplot()];
#'   [locmin_ci()], [abgd_ci()], [asap_ci()], [tcs_ci()], [kot_ci()] and [resl_ci()]
#'   for distance-based methods, [gmyc_ci()] and [bgmyc_ci()] for GMYC and
#'   bGMYC.
#'
#' @examples
#' \donttest{
#' # Newick files of the bootstrap phylograms and of the ML phylogram
#' boots <- system.file("extdata", "geophagus_haps_raxml_bootstrap.nwk", package = "delimtools")
#' ml <- system.file("extdata", "geophagus_haps_raxml.nwk", package = "delimtools")
#'
#' # all the trees rooted on the same clade
#' og <- c("MZ051794.1", "MZ050845.1", "MZ051032.1", "MZ051706.1")
#'
#' ci <- ptp_ci(boots, tree = ml, outgroup = og, plot = FALSE)
#' ci
#' attr(ci, "count_summary")
#' attr(ci, "group_support")
#'
#' # from the bootstrap trees only
#' ptp_ci(geophagus_raxml_bootstrap, outgroup = og, plot = FALSE)
#' }
#'
#' @export
ptp_ci <- function(bootstraps, tree = NULL, method = c("single", "multi"),
                   minbr = 0.0001, n_trees = Inf, haps = NULL,
                   consensus = c("frequency", "majority", "loose", "greedy", "adams"),
                   level = c("support", "fine", "coarse"),
                   n_match = NULL, conf_level = 0.95, plot = TRUE,
                   delimname = "ptp", plot_file = NULL, ...) {
  .check_mptp_dots(list(...), "ptp_ci")
  method <- match.arg(method)
  mptp_ci(bootstraps, tree = tree, method = method, minbr = minbr,
          n_trees = n_trees, haps = haps,
          consensus = if (missing(consensus)) NULL else consensus, level = level,
          n_match = n_match, conf_level = conf_level, plot = plot,
          delimname = delimname, plot_file = plot_file, ...)
}
