#' Bootstrap Confidence and Group Support for K/Theta
#'
#' @description
#' `kot_ci()` does for [kot()] what [locmin_ci()] does for Local Minima: it
#' delimits species on an alignment, then on `reps` bootstrap alignments
#' ([boot_dna()]), and gives the number of groups with its interval, the
#' consensus of the bootstrap delimitations ([delim_consensus()]), and the
#' support of each group.
#'
#' @inheritParams locmin_ci
#' @param threshold The threshold of the method, used for the alignment and for
#'   every bootstrap alignment: the K/\eqn{\theta}{theta} ratio of [kot()].
#'   Default to 4.
#' @param delimname Character. Name of the delimitation column; the
#'   consensus is named `"{delimname}_consensus"`. Default to `"kot"`.
#' @param ... Further arguments of [kot()], such as `transitive`. Not `kmer` or
#'   `kmer_args`, as the bootstrap needs the columns of an alignment.
#'
#' @details
#' The analysis, its checks, the consensus and the support are those of
#' [locmin_ci()], whose help page explains them; only the delimitation
#' differs. Two sequences without a site where both have A, C, G or T cannot
#' be compared: they stop the analysis if in the alignment, and discard a
#' bootstrap alignment, which is drawn again.
#'
#' **Threshold.** The K/\eqn{\theta}{theta} ratio is fixed. K, \eqn{\theta}{theta} and,
#' unless `tree` is given, the tree are computed again for each bootstrap
#' alignment.
#'
#' **Warnings.** The messages of [kot()] are not shown for the bootstrap
#' alignments; its warnings are shown once, with the number of bootstrap
#' alignments that gave them.
#'
#' **The interval need not be centred on the alignment.** Resampling adds
#' noise to the distances. Methods that join sequences through chains of
#' close pairs (TCS, ASAP, Local Minima) then tend to join groups, and give
#' fewer of them than the alignment; K/\eqn{\theta}{theta} can give more, as
#' haplotypes that become identical lower \eqn{\theta}{theta}.
#'
#' **Time.** Every bootstrap alignment is a new analysis: 100 of them for the
#' 354 sequences of [geophagus] take about 30 s to 1 min.
#'
#' @return
#' An object of class `delim_ci`, a [tbl_df][tibble::tbl_df] with the columns
#' `labels`, `delimname` and `"{delimname}_consensus"`, and the attributes
#' described in [locmin_ci()]. `threshold` holds the ratios.
#'
#' @author
#' Tomas Hrbek.
#'
#' @seealso [kot()], [locmin_ci()]; [abgd_ci()], [asap_ci()], [tcs_ci()] and
#'   [resl_ci()] for the other distance-based methods, [mptp_ci()] and
#'   [ptp_ci()] for mPTP and PTP on bootstrap trees, [gmyc_ci()] and
#'   [bgmyc_ci()] for GMYC and bGMYC.
#'
#' @examples
#' \donttest{
#' # few replicates, to be quick; use 100 or more in an analysis
#' ci <- kot_ci(geophagus, reps = 5, plot = FALSE)
#' ci
#' attr(ci, "count_summary")
#' attr(ci, "group_support")
#' }
#' @export
kot_ci <- function(dna, block = 1, reps = 100, threshold = 4, haps = NULL,
                   method = c("frequency", "majority", "loose", "greedy", "adams"),
                   level = c("support", "fine", "coarse"),
                   n_match = NULL, conf_level = 0.95, plot = TRUE,
                   delimname = "kot", plot_file = NULL, ...) {
  dots <- .check_ci_dots(list(...), "kot_ci")
  delimit <- function(x) {
    r <- do.call(kot, c(list(x, threshold = threshold), dots))
    list(group = r$partition, threshold = threshold)
  }
  observe <- function(dna, d) delimit(dna)
  fit <- function(x, d, thr) delimit(x)

  .delim_ci(dna, block, reps, haps, if (missing(method)) NULL else method, level, n_match,
            conf_level, plot, delimname, plot_file, title = "K/theta", thr_name = "ratio",
            observe = observe, fit = fit, dist_fun = .pairs_comparable,
            unaligned = "kot(dna)")
}
