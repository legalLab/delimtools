#' Bootstrap Confidence and Group Support for TCS
#'
#' @description
#' `tcs_ci()` does for [tcs()] what [locmin_ci()] does for Local Minima: it
#' delimits species on an alignment, then on `reps` bootstrap alignments
#' ([boot_dna()]), and gives the number of groups with its interval, the
#' consensus of the bootstrap delimitations ([delim_consensus()]), and the
#' support of each group.
#'
#' @inheritParams locmin_ci
#' @param delimname Character. Name of the delimitation column; the
#'   consensus is named `"{delimname}_consensus"`. Default to `"tcs"`.
#' @param ... Further arguments of [tcs()], such as `prob`. Not `kmer` or
#'   `kmer_args`, as the bootstrap needs the columns of an alignment.
#'
#' @details
#' The analysis, its checks, the consensus and the support are those of
#' [locmin_ci()], whose help page explains them; only the delimitation
#' differs. Two sequences without a site where both have A, C, G or T cannot
#' be compared: they stop the analysis if in the alignment, and discard a
#' bootstrap alignment, which is drawn again.
#'
#' **Threshold.** TCS has a connection limit that depends only on the length of
#' the alignment and `prob`, so it is the same for every bootstrap alignment.
#'
#' **Warnings.** The messages of [tcs()] are not shown for the bootstrap
#' alignments; its warnings are shown once, with the number of bootstrap
#' alignments that gave them. The warning of [tcs()] about short overlaps
#' (`min_overlap`) is given for the alignment only.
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
#' described in [locmin_ci()]. `threshold` holds the connection limits.
#'
#' @author
#' Tomas Hrbek.
#'
#' @seealso [tcs()], [locmin_ci()]; [abgd_ci()], [asap_ci()], [kot_ci()] and
#'   [resl_ci()] for the other distance-based methods, [mptp_ci()] and
#'   [ptp_ci()] for mPTP and PTP on bootstrap trees, [gmyc_ci()] and
#'   [bgmyc_ci()] for GMYC and bGMYC.
#'
#' @examples
#' \donttest{
#' # few replicates, to be quick; use 100 or more in an analysis
#' ci <- tcs_ci(geophagus, reps = 5, plot = FALSE)
#' ci
#' attr(ci, "count_summary")
#' attr(ci, "group_support")
#' }
#' @export
tcs_ci <- function(dna, block = 1, reps = 100, haps = NULL,
                   method = c("frequency", "majority", "loose", "greedy", "adams"),
                   level = c("support", "fine", "coarse"),
                   n_match = NULL, conf_level = 0.95, plot = TRUE,
                   delimname = "tcs", plot_file = NULL, ...) {
  dots <- .check_ci_dots(list(...), "tcs_ci")
  delimit <- function(x, args) {
    r <- do.call(tcs, c(list(x), args))
    list(group = r$partition, threshold = r$conlimit)
  }
  # the overlaps are those of the alignment, whose warning is enough
  boot_dots <- dots
  boot_dots$min_overlap <- 0
  observe <- function(dna, d) delimit(dna, dots)
  fit <- function(x, d, thr) delimit(x, boot_dots)

  .delim_ci(dna, block, reps, haps, if (missing(method)) NULL else method, level, n_match,
            conf_level, plot, delimname, plot_file, title = "TCS", thr_name = "connection limit",
            observe = observe, fit = fit, dist_fun = .pairs_comparable,
            # after resampling, the missing ends of a sequence are no longer at
            # its ends, where tcs(gaps = "fifth") knows them from deletions
            prep = .end_gaps_missing, unaligned = "tcs(dna)")
}
