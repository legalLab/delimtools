#' Bootstrap Confidence and Group Support for ABGD
#'
#' @description
#' `abgd_ci()` does for [abgd()] what [locmin_ci()] does for Local Minima: it
#' delimits species on an alignment, then on `reps` bootstrap alignments
#' ([boot_dna()]), and gives the number of groups with its interval, the
#' consensus of the bootstrap delimitations ([delim_consensus()]), and the
#' support of each group.
#'
#' @inheritParams locmin_ci
#' @param threshold The threshold of the method, used for the alignment and for
#'   every bootstrap alignment: the prior maximal distance within
#'   species, one of those analysed by [abgd()] (the nearest is used).
#'   `NULL` (default) takes that of the best partition of the
#'   alignment ([best_partition()]), and `"multiple"` lets the method choose
#'   its best partition again for each bootstrap alignment.
#' @param delimname Character. Name of the delimitation column; the
#'   consensus is named `"{delimname}_consensus"`. Default to `"abgd"`.
#' @param type The `"recursive"` (default) or `"initial"` partitions of [abgd()].
#' @param ... Further arguments of [abgd()], such as `model`. Not `kmer` or
#'   `kmer_args`, as the bootstrap needs the columns of an alignment.
#'
#' @details
#' The analysis, its checks, the consensus and the support are those of
#' [locmin_ci()], whose help page explains them; only the delimitation
#' differs. Two sequences without a site where both have A, C, G or T cannot
#' be compared: they stop the analysis if in the alignment, and discard a
#' bootstrap alignment, which is drawn again.
#'
#' **Threshold.** As in [locmin_ci()], the threshold of the alignment is
#' used for every bootstrap alignment, so the results show how the groups
#' vary with the sites sampled and not with the choice of the threshold. ABGD
#' analyses a series of priors, and [best_partition()] takes that of the
#' longest run of priors with the same number of groups. The first prior of
#' the run is kept: every bootstrap alignment is delimited by [abgd()] and its
#' partition at that prior is taken. The barcode gap itself is found again for
#' each. ABGD stops at the first prior that gives one group, so a bootstrap
#' alignment without a partition at that prior is taken as one group.
#'
#' With `threshold = "multiple"`, the best partition of each bootstrap
#' alignment is chosen. The choice often jumps between coarse and fine
#' partitions, which gives wide intervals and low support.
#'
#' **Warnings.** The messages of [abgd()] are not shown for the bootstrap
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
#' described in [locmin_ci()]. `threshold` holds the priors.
#'
#' @author
#' Tomas Hrbek.
#'
#' @seealso [abgd()], [locmin_ci()]; [asap_ci()], [tcs_ci()], [kot_ci()] and
#'   [resl_ci()] for the other distance-based methods, [mptp_ci()] and
#'   [ptp_ci()] for mPTP and PTP on bootstrap trees, [gmyc_ci()] and
#'   [bgmyc_ci()] for GMYC and bGMYC.
#'
#' @examples
#' \donttest{
#' # few replicates, to be quick; use 100 or more in an analysis
#' ci <- abgd_ci(geophagus, reps = 5, plot = FALSE)
#' ci
#' attr(ci, "count_summary")
#' attr(ci, "group_support")
#' }
#' @export
abgd_ci <- function(dna, block = 1, reps = 100, threshold = NULL, haps = NULL,
                    method = c("frequency", "majority", "loose", "greedy", "adams"),
                    level = c("support", "fine", "coarse"),
                    n_match = NULL, conf_level = 0.95, plot = TRUE,
                    delimname = "abgd", plot_file = NULL, type = c("recursive", "initial"), ...) {
  dots <- .check_ci_dots(list(...), "abgd_ci")
  type <- match.arg(type)
  multiple <- .check_ci_threshold(threshold)
  run <- function(x) do.call(abgd, c(list(x), dots))
  one_group <- function(a) stats::setNames(rep(1L, length(a$taxa)), a$taxa)
  # the partition at the prior nearest to p on the logarithmic grid; ABGD
  # stops at the first prior that gives one group
  at_prior <- function(a, p) {
    k <- a[[type]]
    beyond <- log(p) - log(max(k$prior)) > 1e-6
    if (beyond && k$n_groups[nrow(k)] == 1L) return(list(group = one_group(a), threshold = p))
    i <- which.min(abs(log(k$prior) - log(p)))
    list(group = k$partition[[i]], threshold = k$prior[i])
  }
  best <- function(a) {
    if (all(a[[type]]$n_groups <= 1L)) {
      return(list(group = one_group(a), threshold = a[[type]]$prior[1L]))
    }
    b <- best_partition(a, pass = type)
    list(group = b$partition, threshold = b$prior_range[1L])
  }

  observe <- function(dna, d) {
    a <- run(dna)
    if (is.numeric(threshold)) return(at_prior(a, threshold))
    o <- best(a)
    if (!multiple) {
      cli::cli_inform("Using the prior of the best partition of {.arg dna}, {.val {signif(o$threshold, 4)}}, as {.arg threshold}.")
    }
    o
  }
  fit <- function(x, d, thr) if (multiple) best(run(x)) else at_prior(run(x), thr)

  .delim_ci(dna, block, reps, haps, if (missing(method)) NULL else method, level, n_match,
            conf_level, plot, delimname, plot_file, title = "ABGD", thr_name = "prior",
            observe = observe, fit = fit, dist_fun = .pairs_comparable,
            refit = multiple, unaligned = "abgd(dna)")
}
