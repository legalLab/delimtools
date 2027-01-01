#' Bootstrap Confidence and Group Support for ASAP
#'
#' @description
#' `asap_ci()` does for [asap()] what [locmin_ci()] does for Local Minima: it
#' delimits species on an alignment, then on `reps` bootstrap alignments
#' ([boot_dna()]), and gives the number of groups with its interval, the
#' consensus of the bootstrap delimitations ([delim_consensus()]), and the
#' support of each group.
#'
#' @inheritParams locmin_ci
#' @param threshold The threshold of the method, used for the alignment and for
#'   every bootstrap alignment: the distance below which sequences are
#'   joined. `NULL` (default) takes that of the best partition of the
#'   alignment ([best_partition()]), and `"multiple"` lets the method choose
#'   its best partition again for each bootstrap alignment.
#' @param delimname Character. Name of the delimitation column; the
#'   consensus is named `"{delimname}_consensus"`. Default to `"asap"`.
#' @param ... Further arguments of [asap()], such as `model`. Not `kmer` or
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
#' vary with the sites sampled and not with the choice of the threshold. ASAP
#' ranks the partitions at a series of distances. The distance of the best one
#' is kept (`d_jump` in the result of [asap()]), and every bootstrap alignment
#' is partitioned at that distance, without ranking.
#'
#' With `threshold = "multiple"`, the best partition of each bootstrap
#' alignment is chosen. The choice often jumps between coarse and fine
#' partitions, which gives wide intervals and low support.
#' The tests of ASAP then draw random numbers for each too, so use
#' [set.seed()] to repeat a result.
#'
#' **Warnings.** The messages of [asap()] are not shown for the bootstrap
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
#' described in [locmin_ci()]. `threshold` holds the distances.
#'
#' @author
#' Tomas Hrbek.
#'
#' @seealso [asap()], [locmin_ci()]; [abgd_ci()], [tcs_ci()], [kot_ci()] and
#'   [resl_ci()] for the other distance-based methods, [mptp_ci()] and
#'   [ptp_ci()] for mPTP and PTP on bootstrap trees, [gmyc_ci()] and
#'   [bgmyc_ci()] for GMYC and bGMYC.
#'
#' @examples
#' \donttest{
#' # few replicates, to be quick; use 100 or more in an analysis
#' ci <- asap_ci(geophagus, reps = 5, plot = FALSE)
#' ci
#' attr(ci, "count_summary")
#' attr(ci, "group_support")
#' }
#' @export
asap_ci <- function(dna, block = 1, reps = 100, threshold = NULL, haps = NULL,
                    method = c("frequency", "majority", "loose", "greedy", "adams"),
                    level = c("support", "fine", "coarse"),
                    n_match = NULL, conf_level = 0.95, plot = TRUE,
                    delimname = "asap", plot_file = NULL, ...) {
  dots <- .check_ci_dots(list(...), "asap_ci")
  multiple <- .check_ci_threshold(threshold)
  run <- function(x) do.call(asap, c(list(x), dots))
  model <- if (is.null(dots$model)) "simple" else dots$model
  deletion <- if (is.null(dots$pairwise.deletion)) TRUE else dots$pairwise.deletion
  # ASAP's partition at a distance: single linkage of the pairs closer than it
  at_dist <- function(m, thr) list(group = .single_linkage(m, thr, strict = TRUE), threshold = thr)
  best <- function(x) {
    a <- run(x)
    if (is.null(a$best)) {
      return(list(group = stats::setNames(rep(1L, length(a$taxa)), a$taxa), threshold = NA_real_))
    }
    at_dist(a$dist_matrix, a$best$d_jump)
  }

  observe <- function(dna, d) {
    if (is.numeric(threshold)) return(at_dist(.asap_dist(dna, model, deletion), threshold))
    o <- best(dna)
    if (is.na(o$threshold)) {
      cli::cli_abort("ASAP found no partition of {.arg dna}: give {.arg threshold} as a number.", call = NULL)
    }
    if (!multiple) {
      cli::cli_inform("Using the distance of the best partition of {.arg dna}, {.val {signif(o$threshold, 4)}}, as {.arg threshold}.")
    }
    o
  }
  fit <- function(x, d, thr) if (multiple) best(x) else at_dist(.asap_dist(x, model, deletion), thr)

  .delim_ci(dna, block, reps, haps, if (missing(method)) NULL else method, level, n_match,
            conf_level, plot, delimname, plot_file, title = "ASAP", thr_name = "distance",
            observe = observe, fit = fit, dist_fun = .pairs_comparable,
            refit = multiple, unaligned = "asap(dna)")
}
