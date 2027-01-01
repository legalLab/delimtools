#' Bootstrap Confidence and Group Support for Local Minima
#'
#' @description
#' `locmin_ci()` delimits species by Local Minima ([locmin_tbl()]) on an
#' alignment, then on `reps` bootstrap alignments ([boot_dna()]), and
#' summarises them: the number of groups of each delimitation with its
#' interval, the consensus of the bootstrap delimitations
#' ([delim_consensus()], by default its `"frequency"` method), and the
#' support of each group. It returns the delimitation and its consensus as a tibble that can
#' be joined with other delimitations ([join_delim()]) and drawn with
#' [delim_autoplot()].
#'
#' @param dna An aligned [DNAbin][ape::DNAbin] object (a matrix, or a list
#'   of sequences of the same length), or a path to an aligned FASTA file.
#'   Unaligned sequences have no columns to resample: to delimit them without
#'   a bootstrap, use [locmin_tbl()] with the distances of [kmer_dist()].
#' @param block integer. Number of contiguous columns resampled together
#'   (see [boot_dna()]). Default to 1.
#' @param reps Number of bootstrap replicates. Default to 100.
#' @param threshold Distance cutoff for clustering: `NULL` (default), the
#'   first local minimum of the distances of the original alignment
#'   ([localMinima][spider::localMinima]), used for it
#'   and for every bootstrap alignment, and reported in a message; a number,
#'   used in the same way; or
#'   `"multiple"`, the first local minimum of each one's distances, so the
#'   interval includes the uncertainty of the threshold.
#' @param haps Optional. Labels to keep (see [locmin_tbl()]), such as the
#'   haplotypes of [hap_tbl()].
#' @param method,level The consensus of the bootstrap delimitations, and how
#'   nested groups are resolved: see [delim_consensus()]. Default to
#'   `"frequency"` and `"support"`, as there.
#' @param n_match For `method = "majority"`: number of bootstrap
#'   delimitations in which a group must be found to be in the consensus.
#'   Default `NULL`: more than half of them (`floor(reps / 2) + 1`). Giving
#'   `n_match` without `method` selects `"majority"`, as in
#'   [delim_consensus()]; the other methods ignore it, with a warning.
#' @param conf_level Probability of the interval of the number of groups. Default
#'   to 0.95.
#' @param plot Logical. Draw the number of groups of the bootstrap
#'   delimitations and the support of the groups? Default to `TRUE`; needs
#'   \pkg{ggplot2}, and \pkg{patchwork} to draw both in one figure.
#' @param delimname Character. Name of the delimitation column; the
#'   consensus is named `"{delimname}_consensus"`. Default to `"locmin"`.
#' @param plot_file Optional. Path of the files in which to save the figure,
#'   such as `"results/locmin"`: it is written both as PDF
#'   (`results/locmin.pdf`) and as SVG (`results/locmin.svg`, which needs
#'   \pkg{svglite}). An extension `.pdf` or `.svg` is dropped, the folder
#'   must exist, and existing files are overwritten. It also works with
#'   `plot = FALSE`, which then only does not draw the figure on the
#'   screen. Default `NULL`: no file.
#' @param ... Further arguments to be passed to [dist.dna][ape::dist.dna],
#'   such as `model`. `pairwise.deletion` defaults to `TRUE` here.
#'
#' @details
#' **Delimitations.** The distances of the alignment are computed by
#' [dist.dna][ape::dist.dna] with the arguments in `...`, and the
#' delimitation by [locmin_tbl()]. Each bootstrap alignment has the same
#' sequences, with columns resampled with replacement, and is delimited in
#' the same way, by default at the same threshold: the first local minimum
#' of the original alignment. `pairwise.deletion = TRUE` by default, as with the default
#' of `dist.dna()` (`FALSE`) only the columns without a gap or N in any
#' sequence are used (see [locmin_tbl()]).
#'
#' **Checks.** As [boot_dna()], `locmin_ci()` first checks that every two
#' sequences overlap, and stops with a report of the groups of sequences
#' that do not; it also stops if the alignment gives undefined distances
#' (`NA` or `NaN`). A bootstrap alignment in which two sequences lose every
#' column in common, a sequence keeps none, or a pair has no distance, is
#' discarded and drawn again, so `reps` are always used; a warning says how
#' many were discarded. After 10 discarded draws in a row, it warns that the
#' dataset is fragile and stops. Sequences that overlap by few sites pass
#' the check, but their distances rest on those sites.
#'
#' **Number of groups.** The number of groups of the delimitation of the
#' alignment is given with the mean, median, standard deviation, range and
#' the `conf_level` interval of the numbers of groups of the bootstrap
#' delimitations (its limits are observed numbers: quantiles of type 1, see
#' [quantile][stats::quantile]).
#'
#' **Consensus.** The bootstrap delimitations (not that of the alignment)
#' are joined by [join_delim()], which gives a group the same name wherever
#' it is found, and summarised by [delim_consensus()]. With `method =
#' "frequency"` (default), a group is kept if it is found, with exactly the
#' same samples, in more bootstrap delimitations than any group that
#' conflicts with it (shares samples with it, neither containing the
#' other), even if in fewer than half of them: read the consensus with the
#' support of its groups. With `"majority"`, a group must be found in at
#' least `n_match` of them. Samples of no group kept get `NA` (no
#' consensus).
#'
#' **Group support.** For each group of the delimitation of the alignment and
#' of the consensus:
#' * `support`: the proportion of the bootstrap delimitations that have the
#'   group with exactly the same samples (as bootstrap support of a clade);
#' * `jaccard`: the mean, over the bootstrap delimitations, of the Jaccard
#'   similarity of the group with the most similar bootstrap group (the
#'   samples shared divided by the samples of either). It is 1 when the
#'   group is always found, and stays high when it loses or gains only a few
#'   samples, where `support` falls to 0. Hennig (2007) took a mean Jaccard
#'   of 0.75 or more as a stable group, and 0.5 or less as one that
#'   dissolves.
#'
#' For each sample, `support` is the proportion of the bootstrap
#' delimitations that put it in exactly its group of the delimitation of the
#' alignment, and `jaccard` the mean Jaccard similarity of that group with
#' the sample's group in each bootstrap delimitation.
#'
#' **Drawing.** The result is a tibble with `labels` and two partitions, so
#' `delim_autoplot(x, tr, consensus = FALSE)` draws the delimitation of the
#' alignment and its consensus next to a tree with the same tips (use `haps`
#' to keep only these); the samples without consensus are marked. To join
#' the consensus with other delimitations, keep `labels` and its column. With `plot = TRUE`, `locmin_ci()` draws the number
#' of groups of the bootstrap delimitations and the support of the groups of
#' the delimitation of the alignment.
#'
#' @return
#' An object of class `delim_ci`, a [tbl_df][tibble::tbl_df] with the
#' columns `labels`, `delimname` (the delimitation of the alignment) and
#' `"{delimname}_consensus"` (the consensus), whose groups are named
#' `sp1`, `sp2`, ... (a group has the same name in both, and in
#' `replicates`).
#' Printing it gives the summaries below and then the table. Its
#' attributes are:
#' \describe{
#'   \item{`counts`}{Integer vector: the number of groups of the
#'     delimitation of the alignment (`observed`), then of each bootstrap
#'     delimitation (`boot_1`, ...).}
#'   \item{`count_summary`}{Tibble with `observed`, `mean`, `median`, `sd`,
#'     `lower`, `upper` (the `conf_level` interval), `min`, `max` and
#'     `conf_level`.}
#'   \item{`group_support`}{Tibble with one row per group of the
#'     delimitation or of the consensus: `group`, `n` (samples), `support`,
#'     `jaccard`, `observed` and `consensus` (whether the group is in each).}
#'   \item{`sample_support`}{Tibble with `labels`, `group`, `consensus`,
#'     `support` and `jaccard`.}
#'   \item{`replicates`}{Tibble of the bootstrap delimitations: `labels`
#'     and `boot_1`, `boot_2`, ..., named as the result.}
#'   \item{`threshold`}{Thresholds used: `observed`, then each bootstrap
#'     delimitation.}
#'   \item{`method`, `n_match`, `reps`, `block`, `discarded`}{The consensus
#'     method and its threshold (`"majority"` only), the numbers of bootstrap alignments and columns per block, and the
#'     numbers of draws discarded by reason.}
#'   \item{`plot`}{The figure, or `NULL` if it was neither drawn nor saved.}
#' }
#' Up to 0.4.3.9043 `locmin_ci()` returned only the vector now in `counts`.
#'
#' @references
#' Hennig C. 2007. Cluster-wise assessment of cluster stability.
#' \emph{Computational Statistics & Data Analysis} 52: 258-271.
#'
#' @author
#' Pedro S. Bittencourt, Rupert A. Collins, Tomas Hrbek.
#'
#' @seealso [abgd_ci()], [asap_ci()], [tcs_ci()], [kot_ci()] and [resl_ci()]
#'   for the same analysis with ABGD, ASAP, TCS,
#'   K/theta and RESL; [locmin_tbl()], [boot_dna()], [delim_consensus()],
#'   [delim_autoplot()], [mptp_ci()] and [ptp_ci()] for mPTP and PTP on bootstrap
#'   trees, [gmyc_ci()] and [bgmyc_ci()] for GMYC and bGMYC.
#'
#' @examples
#' \donttest{
#' ci <- locmin_ci(geophagus, reps = 20, model = "raw", plot = FALSE)
#' ci
#' attr(ci, "count_summary")
#' attr(ci, "group_support")
#' }
#'
#' @export
locmin_ci <- function(dna, block = 1, reps = 100, threshold = NULL, haps = NULL,
                      method = c("frequency", "majority", "loose", "greedy", "adams"),
                      level = c("support", "fine", "coarse"),
                      n_match = NULL, conf_level = 0.95, plot = TRUE,
                      delimname = "locmin", plot_file = NULL, ...) {
  multiple <- .check_ci_threshold(threshold)
  # distances: dist.dna with pairwise deletion unless asked otherwise
  dots <- list(...)
  if (is.null(dots$pairwise.deletion)) dots$pairwise.deletion <- TRUE
  groups <- function(d, thr) {
    p <- locmin_tbl(d, thr)
    stats::setNames(p$locmin, p$labels)
  }

  observe <- function(dna, d) {
    thr <- if (is.numeric(threshold)) threshold else .first_local_min(d)
    if (is.na(thr)) {
      cli::cli_abort("The distances of {.arg dna} have no local minimum: give {.arg threshold} as a number.", call = NULL)
    }
    if (is.null(threshold)) {
      cli::cli_inform("Using the first local minimum of the distances of {.arg dna}, {.val {signif(thr, 4)}}, as {.arg threshold}.")
    }
    list(group = groups(d, thr), threshold = thr)
  }
  fit <- function(x, d, thr) {
    if (multiple) {
      own <- .first_local_min(d)
      if (is.na(own)) cli::cli_warn("No local minimum, so the threshold of the alignment was used.") else thr <- own
    }
    list(group = groups(d, thr), threshold = thr)
  }

  .delim_ci(dna, block, reps, haps, if (missing(method)) NULL else method, level, n_match,
            conf_level, plot, delimname, plot_file, title = "Local Minima", thr_name = "distance",
            observe = observe, fit = fit,
            dist_fun = function(x) do.call(ape::dist.dna, c(list(x), dots)),
            refit = multiple, unaligned = "locmin_tbl(kmer_dist(dna))")
}
