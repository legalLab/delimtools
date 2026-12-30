# The help page of the distance-based *_ci() functions, and the print method of
# the class `delim_ci`, the result of all the *_ci() functions. Their shared
# code is in shared_internal.R.


# Help page shared by abgd_ci(), asap_ci(), tcs_ci(), kot_ci() and resl_ci(),
# each in its own file; locmin_ci() has its own page.

#' Bootstrap Confidence and Group Support for Distance-Based Delimitations
#'
#' @description
#' `abgd_ci()`, `asap_ci()`, `tcs_ci()`, `kot_ci()` and `resl_ci()` do for
#' [abgd()], [asap()], [tcs()], [kot()] and [resl()] what [locmin_ci()] does
#' for Local Minima: they delimit species on an alignment, then on `reps`
#' bootstrap alignments ([boot_dna()]), and give the number of groups with
#' its interval, the consensus of the bootstrap delimitations
#' ([delim_consensus()]), and the support of each group.
#'
#' @inheritParams locmin_ci
#' @param threshold The threshold of the method, used for the alignment and
#'   for every bootstrap alignment.
#'   * `abgd_ci()`: the prior maximal distance within species (one of those
#'     analysed by [abgd()]; the nearest is used).
#'   * `asap_ci()`: the distance below which sequences are joined.
#'
#'   For both, `NULL` (default) takes that of the best partition of the
#'   alignment ([best_partition()]), and `"multiple"` lets the method choose
#'   its best partition again for each bootstrap alignment.
#'   * `kot_ci()`: the K/\eqn{\theta}{theta} ratio of [kot()] (default 4).
#'   * `resl_ci()`: the distance threshold of [resl()] (default 0.022).
#' @param type For `abgd_ci()`: the `"recursive"` (default) or `"initial"`
#'   partitions of [abgd()].
#' @param ... Further arguments of [abgd()], [asap()], [tcs()], [kot()] or
#'   [resl()], such as `model`. Not `kmer` or `kmer_args`, as the bootstrap
#'   needs the columns of an alignment.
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
#' vary with the sites sampled and not with the choice of the threshold:
#' * ABGD analyses a series of priors, and [best_partition()] takes that of
#'   the longest run of priors with the same number of groups. The first
#'   prior of the run is kept: every bootstrap alignment is delimited by
#'   [abgd()] and its partition at that prior is taken. The barcode gap
#'   itself is found again for each. ABGD stops at the first prior that
#'   gives one group, so a bootstrap alignment without a partition at that
#'   prior is taken as one group.
#' * ASAP ranks the partitions at a series of distances. The distance of the
#'   best one is kept (`d_jump` in the result of [asap()]), and every
#'   bootstrap alignment is partitioned at that distance, without ranking.
#' * TCS has a connection limit that depends only on the length of the
#'   alignment and `prob`, so it is the same for every bootstrap alignment.
#' * K/\eqn{\theta}{theta} and RESL have a fixed threshold. For K/theta, K,
#'   theta and, unless `tree` is given, the tree are computed again for each
#'   bootstrap alignment.
#'
#' With `threshold = "multiple"`, `abgd_ci()` and `asap_ci()` choose the best
#' partition of each bootstrap alignment. The choice often jumps between
#' coarse and fine partitions, which gives wide intervals and low support.
#' `asap_ci()` then draws random numbers for the tests of ASAP too, so use
#' [set.seed()] to repeat a result.
#'
#' **Warnings.** The messages of the methods are not shown for the bootstrap
#' alignments; their warnings are shown once, with the number of bootstrap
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
#' described in [locmin_ci()]. `threshold` holds the priors for `abgd_ci()`,
#' the distances for `asap_ci()` and `resl_ci()`, the connection limits for
#' `tcs_ci()` and the ratios for `kot_ci()`.
#'
#' @author
#' Tomas Hrbek.
#'
#' @seealso [locmin_ci()], [mptp_ci()] for PTP and mPTP on bootstrap trees,
#'   [gmyc_ci()] and [bgmyc_ci()] for GMYC and bGMYC.
#'
#' @examples
#' \donttest{
#' ci <- tcs_ci(geophagus, reps = 10, plot = FALSE)
#' ci
#' attr(ci, "group_support")
#' }
#' @name distance_ci
#' @order 1
NULL


#' @export
print.delim_ci <- function(x, ...) {
  cs <- attr(x, "count_summary")
  gs <- attr(x, "group_support")
  ss <- attr(x, "sample_support")
  # after a change of rows or columns the summaries no longer describe the table
  has_obs <- !is.null(cs) && !is.na(cs$observed)
  if (is.null(cs) || is.null(gs) || ncol(x) != 2L + has_obs || !identical(x$labels, ss$labels)) {
    class(x) <- setdiff(class(x), "delim_ci")
    print(x, ...)
    return(invisible(x))
  }
  reps <- attr(x, "reps")
  info <- attr(x, "delimitation")
  one <- info[["data"]]
  many <- info[["replicates"]]
  each <- sub("s$", "", many)
  thr <- attr(x, "threshold")
  thr_boot <- if (has_obs) thr[-1L] else thr
  cli::cat_line(info[["title"]], " with ", reps, " ", many)
  cli::cat_line("  Threshold: ", info[["threshold"]], " ",
                if (info[["refit"]] == "yes")
                  paste0(if (has_obs) paste0(signif(thr[[1L]], 4), " in the ", one, "; "),
                         "found again for each ", each, ", ",
                         signif(min(thr_boot), 4), " to ", signif(max(thr_boot), 4))
                else paste0(signif(thr[[1L]], 4), ", the same for every ", each))
  cli::cat_line("  Groups: ", if (has_obs) paste0(cs$observed, " in the ", one, "; "),
                info[["kind"]], " mean ", round(cs$mean, 1),
                ", median ", cs$median, ", SD ", round(cs$sd, 1))
  cli::cat_line("    ", round(100 * cs$conf_level), "% interval ", cs$lower, "-", cs$upper,
                ", range ", cs$min, "-", cs$max)
  cg <- gs[gs$consensus, ]
  cli::cat_line("  Consensus (", attr(x, "method"),
                if (!is.null(attr(x, "n_match"))) paste0(", in at least ", attr(x, "n_match"), " of ", reps),
                "): ",
                sum(gs$consensus), " groups; ", sum(is.na(ss$consensus)), " samples without consensus")
  if (nrow(cg)) {
    cli::cat_line("    support of its groups ", round(100 * min(cg$support)), "-",
                  round(100 * max(cg$support)), "%; ", sum(cg$support > 0.5), " in more than half")
  }
  og <- if (has_obs) gs[gs$observed, ] else gs
  cli::cat_line("  Support of the ", nrow(og), " groups of the ", if (has_obs) one else "consensus", ": ",
                sum(og$support >= 0.95), " at 95% or more, ", sum(og$support >= 0.7),
                " at 70% or more, ", sum(og$support >= 0.5), " at 50% or more")
  cli::cat_line("  Mean Jaccard: ", sum(og$jaccard >= 0.75), " stable (0.75 or more), ",
                sum(og$jaccard > 0.5 & og$jaccard < 0.75), " doubtful, ",
                sum(og$jaccard <= 0.5), " dissolved (0.5 or less)")
  d <- sum(attr(x, "discarded"))
  if (d > 0) cli::cat_line("  Bootstrap alignments discarded and drawn again: ", d)
  cli::cat_line("  Details: attr(x, \"group_support\"), attr(x, \"sample_support\")")
  y <- x
  class(y) <- setdiff(class(y), "delim_ci")
  print(y, ...)
  invisible(x)
}
