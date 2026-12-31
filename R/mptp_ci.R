#' Bootstrap Confidence and Group Support for mPTP and PTP
#'
#' @description
#' `mptp_ci()` delimits species by mPTP ([mptp()]) on every tree of a set of
#' bootstrap phylograms, and summarises the delimitations as [locmin_ci()]
#' does for bootstrap alignments: the number of groups with its interval,
#' the consensus ([delim_consensus()]), and the support of each group. With
#' `tree`, the maximum likelihood phylogram of the same sequences is
#' delimited too, and compared with the bootstrap.
#'
#' `ptp_ci()` is the same function with the single-rate PTP model as default
#' (`method = "single"`), as [ptp()] is of [mptp()].
#'
#' @param bootstraps The bootstrap phylograms: the path to a Newick or NEXUS file
#'   with all of them (such as the `.bootstraps` file of RAxML-NG), or a
#'   [multiPhylo][ape::multiphylo] object or list of `phylo` or `treedata`
#'   objects, including the `treedataList` of \pkg{treeio}.
#' @param tree Optional. The maximum likelihood phylogram, with the same tips:
#'   the path to a Newick or NEXUS file, a `phylo` or a `treedata` object. Default
#'   `NULL`: only the bootstrap trees are analysed, and the support is that
#'   of the groups of the consensus.
#' @param method The model of [mptp()]: `"multi"` (multi-rate, mPTP) or
#'   `"single"` (single-rate, PTP). The first is the default of `mptp_ci()`
#'   and the second that of `ptp_ci()`. Not to be confused with `method` of
#'   [locmin_ci()], which here is `consensus`.
#' @param minbr Minimum branch length: branches of this length or shorter are
#'   ignored (see [mptp()]). A number, used for every tree (default 0.0001);
#'   `NULL`, the smallest tip-to-tip distance in `tree` ([min_brlen()]), used
#'   for every tree and reported in a message; or `"multiple"`, the smallest
#'   tip-to-tip distance of each tree.
#' @param n_trees Largest number of bootstrap trees to analyse. Default `Inf`:
#'   all of them. If `bootstraps` has more than `n_trees`, the first `n_trees`
#'   are used.
#' @param haps Optional. Labels to keep.
#' @param consensus,level The consensus of the bootstrap delimitations
#'   (`method` of [delim_consensus()]), and how nested groups are resolved.
#'   Default to `"frequency"` and `"support"`, as there.
#' @param n_match For `consensus = "majority"`: number of bootstrap
#'   delimitations in which a group must be found to be in the consensus.
#'   Default `NULL`: more than half of them. Giving `n_match` without
#'   `consensus` selects `"majority"`.
#' @param delimname Character. Name of the delimitation column; the
#'   consensus is named `"{delimname}_consensus"`. Default to `"mptp"` or
#'   `"ptp"`.
#' @param ... Further arguments of [mptp()]: `outgroup` (one or more tips,
#'   see Details), `outgroup_crop`, `pvalue` and `seed`.
#' @inheritParams locmin_ci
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
#' Up to 0.4.3.9044 `mptp_ci()` ran the mPTP executable and returned only
#' the vector now in `counts`.
#'
#' @author
#' Pedro S. Bittencourt, Rupert A. Collins, Tomas Hrbek.
#'
#' @inherit mptp references
#'
#' @seealso [mptp()], [ptp()], [delim_consensus()], [delim_autoplot()];
#'   [locmin_ci()] and [distance_ci] for distance-based methods,
#'   [gmyc_ci()] and [bgmyc_ci()] for GMYC and bGMYC.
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
#' ci <- mptp_ci(boots, tree = ml, outgroup = og, plot = FALSE)
#' ci
#' attr(ci, "count_summary")
#' attr(ci, "group_support")
#'
#' # single-rate PTP, from the bootstrap trees only
#' ptp_ci(geophagus_raxml_bootstrap, outgroup = og, plot = FALSE)
#' }
#'
#' @export
mptp_ci <- function(bootstraps, tree = NULL, method = c("multi", "single"),
                    minbr = 0.0001, n_trees = Inf, haps = NULL,
                    consensus = c("frequency", "majority", "loose", "greedy", "adams"),
                    level = c("support", "fine", "coarse"),
                    n_match = NULL, conf_level = 0.95, plot = TRUE,
                    delimname = "mptp", plot_file = NULL, ...) {
  dots <- list(...)
  .check_mptp_dots(dots, "mptp_ci")
  method <- match.arg(method)
  if (missing(consensus)) consensus <- NULL
  multiple <- identical(minbr, "multiple")
  if (!is.null(minbr) && !multiple &&
      (!is.numeric(minbr) || length(minbr) != 1L || is.na(minbr) || minbr < 0)) {
    cli::cli_abort(c("{.arg minbr} must be a non-negative number, {.code NULL} or {.val multiple}.",
                     "x" = "You've supplied {.val {minbr}}."))
  }
  if (is.null(minbr) && is.null(tree)) {
    cli::cli_abort(c("{.code minbr = NULL} takes the smallest distance of {.arg tree}, which is not given.",
                     "i" = "Give {.arg tree}, a number, or {.val multiple}."))
  }

  n_trees <- .check_n_trees(n_trees)
  boots <- .read_ci_trees(bootstraps, "bootstraps")
  reps <- length(boots)
  if (reps < 2L) {
    cli::cli_abort(c("{.arg bootstraps} must have two or more trees.",
                     "x" = "It has {reps}.",
                     "i" = "The bootstrap trees are the first argument, and the maximum likelihood tree is {.arg tree}."))
  }
  if (reps > n_trees) {
    cli::cli_inform("Using the first {n_trees} of the {reps} bootstrap trees.")
    boots <- boots[seq_len(n_trees)]
    reps <- length(boots)
  }
  ml <- NULL
  if (!is.null(tree)) {
    ml <- .read_ci_trees(tree, "tree")
    if (length(ml) != 1L) {
      cli::cli_abort(c("{.arg tree} must be one tree.", "x" = "It has {length(ml)}.",
                       "i" = "The bootstrap trees are the first argument, {.arg bootstraps}."))
    }
  }
  .check_ci_trees(boots, ml)
  opt <- .check_ci_args(consensus, level, n_match, conf_level, delimname, plot_file, reps,
                        arg = "consensus")

  if (is.null(dots$outgroup)) {
    .check_ci_roots(boots, ml)
  } else {
    # checked here for all the trees, before any is delimited
    all_trees <- .root_free(c(ml, boots), dots$outgroup, has_tree = !is.null(ml))
    dots$outgroup <- paste(dots$outgroup, collapse = ",")
    if (!is.null(ml)) ml <- all_trees[1L]
    boots <- if (is.null(ml)) all_trees else all_trees[-1L]
  }

  smallest <- function(tr) min(stats::as.dist(ape::cophenetic.phylo(tr)))
  if (is.null(minbr)) {
    minbr <- smallest(ml[[1L]])
    cli::cli_inform("Using the smallest tip-to-tip distance of {.arg tree}, {.val {signif(minbr, 4)}}, as {.arg minbr}.")
  }
  fit <- function(tr) {
    thr <- if (multiple) smallest(tr) else minbr
    m <- do.call(mptp, c(list(tr, method = method, minbr = thr, quiet = TRUE), dots))
    group <- stats::setNames(m$assignments[[2L]], m$assignments$labels)
    list(group = group, threshold = thr, passed = m$lrt_passed)
  }

  warned <- character(0)
  o <- NULL
  if (!is.null(ml)) {
    # its messages (the rooting) are given above
    o <- suppressMessages(fit(ml[[1L]]))
    if (!o$passed) {
      cli::cli_warn("The likelihood ratio test of {.arg tree} is not significant: its delimitation is one group.")
    }
  }
  res <- vector("list", reps)
  for (r in seq_len(reps)) {
    f <- .fit_quietly(fit(boots[[r]]))
    warned <- c(warned, f$warnings)
    res[[r]] <- f$value
  }
  .warn_replicates(warned, reps, "bootstrap trees")
  failed <- sum(!vapply(res, function(f) f$passed, NA))
  if (failed > 0L) {
    cli::cli_inform("The likelihood ratio test is not significant for {failed} of the {reps} bootstrap trees, whose delimitation is one group.")
  }

  # the tips delimited (an outgroup may have been cropped), in the order of
  # `tree`, or of the first bootstrap tree
  ref <- if (is.null(o)) res[[1L]]$group else o$group
  tips <- if (is.null(ml)) boots[[1L]]$tip.label else ml[[1L]]$tip.label
  labs <- tips[tips %in% names(ref)]
  if (length(labs) != length(ref)) {
    cli::cli_abort(c("Some tip labels cannot be written in Newick format.",
                     "x" = "Changed by mPTP: {.val {utils::head(setdiff(tips, names(ref)), 5)}}.",
                     "i" = "Use labels without spaces, brackets, commas, colons, semicolons or quotes."))
  }
  if (!is.null(haps)) labs <- labs[labs %in% haps]
  if (!length(labs)) cli::cli_abort("No label of {.arg haps} is in the trees.")
  pick <- function(g) unname(g[labs])

  .ci_summary(labs, if (!is.null(o)) pick(o$group), lapply(res, function(f) pick(f$group)), opt,
              plot = plot, title = if (method == "multi") "mPTP" else "PTP",
              threshold = c(o$threshold, vapply(res, function(f) f$threshold, 0)),
              thr_name = "minimum branch length", refit = multiple,
              data_name = "tree", boot_name = "bootstrap trees")
}


#' Warn if the trees are not rooted in the same place
#' @keywords internal
#' @noRd
.check_ci_roots <- function(boots, ml) {
  trees <- c(ml, boots)
  rooted <- vapply(trees, ape::is.rooted, NA)
  hint <- c("i" = "The groups depend on the root: give {.arg outgroup} to root all the trees in the same way.")
  if (!all(rooted)) {
    n <- sum(!rooted)
    cli::cli_warn(c("{n} of the {length(trees)} trees {cli::qty(n)}{?is/are} unrooted, and mPTP roots each on its longest terminal branch, which can differ between trees.",
                    hint))
    return(invisible(NULL))
  }
  # the tips on the side of the root without the first tip
  first <- trees[[1L]]$tip.label[1L]
  split <- vapply(trees, function(t) {
    n <- length(t$tip.label)
    child <- t$edge[t$edge[, 1L] == n + 1L, 2L][1L]
    side <- if (child <= n) t$tip.label[child] else ape::extract.clade(t, child)$tip.label
    if (first %in% side) side <- setdiff(t$tip.label, side)
    paste(sort(side), collapse = "\r")
  }, "")
  if (is.null(ml)) {
    if (length(unique(split)) > 1L) {
      cli::cli_warn(c("The {length(boots)} bootstrap trees have {length(unique(split))} different roots.", hint))
    }
  } else if (any(split[-1L] != split[1L])) {
    cli::cli_warn(c("{sum(split[-1L] != split[1L])} of the {length(boots)} bootstrap trees are not rooted as {.arg tree}.", hint))
  }
  invisible(NULL)
}
