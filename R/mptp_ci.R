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
#'   objects.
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
#' boots <- system.file("extdata", "geophagus_bootstraps.nwk", package = "delimtools")
#' ml <- system.file("extdata", "geophagus_raxml.nwk", package = "delimtools")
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
#' ptp_ci(geophagus_bootstraps, outgroup = og, plot = FALSE)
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


#' Read one or more trees, as a list of phylo objects
#' @keywords internal
#' @noRd
.read_ci_trees <- function(x, arg, call = rlang::caller_env()) {
  if (is.character(x) && length(x) == 1L && !is.na(x)) {
    if (!file.exists(x)) cli::cli_abort("File not found: {.file {x}}.", call = call)
    path <- x
    nexus <- any(grepl("^\\s*#NEXUS", readLines(path, n = 1L, warn = FALSE), ignore.case = TRUE))
    x <- tryCatch(if (nexus) ape::read.nexus(path) else ape::read.tree(path),
                  error = function(e) NULL, warning = function(w) NULL)
    if (is.null(x)) {
      cli::cli_abort("{.arg {arg}} could not be read as a {if (nexus) 'NEXUS' else 'Newick'} file: {.file {path}}.", call = call)
    }
  }
  if (inherits(x, c("phylo", "treedata"))) x <- list(x)
  ok <- is.list(x) && length(x) > 0L
  if (ok) {
    # [[ ]] gives each tree of a multiPhylo its tip labels
    x <- lapply(seq_along(x), function(i) {
      if (inherits(x[[i]], "treedata")) ape::as.phylo(x[[i]]) else x[[i]]
    })
    ok <- all(vapply(x, inherits, NA, "phylo"))
  }
  if (!ok) {
    what <- if (arg == "tree") "a {.cls phylo} or a {.cls treedata} object"
            else "a {.cls multiPhylo} object or a list of trees"
    cli::cli_abort(paste0("{.arg {arg}} must be the path to a Newick or NEXUS file, ", what, "."), call = call)
  }
  x
}


#' Number of trees to analyse: a whole number of 2 or more, or Inf
#' @keywords internal
#' @noRd
.check_n_trees <- function(n_trees, call = rlang::caller_env()) {
  if (identical(n_trees, Inf)) return(Inf)
  .check_count(n_trees, "n_trees", min = 2L, call = call)
}


#' Check that the trees can be delimited and compared
#'
#' @param name What each of `boots` is called.
#' @param needs The kind of tree that the method needs.
#' @param ultrametric `NULL`, or the tolerance if they must be ultrametric.
#' @param long_tips Must the branches of the tips be longer than zero?
#' @param index Numbers of `boots`, for the messages.
#' @keywords internal
#' @noRd
.check_ci_trees <- function(boots, ml, name = "bootstrap tree", needs = "phylograms",
                            ultrametric = NULL, long_tips = FALSE, index = seq_along(boots),
                            call = rlang::caller_env()) {
  trees <- c(ml, boots)
  nm <- c(if (!is.null(ml)) "tree", paste(name, index))
  stop_if <- function(bad, problem, hint = NULL) {
    if (!any(bad)) return(invisible(NULL))
    which_bad <- nm[bad]
    more <- if (length(which_bad) > 5L) paste0(" and ", length(which_bad) - 5L, " more")
    cli::cli_abort(c(problem, "x" = paste0(paste(utils::head(which_bad, 5L), collapse = ", "), more, "."),
                     if (!is.null(hint)) c("i" = hint)), call = call)
  }
  stop_if(vapply(trees, function(t) is.null(t$edge.length) || anyNA(t$edge.length), NA),
          "Trees must have branch lengths.", paste0("The method needs ", needs, "."))
  tips <- lapply(trees, function(t) t$tip.label)
  stop_if(vapply(tips, function(t) anyDuplicated(t) > 0L, NA), "Tip labels of a tree must be unique.")
  stop_if(lengths(tips) < 3L, "Trees must have three or more tips.")
  bad <- !vapply(tips, setequal, NA, tips[[1L]])
  stop_if(bad, paste0("All trees must have the same tips as the ", if (is.null(ml)) "first." else "one in {.arg tree}."))
  stop_if(!vapply(trees, ape::is.binary, NA), "Trees must be binary: some have polytomies.",
          "Resolve them first, e.g. with {.code ape::multi2di()}.")
  if (!is.null(ultrametric)) {
    stop_if(!vapply(trees, ape::is.rooted, NA), "Trees must be rooted.")
    stop_if(!vapply(trees, ape::is.ultrametric, NA, tol = ultrametric), "Trees must be ultrametric.")
  }
  if (long_tips) {
    stop_if(vapply(trees, function(t) any(t$edge.length[t$edge[, 2L] <= length(t$tip.label)] == 0), NA),
            "The branches of the tips must be longer than zero.", "Use unique haplotypes.")
  }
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


#' Unroot the trees, to root them on an outgroup
#' @keywords internal
#' @noRd
.root_free <- function(trees, outgroup, has_tree, call = rlang::caller_env()) {
  if (!is.character(outgroup) || !length(outgroup) || anyNA(outgroup)) {
    cli::cli_abort("{.arg outgroup} must be one or more tip labels.", call = call)
  }
  # also accepts the comma-separated form of mptp()
  outgroup <- unlist(strsplit(outgroup, ",", fixed = TRUE))
  lost <- setdiff(outgroup, trees[[1L]]$tip.label)
  if (length(lost)) {
    where <- if (length(trees) == 1L) "{.arg tree}" else "the trees"
    cli::cli_abort(paste0("{.arg outgroup} is not in ", where, ": {.val {lost}}."), call = call)
  }
  trees <- lapply(trees, function(t) if (ape::is.rooted(t)) ape::unroot(t) else t)
  if (length(outgroup) > 1L) {
    ok <- vapply(trees, function(t) ape::is.monophyletic(t, outgroup, reroot = TRUE), NA)
    if (has_tree && !ok[1L]) {
      cli::cli_abort("{.arg outgroup} is not a clade in {.arg tree}, which cannot be rooted on it.", call = call)
    }
    if (!all(ok)) {
      cli::cli_abort(c("{.arg outgroup} is not a clade in {sum(!ok)} of the {length(ok) - has_tree} bootstrap trees, which cannot be rooted on it.",
                       "i" = "Give another outgroup, or a single tip."), call = call)
    }
  }
  trees
}


#' Arguments that mptp_ci() does not take
#' @keywords internal
#' @noRd
.check_mptp_dots <- function(dots, fun, call = rlang::caller_env()) {
  now <- c(infile = "{.arg infile} is now {.arg tree}, after {.arg bootstraps}.",
           minbrlen = "{.arg minbrlen} is now {.arg minbr}, as in {.fn mptp}.",
           exe = "{.arg exe} is not needed: the delimitation is done by {.fn mptp}.",
           outfolder = "{.arg outfolder} is not needed: no file is written.",
           webserver = "{.arg webserver} is not used: the delimitation is done by {.fn mptp}.")
  nms <- names(dots)
  if (length(dots) && (is.null(nms) || any(nms == ""))) {
    cli::cli_abort("The arguments after {.arg plot_file} must be named.", call = call)
  }
  old <- intersect(nms, names(now))
  bad <- setdiff(nms, c("outgroup", "outgroup_crop", "pvalue", "seed", old))
  if (length(old) || length(bad)) {
    unknown <- c(old, bad)
    cli::cli_abort(c("{cli::qty(length(unknown))}Unknown argument{?s} of {.fn {fun}}: {.arg {unknown}}.",
                     stats::setNames(now[old], rep("i", length(old)))), call = call)
  }
  invisible(dots)
}
