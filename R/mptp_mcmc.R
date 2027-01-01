# ── Internal: call the C++ engine ──────────────────────────────────────────────

# The checks of the tree, the rooting, .build_mptp_ml() and .mptp_one_group()
# are shared with mptp(), in shared_internal.R.
#' @keywords internal
.mptp_call_mcmc <- function(tree_file, outfile, outgroup, method,
                             minbr, pvalue, quiet, seed, crop,
                             mcmc_steps, mcmc_sample, mcmc_burnin,
                             mcmc_runs, mcmc_credible,
                             mcmc_startnull, mcmc_startrandom, mcmc_startml) {
  .Call(rmptp_mcmc,
        tree_file,
        outfile,
        outgroup,
        as.integer(method),
        as.double(minbr),
        as.double(pvalue),
        as.integer(quiet),
        as.double(seed),
        as.integer(crop),
        as.double(mcmc_steps),
        as.integer(mcmc_sample),
        as.double(mcmc_burnin),
        as.integer(mcmc_runs),
        as.double(mcmc_credible),
        as.integer(mcmc_startnull),
        as.integer(mcmc_startrandom),
        as.integer(mcmc_startml))
}

# ── Internal: build structured result from raw .Call() output ─────────────────

#' @keywords internal
.build_mptp_mcmc <- function(raw, method,
                              mcmc_steps, mcmc_sample, mcmc_burnin,
                              mcmc_runs, seed, tree) {
  ml_part <- .build_mptp_ml(raw, method)

  support <- data.frame(
    node_label = raw$support$node_label,
    support    = raw$support$support,
    node       = .match_nodes(tree, raw$assignments$taxon,
                              raw$support$first, raw$support$last),
    stringsAsFactors = FALSE
  )

  structure(
    list(
      n_species   = ml_part$n_species,
      method      = method,
      null_logl   = ml_part$null_logl,
      best_logl   = ml_part$best_logl,
      pvalue      = ml_part$pvalue,
      lrt_passed  = ml_part$lrt_passed,
      edge_count  = ml_part$edge_count,
      total_edges = ml_part$total_edges,
      assignments = ml_part$assignments,
      support     = support,
      mcmc_steps  = as.integer(mcmc_steps),
      mcmc_sample = as.integer(mcmc_sample),
      mcmc_burnin = as.integer(mcmc_burnin),
      mcmc_runs   = as.integer(mcmc_runs),
      seed        = as.integer(raw$seed)
    ),
    class = c("mptp_mcmc", "mptp_ml")
  )
}


# ── Public API ────────────────────────────────────────────────────────────────

#' Run mPTP species delimitation (MCMC)
#'
#' Calls the mPTP MCMC engine directly via \code{.Call()}. Returns ML species
#' assignments plus per-node posterior support values.
#'
#' @param tree A path to a Newick tree file (character), a \code{phylo}
#'   object from \pkg{ape}, or a \code{treedata} object (\pkg{treeio}),
#'   which is converted.  See \code{\link{mptp}} for details.
#' @param method Coalescent rate model: \code{"multi"} (default) or
#'   \code{"single"}.
#' @param mcmc_steps Integer. Total MCMC steps per run (default 1,000,000).
#' @param mcmc_sample Integer. Sampling frequency (default 1,000).
#' @param mcmc_burnin Integer. Steps discarded as burn-in (default 100,000).
#' @param mcmc_runs Integer. Number of independent runs (default 1).
#' @param mcmc_credible Numeric. Credible interval (default 0.95).
#' @param mcmc_startnull Logical. Start from the null (one-species) model.
#' @param mcmc_startrandom Logical. Start from a random delimitation.
#' @param mcmc_startml Logical. Start from the ML delimitation.
#' @param outgroup Character. Optional. Label of the outgroup, or labels of
#'   several tips that form a clade. The tree is rooted on it, also when it is
#'   already rooted elsewhere. See \code{\link{mptp}}.
#' @param outgroup_crop Logical. Remove outgroup after rooting (default
#'   \code{FALSE}).
#' @param pvalue Numeric. LRT significance threshold (default 0.001).
#' @param minbr Numeric. Minimum branch length threshold (default 0.0001).
#' @param seed Integer. Random seed (default: current time).
#' @param quiet Logical. Suppress C-level progress messages (default
#'   \code{FALSE}).
#'
#' @return An object of classes \code{c("mptp_mcmc", "mptp_ml")}, a list with
#'   all fields of \code{"mptp_ml"} (as in \code{\link{mptp}}, all the tips
#'   are in one group when the LRT is not significant; the support values are
#'   those of the MCMC, whatever the result of the test) plus:
#'   \describe{
#'     \item{\code{support}}{Data frame with the estimated probability of each
#'       inner node being a speciation node, that is, of its two descendant
#'       lineages being different species; see \code{\link{mptp_support}}.}
#'     \item{\code{mcmc_steps}}{Integer.}
#'     \item{\code{mcmc_sample}}{Integer.}
#'     \item{\code{mcmc_burnin}}{Integer.}
#'     \item{\code{mcmc_runs}}{Integer.}
#'     \item{\code{seed}}{Integer. Actual seed used.}
#'   }
#'
#' @author
#' Pedro S. Bittencourt, Rupert A. Collins, Tomas Hrbek
#'
#' @examples
#' \dontrun{
#' # a Newick file (a short chain: use more steps, the default 1e6, and
#' # several runs, mcmc_runs, in an analysis)
#' nwk <- system.file("extdata", "geophagus_haps_raxml.nwk", package = "delimtools")
#' res <- mptp_mcmc(nwk, mcmc_steps = 100000L, mcmc_burnin = 10000L,
#'                  seed = 1, quiet = TRUE)
#' print(res)
#'
#' # the same tree as a treedata object (treeio)
#' if (requireNamespace("treeio", quietly = TRUE)) {
#'   tr <- treeio::as.treedata(treeio::read.newick(nwk))
#'   res <- mptp_mcmc(tr, mcmc_steps = 100000L, mcmc_burnin = 10000L,
#'                    seed = 1, quiet = TRUE)
#' }
#'
#' # the same tree read with ape, as a phylo object
#' phy <- ape::read.tree(nwk)
#' res <- mptp_mcmc(phy, mcmc_steps = 100000L, mcmc_burnin = 10000L,
#'                  seed = 1, quiet = TRUE)
#' mptp_tbl(res)
#' head(mptp_support(res))
#' # the bundled tree (treedata) is also accepted: mptp_mcmc(geophagus_raxml)
#' }
#'
#' @references
#' Zhang J., Kapli P., Pavlidis P., Stamatakis A. 2013. A general species
#' delimitation method with applications to phylogenetic placements.
#' \emph{Bioinformatics} 29: 2869-2876. \doi{10.1093/bioinformatics/btt499}
#'
#' Kapli P., Lutteropp S., Zhang J., Kobert K., Pavlidis P., Stamatakis A.,
#' Flouri T. 2017. Multi-rate Poisson tree processes for single-locus species
#' delimitation under maximum likelihood and Markov chain Monte Carlo.
#' \emph{Bioinformatics} 33: 1630-1638. \doi{10.1093/bioinformatics/btx025}
#'
#' @seealso \code{\link{ptp_mcmc}}, \code{\link{mptp}}, \code{\link{mptp_tbl}},
#'   \code{\link{mptp_support}}
#' @export
mptp_mcmc <- function(tree,
                          method           = c("multi", "single"),
                          mcmc_steps       = 1000000L,
                          mcmc_sample      = 1000L,
                          mcmc_burnin      = 100000L,
                          mcmc_runs        = 1L,
                          mcmc_credible    = 0.95,
                          mcmc_startnull   = FALSE,
                          mcmc_startrandom = FALSE,
                          mcmc_startml     = FALSE,
                          outgroup         = NULL,
                          outgroup_crop    = FALSE,
                          pvalue           = 0.001,
                          minbr            = 0.0001,
                          seed             = as.integer(Sys.time()),
                          quiet            = FALSE) {

  method   <- match.arg(method)
  node_labels <- NULL
  if (inherits(tree, "treedata")) {
    node_labels <- .treedata_node_labels(tree)
    tree <- ape::as.phylo(tree)
  }
  .mptp_rooting_notice(tree, outgroup)
  # the tree as given, whose node numbers are in the support table
  given    <- if (inherits(tree, "phylo")) tree
              else tryCatch(ape::read.tree(tree), error = function(e) NULL)
  if (!is.null(outgroup)) {
    tree     <- .mptp_unroot(tree, outgroup)
    outgroup <- paste(outgroup, collapse = ",")
  }
  tmpfiles <- new.env(parent = emptyenv())
  on.exit(if (!is.null(tmpfiles$path)) unlink(tmpfiles$path), add = TRUE)
  tree_file <- .resolve_tree_input(tree, tmpfiles)
  outfile   <- tempfile(pattern = "mptp_mcmc_")
  method_id <- if (method == "multi") 1L else 0L

  raw <- .mptp_call_mcmc(
    tree_file        = tree_file,
    outfile          = outfile,
    outgroup         = outgroup,
    method           = method_id,
    minbr            = minbr,
    pvalue           = pvalue,
    quiet            = as.integer(quiet),
    seed             = as.double(seed),
    crop             = as.integer(outgroup_crop),
    mcmc_steps       = mcmc_steps,
    mcmc_sample      = as.integer(mcmc_sample),
    mcmc_burnin      = mcmc_burnin,
    mcmc_runs        = as.integer(mcmc_runs),
    mcmc_credible    = mcmc_credible,
    mcmc_startnull   = as.integer(mcmc_startnull),
    mcmc_startrandom = as.integer(mcmc_startrandom),
    mcmc_startml     = as.integer(mcmc_startml)
  )

  result      <- .build_mptp_mcmc(raw, method,
                                   mcmc_steps, mcmc_sample, mcmc_burnin,
                                   mcmc_runs, seed, given)
  if (!is.null(node_labels)) {
    lab <- node_labels[as.character(result$support$node)]
    result$support$node_label[!is.na(lab)] <- lab[!is.na(lab)]
  }
  result      <- .mptp_one_group(result)
  result$call <- match.call()
  result
}


# ── Accessor helpers ──────────────────────────────────────────────────────────

#' Node Support of an mPTP or PTP Delimitation
#'
#' @description
#' `mptp_support()` gives the support of every inner node of the tree in a
#' result of [mptp_mcmc()] or [ptp_mcmc()]: the estimated probability that the
#' node is a speciation, that is, that the lineages on its two sides are
#' different species.
#'
#' `ptp_support()` is the same function under another name, for the results of
#' [ptp_mcmc()]. Both accept either result: the model, PTP or mPTP, is the one
#' used in the MCMC, whichever function reads the support.
#'
#' @param x A result of [mptp_mcmc()] or [ptp_mcmc()], of class `"mptp_mcmc"`.
#'
#' @details
#' PTP and mPTP divide the nodes of a tree into speciations and coalescences
#' (splits within a species). [mptp_mcmc()] samples such divisions by MCMC, and
#' the support of a node is the proportion of the chain after the burn-in in
#' which it is a speciation, with each division weighted by its AIC, and
#' averaged over the runs:
#' * near 1, the split is between species;
#' * near 0, the split is within a species;
#' * in between, the model does not decide.
#'
#' In most trees most nodes are splits within species, so most values are near
#' 0. This does not mean that the delimitation is poorly supported: `n`
#' species need only `n - 1` speciations.
#'
#' **What it is not.** The support is that of a split, not of a clade as a
#' species, and it is not the bootstrap support or posterior probability of a
#' branch. It is conditional on the tree, which is taken as known, and on the
#' model, mPTP (`method = "multi"`) or PTP (`method = "single"`). For the
#' support of the groups over many trees, which includes the uncertainty of
#' the tree, use [mptp_ci()] or [ptp_ci()].
#'
#' The groups of [mptp_mcmc()] are those of the maximum likelihood delimitation
#' of [mptp()], not of the MCMC, so the two can disagree for some nodes. The
#' support does not depend on the likelihood ratio test either. Use several
#' runs (`mcmc_runs`) and enough steps in [mptp_mcmc()].
#'
#' **Node numbers.** `node` is the number of the node in the tree given to
#' [mptp_mcmc()], a `treedata` or a `phylo` object, so the support can be drawn
#' on that tree: \pkg{treeio}, \pkg{ggtree} and \pkg{ape} number the nodes in
#' the same way, also those of a tree read from a file. It is found by the tips below the node. It is
#' `NA` if no node of the tree given has the same tips below it, which happens
#' when mPTP roots the tree elsewhere: because it is unrooted, or because of
#' `outgroup`. To have all the numbers, root the tree first with
#' [root()][ape::root] and `resolve.root = TRUE`. Convert a `treedata` object
#' with [as.phylo()][ape::as.phylo] before: `root()` on the object itself
#' replaced the names of the sequences with numbers in \pkg{treeio} 1.36.1.
#'
#' **Drawing the support.** A `treedata` object often has a column `support`
#' already, with the bootstrap values, as [geophagus_raxml] does. Rename the
#' column of `mptp_support()` before joining the two by `node`, as in the
#' example: otherwise it is added as `support.y`, and `support` is still the
#' bootstrap.
#'
#' @return
#' A data frame with a row per inner node and the columns:
#' * `node_label`: the label of the node in the tree, often a bootstrap value.
#'   If a `treedata` object has no node labels, its column `support` or
#'   `bootstrap` is used, where \pkg{treeio} puts them. Nodes without a label
#'   are named `Inner_1`, `Inner_2`, ..., in the order of the mPTP engine; these are
#'   not node numbers.
#' * `support`: the support, from 0 to 1.
#' * `node`: the number of the node in the tree given, or `NA`.
#'
#' Results saved by versions up to 0.4.3.9060 do not have the column `node`.
#'
#' @author
#' `mptp_support()`: Pedro S. Bittencourt, Rupert A. Collins, Tomas Hrbek
#'
#' `ptp_support()`: Tomas Hrbek
#'
#' @inherit mptp_mcmc references
#'
#' @seealso [mptp_mcmc()], [ptp_mcmc()]; [mptp_ci()] and [ptp_ci()] for the
#'   support of the groups over bootstrap trees; [gmyc_support()] and
#'   [bgmyc_support()] for GMYC and bGMYC.
#'
#' @examples
#' \donttest{
#' # a treedata object, as read by treeio; the chain is short, to be quick: use
#' # the default steps, or more, in an analysis
#' res <- mptp_mcmc(geophagus_raxml, mcmc_steps = 100000, mcmc_burnin = 10000, seed = 1,
#'                  quiet = TRUE)
#' sup <- mptp_support(res)
#'
#' # the nodes that are more probably speciations than not
#' high <- sup[sup$support > 0.5, ]
#' high
#'
#' # their support on the treedata object, with ggtree; the column is renamed, as
#' # the tree has a column `support` with its bootstrap values
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   mcmc <- data.frame(node = high$node, mcmc_support = high$support)
#'   tr <- dplyr::full_join(geophagus_raxml, mcmc, by = "node")
#'   print(ggtree::ggtree(tr) +
#'     ggtree::geom_nodelab(ggplot2::aes(label = round(mcmc_support, 2),
#'                                       subset = !is.na(mcmc_support))))
#' }
#'
#' # the same on a phylo object, with ape
#' phy <- ape::as.phylo(geophagus_raxml)
#' plot(phy, show.tip.label = FALSE)
#' ape::nodelabels(round(high$support, 2), node = high$node)
#'
#' # the same with the PTP model
#' res_ptp <- ptp_mcmc(geophagus_raxml, mcmc_steps = 100000, mcmc_burnin = 10000, seed = 1,
#'                     quiet = TRUE)
#' head(ptp_support(res_ptp))
#' }
#'
#' @export
mptp_support <- function(x) {
  if (!inherits(x, "mptp_mcmc"))
    cli::cli_abort(c("Input data must have class {.cls mptp_mcmc}.",
                     "i" = "You can create an {.cls mptp_mcmc} object by running {.fn mptp_mcmc} or {.fn ptp_mcmc}."))
  x$support
}


# ── Summary method ────────────────────────────────────────────────────────────

#' @export
print.mptp_mcmc <- function(x, ...) {
  NextMethod()
  s <- x$support$support
  cli::cat_line("  MCMC:             ", format(x$mcmc_steps, scientific = FALSE), " steps, ",
                x$mcmc_runs, " run", if (x$mcmc_runs != 1L) "s")
  cli::cat_line("  node support:     ", sum(s >= 0.95), " of ", length(s),
                " inner nodes are speciations with 0.95 or more")
  invisible(x)
}

#' @export
summary.mptp_mcmc <- function(object, ...) {
  cli::cat_line("mPTP MCMC Delimitation")
  cli::cat_line("-----------------------")
  cli::cat_line(sprintf("  Method        : %s coalescent rate", object$method))
  cli::cat_line(sprintf("  MCMC steps    : %d",   object$mcmc_steps))
  cli::cat_line(sprintf("  Burn-in       : %d",   object$mcmc_burnin))
  cli::cat_line(sprintf("  Runs          : %d",   object$mcmc_runs))
  cli::cat_line(sprintf("  Seed          : %d",   object$seed))
  cli::cat_line(sprintf("  N species     : %d",   object$n_species))
  cli::cat_line(sprintf("  Null log-L    : %.6f", object$null_logl))
  cli::cat_line(sprintf("  Best log-L    : %.6f", object$best_logl))
  cli::cat_line(sprintf("  LRT p-value   : %.6f", object$pvalue))
  cli::cat_line(sprintf("  LRT result    : %s",
                        if (isTRUE(object$lrt_passed)) "passed" else "failed"))
  cli::cat_line(sprintf("  Edges > minbr : %d / %d", object$edge_count, object$total_edges))
  cli::cat_line(sprintf("  Support nodes : %d inner nodes", nrow(object$support)))
  invisible(object)
}
