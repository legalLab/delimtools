# ── Internal: validate tree input (ape phylo) ─────────────────────

#' @keywords internal
.mptp_validate_tree <- function(tree) {
  if (!inherits(tree, "phylo"))
    cli::cli_abort(c("{.arg tree} must have class {.cls phylo}.",
                     "x" = "You've supplied an input of class {.cls {class(tree)}}."), call = NULL)
  
  dupes <- tree$tip.label[duplicated(tree$tip.label)]
  if (length(dupes) > 0)
    cli::cli_abort(c("Tip labels of {.arg tree} must be unique.",
                     "x" = "Duplicated: {.val {unique(dupes)}}"), call = NULL)
  
  if (length(tree$tip.label) < 3L)
    cli::cli_abort("mPTP requires at least 3 taxa.", call = NULL)
  
  if (!ape::is.binary(tree))
    cli::cli_abort(c("{.arg tree} is not fully binary (it contains polytomies), which mPTP's Newick parser cannot read.",
                     "i" = "Resolve polytomies first, e.g. with {.code ape::multi2di(tree)}."),
                   call = NULL)
  
  invisible(TRUE)
}

#' @keywords internal
.mptp_rooting_notice <- function(tree, outgroup) {
  if (!is.null(outgroup)) return(invisible(NULL))

  phy <- if (inherits(tree, "phylo")) tree
         else tryCatch(ape::read.tree(tree), error = function(e) NULL)

  if (!is.null(phy) && !ape::is.rooted(phy))
    cli::cli_inform(c(
      "!" = "{.arg tree} is unrooted and no {.arg outgroup} was given: mPTP will root it automatically, using the tip with the single longest terminal branch as outgroup. This is not midpoint rooting.",
      "i" = "Consider rooting the tree yourself beforehand, or passing {.arg outgroup} explicitly, for a reproducible result."
    ))

  invisible(NULL)
}

# ── Internal: root a rooted tree on the outgroup ──────────────────────────────

# The engine uses the outgroup only for unrooted trees, so a rooted tree is
# unrooted first. A file is returned as it is if there is nothing to unroot.
#' @keywords internal
.mptp_unroot <- function(tree, outgroup, call = rlang::caller_env()) {
  phy <- tree
  if (is.character(tree)) {
    phy <- if (length(tree) == 1L && file.exists(tree))
      tryCatch(ape::read.tree(tree), error = function(e) NULL)
  }
  if (!inherits(phy, "phylo")) return(tree)
  .mptp_validate_tree(phy)
  free <- .root_free(list(phy), outgroup, has_tree = TRUE, call = call)[[1L]]
  if (ape::is.rooted(phy)) free else tree
}

# ── Internal: resolve tree input (file path or ape phylo) ─────────────────────

#' @keywords internal
.resolve_tree_input <- function(tree, tmpfiles) {
  if (inherits(tree, "phylo")) {
    .mptp_validate_tree(tree)
    if (!requireNamespace("ape", quietly = TRUE))
      cli::cli_abort("Package {.pkg ape} is required to pass a {.cls phylo} object.", call = NULL)
    tmp <- tempfile(fileext = ".nwk")
    tmpfiles$path <- tmp
    ape::write.tree(tree, file = tmp)
    return(tmp)
  }
  if (!is.character(tree) || length(tree) != 1L)
    cli::cli_abort("{.arg tree} must be a file path (character), a {.cls phylo} or a {.cls treedata} object.", call = NULL)
  path <- normalizePath(tree, mustWork = TRUE)
  
  # Best-effort pre-check: a file ape can't parse is left to the C parser's
  # own error, so this never introduces a new failure mode for valid Newick
  # the R side happens not to understand.
  phy <- tryCatch(ape::read.tree(path), error = function(e) NULL)
  if (!is.null(phy)) .mptp_validate_tree(phy)
  
  path
}

# ── Internal: call the C++ engine ──────────────────────────────────────────────

#' @keywords internal
.mptp_call_ml <- function(tree_file, outfile, outgroup, method,
                           minbr, pvalue, quiet, seed, crop) {
  .Call(rmptp_ml,
        tree_file,
        outfile,
        outgroup,
        as.integer(method),
        as.double(minbr),
        as.double(pvalue),
        as.integer(quiet),
        as.double(seed),
        as.integer(crop))
}

# ── Internal: build structured result from raw .Call() output ─────────────────

#' @keywords internal
.build_mptp_ml <- function(raw, method) {
  asgn   <- raw$assignments
  sp_col <- if (method == "multi") "mptp" else "ptp"

  df <- setNames(
    data.frame(asgn$taxon, asgn$species, stringsAsFactors = FALSE),
    c("labels", sp_col)
  )

  structure(
    list(
      n_species   = raw$n_species,
      method      = method,
      null_logl   = raw$null_logl,
      best_logl   = raw$best_logl,
      pvalue      = raw$pvalue,
      lrt_passed  = isTRUE(raw$lrt_passed),
      edge_count  = raw$edge_count,
      total_edges = raw$total_edges,
      assignments = df
    ),
    class = "mptp_ml"
  )
}

# The engine still gives the groups of a delimitation that the likelihood
# ratio test rejects: put all the tips in one group, as `n_species` says.
#' @keywords internal
.mptp_one_group <- function(result) {
  if (!result$lrt_passed) {
    result$assignments[[2L]][] <- 1L
    cli::cli_inform("The likelihood ratio test is not significant (p = {signif(result$pvalue, 3)}): all the tips are in one group.")
  }
  result
}


# ── Public API ────────────────────────────────────────────────────────────────

#' Run mPTP species delimitation (Maximum Likelihood)
#'
#' Calls the mPTP engine (C++ port) directly via \code{.Call()} — no external process,
#' no file parsing. Results are returned as a structured R object.
#'
#' @param tree A path to a Newick tree file (character), an
#'   \code{\link[ape]{read.tree}} \code{phylo} object, or a \code{treedata}
#'   object (\pkg{treeio}, e.g. from \code{treeio::read.newick()}), which is
#'   converted with \code{ape::as.phylo()}.  Rooted and unrooted trees are
#'   both accepted.
#' @param method Coalescent rate model: \code{"multi"} (default, recommended)
#'   or \code{"single"}.
#' @param outgroup Character. Optional. Label of the outgroup, or labels of
#'   several tips that form a clade. The tree is rooted in the middle of the
#'   branch of the outgroup, also when it is already rooted elsewhere. If
#'   omitted, a rooted tree keeps its root, and an unrooted tree is rooted on
#'   its longest tip branch.
#' @param outgroup_crop Logical. If \code{TRUE}, removes the outgroup after
#'   rooting (default \code{FALSE}).
#' @param pvalue Numeric. Significance threshold for the likelihood ratio test
#'   (default \code{0.001}).
#' @param minbr Numeric. Minimum branch length; edges shorter than this are
#'   excluded from the analysis (default \code{0.0001}).
#' @param seed Integer. Random seed (default: current time).
#' @param quiet Logical. Suppress C-level progress messages (default
#'   \code{FALSE}).
#'
#' @return An object of class \code{"mptp_ml"}, a list with:
#'   \describe{
#'     \item{\code{n_species}}{Integer. Number of delimited species.}
#'     \item{\code{method}}{Character. \code{"multi"} or \code{"single"}.}
#'     \item{\code{null_logl}}{Numeric. Null-model log-likelihood.}
#'     \item{\code{best_logl}}{Numeric. Best log-likelihood under mPTP.}
#'     \item{\code{pvalue}}{Numeric. LRT p-value.}
#'     \item{\code{lrt_passed}}{Logical. Whether the LRT rejected the null.}
#'     \item{\code{edge_count}}{Integer. Edges longer than \code{minbr}.}
#'     \item{\code{total_edges}}{Integer. Total edges in the tree.}
#'     \item{\code{assignments}}{Data frame with columns \code{labels} and
#'       \code{mptp} (integer index; \code{ptp} when \code{method = "single"}).
#'       When the LRT is not significant, all the tips are in one group, and a
#'       message says so.}
#'   }
#'
#' @author 
#' Pedro S. Bittencourt
#' 
#' @section AI Disclaimer: 
#' 
#' This function was written with assistance of AI coding agent (Claude Code Opus 5.5).
#' Correctness was validated by comparing against original software, on a suite 
#' of real sequence datasets, and manual code review. All validation and output
#' verification was made by the authors.
#' 
#' @examples
#' \dontrun{
#' # a Newick file
#' nwk <- system.file("extdata", "geophagus_raxml.nwk", package = "delimtools")
#' res <- mptp(nwk, seed = 1, quiet = TRUE)
#' print(res)
#'
#' # the same tree read with treeio, as a treedata object
#' if (requireNamespace("treeio", quietly = TRUE)) {
#'   tr <- treeio::read.newick(nwk, node.label = "support")
#'   res <- mptp(tr, seed = 1, quiet = TRUE)
#' }
#'
#' # the same tree read with ape, as a phylo object
#' phy <- ape::read.tree(nwk)
#' res <- mptp(phy, seed = 1, quiet = TRUE)
#' mptp_tbl(res)
#' # the bundled tree (treedata) is also accepted: mptp(geophagus_raxml)
#' # rooted on an outgroup, which is then removed:
#' # mptp(nwk, outgroup = "MZ051794.1", outgroup_crop = TRUE)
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
#' @seealso \code{\link{mptp_mcmc}}, \code{\link{mptp_tbl}}
#' @export
mptp <- function(tree,
                        method        = c("multi", "single"),
                        outgroup      = NULL,
                        outgroup_crop = FALSE,
                        pvalue        = 0.001,
                        minbr         = 0.0001,
                        seed          = as.integer(Sys.time()),
                        quiet         = FALSE) {

  method    <- match.arg(method)
  if (inherits(tree, "treedata"))
    tree <- ape::as.phylo(tree)
  .mptp_rooting_notice(tree, outgroup)
  if (!is.null(outgroup)) {
    tree     <- .mptp_unroot(tree, outgroup)
    outgroup <- paste(outgroup, collapse = ",")
  }
  tmpfiles  <- new.env(parent = emptyenv())
  on.exit(if (!is.null(tmpfiles$path)) unlink(tmpfiles$path), add = TRUE)
  tree_file <- .resolve_tree_input(tree, tmpfiles)
  outfile   <- tempfile(pattern = "mptp_ml_")
  method_id <- if (method == "multi") 1L else 0L

  raw <- .mptp_call_ml(
    tree_file = tree_file,
    outfile   = outfile,
    outgroup  = outgroup,
    method    = method_id,
    minbr     = minbr,
    pvalue    = pvalue,
    quiet     = as.integer(quiet),
    seed      = as.double(seed),
    crop      = as.integer(outgroup_crop)
  )

  result      <- .build_mptp_ml(raw, method)
  result      <- .mptp_one_group(result)
  result$call <- match.call()
  result
}


# ── Summary methods ───────────────────────────────────────────────────────────

#' @export
summary.mptp_ml <- function(object, ...) {
  cli::cat_line("mPTP Maximum Likelihood Delimitation")
  cli::cat_line("--------------------------------------")
  cli::cat_line(sprintf("  Method        : %s coalescent rate", object$method))
  cli::cat_line(sprintf("  N species     : %d",      object$n_species))
  cli::cat_line(sprintf("  Null log-L    : %.6f",    object$null_logl))
  cli::cat_line(sprintf("  Best log-L    : %.6f",    object$best_logl))
  cli::cat_line(sprintf("  LRT p-value   : %.6f",    object$pvalue))
  cli::cat_line(sprintf("  LRT result    : %s",
                        if (isTRUE(object$lrt_passed)) "passed" else "failed"))
  cli::cat_line(sprintf("  Edges > minbr : %d / %d", object$edge_count, object$total_edges))
  invisible(object)
}
