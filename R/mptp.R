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
#' Pedro S. Bittencourt, Tomas Hrbek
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
#' nwk <- system.file("extdata", "geophagus_haps_raxml.nwk", package = "delimtools")
#' res <- mptp(nwk, seed = 1, quiet = TRUE)
#' print(res)
#'
#' # the same tree as a treedata object (treeio)
#' if (requireNamespace("treeio", quietly = TRUE)) {
#'   tr <- treeio::as.treedata(treeio::read.newick(nwk))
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
print.mptp_ml <- function(x, ...) {
  name <- if (identical(x$method, "single")) "PTP" else "mPTP"
  cli::cat_line(cli::style_bold(paste(name, "species delimitation")))
  cli::cat_line("  tips:             ", nrow(x$assignments))
  cli::cat_line("  species:          ", x$n_species)
  cli::cat_line("  likelihood ratio: p ",
                if (x$pvalue < 0.001) "< 0.001" else paste("=", format(signif(x$pvalue, 3))),
                if (isTRUE(x$lrt_passed)) "" else " (not significant: one species)")
  invisible(x)
}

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
