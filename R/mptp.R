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

#' @keywords internal
.build_mptp_mcmc <- function(raw, method,
                              mcmc_steps, mcmc_sample, mcmc_burnin,
                              mcmc_runs, seed) {
  ml_part <- .build_mptp_ml(raw, method)

  support <- data.frame(
    node_label = raw$support$node_label,
    support    = raw$support$support,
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
#' @param outgroup Character. Name of the outgroup taxon used for rooting an
#'   unrooted tree (optional; if omitted, the longest tip branch is used).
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
#'       \code{mptp} (integer index; \code{ptp} when \code{method = "single"}).}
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
  result$call <- match.call()
  result
}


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
#' @param outgroup Character. Outgroup taxon name for rooting (optional).
#' @param outgroup_crop Logical. Remove outgroup after rooting (default
#'   \code{FALSE}).
#' @param pvalue Numeric. LRT significance threshold (default 0.001).
#' @param minbr Numeric. Minimum branch length threshold (default 0.0001).
#' @param seed Integer. Random seed (default: current time).
#' @param quiet Logical. Suppress C-level progress messages (default
#'   \code{FALSE}).
#'
#' @return An object of classes \code{c("mptp_mcmc", "mptp_ml")}, a list with
#'   all fields of \code{"mptp_ml"} plus:
#'   \describe{
#'     \item{\code{support}}{Data frame with columns \code{node_label} and
#'       \code{support} (0–1); posterior probability of each inner node being
#'       a coalescent root.}
#'     \item{\code{mcmc_steps}}{Integer.}
#'     \item{\code{mcmc_sample}}{Integer.}
#'     \item{\code{mcmc_burnin}}{Integer.}
#'     \item{\code{mcmc_runs}}{Integer.}
#'     \item{\code{seed}}{Integer. Actual seed used.}
#'   }
#'
#' @examples
#' \dontrun{
#' # a Newick file (a short chain: use more steps, the default 1e6, and
#' # several runs, mcmc_runs, in an analysis)
#' nwk <- system.file("extdata", "geophagus_raxml.nwk", package = "delimtools")
#' res <- mptp_mcmc(nwk, mcmc_steps = 100000L, mcmc_burnin = 10000L,
#'                  seed = 1, quiet = TRUE)
#' print(res)
#'
#' # the same tree read with treeio, as a treedata object
#' if (requireNamespace("treeio", quietly = TRUE)) {
#'   tr <- treeio::read.newick(nwk, node.label = "support")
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
#' @seealso \code{\link{mptp}}, \code{\link{mptp_tbl}}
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
  if (inherits(tree, "treedata"))
    tree <- ape::as.phylo(tree)
  .mptp_rooting_notice(tree, outgroup)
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
                                   mcmc_runs, seed)
  result$call <- match.call()
  result
}


# ── Accessor helpers ──────────────────────────────────────────────────────────

#' Extract MCMC support values
#'
#' @param x An object of class \code{"mptp_mcmc"}.
#' @return A data frame with columns \code{node_label} and \code{support}.
#' @export
mptp_support <- function(x) {
  if (!inherits(x, "mptp_mcmc"))
    cli::cli_abort(c("Input data must have class {.cls mptp_mcmc}.",
                     "i" = "You can create an {.cls mptp_mcmc} object by running {.fn mptp_mcmc}."))
  x$support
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
