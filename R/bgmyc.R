#' Internal: precompute GMYC tree state
#'
#' @keywords internal
#' @noRd
.bgmyc_prep <- function(tree) {
  # convert BEAST tree read with treeio::read.beast() to a phylo object
  if (inherits(tree, "treedata"))
    tree <- ape::as.phylo(tree)
  if (!inherits(tree, "phylo"))
    cli::cli_abort(c("{.arg tree} must have class {.cls phylo}.",
                     "x" = "You've supplied an input of class {.cls {class(tree)}}."),
                   call = rlang::caller_env())
  if (!ape::is.ultrametric(tree))
    cli::cli_abort("{.arg tree} must be ultrametric.", call = rlang::caller_env())
  if (!ape::is.binary(tree))
    cli::cli_abort(c("{.arg tree} must be fully binary.",
                     "i" = "Use {.fn ape::multi2di} to resolve polytomies."),
                   call = rlang::caller_env())

  n_tips    <- length(tree$tip.label)
  tip_rows  <- which(tree$edge[, 2L] <= n_tips)
  if (any(tree$edge.length[tip_rows] == 0))
    cli::cli_abort("{.arg tree} contains tip branches with zero length.", call = rlang::caller_env())

  bt         <- .node_times(tree)
  # Order by APE node number, NOT sorted by time value (required by C_gmyc_setup)
  bt_ordered <- bt[order(as.integer(names(bt)))]

  n_internal <- length(bt)
  n_nodes    <- n_tips + n_internal

  setup <- .Call(C_gmyc_setup,
                 tree$edge, tree$edge.length, tree$tip.label,
                 n_tips, n_nodes, bt_ordered, c(0, 5))

  list(setup = setup, n_tips = n_tips, n_internal = n_internal)
}

#' Internal: resolve t2 bound and validate start
#'
#' @keywords internal
#' @noRd
.bgmyc_resolve_t2 <- function(t2, n_internal, t1, start) {
  if (is.null(t2)) t2 <- n_internal - 1L
  t2 <- min(as.integer(t2), n_internal - 1L)
  if (start[3L] < t1 || start[3L] > t2)
    cli::cli_abort("{.code start[3]} = {start[3L]} is outside [{.arg t1} = {t1}, {.arg t2} = {t2}].",
                   call = rlang::caller_env())
  t2
}

#' Internal: build co-occurrence probability matrix from retained samples
#'
#' @keywords internal
#' @noRd
.bgmyc_probmat <- function(par, setup, n_tips) {
  n_samp <- nrow(par)
  if (n_samp == 0L) return(matrix(0.0, n_tips, n_tips))

  comat <- matrix(0.0, nrow = n_tips, ncol = n_tips)
  for (i in seq_len(n_samp)) {
    cl    <- .Call(C_gmyc_clusters, setup, as.integer(par[i, 3L]) - 1L)
    comat <- comat + outer(cl, cl, "==")
  }
  comat / n_samp
}


#' Internal: co-occurrence probability matrix from a legacy singlebgmyc object
#'
#' Native replacement for \code{bGMYC::spec.probmat()} for objects of class
#' \code{"singlebgmyc"} (fields \code{par}, \code{tree}, \code{mrca}).
#' @keywords internal
#' @noRd
.bgmyc_spec_probmat <- function(res) {
  tree   <- res$tree
  labs   <- tree$tip.label
  n_tips <- length(labs)
  tips_of <- ape::prop.part(tree)  # descendant tips per internal node
  thr     <- as.integer(res$par[, 3L])

  comat <- matrix(0.0, n_tips, n_tips, dimnames = list(labs, labs))
  for (t in unique(thr)) {
    cl <- seq_len(n_tips) + length(tips_of)  # singletons get unique ids
    for (i in seq_along(res$mrca[[t]])) {
      cl[tips_of[[res$mrca[[t]][i]]]] <- i
    }
    comat <- comat + sum(thr == t) * outer(cl, cl, "==")
  }
  comat / length(thr)
}

#' Public API

#' Run Bayesian GMYC species delimitation
#'
#' Runs a Bayesian implementation of the General Mixed Yule-Coalescent (bGMYC)
#' model using the embedded C++ GMYC engine.  Likelihood evaluations are performed
#' in C++ (via \code{C_gmyc_loglik}), eliminating the dependency on the external
#' \pkg{bGMYC} package.
#'
#' The Metropolis-within-Gibbs sampler follows Reid & Carstens (2012): a gamma
#' proposal for \code{py} and \code{pc}, and a Gaussian random walk for the
#' integer threshold \code{t}.  The prior is uniform on
#' \code{[py1, py2] * [pc1, pc2] * \{t1, ..., t2\}}.
#'
#' @param tree An ultrametric, fully binary \code{\link[ape]{phylo}} object,
#'   or a \code{treedata} object (\pkg{treeio}, e.g. from
#'   \code{treeio::read.beast()}), which is converted with
#'   \code{ape::as.phylo()}.
#' @param mcmc Integer. Total MCMC steps (default 11 000).
#' @param burnin Integer. Steps discarded as burn-in (default 1 000).
#' @param thinning Integer. Thinning interval; every \code{thinning}-th
#'   post-burnin step is retained (default 100).
#' @param py1,py2 Numeric. Prior bounds for the Yule rate-change exponent
#'   (default 0 and 2).
#' @param pc1,pc2 Numeric. Prior bounds for the coalescent rate-change exponent
#'   (default 0 and 2).
#' @param t1,t2 Integer. Prior bounds for the threshold parameter (number of
#'   species). Defaults: \code{t1 = 2}, \code{t2 = NULL} (auto: \code{Nnode - 1}).
#' @param scale Numeric vector of length 3. Proposal scale parameters for
#'   \code{py}, \code{pc}, and \code{t} (default \code{c(20, 10, 5)}).
#' @param start Numeric vector of length 3. Starting values for
#'   \code{py}, \code{pc}, and \code{t} (default \code{c(1, 0.5, 50)}).
#' @param ppcutoff Numeric. Posterior co-occurrence probability threshold used
#'   to compute the point-estimate \code{$assignments}. Tip pairs with
#'   posterior probability of co-occurrence \eqn{\geq} \code{ppcutoff} are
#'   merged into the same species (default 0.05). Can be recomputed later via
#'   \code{\link{bgmyc_tbl}}.
#' @param quiet Logical. Suppress progress output (default \code{FALSE}).
#'
#' @return An object of class \code{"bgmyc_fit"}, a named list with:
#'   \describe{
#'     \item{\code{par}}{Matrix of retained MCMC samples (rows = samples,
#'       columns \code{py}, \code{pc}, \code{t}, \code{loglik}).}
#'     \item{\code{assignments}}{Data frame with columns \code{labels}
#'       (tip labels) and \code{bgmyc} (integer species index), giving the
#'       point-estimate partition at \code{ppcutoff}.}
#'     \item{\code{probmat}}{Numeric matrix (\code{n_tips * n_tips}) of
#'       posterior co-occurrence probabilities. Use with
#'       \code{\link{bgmyc_tbl}} to recompute the partition at any cutoff.}
#'     \item{\code{accept_rates}}{Named numeric vector of per-parameter
#'       acceptance rates (\code{py}, \code{pc}, \code{t}).}
#'     \item{\code{mcmc}, \code{burnin}, \code{thinning}}{Integer scalars.}
#'     \item{\code{ppcutoff}}{The cutoff used for \code{assignments}.}
#'     \item{\code{tree}}{The input \code{phylo} object.}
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
#' @references
#' Reid N.M., Carstens B.C. 2012. Phylogenetic estimation error can decrease
#' the accuracy of species delimitation: a Bayesian implementation of the
#' general mixed Yule-coalescent model. \emph{BMC Evolutionary Biology} 12, 196.
#'
#' @seealso \code{\link{bgmyc_tbl}}, \code{\link{bgmyc_support}},
#'   \code{\link{gmyc}}, \code{\link{mptp_mcmc}}
#' @examples
#' \dontrun{
#' # a BEAST (TreeAnnotator) tree read with treeio, as a treedata object
#' tre <- system.file("extdata", "geophagus_haps_beast.nex", package = "delimtools")
#' if (requireNamespace("treeio", quietly = TRUE)) {
#'   tr <- treeio::read.beast(tre)
#'   set.seed(1)
#'   res <- bgmyc(tr, quiet = TRUE)
#'   summary(res)
#' }
#'
#' # the same tree read with ape, as a phylo object
#' phy <- ape::read.nexus(tre)
#' set.seed(1)
#' res <- bgmyc(phy, quiet = TRUE)
#' bgmyc_tbl(res, ppcutoff = 0.95)
#' # the bundled tree (treedata) is also accepted: bgmyc(geophagus_beast)
#' }
#'
#' @export
bgmyc <- function(tree,
                      mcmc     = 11000L,
                      burnin   = 1000L,
                      thinning = 100L,
                      py1 = 0,   py2 = 2,
                      pc1 = 0,   pc2 = 2,
                      t1  = 2L,  t2  = NULL,
                      scale    = c(20, 10, 5),
                      start    = c(1.0, 0.5, 50.0),
                      ppcutoff = 0.05,
                      quiet    = FALSE) {

  mcmc     <- as.integer(mcmc)
  burnin   <- as.integer(burnin)
  thinning <- as.integer(thinning)
  t1       <- as.integer(t1)

  # a BEAST tree read with treeio::read.beast(): use its phylo
  if (inherits(tree, "treedata"))
    tree <- .treedata_phylo(tree)

  prep <- .bgmyc_prep(tree)
  t2   <- .bgmyc_resolve_t2(t2, prep$n_internal, t1, start)

  if (!quiet)
    cli::cli_alert_info("bGMYC (C engine): {prep$n_tips} tips, {mcmc} MCMC steps, {floor((mcmc - burnin) / thinning)} post-burnin samples")

  out <- .Call(C_bgmyc_mcmc,
               prep$setup,
               mcmc, burnin, thinning,
               c(py1, py2, pc1, pc2, as.double(t1), as.double(t2)),
               as.double(scale),
               c(as.double(start[1L]), as.double(start[2L]), as.double(start[3L])),
               as.integer(quiet))

  probmat     <- .bgmyc_probmat(out$par, prep$setup, prep$n_tips)
  assignments <- .bgmyc_point(probmat, tree$tip.label, ppcutoff)

  structure(
    list(
      par          = out$par,
      assignments  = assignments,
      probmat      = probmat,
      accept_rates = setNames(out$accept, c("py", "pc", "t")),
      mcmc         = mcmc,
      burnin       = burnin,
      thinning     = thinning,
      ppcutoff     = ppcutoff,
      tree         = tree,
      call         = match.call()
    ),
    class = "bgmyc_fit"
  )
}

#' @export
print.bgmyc_fit <- function(x, ...) {
  n_samp <- nrow(x$par)
  cli::cat_line(cli::style_bold("Bayesian GMYC (bGMYC) species delimitation"))
  cli::cat_line("  tips:            ", nrow(x$assignments))
  cli::cat_line("  MCMC samples:    ", n_samp, " (", format(x$mcmc, scientific = FALSE), " steps)")
  if (n_samp > 0L) {
    t_vals <- x$par[, "t"]
    cli::cat_line("  species:         ", max(x$assignments[[2L]]),
                  if (!is.null(x$ppcutoff)) paste0(" (ppcutoff = ", x$ppcutoff, ")"))
    cli::cat_line("  in the samples:  mean ", round(mean(t_vals), 1), ", range ",
                  min(t_vals), "-", max(t_vals))
  }
  invisible(x)
}

#' Summary of a Bayesian GMYC (bGMYC) delimitation
#' @description Prints a summary of the MCMC run and species delimitation
#'   results from a \code{bgmyc_fit} object.
#'
#' @param object An object of class \code{bgmyc_fit}, as returned by
#'   \code{bgmyc()} (or equivalent fitting function).
#' @param ... Additional arguments, currently ignored (included for
#'   S3 method consistency).
#'
#' @return Invisibly returns \code{object}.
#'
#' @method summary bgmyc_fit
#' @export

#' @export
summary.bgmyc_fit <- function(object, ...) {
  n_samp  <- nrow(object$par)
  n_sp    <- if (n_samp > 0L) max(object$assignments[[2L]]) else NA_integer_
  cli::cat_line("Bayesian GMYC (bGMYC) Delimitation")
  cli::cat_line("------------------------------------")
  cli::cat_line(sprintf("  Tips          : %d",         nrow(object$assignments)))
  cli::cat_line(sprintf("  MCMC steps    : %d",         object$mcmc))
  cli::cat_line(sprintf("  Burn-in       : %d",         object$burnin))
  cli::cat_line(sprintf("  Thinning      : %d",         object$thinning))
  cli::cat_line(sprintf("  Retained      : %d samples", n_samp))
  cli::cat_line(sprintf("  Accept (py)   : %.4f",       object$accept_rates[["py"]]))
  cli::cat_line(sprintf("  Accept (pc)   : %.4f",       object$accept_rates[["pc"]]))
  cli::cat_line(sprintf("  Accept (t)    : %.4f",       object$accept_rates[["t"]]))
  if (n_samp > 0L) {
    t_vals <- object$par[, "t"]
    cli::cat_line(sprintf("  N species (t) : mean %.1f  [%d - %d]",
                          mean(t_vals), as.integer(min(t_vals)), as.integer(max(t_vals))))
    cli::cat_line(sprintf("  Point est.    : %d species (ppcutoff = %g)", n_sp,
                          if (!is.null(object$ppcutoff)) object$ppcutoff else 0.05))
  }
  invisible(object)
}
