#' @rdname gmyc_ci
#' @param ppcutoff Posterior probability from which two tips are joined; see
#'   [bgmyc()] and [bgmyc_tbl()]. Default 0.05.
#' @param mcmc,burnin,thinning,py1,py2,pc1,pc2,t1,t2,scale,start The MCMC of
#'   each tree, its priors, proposals and starting values, with the defaults
#'   of [bgmyc()].
#' @export
bgmyc_ci <- function(posterior, tree = NULL, ppcutoff = 0.05,
                     mcmc = 11000L, burnin = 1000L, thinning = 100L,
                     py1 = 0, py2 = 2, pc1 = 0, pc2 = 2, t1 = 2L, t2 = NULL,
                     scale = c(20, 10, 5), start = c(1, 0.5, 50), n_trees = Inf, haps = NULL,
                     consensus = c("frequency", "majority", "loose", "greedy", "adams"),
                     level = c("support", "fine", "coarse"),
                     n_match = NULL, conf_level = 0.95, plot = TRUE,
                     delimname = "bgmyc", plot_file = NULL) {
  if (!is.numeric(ppcutoff) || length(ppcutoff) != 1L || is.na(ppcutoff) || ppcutoff <= 0 || ppcutoff > 1) {
    cli::cli_abort("{.arg ppcutoff} must be one number above 0 and up to 1.")
  }
  mcmc <- .check_count(mcmc, "mcmc")
  burnin <- .check_count(burnin, "burnin", min = 0L)
  thinning <- .check_count(thinning, "thinning")
  if (mcmc - burnin < thinning) {
    cli::cli_abort(c("No sample of the MCMC is kept.",
                     "i" = "{.arg mcmc} must be at least {.arg burnin} + {.arg thinning}."))
  }
  if (missing(consensus)) consensus <- NULL
  fit <- function(tr) {
    b <- bgmyc(tr, mcmc = mcmc, burnin = burnin, thinning = thinning,
               py1 = py1, py2 = py2, pc1 = pc1, pc2 = pc2, t1 = t1, t2 = t2,
               scale = scale, start = start, ppcutoff = ppcutoff, quiet = TRUE)
    list(group = stats::setNames(b$assignments[[2L]], b$assignments$labels),
         threshold = ppcutoff, passed = TRUE)
  }
  .posterior_ci(posterior, tree, fit, n_trees, haps, consensus, level, n_match, conf_level,
                plot, delimname, plot_file, title = "bGMYC",
                thr_name = "posterior probability", refit = FALSE,
                tol = .Machine$double.eps^0.5, tips = TRUE)
}
