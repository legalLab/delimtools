#' Run PTP species delimitation (MCMC)
#'
#' Alias of \code{\link{mptp_mcmc}} with \code{method} defaulting to
#' \code{"single"} (the single-rate PTP model), rather than
#' \code{mptp_mcmc}'s own default of \code{"multi"} (the multi-rate mPTP
#' model).
#'
#' @inheritParams mptp_mcmc
#' @param method Coalescent rate model: \code{"single"} (default) or
#'   \code{"multi"}.
#'
#' @return
#' See \code{\link{mptp_mcmc}}.
#'
#' @author
#' Tomas Hrbek
#'
#' @examples
#' \dontrun{
#' # a short chain: use more steps, the default 1e6, and several runs,
#' # mcmc_runs, in an analysis
#' nwk <- system.file("extdata", "geophagus_haps_raxml.nwk", package = "delimtools")
#' res <- ptp_mcmc(nwk, mcmc_steps = 100000L, mcmc_burnin = 10000L,
#'                 seed = 1, quiet = TRUE)
#' print(res)
#' ptp_tbl(res)
#' head(mptp_support(res))
#' }
#'
#' @inherit mptp_mcmc references
#'
#' @seealso \code{\link{mptp_mcmc}}, \code{\link{ptp}}, \code{\link{ptp_tbl}},
#'   \code{\link{mptp_support}}
#' @export
ptp_mcmc <- function(tree,
                     method           = c("single", "multi"),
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

  method <- match.arg(method)

  mptp_mcmc(
    tree             = tree,
    method           = method,
    mcmc_steps       = mcmc_steps,
    mcmc_sample      = mcmc_sample,
    mcmc_burnin      = mcmc_burnin,
    mcmc_runs        = mcmc_runs,
    mcmc_credible    = mcmc_credible,
    mcmc_startnull   = mcmc_startnull,
    mcmc_startrandom = mcmc_startrandom,
    mcmc_startml     = mcmc_startml,
    outgroup         = outgroup,
    outgroup_crop    = outgroup_crop,
    pvalue           = pvalue,
    minbr            = minbr,
    seed             = seed,
    quiet            = quiet
  )
}
