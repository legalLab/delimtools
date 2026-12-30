#' Run PTP species delimitation (Maximum Likelihood)
#'
#' Alias of \code{\link{mptp}} with \code{method} defaulting to
#' \code{"single"} (the single-rate PTP model), rather than \code{mptp}'s own
#' default of \code{"multi"} (the multi-rate mPTP model).
#'
#' @inheritParams mptp
#'
#' @return
#' See \code{\link{mptp}}.
#' 
#' @author 
#' Tomas Hrbek
#'
#' @examples
#' \dontrun{
#' # a Newick file
#' nwk <- system.file("extdata", "geophagus_raxml.nwk", package = "delimtools")
#' res <- ptp(nwk, seed = 1, quiet = TRUE)
#' print(res)
#'
#' # the same tree read with treeio, as a treedata object
#' if (requireNamespace("treeio", quietly = TRUE)) {
#'   tr <- treeio::read.newick(nwk, node.label = "support")
#'   res <- ptp(tr, seed = 1, quiet = TRUE)
#' }
#'
#' # the same tree read with ape, as a phylo object
#' phy <- ape::read.tree(nwk)
#' res <- ptp(phy, seed = 1, quiet = TRUE)
#' ptp_tbl(res)
#' # the bundled tree (treedata) is also accepted: ptp(geophagus_raxml)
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
#' @seealso \code{\link{mptp}}, \code{\link{ptp_mcmc}}, \code{\link{ptp_tbl}}
#' @export
ptp <- function(tree,
                 method        = c("single", "multi"),
                 outgroup      = NULL,
                 outgroup_crop = FALSE,
                 pvalue        = 0.001,
                 minbr         = 0.0001,
                 seed          = as.integer(Sys.time()),
                 quiet         = FALSE) {

  method <- match.arg(method)

  mptp(
    tree          = tree,
    method        = method,
    outgroup      = outgroup,
    outgroup_crop = outgroup_crop,
    pvalue        = pvalue,
    minbr         = minbr,
    seed          = seed,
    quiet         = quiet
  )
}
