#' Node Support of a bGMYC Delimitation
#'
#' @description
#' `bgmyc_support()` gives the support of every inner node of the tree in a
#' result of [bgmyc()]: the posterior probability that the node is a
#' speciation, that is, that the lineages on its two sides are different
#' species. It also gives the posterior probability that the node is the
#' ancestor of a species, in the column `species_support`, which is the
#' equivalent for bGMYC of the original support value of GMYC.
#'
#' @param x A result of [bgmyc()], of class `"bgmyc_fit"`.
#'
#' @details
#' GMYC divides the nodes of an ultrametric tree by a threshold in time: those
#' older than it are speciations, and the others are coalescences (splits
#' within a species). [bgmyc()] samples the threshold by MCMC, and the support
#' of a node is the proportion of the samples in which it is older than the
#' threshold:
#' * near 1, the split is between species;
#' * near 0, the split is within a species;
#' * in between, the node is close to the threshold.
#'
#' It is calculated from the matrix `probmat` of the result: it is 1 minus the
#' probability that two tips on different sides of the node are of the same
#' species. It does not depend on `ppcutoff`.
#'
#' **Two kinds of support.** `support` is that of a split: the lineages on the
#' two sides of the node are different species. `species_support` is that of a
#' species: all the tips below the node, and no others, are one species. A
#' clade with a high `species_support` is a well supported species, and its own
#' node has a low `support`, as the splits within it are not between species.
#'
#' **`species_support` is the equivalent of the original GMYC support**, the one
#' that `gmyc.support()` of the package \pkg{splits} calculates for the results
#' of GMYC (Fujisawa and Barraclough 2013) and that [gmyc_support()] gives in
#' the column of the same name. Here it is the proportion of the samples in
#' which the node is the most recent common ancestor of a species, so it is a
#' posterior probability and not a sum of Akaike weights. `support` is the
#' equivalent of [mptp_support()].
#'
#' The two columns are related: `species_support` is the `support` of the parent
#' node minus that of the node, and for the root, 1 minus its `support`. A
#' species of a single tip has no value, as it has no inner node.
#'
#' **`support` depends only on the age of the node.** As there is one
#' threshold for the whole tree, an older node never has less support than a
#' younger one. An intermediate value says that the node is close to the
#' threshold, and not that this clade in particular is doubtful. With
#' [mptp_support()] two nodes of the same age can have a very different support.
#'
#' **What they are not.** Neither column is the posterior probability of the
#' clade in the tree. Both are conditional on the tree and its node ages, which are taken as known,
#' on the model and on its priors. With the default `t1 = 2` the whole tree is
#' never one species, so the root always has a `support` of 1. For the support of
#' the groups over many trees, which includes the uncertainty of the tree, use
#' [bgmyc_ci()].
#'
#' **Drawing the support.** `node` is the number of the node in the tree given
#' to [bgmyc()], a `treedata` or a `phylo` object, as \pkg{treeio},
#' \pkg{ggtree} and \pkg{ape} number the nodes in the same way. If a `treedata`
#' object already has a column `support`, rename that of `bgmyc_support()`
#' before joining the two by `node`, as in the example.
#'
#' @return
#' A data frame with a row per inner node, the columns of [mptp_support()], and
#' `species_support`:
#' * `node_label`: the label of the node in the tree. If a `treedata` object
#'   has no node labels, its column `support` or `bootstrap` is used. Nodes
#'   without a label are named `Inner_1`, `Inner_2`, ..., which are not node
#'   numbers.
#' * `support`: the posterior probability that the node is a split between
#'   species.
#' * `node`: the number of the node in the tree.
#' * `species_support`: the posterior probability that the node is the ancestor
#'   of a species.
#'
#' @author
#' Tomas Hrbek
#'
#' @references
#' Reid N.M., Carstens B.C. 2012. Phylogenetic estimation error can decrease
#' the accuracy of species delimitation: a Bayesian implementation of the
#' general mixed Yule-coalescent model. BMC Evolutionary Biology 12: 196.
#'
#' Fujisawa T., Barraclough T.G. 2013. Delimiting species using single-locus
#' data and the Generalized Mixed Yule Coalescent approach: a revised method
#' and evaluation on simulated data sets. Systematic Biology 62(5): 707-724.
#'
#' @seealso [bgmyc()], [gmyc_support()], [mptp_support()]; [bgmyc_ci()] for the
#'   support of the groups over posterior trees.
#'
#' @examples
#' \donttest{
#' set.seed(1)
#' res <- bgmyc(geophagus_beast, quiet = TRUE)
#' sup <- bgmyc_support(res)
#'
#' # the nodes close to the threshold
#' sup[sup$support > 0.05 & sup$support < 0.95, ]
#'
#' # the species, from the best supported
#' species <- sup[sup$species_support > 0.5, ]
#' species[order(-species$species_support), ]
#'
#' # the support of the speciations on the tree, with ggtree
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   high <- sup[sup$support > 0.5, ]
#'   bgmyc_sup <- data.frame(node = high$node, bgmyc_support = high$support)
#'   tr <- dplyr::full_join(geophagus_beast, bgmyc_sup, by = "node")
#'   print(ggtree::ggtree(tr) +
#'     ggtree::geom_nodelab(ggplot2::aes(label = round(bgmyc_support, 2),
#'                                       subset = !is.na(bgmyc_support))))
#' }
#' }
#'
#' @export
bgmyc_support <- function(x) {
  if (!inherits(x, "bgmyc_fit"))
    cli::cli_abort(c("Input data must have class {.cls bgmyc_fit}.",
                     "i" = "You can create a {.cls bgmyc_fit} object by running {.fn bgmyc}."))
  if (nrow(x$par) == 0L)
    cli::cli_abort(c("The {.fn bgmyc} result has no MCMC samples.",
                     "i" = "Use a larger {.arg mcmc}, or a smaller {.arg burnin} or {.arg thinning}."))

  # a tip on each side of every inner node; a species is a clade, so these two
  # are in the same one only if the node is within a species
  sides <- .node_sides(x$tree)
  .node_support(x$tree, 1 - x$probmat[sides])
}
