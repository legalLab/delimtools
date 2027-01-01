#' Node Support of a GMYC Delimitation
#'
#' @description
#' `gmyc_support()` gives the support of every inner node of the tree in a
#' result of [gmyc()]: the weight of the evidence that the node is a
#' speciation, that is, that the lineages on its two sides are different
#' species. It also gives the original support value of GMYC (Fujisawa and
#' Barraclough 2013), that of the node as the ancestor of a species, in the
#' column `species_support`.
#'
#' @param x A result of [gmyc()], of class `"gmyc"`.
#'
#' @details
#' GMYC divides the nodes of an ultrametric tree by a threshold in time: those
#' older than it are speciations, and the others are coalescences (splits
#' within a species). [gmyc()] calculates the likelihood of every threshold
#' and [gmyc_tbl()] gives the groups of the best one. `gmyc_support()` uses
#' all of them: each has an Akaike weight, and the support of a node is the sum
#' of the weights of the thresholds younger than it:
#' * near 1, the split is between species;
#' * near 0, the split is within a species;
#' * in between, the node is close to the threshold.
#'
#' The null model, in which the whole tree is one species, is among the models,
#' with 2 parameters; the others have 4, as in the likelihood ratio test of
#' [gmyc()]. If the null model is not much worse than the others, the support of
#' all the nodes is low, including the root.
#'
#' **Two kinds of support.** `support` is that of a split: the lineages on the
#' two sides of the node are different species. `species_support` is that of a
#' species: all the tips below the node, and no others, are one species. A
#' clade with a high `species_support` is a well supported species, and its own
#' node has a low `support`, as the splits within it are not between species.
#'
#' **`species_support` is the original GMYC support**, the one that
#' `gmyc.support()` of the package \pkg{splits} calculates: the sum of the
#' Akaike weights of the delimitations in which the node is the most recent
#' common ancestor of a species. Use this column to report the GMYC support of
#' the species, or to compare it with published values. `support` is not in
#' \pkg{splits}; it is the equivalent of [mptp_support()].
#'
#' The values can differ a little from those of \pkg{splits}, because all the
#' thresholds are used here. `gmyc.support()` uses only the best ones, up to a
#' total weight of 0.95 (its argument `p`), and rescales their weights to sum
#' to 1, which makes high values slightly higher. With all the thresholds the
#' two are the same.
#'
#' The two columns are related: `species_support` is the `support` of the parent
#' node minus that of the node, and for the root, 1 minus its `support`. A
#' species of a single tip has no value, as it has no inner node.
#'
#' **They are not probabilities.** The Akaike weights say how much of the evidence
#' favours a split at the node, among the thresholds of this tree. There are no
#' priors, and the other parameters are at their best values for each threshold.
#' For a posterior probability use [bgmyc_support()]. The values of the two are
#' usually similar. The result is always the same for the same tree, as there is
#' no sampling.
#'
#' **`support` depends only on the age of the node.** As there is one
#' threshold for the whole tree, an older node never has less support than a
#' younger one. An intermediate value says that the node is close to the
#' threshold, and not that this clade in particular is doubtful. With
#' [mptp_support()] two nodes of the same age can have a very different support.
#'
#' **What they are not.** Neither column is the posterior probability of the
#' clade in the tree. Both are conditional on the tree and its node ages, which are taken as known. For the support of the groups
#' over many trees, which includes the uncertainty of the tree, use
#' [gmyc_ci()].
#'
#' **Drawing the support.** `node` is the number of the node in the tree given
#' to [gmyc()], a `treedata` or a `phylo` object, as \pkg{treeio},
#' \pkg{ggtree} and \pkg{ape} number the nodes in the same way. If a `treedata`
#' object already has a column `support`, rename that of `gmyc_support()`
#' before joining the two by `node`, as in the example.
#'
#' @return
#' A data frame with a row per inner node, the columns of [mptp_support()], and
#' `species_support`:
#' * `node_label`: the label of the node in the tree. If a `treedata` object
#'   has no node labels, its column `support` or `bootstrap` is used. Nodes
#'   without a label are named `Inner_1`, `Inner_2`, ..., which are not node
#'   numbers.
#' * `support`: the support of the node as a split between species, a sum of
#'   Akaike weights from 0 to 1.
#' * `node`: the number of the node in the tree.
#' * `species_support`: the support of the node as the ancestor of a species, a
#'   sum of Akaike weights from 0 to 1. This is the original GMYC support.
#'
#' @author
#' Tomas Hrbek
#'
#' @references
#' Fujisawa T., Barraclough T.G. 2013. Delimiting species using single-locus
#' data and the Generalized Mixed Yule Coalescent approach: a revised method
#' and evaluation on simulated data sets. Systematic Biology 62(5): 707-724.
#'
#' @seealso [gmyc()], [bgmyc_support()], [mptp_support()]; [gmyc_ci()] for the
#'   support of the groups over posterior trees.
#'
#' @examples
#' \donttest{
#' res <- gmyc(geophagus_beast)
#' sup <- gmyc_support(res)
#'
#' # the nodes close to the threshold
#' sup[sup$support > 0.05 & sup$support < 0.95, ]
#'
#' # the original GMYC support: the species, from the best supported
#' species <- sup[sup$species_support > 0.5, ]
#' species[order(-species$species_support), ]
#'
#' # the support of the speciations on the tree, with ggtree
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   high <- sup[sup$support > 0.5, ]
#'   gmyc_sup <- data.frame(node = high$node, gmyc_support = high$support)
#'   tr <- dplyr::full_join(geophagus_beast, gmyc_sup, by = "node")
#'   print(ggtree::ggtree(tr) +
#'     ggtree::geom_nodelab(ggplot2::aes(label = round(gmyc_support, 2),
#'                                       subset = !is.na(gmyc_support))))
#' }
#' }
#'
#' @export
gmyc_support <- function(x) {
  if (!inherits(x, "gmyc"))
    cli::cli_abort(c("Input data must have class {.cls gmyc}.",
                     "i" = "You can create a {.cls gmyc} object by running {.fn gmyc}."))

  tree   <- x$tree
  n_tips <- length(tree$tip.label)
  ll     <- x$likelihood

  # the first model is the null model: the root is the ancestor of one species
  mrca       <- x$MRCA
  mrca[[1L]] <- 1L
  # nodes of the same age give the same threshold more than once
  use    <- which(is.finite(ll) & !duplicated(mrca))
  aic    <- 2 * ifelse(use == 1L, 2, 4) - 2 * ll[use]
  weight <- exp(-(aic - min(aic)) / 2)
  weight <- weight / sum(weight)

  # the nodes from the root to the tips, so that a parent is before its children
  order  <- rev(.node_order(tree)) - n_tips
  parent <- tree$edge[match(order + n_tips, tree$edge[, 2L]), 1L] - n_tips
  within <- numeric(tree$Nnode)
  for (i in seq_along(use)) {
    species <- logical(tree$Nnode)
    species[mrca[[use[[i]]]]] <- TRUE
    for (k in seq_along(order)[-1L])
      if (species[[parent[[k]]]]) species[[order[[k]]]] <- TRUE
    within[species] <- within[species] + weight[[i]]
  }
  .node_support(tree, pmax(0, 1 - within))
}
