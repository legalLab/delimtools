# delineate.R -- speciation-completion model of species delimitation
# (DELINEATE; Sukumaran, Holder & Knowles 2021), reimplemented from the paper
# and the published code (github.com/jeetsukumaran/delineate, BSD-3-clause).


#' Species Delimitation with a Speciation-Completion Model (DELINEATE)
#'
#' @description
#' `delineate()` decides which lineages of a population tree are separate
#' species under the protracted-speciation model of DELINEATE (Sukumaran,
#' Holder & Knowles 2021). Speciation is completed along the branches of the
#' tree at a rate \eqn{\sigma}{σ}, which is estimated from lineages whose species is
#' already known. The function returns the probability of every species
#' partition consistent with these known species, and, for each unassigned
#' lineage, the probability that it belongs to each known species or to a
#' new one.
#'
#' @param tree A rooted, ultrametric `phylo` tree whose tips are the
#'   lineages (populations, or groups from another delimitation; see
#'   [unit_tree()]), with branch lengths in units of time.
#' @param known A data frame with the columns `labels` (tip labels) and
#'   `species`: the known species of some tips, `NA` for unassigned tips.
#'   Tips missing from `known` are unassigned.
#' @param sigma Optional. A speciation-completion rate (per unit of branch
#'   length) to use instead of estimating it.
#' @param prob_set Cumulative probability of the reported credible set of
#'   partitions. Default: `0.95`.
#' @param max_memory Memory, in GB, that the enumeration of the partitions
#'   may use. Default: `2`. Beyond it the partitions are not enumerated
#'   (with a warning), but `sigma` and the marginal probabilities are still
#'   computed. `0` skips the enumeration.
#' @param max_partitions Number of most probable partitions returned in
#'   `partitions`. Default: `1e4`. The cumulative probabilities and the
#'   credible set are computed over all partitions.
#'
#' @details
#' The model (Sukumaran et al. 2021): along each branch of duration
#' \eqn{\tau}, speciation-completion events occur as a Poisson process of
#' rate \eqn{\sigma}, so a branch carries none with probability
#' \eqn{e^{-\sigma\tau}}. Two tips belong to the same species if and only if
#' no event lies on the path between them (species may be paraphyletic). The
#' probability of a partition of the tips into species is the sum, over all
#' sets of branches carrying events that produce it, of the product of the
#' branch probabilities. Tips of the same known species are never separated, and tips of
#' different known species are never joined.
#'
#' \eqn{\sigma} is estimated by maximum likelihood from the known species
#' alone: the probability of their partition on the tree pruned to the
#' known tips, maximised over \eqn{\sigma} in \eqn{[10^{-8}, 10\lambda]},
#' where \eqn{\lambda} is the pure-birth rate of `tree` (as DELINEATE). As in
#' DELINEATE, \eqn{\hat\sigma = 0} when all known tips are one species,
#' \eqn{\hat\sigma = \infty} when every known species has a single tip, and
#' the confidence interval is the range of \eqn{\sigma} within 1.96
#' log-likelihood units of the maximum. Estimating \eqn{\sigma} needs at
#' least two tips with a known species; the boundary estimates 0 and
#' \eqn{\infty} carry no information on the unassigned tips, so give
#' `sigma` in those cases if you have an independent value.
#'
#' The probabilities of the partitions are joint probabilities with the
#' constraints (`probability`) and, divided by their sum, probabilities
#' given the known species (`conditional`), which sum to 1 and define the
#' credible set.
#'
#' The computations are in C++. The total probability of the known species
#' (hence the estimate of \eqn{\sigma}) and the marginal probabilities of
#' the unassigned tips are computed exactly without listing the partitions,
#' by passes over the tree whose state is only the known species of the
#' block connected to the branch above a node; their cost grows with the
#' number of tips and of known species, not exponentially, so they are
#' available for trees of any size. Listing the partitions, as DELINEATE
#' does, cannot avoid exponential growth with the number of unassigned
#' tips: on a tree of 30 tips with 16 known, 10 unassigned tips give about
#' 180,000 partitions (under a second), 12 give 1.8 million (5 s) and 13
#' give 5.6 million (15 s); 14 exceed `max_memory`. Turning the partial
#' partitions into the final list needs about as much memory again. When
#' the partitions cannot be enumerated, the marginal probabilities show
#' where each unassigned tip belongs; assigning species to more tips, or
#' using fewer, larger units (see [unit_tree()]), makes the enumeration
#' feasible.
#'
#' @return An object of class `"delineate"`: a list with
#' \describe{
#'   \item{`partitions`}{A tibble of the (at most `max_partitions`)
#'     partitions consistent with the known species, from the most to the
#'     least probable: `rank`,
#'     `n_species`, `probability`, `conditional`, `cumulative`, `in_set`
#'     (within the `prob_set` credible set, which also takes partitions
#'     tied with its last one) and `species` (a list of
#'     character vectors, one per species).}
#'   \item{`marginal`}{A tibble with one row per unassigned tip: the
#'     probability `p_new` that it belongs to no known species, and one
#'     column per known species with the probability that it belongs to
#'     it.}
#'   \item{`sigma`, `sigma_ci`, `sigma_estimated`}{The speciation-completion
#'     rate used, its confidence interval, and whether it was estimated.}
#'   \item{`log_prob_known`}{The log of the total probability of the
#'     partitions consistent with the known species.}
#'   \item{`n_partitions`, `n_in_set`}{The numbers of partitions consistent
#'     with the known species and in the credible set (`NA` when they were
#'     not enumerated).}
#'   \item{`known`, `tree`}{The inputs used.}
#' }
#'
#' @author
#' Tomas Hrbek
#'
#' @references
#' Sukumaran J., Holder M. T., Knowles L. L. 2021. Incorporating the
#' speciation process into species delimitation. \emph{PLoS Computational
#' Biology} 17: e1008924. \doi{10.1371/journal.pcbi.1008924}
#'
#' @seealso [unit_tree()], [delineate_tbl()].
#'
#' @examples
#' tr <- ape::read.tree(text = "((a:1,b:1):4,((c:2,d:2):1,(e:0.5,f:0.5):2.5):2);")
#' known <- data.frame(labels = c("a", "b", "c", "d"),
#'                     species = c("sp1", "sp1", "sp2", "sp2"))
#' res <- delineate(tr, known)
#' res
#' res$marginal
#' delineate_tbl(res)
#'
#' @export
delineate <- function(tree, known, sigma = NULL, prob_set = 0.95, max_memory = 2,
                      max_partitions = 1e4) {
  if (!inherits(tree, "phylo"))
    cli::cli_abort(c("{.arg tree} must have class {.cls phylo}.",
                     "x" = "You've supplied an input of class {.cls {class(tree)}}."))
  if (!ape::is.rooted(tree) || !ape::is.binary(tree))
    cli::cli_abort("{.arg tree} must be rooted and binary.")
  if (is.null(tree$edge.length) || anyNA(tree$edge.length) || any(tree$edge.length < 0))
    cli::cli_abort("{.arg tree} must have non-negative branch lengths.")
  if (!ape::is.ultrametric(tree, tol = 1e-6 * max(ape::node.depth.edgelength(tree)), option = 2))
    cli::cli_abort(c("{.arg tree} must be ultrametric (branch lengths in units of time).",
                     "i" = "Make it ultrametric, e.g. with {.fn ape::chronos}."))
  if (anyDuplicated(tree$tip.label))
    cli::cli_abort("Tip labels of {.arg tree} must be unique.")
  if (!is.data.frame(known) || !all(c("labels", "species") %in% names(known)))
    cli::cli_abort("{.arg known} must be a data frame with the columns {.field labels} and {.field species}.")
  if (anyDuplicated(as.character(known$labels)))
    cli::cli_abort("Labels in {.arg known} must be unique.")
  absent <- setdiff(as.character(known$labels), tree$tip.label)
  if (length(absent))
    cli::cli_abort(c("{length(absent)} label{?s} of {.arg known} {?is/are} not tips of {.arg tree}.",
                     "x" = "{.val {absent}}"))
  if (!is.numeric(prob_set) || length(prob_set) != 1L || is.na(prob_set) || prob_set <= 0 || prob_set > 1)
    cli::cli_abort("{.arg prob_set} must be a single number in (0, 1].")
  if (!is.numeric(max_memory) || length(max_memory) != 1L || is.na(max_memory) || max_memory < 0)
    cli::cli_abort("{.arg max_memory} must be a single non-negative number (GB).")
  if (!is.numeric(max_partitions) || length(max_partitions) != 1L || is.na(max_partitions) ||
      max_partitions < 1)
    cli::cli_abort("{.arg max_partitions} must be a single number of at least 1.")

  labs <- tree$tip.label
  sp <- rep(NA_character_, length(labs))
  sp[match(as.character(known$labels), labs)] <- as.character(known$species)
  names(sp) <- labs

  # ---- speciation-completion rate
  ci <- c(NA_real_, NA_real_)
  estimated <- is.null(sigma)
  if (estimated) {
    est <- .delineate_estimate_sigma(tree, sp)
    sigma <- est$sigma
    ci <- est$ci
  } else if (!is.numeric(sigma) || length(sigma) != 1L || is.na(sigma) || sigma < 0) {
    cli::cli_abort("{.arg sigma} must be a single non-negative number.")
  }

  # ---- total probability of the known species, and marginals (polynomial)
  args <- .delineate_args(tree, sp)
  log_total <- .delineate_call("loglik", args, sigma)
  if (!is.finite(log_total))
    cli::cli_abort("No partition is consistent with the known species at sigma = {.val {sigma}}.")
  known_sp <- args$species
  free <- which(is.na(sp))
  marginal <- tibble::tibble(labels = labs[free])
  if (length(free)) {
    mat <- .delineate_call("marginal", args, sigma)
    marginal$p_new <- mat[, 1]
    for (k in seq_along(known_sp)) marginal[[known_sp[k]]] <- mat[, k + 1L]
  }

  # ---- enumeration of the partitions (exponential)
  en <- if (max_memory > 0) {
    .delineate_call("enum", args, sigma, max_memory = max_memory,
                    max_out = max_partitions)
  } else list(overflow = TRUE)
  n_parts <- NA_integer_
  n_set <- NA_integer_
  if (en$overflow) {
    if (max_memory > 0)
      cli::cli_warn(c("Too many partitions to enumerate: they would need more than {max_memory} GB of memory.",
                      "i" = "{.field sigma} and the marginal probabilities in {.field marginal} are exact; {.field partitions} is empty.",
                      "i" = "Assign species to more tips, use fewer, larger units (see {.fn unit_tree}), or raise {.arg max_memory}."))
    partitions <- tibble::tibble(rank = integer(0), n_species = integer(0),
                                 probability = numeric(0), conditional = numeric(0),
                                 cumulative = numeric(0), in_set = logical(0), species = list())
  } else {
    cond <- exp(en$logp - log_total)
    cum <- cumsum(cond)
    in_set <- c(TRUE, utils::head(cum, -1) < prob_set)
    # partitions tied with the last one in the set are in it too
    last <- cond[max(which(in_set))]
    in_set <- in_set | abs(cond - last) <= 1e-9 * last
    n_parts <- length(cond)
    n_set <- sum(in_set)
    keep <- seq_len(min(n_parts, max_partitions))
    memb <- en$membership
    species <- lapply(keep, function(i) unname(split(labs, memb[i, ])))
    partitions <- tibble::tibble(rank = keep, n_species = apply(memb, 1L, max),
                                 probability = exp(en$logp[keep]), conditional = cond[keep],
                                 cumulative = cum[keep], in_set = in_set[keep], species = species)
  }

  structure(
    list(partitions = partitions, marginal = marginal, sigma = sigma, sigma_ci = ci,
         sigma_estimated = estimated, known = sp, tree = tree, prob_set = prob_set,
         log_prob_known = log_total, n_partitions = n_parts, n_in_set = n_set),
    class = "delineate"
  )
}


#' @export
print.delineate <- function(x, ...) {
  p <- x$partitions
  cli::cat_line(cli::style_bold("Speciation-completion delimitation (DELINEATE)"))
  cli::cat_line("  lineages:              ", length(x$known), " (",
                sum(!is.na(x$known)), " with a known species)")
  cli::cat_line("  completion rate sigma: ", signif(x$sigma, 4),
                if (x$sigma_estimated && all(is.finite(x$sigma_ci)))
                  paste0(" (CI ", signif(x$sigma_ci[1], 3), " - ", signif(x$sigma_ci[2], 3), ")")
                else if (!x$sigma_estimated) " (given)" else "")
  if (is.na(x$n_partitions)) {
    cli::cat_line("  partitions:            not enumerated (see max_memory); marginal probabilities only")
  } else {
    cli::cat_line("  partitions:            ", x$n_partitions, " consistent with the known species",
                  if (nrow(p) < x$n_partitions) paste0(" (", nrow(p), " most probable kept)") else "")
    cli::cat_line("  best partition:        ", p$n_species[1], " species, probability ",
                  signif(p$conditional[1], 3))
    cli::cat_line("  ", round(100 * x$prob_set), "% credible set:      ", x$n_in_set,
                  " partition", if (x$n_in_set > 1) "s")
  }
  invisible(x)
}

#' @export
summary.delineate <- function(object, ...) print(object, ...)


#' Reduce a Tree to One Tip per Group of a Delimitation
#'
#' @description
#' `unit_tree()` prepares the population tree of [delineate()] from an
#' ultrametric gene tree and a delimitation (e.g. the output of a `*_tbl()`
#' function or of [delim_consensus()]): each group is reduced to one tip,
#' labelled with the group name.
#'
#' @param tree A rooted, binary, ultrametric `phylo` tree whose tips are the
#'   samples (e.g. a BEAST tree or the output of [ape::chronos()]).
#' @param delim A data frame with a first column `labels` and one or more
#'   partition columns.
#' @param group Name of the partition column. Default: the only partition
#'   column.
#'
#' @details
#' Each group keeps the tip that comes first in the tree, so the branch to
#' it runs from the group's stem (where it joins the rest of the tree) to
#' the present. Groups should be
#' monophyletic in `tree`; a warning lists those that are not, whose
#' position in the reduced tree is that of their first tip. Samples of
#' `tree` not in `delim`, or with no group (`NA`), are dropped. The sample
#' of each group is kept in the attribute `"units"`, so that
#' [delineate_tbl()] can return species for every sample.
#'
#' @return A `phylo` tree with one tip per group.
#'
#' @author
#' Tomas Hrbek
#'
#' @seealso [delineate()].
#'
#' @export
unit_tree <- function(tree, delim, group = NULL) {
  if (!inherits(tree, "phylo"))
    cli::cli_abort(c("{.arg tree} must have class {.cls phylo}.",
                     "x" = "You've supplied an input of class {.cls {class(tree)}}."))
  if (!ape::is.rooted(tree) || !ape::is.binary(tree))
    cli::cli_abort("{.arg tree} must be rooted and binary.")
  if (is.null(tree$edge.length) || anyNA(tree$edge.length) || any(tree$edge.length < 0))
    cli::cli_abort("{.arg tree} must have non-negative branch lengths.")
  if (!ape::is.ultrametric(tree, tol = 1e-6 * max(ape::node.depth.edgelength(tree)), option = 2))
    cli::cli_abort(c("{.arg tree} must be ultrametric (branch lengths in units of time).",
                     "i" = "Make it ultrametric, e.g. with {.fn ape::chronos}."))
  if (anyDuplicated(tree$tip.label))
    cli::cli_abort("Tip labels of {.arg tree} must be unique.")
  .check_delim_table(delim, min_parts = 1L)
  parts <- names(delim)[-1]
  if (is.null(group)) {
    if (length(parts) > 1L)
      cli::cli_abort(c("{.arg delim} has several partition columns: choose one with {.arg group}.",
                       "i" = "Columns: {.val {parts}}."))
    group <- parts
  }
  if (!group %in% parts)
    cli::cli_abort("{.arg group} must be the name of a partition column of {.arg delim}.")

  g <- as.character(delim[[group]])[match(tree$tip.label, as.character(delim$labels))]
  drop <- is.na(g)
  if (any(drop)) {
    cli::cli_inform(c("i" = "Dropping {sum(drop)} tip{?s} of {.arg tree} without a group in {.field {group}}."))
    tree <- ape::drop.tip(tree, tree$tip.label[drop])
    g <- g[!drop]
  }
  units <- stats::setNames(g, tree$tip.label)
  groups <- unique(g)
  not_mono <- groups[vapply(groups, function(k) {
    tips <- tree$tip.label[g == k]
    length(tips) > 1L && !ape::is.monophyletic(tree, tips)
  }, logical(1))]
  if (length(not_mono))
    cli::cli_warn(c("{length(not_mono)} group{?s} {?is/are} not monophyletic in {.arg tree}:",
                    "i" = "{.val {not_mono}}"))
  keep <- tree$tip.label[match(groups, g)]
  out <- ape::keep.tip(tree, keep)
  out$tip.label <- groups[match(out$tip.label, keep)]
  attr(out, "units") <- units
  out
}


#' Arguments of the C++ engine: postorder edges, species codes
#' @return list(parent, child, len, n_tips, sp (0-based species codes, -1
#'   unassigned), K, species (names of the codes))
#' @keywords internal
#' @noRd
.delineate_args <- function(tree, sp) {
  species <- sort(unique(stats::na.omit(unname(sp))))
  code <- match(sp[tree$tip.label], species) - 1L
  code[is.na(code)] <- -1L
  list(parent = as.integer(tree$edge[, 1]), child = as.integer(tree$edge[, 2]),
       len = as.double(tree$edge.length), n_tips = length(tree$tip.label),
       sp = as.integer(code), K = length(species), species = species)
}

#' Call an entry point of delineate_r.cpp
#' @keywords internal
#' @noRd
.delineate_call <- function(what = c("loglik", "marginal", "enum"), args, sigma,
                            max_memory = NULL, max_out = NULL) {
  # each .Call names its registered routine directly, so R CMD check can
  # verify the registration
  sigma <- as.double(sigma)
  switch(match.arg(what),
    loglik = .Call(delineate_loglik_call, args$parent, args$child, args$len,
                   args$n_tips, args$sp, args$K, sigma),
    marginal = .Call(delineate_marginal_call, args$parent, args$child, args$len,
                     args$n_tips, args$sp, args$K, sigma),
    enum = .Call(delineate_enum_call, args$parent, args$child, args$len,
                 args$n_tips, args$sp, args$K, sigma, as.double(max_memory),
                 as.double(max_out))
  )
}

#' Estimate sigma from the known species (tree pruned to the known tips)
#' @keywords internal
#' @noRd
.delineate_estimate_sigma <- function(tree, sp) {
  kt <- names(sp)[!is.na(sp)]
  spk <- sp[kt]
  n_sp <- length(unique(spk))
  if (length(kt) < 2L || n_sp < 1L)
    cli::cli_abort(c("Too few tips with a known species to estimate {.arg sigma}.",
                     "i" = "Assign species to more tips, or give {.arg sigma}."), call = NULL)
  if (n_sp == 1L) return(list(sigma = 0, ci = c(0, NA_real_)))
  if (all(table(spk) == 1L)) return(list(sigma = Inf, ci = c(NA_real_, Inf)))

  sub <- ape::keep.tip(tree, kt)
  args <- .delineate_args(sub, spk)
  lnl <- function(s) .delineate_call("loglik", args, s)
  lambda <- tryCatch(ape::yule(tree)$lambda, error = function(e) NA_real_)
  if (!is.finite(lambda) || lambda <= 0) lambda <- (length(tree$tip.label) - 2) / sum(tree$edge.length)
  lo <- 1e-8
  hi <- 10 * lambda
  if (!is.finite(lnl(sqrt(lo * hi))))
    cli::cli_abort(c("The known species are incompatible with {.arg tree}.",
                     "i" = "No placement of speciation-completion events keeps each known species together and apart from the others.",
                     "i" = "Check the species of the tips in {.arg known}."), call = NULL)
  opt <- stats::optimize(function(ls) lnl(exp(ls)), log(c(lo, hi)), maximum = TRUE)
  s_hat <- exp(opt$maximum)
  l_max <- opt$objective
  # 1.96 log-likelihood units below the maximum (as in DELINEATE's code)
  drop <- function(ls) lnl(exp(ls)) - (l_max - 1.96)
  ci_lo <- if (drop(log(lo)) < 0) exp(stats::uniroot(drop, c(log(lo), log(s_hat)))$root) else lo
  ci_hi <- if (drop(log(hi)) < 0) exp(stats::uniroot(drop, c(log(s_hat), log(hi)))$root) else hi
  list(sigma = s_hat, ci = c(ci_lo, ci_hi))
}
