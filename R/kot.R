# kot.R -- Birky's K/theta method of species delimitation (Birky 2013;
# Birky et al. 2010), following the operational choices of KoT (Spoeri et
# al. 2021): raw p-distances over sites where both sequences have A, C, G or
# T; a neighbour-joining tree of the unique haplotypes rooted at its
# midpoint; theta = pi / (1 - 4 pi / 3) within clades and K = Jukes-Cantor
# of the mean p between clades; sister groups tested from the tips to the
# root.


#' K/\eqn{\theta}{θ} Species Delimitation (Birky's 4× Rule)
#'
#' @description
#' `kot()` delimits species with the K/\eqn{\theta}{θ} method of Birky (2013): two sister
#' clades are separate species when the mean distance between them (K) is
#' at least `threshold` times the diversity within them (\eqn{\theta}{θ}). With the
#' default threshold of 4, this means that the clades are separate species
#' with a probability of at least 0.95. The implementation follows KoT
#' (Spöri et al. 2021).
#'
#' @param x Path to a FASTA file, or a `DNAbin` object: aligned, or
#'   unaligned (see `kmer`).
#' @param tree Optional. A `phylo` tree whose tips are the sequences of `x`
#'   (same labels). It must be binary; an unrooted tree is rooted at its
#'   midpoint. Default: a neighbour-joining tree of the unique haplotypes,
#'   rooted at its midpoint, as in KoT.
#' @param threshold K/\eqn{\theta}{θ} ratio at or above which two clades are separate
#'   species. Default: `4` (probability \eqn{\ge}{≥} 0.95); KoT suggests `6` for a
#'   probability \eqn{\ge}{≥} 0.99.
#' @param transitive If `TRUE`, after two groups are merged at a node, any
#'   other pair of groups below that node whose ratio is below `threshold`
#'   is merged too, until none is left (KoT's "transitivity" option).
#'   Default: `FALSE`. Merged groups are more diverse (larger \eqn{\theta}{θ}), which
#'   lowers their ratios with the other groups, so this option can merge
#'   widely (all of `geophagus` becomes one species at the default
#'   threshold).
#' @param kmer Logical. Compute the p-distances with [kmer_dist()] (k-mers
#'   and pairwise alignment of the ungapped sequences) even when `x` is
#'   aligned. Default `FALSE`: an alignment is used as it is, as before.
#'   Unaligned sequences (a FASTA file or `DNAbin` list whose sequences
#'   differ in length) always use [kmer_dist()], with a message. Sequences of
#'   the same length are taken as aligned, so set `kmer = TRUE` for unaligned
#'   sequences that happen to have the same length (such as trimmed
#'   amplicons). With the k-mer distances, haplotypes are identical ungapped
#'   sequences, and \eqn{L} (see Details) is the length of the longest
#'   sequence.
#' @param kmer_args A named list of arguments for [kmer_dist()]: `k`,
#'   `threshold`, `band` and `scores`. Default: its defaults.
#'
#' @details
#' Distances are raw p-distances over the sites where both sequences have
#' A, C, G or T (pairwise deletion of gaps, N and ambiguity codes), as in
#' KoT. Unless a tree is given, identical sequences are merged into one
#' haplotype for the tree, but every individual counts in the means below.
#'
#' The tree is visited from the tips to the root. Each tip starts as one
#' group. At each node, the two sides are compared through their closest
#' pair of groups (smallest K, one group from each side):
#' \itemize{
#'   \item \eqn{\pi} of a group is the mean p-distance over all pairs of its
#'     individuals, and \eqn{\theta = \pi / (1 - 4\pi/3)}. A group of one
#'     individual counts as \eqn{n = 2}, and when \eqn{\pi = 0} (identical
#'     sequences) it is replaced by \eqn{2 / (L n (n - 1))}, where \eqn{L} is
#'     the alignment length (one difference assumed; Birky 2013).
#'   \item \eqn{K = -\frac{3}{4} \ln(1 - \frac{4}{3} \bar p)}, where
#'     \eqn{\bar p} is the mean p-distance over all pairs of individuals of
#'     the two groups.
#'   \item The larger of the two \eqn{\theta}{θ} is used. If \eqn{K/\theta \ge}
#'     `threshold`, all groups of both sides are kept as separate species;
#'     otherwise the two compared groups are merged.
#' }
#' KoT compares the first group listed on each side rather than the closest
#' pair; its documentation and Birky (2013) describe the closest one, which
#' is what `kot()` uses. Results can therefore differ from KoT's when a side
#' already holds several species. Clade support (Birky uses NJ bootstrap
#' support of at least 70 percent) is not taken into account.
#'
#' **Overlap.** In an alignment, the 5' and 3' ends of a sequence that
#' hold only `-`, `?` or `N` are missing data (best coded `-`); within the
#' sequence, `-` is a deletion and `?` or `N` an ambiguous base (best coded
#' `N`). Two sequences overlap over the sites between the later start and
#' the earlier end. If any two do not overlap, their distance is undefined,
#' and `kot()` stops, listing the groups of sequences that do not
#' overlap, which groups do not overlap which, and the largest set of
#' sequences that all overlap one another: one group of each such pair must
#' be removed.
#' Unaligned sequences have no common sites, so they are first placed
#' against each other by the offsets of the k-mers (k = 8) that they share,
#' counting a pair only when at least 4 k-mers agree on its offset; a
#' sequence that cannot be placed this way is aligned against the longest
#' sequence. The analysis also stops if a sequence cannot be placed, or is
#' in the opposite orientation to the others (reverse complement); the
#' positions in the report are then approximate.
#'
#' @return An object of class `"kot"`: a list with
#' \describe{
#'   \item{`partition`}{Integer vector of species numbers, named by sample.}
#'   \item{`n_species`}{Number of species.}
#'   \item{`comparisons`}{A tibble with one row per internal node of the
#'     tree: `node`, the sizes `n_1` and `n_2` of the two compared groups,
#'     `K`, `theta_1`, `theta_2`, `ratio` (K over the larger \eqn{\theta}{θ}) and `split`
#'     (`TRUE` when `ratio >= threshold`).}
#'   \item{`tree`}{The rooted tree used (tips are haplotypes, labelled with
#'     their first sample, unless `tree` was given).}
#'   \item{`haplotype`}{Tip label of each sample's haplotype.}
#'   \item{`threshold`, `transitive`, `seqlength`}{The settings used.}
#'   \item{`kmer`}{`TRUE` if the distances were computed with [kmer_dist()].}
#' }
#'
#' @author 
#' Tomas Hrbek
#' 
#' @references
#' Birky C. W. Jr. 2013. Species detection and identification in sexual
#' organisms using population genetic theory and DNA sequences.
#' \emph{PLoS ONE} 8: e52544. \doi{10.1371/journal.pone.0052544}
#'
#' Birky C. W. Jr., Adams J., Gemmel M., Perry J. 2010. Using population
#' genetic theory and DNA sequences for species detection and
#' identification in asexual organisms. \emph{PLoS ONE} 5: e10609.
#' \doi{10.1371/journal.pone.0010609}
#'
#' Spöri Y., Stoch F., Dellicour S., Birky C. W. Jr., Flot J.-F. 2021. KoT: an
#' automatic implementation of the K/\eqn{\theta}{θ} method for species delimitation.
#' \emph{bioRxiv}. \doi{10.1101/2021.08.17.454531}
#'
#' @seealso [kot_tbl()], [join_delim()].
#'
#' @examples
#' \dontrun{
#' # an aligned FASTA file
#' fas <- system.file("extdata", "geophagus_ali.fasta", package = "delimtools")
#' res <- kot(fas)
#' res
#'
#' # the same alignment as a DNAbin object
#' seqs <- ape::read.FASTA(fas)
#' res <- kot(seqs)
#' kot_tbl(res)
#'
#' # unaligned sequences, as a DNAbin object: the distances are computed
#' # with kmer_dist()
#' unali <- system.file("extdata", "geophagus.fasta", package = "delimtools")
#' seqs_unali <- ape::read.FASTA(unali)
#' res_unali <- kot(seqs_unali)
#' kot_tbl(res_unali)
#' # the unaligned FASTA file is also accepted: kot(unali); and
#' # kot(seqs, kmer = TRUE) uses kmer_dist() on the alignment
#' }
#'
#' @export
kot <- function(x, tree = NULL, threshold = 4, transitive = FALSE, kmer = FALSE,
                kmer_args = list()) {
  if (!is.numeric(threshold) || length(threshold) != 1L || is.na(threshold) || threshold <= 0)
    cli::cli_abort(c("{.arg threshold} must be a single positive number.",
                     "x" = "You've supplied {.val {threshold}}."))
  if (!is.logical(transitive) || length(transitive) != 1L || is.na(transitive))
    cli::cli_abort("{.arg transitive} must be {.code TRUE} or {.code FALSE}.")

  input <- .delim_input(x, kmer)
  if (input$kmer) {
    seqs <- input$seqs
    labs <- names(seqs)
    L <- max(nchar(seqs))
  } else {
    dna <- input$dna
    labs <- rownames(dna)
    L <- ncol(dna)
  }
  if (anyDuplicated(labs))
    cli::cli_abort(c("Sequence names must be unique.",
                     "x" = "Duplicated: {.val {unique(labs[duplicated(labs)])}}."))

  # ---- units of the tree (haplotypes, or the given tips) and their weights
  if (is.null(tree)) {
    key <- if (input$kmer) unname(seqs) else apply(toupper(as.character(dna)), 1L, paste, collapse = "")
    first <- which(!duplicated(key))
    hap <- match(key, key[first])            # unit of each sample
    unit_labels <- labs[first]
    if (!input$kmer) units <- dna[first, , drop = FALSE]
  } else {
    if (!inherits(tree, "phylo"))
      cli::cli_abort(c("{.arg tree} must have class {.cls phylo}.",
                       "x" = "You've supplied an input of class {.cls {class(tree)}}."))
    if (!setequal(tree$tip.label, labs) || anyDuplicated(tree$tip.label))
      cli::cli_abort(c("The tips of {.arg tree} must be exactly the sequences of {.arg x}.",
                       "i" = "Not in the tree: {.val {setdiff(labs, tree$tip.label)}}.",
                       "i" = "Not in the alignment: {.val {setdiff(tree$tip.label, labs)}}."))
    unit_labels <- tree$tip.label
    if (!input$kmer) units <- dna[unit_labels, , drop = FALSE]
    hap <- match(labs, unit_labels)
  }
  w <- tabulate(hap, nbins = length(unit_labels))
  nu <- length(unit_labels)

  # ---- raw p-distances with pairwise deletion
  p <- if (input$kmer) .kot_pdist_kmer(seqs[unit_labels], kmer_args) else .kot_pdist(units)

  # ---- rooted binary tree of the units
  tr <- if (is.null(tree)) .kot_nj_tree(p, unit_labels) else .kot_user_tree(tree)
  tip_unit <- match(tr$tip.label, unit_labels)

  res <- .kot_traverse(tr, tip_unit, p, w, L, threshold, transitive)

  # ---- species of each sample, numbered in order of first appearance
  unit_species <- integer(nu)
  for (k in seq_along(res$species)) unit_species[res$species[[k]]] <- k
  sp <- unit_species[hap]
  sp <- match(sp, unique(sp))
  names(sp) <- labs

  structure(
    list(partition = sp, n_species = length(unique(sp)), comparisons = res$comparisons,
         tree = tr, haplotype = stats::setNames(unit_labels[hap], labs),
         threshold = threshold, transitive = transitive, seqlength = L,
         kmer = input$kmer),
    class = "kot"
  )
}


#' @export
print.kot <- function(x, ...) {
  cli::cat_line(cli::style_bold("K/theta species delimitation (Birky's 4x rule)"))
  cli::cat_line("  samples:    ", length(x$partition))
  cli::cat_line("  haplotypes: ", length(unique(x$haplotype)))
  cli::cat_line("  threshold:  K/theta >= ", x$threshold,
                if (x$transitive) " (transitive)" else "")
  cli::cat_line("  species:    ", x$n_species)
  invisible(x)
}

#' @export
summary.kot <- function(object, ...) print(object, ...)


#' Raw p-distances over sites where both sequences have A, C, G or T
#' @keywords internal
#' @noRd
.kot_pdist <- function(units) {
  if (nrow(units) == 1L) {
    p <- matrix(0, 1L, 1L, dimnames = list(rownames(units), rownames(units)))
    return(p)
  }
  cnt <- tryCatch(
    .dna_dist(units, model = "simple", counts = TRUE, acgt = TRUE),
    error = function(e) cli::cli_abort(c("Distances cannot be computed.",
                                         "x" = "{conditionMessage(e)}"), call = NULL)
  )
  none <- cnt$acgt_sites == 0
  diag(none) <- FALSE
  if (any(none)) {
    ij <- which(none, arr.ind = TRUE)[1, ]
    cli::cli_abort(c("Sequences {.val {rownames(units)[ij[1]]}} and {.val {rownames(units)[ij[2]]}} have no site where both have A, C, G or T.",
                     "i" = "Remove one of them, or sequences with very little data."))
  }
  p <- cnt$acgt_diff / cnt$acgt_sites
  diag(p) <- 0
  p
}

#' Raw p-distances of the units from kmer_dist()
#' @keywords internal
#' @noRd
.kot_pdist_kmer <- function(seqs, kmer_args) {
  if (length(seqs) == 1L) return(matrix(0, 1L, 1L, dimnames = list(names(seqs), names(seqs))))
  km <- .delim_kmer(seqs, kmer_args, model = "raw", fill = FALSE)
  p <- km$dist
  if (anyNA(p)) {
    ij <- which(is.na(p), arr.ind = TRUE)[1, ]
    cli::cli_abort(c("Sequences {.val {rownames(p)[ij[1]]}} and {.val {rownames(p)[ij[2]]}} have no site where both have A, C, G or T.",
                     "i" = "Remove one of them, or sequences with very little data."), call = NULL)
  }
  p
}

#' Neighbour-joining tree of the units, rooted at its midpoint
#' @keywords internal
#' @noRd
.kot_nj_tree <- function(p, labels) {
  n <- length(labels)
  if (n == 1L)
    return(structure(list(edge = matrix(integer(0), 0, 2), tip.label = labels, Nnode = 0L),
                     class = "phylo"))
  if (n == 2L)
    return(structure(list(edge = matrix(c(3L, 3L, 1L, 2L), 2L), tip.label = labels,
                          edge.length = rep(p[1, 2] / 2, 2), Nnode = 1L), class = "phylo"))
  tr <- ape::nj(stats::as.dist(p))
  .kot_midpoint_root(tr)
}

#' Check a user tree; root it at its midpoint if needed
#' @keywords internal
#' @noRd
.kot_user_tree <- function(tree) {
  if (length(tree$tip.label) < 3L) return(tree)
  if (!ape::is.rooted(tree)) {
    if (is.null(tree$edge.length))
      cli::cli_abort(c("{.arg tree} is unrooted and has no branch lengths.",
                       "i" = "Root it, e.g. with {.fn ape::root}, or give branch lengths so it can be rooted at its midpoint."))
    cli::cli_inform(c("i" = "{.arg tree} is unrooted: rooting it at its midpoint."))
    tree <- .kot_midpoint_root(tree)
  }
  if (!ape::is.binary(tree))
    cli::cli_abort(c("{.arg tree} must be binary (fully resolved).",
                     "i" = "Resolve polytomies, e.g. with {.fn ape::multi2di}."))
  tree
}

#' Root a tree at the midpoint of its longest tip-to-tip path
#' @keywords internal
#' @noRd
.kot_midpoint_root <- function(tr) {
  el <- pmax(tr$edge.length, 0)      # NJ can give negative branch lengths
  tr2 <- tr
  tr2$edge.length <- el
  cop <- ape::cophenetic.phylo(tr2)
  ij <- which(cop == max(cop), arr.ind = TRUE)[1, ]
  path <- ape::nodepath(tr2, ij[[1]], ij[[2]])
  half <- max(cop) / 2
  run <- 0
  child <- NA_integer_
  for (k in seq_len(length(path) - 1L)) {
    u <- path[k]; v <- path[k + 1L]
    e <- which((tr2$edge[, 1] == u & tr2$edge[, 2] == v) | (tr2$edge[, 1] == v & tr2$edge[, 2] == u))
    run <- run + el[e]
    if (run >= half) { child <- tr2$edge[e, 2]; break }
  }
  side <- .kot_descendant_tips(tr2, child)
  if (length(side) == length(tr$tip.label)) return(tr)
  ape::root(tr, outgroup = tr$tip.label[side], resolve.root = TRUE)
}

#' Tip numbers descending from a node
#' @keywords internal
#' @noRd
.kot_descendant_tips <- function(tr, node) {
  n <- length(tr$tip.label)
  out <- integer(0)
  stack <- node
  while (length(stack)) {
    v <- stack[1L]; stack <- stack[-1L]
    if (v <= n) out <- c(out, v) else stack <- c(stack, tr$edge[tr$edge[, 1] == v, 2])
  }
  out
}

#' Visit the tree from the tips to the root, applying the K/theta rule
#' @keywords internal
#' @noRd
.kot_traverse <- function(tr, tip_unit, p, w, L, threshold, transitive) {
  wp <- outer(w, w) * p              # weighted p of each pair of units
  n_tips <- length(tr$tip.label)

  # a group: unit indices, number of individuals, sum of wp over its pairs
  group <- function(u) list(u = u, n = sum(w[u]), s = sum(wp[u, u]))
  theta <- function(g) {
    n <- g$n
    pi <- if (n > 1) g$s / (n * (n - 1)) else 0
    if (n == 1) n <- 2
    if (pi == 0) pi <- 2 / (L * n * (n - 1))
    if (pi >= 0.75)
      cli::cli_abort("The diversity within a group is too high for the K/theta method (pi >= 0.75).")
    pi / (1 - 4 * pi / 3)
  }
  kdist <- function(a, b) {
    pbar <- sum(wp[a$u, b$u]) / (a$n * b$n)
    if (pbar >= 0.75)
      cli::cli_abort("Two groups are too divergent for the Jukes-Cantor correction of K (mean p >= 0.75).")
    if (pbar == 0) 0 else -0.75 * log(1 - 4 * pbar / 3)
  }
  merge <- function(a, b) {
    list(u = c(a$u, b$u), n = a$n + b$n, s = a$s + b$s + 2 * sum(wp[a$u, b$u]))
  }

  if (n_tips == 1L)
    return(list(species = list(tip_unit), comparisons = .kot_empty_comparisons()))

  groups <- vector("list", n_tips + tr$Nnode)
  for (t in seq_len(n_tips)) groups[[t]] <- list(group(tip_unit[t]))

  # children are visited before their parents: order nodes by number of tips
  internal <- (n_tips + 1L):(n_tips + tr$Nnode)
  size <- ape::node.depth(tr, method = 1)[internal]
  rows <- vector("list", length(internal))
  r <- 0L
  for (v in internal[order(size)]) {
    ch <- tr$edge[tr$edge[, 1] == v, 2]
    A <- groups[[ch[1]]]
    B <- groups[[ch[2]]]
    # closest pair of groups, one from each side
    best <- c(1L, 1L)
    best_k <- Inf
    for (i in seq_along(A)) for (j in seq_along(B)) {
      k <- kdist(A[[i]], B[[j]])
      if (k < best_k) { best_k <- k; best <- c(i, j) }
    }
    a <- A[[best[1]]]
    b <- B[[best[2]]]
    t1 <- theta(a)
    t2 <- theta(b)
    ratio <- best_k / max(t1, t2)
    split <- ratio >= threshold
    r <- r + 1L
    rows[[r]] <- list(node = v, n_1 = a$n, n_2 = b$n, K = best_k, theta_1 = t1,
                      theta_2 = t2, ratio = ratio, split = split)
    if (split) {
      out <- c(A, B)
    } else {
      out <- c(A[-best[1]], B[-best[2]], list(merge(a, b)))
      if (transitive) {
        repeat {
          done <- TRUE
          if (length(out) > 1L) {
            for (i in seq_len(length(out) - 1L)) {
              for (j in (i + 1L):length(out)) {
                if (kdist(out[[i]], out[[j]]) / max(theta(out[[i]]), theta(out[[j]])) < threshold) {
                  m <- merge(out[[i]], out[[j]])
                  out <- c(out[-c(i, j)], list(m))
                  done <- FALSE
                  break
                }
              }
              if (!done) break
            }
          }
          if (done) break
        }
      }
    }
    groups[[v]] <- out
    for (cc in ch) groups[cc] <- list(NULL)   # free memory
  }

  root <- n_tips + 1L                     # ape numbers the root n_tips + 1
  comparisons <- tibble::as_tibble(do.call(rbind.data.frame, rows[seq_len(r)]))
  list(species = lapply(groups[[root]], `[[`, "u"), comparisons = comparisons)
}

#' @keywords internal
#' @noRd
.kot_empty_comparisons <- function() {
  tibble::tibble(node = integer(0), n_1 = numeric(0), n_2 = numeric(0), K = numeric(0),
                 theta_1 = numeric(0), theta_2 = numeric(0), ratio = numeric(0),
                 split = logical(0))
}
