# resl.R -- RESL-like clustering (Refined Single Linkage; Ratnasingham &
# Hebert 2013), the algorithm behind BOLD's Barcode Index Numbers (BINs).
#
# BOLD's code is not public and parts of the algorithm are not published;
# the choices made where the paper is silent are listed in the help page.


#' RESL-like Clustering (BOLD Barcode Index Numbers)
#'
#' @description
#' `resl()` clusters sequences with a reimplementation of RESL (Refined
#' Single Linkage; Ratnasingham & Hebert 2013), the algorithm that assigns
#' Barcode Index Numbers (BINs) in BOLD. Sequences are first grouped by
#' single linkage at 2.2 percent p-distance, and the groups are then refined with
#' Markov clustering (MCL), keeping the partition with the best silhouette
#' score. BOLD's code is not public and some steps are not fully published,
#' so the results approximate, but do not reproduce, BOLD's BINs.
#'
#' @param x Path to an aligned FASTA file, or an aligned `DNAbin` object.
#' @param threshold Single-linkage threshold (p-distance). Sequences closer
#'   than this (strictly) are linked. Default: `0.022`, as in BOLD.
#' @param inflation MCL inflation values tried in the refinement. Default:
#'   `seq(1, 2.4, by = 0.2)`, as in BOLD.
#' @param refine If `FALSE`, only the single-linkage step is done. Default:
#'   `TRUE`.
#' @param max_unit Largest number of sequences in a unit for which MCL is
#'   run (its cost grows with the cube of the unit size); larger units keep
#'   their single-linkage clusters, with a warning. Default: `2000`.
#'
#' @details
#' The steps, following Ratnasingham & Hebert (2013):
#' \enumerate{
#'   \item Distances are uncorrected p-distances over the sites where both
#'     sequences have A, C, G or T (pairwise deletion of gaps, N and
#'     ambiguity codes). Pairs without such a site are never linked.
#'   \item Single linkage: sequences closer than `threshold` (strictly) are
#'     linked, and each connected group is one OTU (element `otu`).
#'   \item OTUs closer than `2 * threshold` to each other (4.4 percent by default)
#'     are combined into one unit for the refinement. Units of at least 3
#'     sequences with some variation are refined; the others keep their
#'     OTUs.
#'   \item Refinement: in each unit, sequences are linked when closer than
#'     `threshold` (the single-linkage graph), with weight \eqn{1 - p}
#'     (similarity), plus a self-loop of weight 1. MCL (van Dongen 2000) is run with each
#'     `inflation` value: expansion by squaring the column-stochastic
#'     matrix, inflation by raising its entries to the power `inflation` and
#'     renormalising, until the matrix no longer changes (at most 200
#'     rounds). Each sequence joins the attractor it flows to most, and
#'     attractors that flow to each other form one cluster.
#'   \item Among the MCL partitions and the unit's single-linkage OTUs, the
#'     one with the highest mean silhouette width (Rousseeuw 1987, computed
#'     on the p-distances; a partition into one group scores 0) is kept;
#'     ties go to the partition with fewer groups.
#' }
#' Steps 1-3 follow the paper; in step 4 the edge rule and weights, the
#' self-loops and the stopping rule, and in step 5 the distances of the
#' silhouette and the inclusion of the single-linkage OTUs as a candidate,
#' are choices made here, as the paper does not give them.
#'
#' BOLD only assigns BINs to COI sequences of at least 500 bp with less than
#' 1 percent ambiguous bases and no stop codons, aligned with a profile hidden
#' Markov model of the COI protein; `resl()` does not filter or align
#' sequences.
#'
#' @return An object of class `"resl"`: a list with
#' \describe{
#'   \item{`partition`}{Integer vector of final clusters, named by sample.}
#'   \item{`otu`}{Integer vector of single-linkage OTUs, named by sample.}
#'   \item{`n_clusters`, `n_otus`}{Numbers of clusters and OTUs.}
#'   \item{`refinement`}{A tibble with one row per refined unit: `unit`,
#'     `n` (sequences), `n_otus`, `n_clusters` (chosen), `inflation` (of
#'     the chosen partition, `NA` when the OTUs were kept) and `silhouette`.}
#'   \item{`threshold`, `inflation`}{The settings used.}
#' }
#'
#' @references
#' Ratnasingham S., Hebert P. D. N. 2013. A DNA-based registry for all
#' animal species: the Barcode Index Number (BIN) system. \emph{PLoS ONE} 8:
#' e66213. \doi{10.1371/journal.pone.0066213}
#'
#' Rousseeuw P. J. 1987. Silhouettes: a graphical aid to the interpretation
#' and validation of cluster analysis. \emph{Journal of Computational and
#' Applied Mathematics} 20: 53-65. \doi{10.1016/0377-0427(87)90125-7}
#'
#' van Dongen S. 2000. Graph clustering by flow simulation. PhD thesis,
#' University of Utrecht.
#'
#' @seealso [resl_tbl()], [delim_join()].
#'
#' @examples
#' \donttest{
#' fas <- system.file("extdata", "geophagus.fasta", package = "delimtools")
#' res <- resl(fas)
#' res
#' resl_tbl(res)
#' }
#'
#' @export
resl <- function(x, threshold = 0.022, inflation = seq(1, 2.4, by = 0.2), refine = TRUE,
                 max_unit = 2000) {
  if (!is.numeric(threshold) || length(threshold) != 1L || is.na(threshold) ||
      threshold <= 0 || threshold >= 1)
    cli::cli_abort(c("{.arg threshold} must be a single number in (0, 1).",
                     "x" = "You've supplied {.val {threshold}}."))
  if (!is.numeric(inflation) || !length(inflation) || anyNA(inflation) || any(inflation < 1))
    cli::cli_abort(c("{.arg inflation} must be numbers >= 1.",
                     "x" = "You've supplied {.val {inflation}}."))
  if (!is.logical(refine) || length(refine) != 1L || is.na(refine))
    cli::cli_abort("{.arg refine} must be {.code TRUE} or {.code FALSE}.")

  dna <- .read_aligned_dna(x)
  labs <- rownames(dna)
  if (anyDuplicated(labs))
    cli::cli_abort(c("Sequence names must be unique.",
                     "x" = "Duplicated: {.val {unique(labs[duplicated(labs)])}}."))
  n <- nrow(dna)

  # 1. p-distances with pairwise deletion (NA: no comparable site)
  if (n == 1L) {
    p <- matrix(0, 1, 1, dimnames = list(labs, labs))
  } else {
    cnt <- tryCatch(
      .dna_dist(dna, model = "simple", counts = TRUE, acgt = TRUE),
      error = function(e) cli::cli_abort(c("Distances cannot be computed.",
                                           "x" = "{conditionMessage(e)}"), call = NULL)
    )
    p <- cnt$acgt_diff / cnt$acgt_sites
    p[cnt$acgt_sites == 0] <- NA
    diag(p) <- 0
  }
  p_link <- p
  p_link[is.na(p_link)] <- Inf

  # 2. single linkage at threshold (strict)
  otu <- .single_linkage(p_link, threshold, strict = TRUE)
  final <- otu
  rows <- list()

  if (refine && n >= 3L) {
    # 3. units: OTUs within 2 * threshold of each other
    unit <- .single_linkage(p_link, 2 * threshold, strict = TRUE)
    next_id <- 0L
    final <- integer(n)
    for (u in sort(unique(unit))) {
      idx <- which(unit == u)
      sub_otu <- match(otu[idx], unique(otu[idx]))
      d <- p[idx, idx, drop = FALSE]
      varies <- length(idx) >= 3L && any(d > 0, na.rm = TRUE)
      if (varies && length(idx) > max_unit) {
        cli::cli_warn(c("A unit of {length(idx)} sequences is larger than {.arg max_unit} = {max_unit}.",
                        "i" = "Keeping its single-linkage clusters without refinement."))
        varies <- FALSE
      }
      chosen <- sub_otu
      if (varies) {
        best <- .resl_refine(d, sub_otu, threshold, inflation)
        chosen <- best$partition
        rows[[length(rows) + 1L]] <- list(unit = u, n = length(idx),
                                          n_otus = length(unique(sub_otu)),
                                          n_clusters = length(unique(chosen)),
                                          inflation = best$inflation,
                                          silhouette = best$silhouette)
      }
      final[idx] <- next_id + chosen
      next_id <- next_id + max(chosen)
    }
  }

  final <- match(final, unique(final))
  names(final) <- labs
  otu <- match(otu, unique(otu))
  names(otu) <- labs
  refinement <- if (length(rows)) tibble::as_tibble(do.call(rbind.data.frame, rows)) else
    tibble::tibble(unit = integer(0), n = integer(0), n_otus = integer(0),
                   n_clusters = integer(0), inflation = numeric(0), silhouette = numeric(0))

  structure(
    list(partition = final, otu = otu, n_clusters = length(unique(final)),
         n_otus = length(unique(otu)), refinement = refinement,
         threshold = threshold, inflation = inflation),
    class = "resl"
  )
}


#' @export
print.resl <- function(x, ...) {
  cli::cat_line(cli::style_bold("RESL-like clustering (BOLD BINs)"))
  cli::cat_line("  samples:                 ", length(x$partition))
  cli::cat_line("  threshold:               ", x$threshold)
  cli::cat_line("  single-linkage OTUs:     ", x$n_otus)
  cli::cat_line("  units refined with MCL:  ", nrow(x$refinement))
  cli::cat_line("  clusters:                ", x$n_clusters)
  invisible(x)
}


#' Refine one unit: MCL at each inflation, keep the best silhouette
#' @keywords internal
#' @noRd
.resl_refine <- function(d, otu, threshold, inflation) {
  d_sil <- d
  d_sil[is.na(d_sil)] <- 1
  adj <- !is.na(d) & d < threshold
  w <- ifelse(adj, 1 - d, 0)
  diag(w) <- 1

  cand <- list(list(partition = otu, inflation = NA_real_))
  for (r in inflation) cand[[length(cand) + 1L]] <- list(partition = .mcl(w, r), inflation = r)

  sil <- vapply(cand, function(cnd) .mean_silhouette(d_sil, cnd$partition), numeric(1))
  k <- vapply(cand, function(cnd) length(unique(cnd$partition)), integer(1))
  best <- order(-round(sil, 12), k)[1L]
  list(partition = cand[[best]]$partition, inflation = cand[[best]]$inflation,
       silhouette = sil[best])
}

#' Markov clustering of a weighted adjacency matrix (with self-loops)
#' @keywords internal
#' @noRd
.mcl <- function(w, inflation, max_iter = 200L, tol = 1e-8, prune = 1e-5) {
  normalise <- function(m) sweep(m, 2L, colSums(m), "/")
  m <- normalise(w)
  for (it in seq_len(max_iter)) {
    prev <- m
    act <- which(rowSums(m) > 0)        # all-zero rows add nothing to m %*% m
    m <- m[, act, drop = FALSE] %*% m[act, , drop = FALSE]
    m <- m^inflation
    m[m < prune] <- 0
    m <- normalise(m)
    if (max(abs(m - prev)) < tol) break
  }
  # each sequence joins the attractor it flows to most; attractors that
  # flow to each other (one attractor system) form one cluster
  att <- apply(m, 2L, which.max)
  a <- unique(att)
  e <- which(m[a, a, drop = FALSE] > 1e-6, arr.ind = TRUE)
  sys <- .components(length(a), e[, 1], e[, 2])
  g <- sys[match(att, a)]
  match(g, unique(g))
}

#' Mean silhouette width (Rousseeuw 1987); 0 for a single group
#' @keywords internal
#' @noRd
.mean_silhouette <- function(d, cl) {
  k <- unique(cl)
  if (length(k) < 2L) return(0)
  s <- numeric(length(cl))
  for (i in seq_along(cl)) {
    own <- cl == cl[i]
    if (sum(own) == 1L) { s[i] <- 0; next }
    a <- sum(d[i, own]) / (sum(own) - 1)
    b <- min(vapply(setdiff(k, cl[i]), function(g) mean(d[i, cl == g]), numeric(1)))
    s[i] <- if (max(a, b) > 0) (b - a) / max(a, b) else 0
  }
  mean(s)
}
