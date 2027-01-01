# resl.R -- RESL-like clustering (Refined Single Linkage; Ratnasingham &
# Hebert 2013), the algorithm behind BOLD's Barcode Index Numbers (BINs).
#
# BOLD's code is not public and parts of the algorithm are not published.
# Where the paper and BOLD's patent (US20160103958A1) are silent, the choices
# follow rdmpage/resl (R. Page, MIT licence), an open reimplementation tuned
# against BOLD's BINs; see the help page.


#' RESL-like Clustering (BOLD Barcode Index Numbers)
#'
#' @description
#' `resl()` clusters sequences with a reimplementation of RESL (Refined
#' Single Linkage; Ratnasingham & Hebert 2013), the algorithm that assigns
#' Barcode Index Numbers (BINs) in BOLD. Sequences are first grouped by
#' single linkage at 2.2 percent p-distance, and the groups are then refined
#' with Markov clustering (MCL), keeping a split only when its silhouette
#' score is high enough. BOLD's code is not public and some steps are not
#' published, so the results approximate, but do not reproduce, BOLD's BINs.
#'
#' @param x Path to a FASTA file, or a `DNAbin` object: aligned, or
#'   unaligned (see `kmer`).
#' @param threshold Single-linkage threshold (p-distance). Sequences closer
#'   than this (strictly) are linked. Default: `0.022`, as in BOLD.
#' @param inflation MCL inflation values tried in the refinement. Default:
#'   `seq(1.2, 2.4, by = 0.2)`. BOLD's paper starts at 1.0, but at 1.0 MCL
#'   does not cluster (it converges to the stationary distribution).
#' @param min_silhouette Smallest mean silhouette width for which an MCL
#'   split of a unit is accepted; below it, the unit keeps its
#'   single-linkage OTUs. Default: `0.15`.
#' @param min_separation Clusters split by MCL whose nearest sequences are
#'   closer than this p-distance are merged back. Default: `0.01`; `NULL`
#'   switches the rule off. No two BINs in BOLD's published BIN registry are
#'   closer than 0.965 percent, which suggests a similar rule in BOLD; on the
#'   benchmark datasets of Ratnasingham & Hebert (2013) it slightly improves
#'   agreement with BOLD's BINs.
#' @param refine If `FALSE`, only the single-linkage step is done. Default:
#'   `TRUE`.
#' @param max_unit Largest number of haplotypes in a unit for which MCL is
#'   run (its cost grows with the cube of that number); larger units keep
#'   their single-linkage clusters, with a warning. Default: `2000`.
#' @param kmer Logical. Compute the p-distances with [kmer_dist()] (k-mers
#'   and pairwise alignment of the ungapped sequences) even when `x` is
#'   aligned. Default `FALSE`: an alignment is used as it is, as before.
#'   Unaligned sequences (a FASTA file or `DNAbin` list whose sequences
#'   differ in length) always use [kmer_dist()], with a message. Sequences of
#'   the same length are taken as aligned, so set `kmer = TRUE` for unaligned
#'   sequences that happen to have the same length (such as trimmed
#'   amplicons). The pairs up to twice the k-mer `threshold` of
#'   [kmer_dist()] apart are aligned, so the distances that decide the
#'   single-linkage OTUs and units are exact; more distant pairs within a
#'   unit, used by MCL, may be k-mer estimates.
#' @param kmer_args A named list of arguments for [kmer_dist()]: `k`,
#'   `threshold`, `band` and `scores`. Default: its defaults, except that
#'   `threshold` is at least four times `threshold`.
#'
#' @details
#' The steps:
#' \enumerate{
#'   \item Distances are uncorrected p-distances over the sites where both
#'     sequences have A, C, G or T (pairwise deletion of gaps, N and
#'     ambiguity codes). There is no minimum overlap, so short alignments
#'     can be used; pairs without any comparable site are never linked.
#'   \item Single linkage: sequences closer than `threshold` (strictly) are
#'     linked, and each connected group is one OTU (element `otu`).
#'   \item OTUs closer than `2 * threshold` to each other (4.4 percent by
#'     default) are combined into one unit for the refinement (paper and
#'     patent).
#'   \item In each unit, identical sequences are collapsed into haplotypes
#'     (patent): taking sequences from the most to the least complete, each
#'     joins the first haplotype it differs from at no site, or starts a new
#'     one. Units with at least 3 haplotypes and some variation are refined;
#'     the others keep their OTUs.
#'   \item MCL on the haplotypes (van Dongen 2000): haplotypes closer than
#'     `threshold` are linked with weight \eqn{1 - p/}`threshold`, plus a
#'     self-loop of weight 1; the matrix is made column-stochastic, then
#'     repeatedly squared (expansion), raised to the power `inflation` and
#'     renormalised, with entries below \eqn{10^{-5}} removed except the
#'     largest of each column, until it changes by less than \eqn{10^{-6}}
#'     (at most 100 rounds). Each haplotype joins the attractor that holds
#'     most of its flow.
#'   \item Among the MCL partitions that split the unit further than its
#'     OTUs, the one with the highest mean silhouette width (Rousseeuw 1987)
#'     is kept if that width is at least `min_silhouette`; otherwise the
#'     OTUs are kept. The silhouette is computed on the p-distances of the
#'     haplotypes, weighted by their numbers of sequences, skipping
#'     haplotypes alone in their cluster.
#'   \item MCL clusters whose nearest sequences are closer than
#'     `min_separation` (1 percent by default) are merged back.
#' }
#' Steps 1-4 and the inflation values follow the paper and BOLD's patent
#' (US20160103958A1). The edge rule and weights, self-loops, pruning,
#' stopping and assignment rules, the silhouette weighting and the 0.15
#' floor follow rdmpage/resl (R. Page, MIT licence), which was tuned against
#' BOLD's BINs; unlike it, `resl()` combines OTUs within 4.4 percent into
#' units, as the paper describes, requires no minimum overlap, and merges
#' clusters closer than `min_separation`.
#'
#' On seven of the eight benchmark datasets of Ratnasingham & Hebert (2013)
#' (BOLD public data, aligned to a reference sequence; DS-LEPNA1 left out
#' for size), the pair F1 against BOLD's BINs averages 0.979, against 0.918
#' for single linkage alone, and 96 percent of the clusters are identical to
#' a BOLD BIN.
#'
#' BOLD only assigns BINs to COI sequences of at least 500 bp with less than
#' 1 percent ambiguous bases and no stop codons, aligned with a profile
#' hidden Markov model of the COI protein; `resl()` does not filter or align
#' sequences.
#'
#' **Overlap.** In an alignment, the 5' and 3' ends of a sequence that
#' hold only `-`, `?` or `N` are missing data (best coded `-`); within the
#' sequence, `-` is a deletion and `?` or `N` an ambiguous base (best coded
#' `N`). Two sequences overlap over the sites between the later start and
#' the earlier end. If any two do not overlap, their distance is undefined,
#' and `resl()` stops, listing the groups of sequences that do not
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
#' @return An object of class `"resl"`: a list with
#' \describe{
#'   \item{`partition`}{Integer vector of final clusters, named by sample.}
#'   \item{`otu`}{Integer vector of single-linkage OTUs, named by sample.}
#'   \item{`n_clusters`, `n_otus`}{Numbers of clusters and OTUs.}
#'   \item{`refinement`}{A tibble with one row per unit refined with MCL:
#'     `unit`, `n` (sequences), `n_haplotypes`, `n_otus`, `n_clusters`
#'     (chosen), `inflation` (of the chosen MCL partition, `NA` when the
#'     OTUs were kept), `silhouette` (of the best MCL split, `NA` if MCL
#'     never split the unit) and `merged` (clusters merged back by
#'     `min_separation`).}
#'   \item{`threshold`, `inflation`, `min_silhouette`, `min_separation`}{The
#'     settings used.}
#'   \item{`kmer`}{`TRUE` if the distances were computed with [kmer_dist()].}
#' }
#'
#' @author 
#' Tomas Hrbek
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
#' Page R. 2026. Open RESL. \url{https://github.com/rdmpage/resl}
#'
#' @seealso [resl_tbl()], [join_delim()].
#'
#' @examples
#' \dontrun{
#' # an aligned FASTA file
#' fas <- system.file("extdata", "geophagus_ali.fasta", package = "delimtools")
#' res <- resl(fas)
#' res
#'
#' # the same alignment as a DNAbin object
#' seqs <- ape::read.FASTA(fas)
#' res <- resl(seqs)
#' resl_tbl(res)
#'
#' # unaligned sequences, as a DNAbin object: the distances are computed
#' # with kmer_dist()
#' unali <- system.file("extdata", "geophagus.fasta", package = "delimtools")
#' seqs_unali <- ape::read.FASTA(unali)
#' res_unali <- resl(seqs_unali)
#' resl_tbl(res_unali)
#' # the unaligned FASTA file is also accepted: resl(unali); and
#' # resl(seqs, kmer = TRUE) uses kmer_dist() on the alignment
#' }
#'
#' @export
resl <- function(x, threshold = 0.022, inflation = seq(1.2, 2.4, by = 0.2),
                 min_silhouette = 0.15, min_separation = 0.01, refine = TRUE,
                 max_unit = 2000, kmer = FALSE, kmer_args = list()) {
  if (!is.numeric(threshold) || length(threshold) != 1L || is.na(threshold) ||
      threshold <= 0 || threshold >= 1)
    cli::cli_abort(c("{.arg threshold} must be a single number in (0, 1).",
                     "x" = "You've supplied {.val {threshold}}."))
  if (!is.numeric(inflation) || !length(inflation) || anyNA(inflation) || any(inflation < 1))
    cli::cli_abort(c("{.arg inflation} must be numbers >= 1.",
                     "x" = "You've supplied {.val {inflation}}."))
  if (!is.numeric(min_silhouette) || length(min_silhouette) != 1L || is.na(min_silhouette) ||
      min_silhouette < -1 || min_silhouette > 1)
    cli::cli_abort(c("{.arg min_silhouette} must be a single number in [-1, 1].",
                     "x" = "You've supplied {.val {min_silhouette}}."))
  if (!is.null(min_separation) &&
      (!is.numeric(min_separation) || length(min_separation) != 1L ||
       is.na(min_separation) || min_separation < 0))
    cli::cli_abort(c("{.arg min_separation} must be {.code NULL} or a single non-negative number.",
                     "x" = "You've supplied {.val {min_separation}}."))
  if (!is.logical(refine) || length(refine) != 1L || is.na(refine))
    cli::cli_abort("{.arg refine} must be {.code TRUE} or {.code FALSE}.")

  input <- .delim_input(x, kmer)
  dna <- if (input$kmer) NULL else input$dna
  labs <- if (input$kmer) names(input$seqs) else rownames(dna)
  if (anyDuplicated(labs))
    cli::cli_abort(c("Sequence names must be unique.",
                     "x" = "Duplicated: {.val {unique(labs[duplicated(labs)])}}."))
  n <- length(labs)

  # 1. p-distances with pairwise deletion (NA: no comparable site)
  if (n == 1L) {
    p <- matrix(0, 1, 1, dimnames = list(labs, labs))
    coverage <- 1
  } else if (input$kmer) {
    km <- .delim_kmer(input$seqs, kmer_args, model = "raw", fill = FALSE,
                      threshold_min = 4 * threshold)
    p <- km$dist
    coverage <- unname(lengths(regmatches(input$seqs, gregexpr("[ACGTU]", input$seqs))))
  } else {
    cnt <- tryCatch(
      .dna_dist(dna, model = "simple", counts = TRUE, acgt = TRUE),
      error = function(e) cli::cli_abort(c("Distances cannot be computed.",
                                           "x" = "{conditionMessage(e)}"), call = NULL)
    )
    coverage <- diag(cnt$acgt_sites)     # A/C/G/T sites of each sequence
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
      chosen <- sub_otu
      d <- p[idx, idx, drop = FALSE]
      if (length(idx) >= 3L && any(d > 0, na.rm = TRUE)) {
        # 4. haplotypes
        hap <- .resl_haplotypes(d, coverage[idx])
        nh <- length(hap$rep)
        if (nh > max_unit) {
          cli::cli_warn(c("A unit of {nh} haplotypes is larger than {.arg max_unit} = {max_unit}.",
                          "i" = "Keeping its single-linkage clusters without refinement."))
        } else if (nh >= 3L) {
          # 5.-6. MCL and silhouette on the haplotypes
          best <- .resl_refine(d[hap$rep, hap$rep, drop = FALSE], hap$weight,
                               sub_otu[hap$rep], threshold, inflation, min_silhouette)
          chosen <- best$partition[hap$of]
          merged <- 0L
          # 7. optional minimum separation between MCL clusters
          if (!is.null(min_separation) && !is.na(best$inflation)) {
            ms <- .resl_min_separation(d, chosen, min_separation)
            chosen <- ms$partition
            merged <- ms$merged
          }
          chosen <- match(chosen, unique(chosen))
          rows[[length(rows) + 1L]] <- list(
            unit = u, n = length(idx), n_haplotypes = nh,
            n_otus = length(unique(sub_otu)), n_clusters = length(unique(chosen)),
            inflation = best$inflation, silhouette = best$silhouette, merged = merged)
        }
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
    tibble::tibble(unit = integer(0), n = integer(0), n_haplotypes = integer(0),
                   n_otus = integer(0), n_clusters = integer(0), inflation = numeric(0),
                   silhouette = numeric(0), merged = integer(0))

  structure(
    list(partition = final, otu = otu, n_clusters = length(unique(final)),
         n_otus = length(unique(otu)), refinement = refinement,
         threshold = threshold, inflation = inflation, min_silhouette = min_silhouette,
         min_separation = min_separation, kmer = input$kmer),
    class = "resl"
  )
}


#' @export
print.resl <- function(x, ...) {
  cli::cat_line(cli::style_bold("RESL-like clustering (BOLD BINs)"))
  cli::cat_line("  samples:                 ", length(x$partition))
  cli::cat_line("  threshold:               ", x$threshold)
  cli::cat_line("  single-linkage OTUs:     ", x$n_otus)
  cli::cat_line("  units refined with MCL:  ", nrow(x$refinement),
                " (", sum(!is.na(x$refinement$inflation)), " split)")
  cli::cat_line("  clusters:                ", x$n_clusters)
  invisible(x)
}

#' @export
summary.resl <- function(object, ...) print(object, ...)


#' Collapse identical sequences of a unit into haplotypes
#'
#' From the most to the least complete sequence, each joins the first
#' haplotype representative it differs from at no comparable site, or
#' becomes a new representative.
#' @return list(rep = representative indices, weight = sequences per
#'   haplotype, of = haplotype of each sequence)
#' @keywords internal
#' @noRd
.resl_haplotypes <- function(d, coverage) {
  n <- nrow(d)
  of <- integer(n)
  rep <- integer(0)
  for (i in order(-coverage, seq_len(n))) {
    k <- if (length(rep)) which(!is.na(d[i, rep]) & d[i, rep] == 0)[1] else NA
    if (is.na(k)) {
      rep <- c(rep, i)
      of[i] <- length(rep)
    } else {
      of[i] <- k
    }
  }
  list(rep = rep, weight = tabulate(of, nbins = length(rep)), of = of)
}

#' Refine one unit of haplotypes: MCL at each inflation, best silhouette
#' @keywords internal
#' @noRd
.resl_refine <- function(d, w, otu, threshold, inflation, min_silhouette) {
  d_sil <- d
  d_sil[is.na(d_sil)] <- 1
  adj <- !is.na(d) & d < threshold
  sim <- ifelse(adj, 1 - d / threshold, 0)
  diag(sim) <- 1

  k_otu <- length(unique(otu))
  best <- list(partition = otu, inflation = NA_real_, silhouette = NA_real_)
  best_sil <- -Inf
  for (r in inflation) {
    part <- .mcl(sim, r)
    if (length(unique(part)) <= k_otu) next          # no split beyond the OTUs
    s <- .mean_silhouette(d_sil, part, w)
    if (s > best_sil) {
      best_sil <- s
      best <- list(partition = part, inflation = r, silhouette = s)
    }
  }
  if (is.finite(best_sil) && best_sil < min_silhouette)
    best <- list(partition = otu, inflation = NA_real_, silhouette = best_sil)
  best
}

#' Markov clustering of a weighted adjacency matrix (with self-loops)
#' @keywords internal
#' @noRd
.mcl <- function(w, inflation, max_iter = 100L, tol = 1e-6, prune = 1e-5) {
  normalise <- function(m) {
    cs <- colSums(m)
    cs[cs == 0] <- 1
    sweep(m, 2L, cs, "/")
  }
  m <- normalise(w)
  for (it in seq_len(max_iter)) {
    prev <- m
    act <- which(rowSums(m) > 0)        # all-zero rows add nothing to m %*% m
    m <- m[, act, drop = FALSE] %*% m[act, , drop = FALSE]
    m <- m^inflation
    colmax <- apply(m, 2L, max)
    m[m < prune & m < rep(colmax, each = nrow(m))] <- 0   # keep each column's maximum
    m <- normalise(m)
    if (max(abs(m - prev)) < tol) break
  }
  # each node joins the attractor that holds most of its flow
  att <- apply(m, 2L, which.max)
  match(att, unique(att))
}

#' Mean silhouette width (Rousseeuw 1987), weighted; nodes alone in their
#' cluster are skipped; -Inf for fewer than two clusters
#' @keywords internal
#' @noRd
.mean_silhouette <- function(d, cl, w = rep(1, length(cl))) {
  k <- unique(cl)
  if (length(k) < 2L) return(-Inf)
  num <- 0
  den <- 0
  for (i in seq_along(cl)) {
    own <- which(cl == cl[i])
    if (length(own) == 1L) next
    same <- setdiff(own, i)
    a <- sum(d[i, same] * w[same]) / sum(w[same])
    b <- min(vapply(setdiff(k, cl[i]), function(g) {
      o <- cl == g
      sum(d[i, o] * w[o]) / sum(w[o])
    }, numeric(1)))
    m <- max(a, b)
    if (m > 0) {
      num <- num + w[i] * (b - a) / m
      den <- den + w[i]
    }
  }
  if (den > 0) num / den else -Inf
}

#' Merge clusters whose nearest sequences are closer than min_sep
#' @keywords internal
#' @noRd
.resl_min_separation <- function(d, cl, min_sep) {
  k <- unique(cl)
  if (length(k) < 2L) return(list(partition = cl, merged = 0L))
  dd <- d
  dd[is.na(dd)] <- Inf
  from <- integer(0)
  to <- integer(0)
  for (a in seq_along(k)) for (b in seq_along(k)) {
    if (b <= a) next
    if (min(dd[cl == k[a], cl == k[b]]) < min_sep) {
      from <- c(from, a)
      to <- c(to, b)
    }
  }
  g <- .components(length(k), from, to)
  list(partition = g[match(cl, k)], merged = length(k) - length(unique(g)))
}
