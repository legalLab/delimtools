#' Compare Species Delimitation Partitions
#'
#' @description
#' `delim_compare()` computes agreement indices between every pair of
#' partitions in a table of species delimitations.
#'
#' @param delim A data frame whose first column is `labels` and whose other
#'   columns are partitions, such as the output of [delim_join()], of any
#'   `*_tbl()` function or of [read_spart()]. Group names do not need to be
#'   consistent across columns.
#' @param index Indices to compute; any of `"match_ratio"`, `"ctax"`,
#'   `"rand"`, `"adj_rand"`, `"jaccard"`, `"vi"`, `"nvi"`, `"ami"` and
#'   `"cond_entropy"`. Default: all.
#' @param common If `TRUE`, samples without a group in every partition are
#'   removed before any comparison, as LIMES does, so that all pairs are
#'   compared on the same samples. Default: `FALSE` (samples are skipped pair
#'   by pair).
#'
#' @details
#' For each pair of partitions, only the samples with a group in both are
#' used (column `n`), or with `common = TRUE` only those with a group in all
#' partitions. With \eqn{n_{ij}} the number of samples in group
#' \eqn{i} of the first partition and group \eqn{j} of the second,
#' \eqn{a_i} and \eqn{b_j} the group sizes, and \eqn{N} the number of pairs
#' of samples:
#' \describe{
#'   \item{`match_ratio`}{\eqn{2 m / (k_1 + k_2)}, where \eqn{m} is the
#'     number of groups identical in both partitions and \eqn{k_1}, \eqn{k_2}
#'     the numbers of groups (Ahrens et al. 2016). Same value as
#'     [match_ratio()], without rounding.}
#'   \item{`ctax`}{Taxonomic index of congruence (Miralles & Vences 2013), as
#'     computed by LIMES (Ducasse et al. 2020): the number of species
#'     boundaries shared by the two partitions divided by the number
#'     proposed by either. A partition into \eqn{k} groups proposes
#'     \eqn{k - 1} boundaries; the shared ones are those of the finest
#'     partition coarser than both (groups linked through shared samples),
#'     and those proposed by either the ones of their common refinement
#'     (the non-empty intersections of their groups). `NA` when both
#'     partitions are a single group.}
#'   \item{`rand`}{Rand index: the proportion of pairs of samples on which
#'     the partitions agree (together in both, or apart in both).}
#'   \item{`adj_rand`}{Adjusted Rand index (Hubert & Arabie 1985): the Rand
#'     index corrected for chance agreement; 1 for identical partitions,
#'     about 0 for unrelated ones, and possibly negative. Defined as 1 when
#'     both partitions are identical and the index is otherwise undefined
#'     (all samples in one group, or all in separate groups).}
#'   \item{`jaccard`}{Pairs of samples placed together by both partitions,
#'     divided by pairs placed together by at least one; 1 when neither
#'     places any pair together.}
#' }
#' The information-theoretic indices use the entropies, in bits, of the
#' partitions, \eqn{H_1 = -\sum_i (a_i/n) \log_2 (a_i/n)}{H1 = -sum(a_i/n log2(a_i/n))}
#' and \eqn{H_2}{H2}, and of their cross-tabulation,
#' \eqn{H_{12} = -\sum_{ij} (n_{ij}/n) \log_2 (n_{ij}/n)}{H12 = -sum(n_ij/n log2(n_ij/n))},
#' where \eqn{n} is the number of samples. The mutual information is
#' \eqn{I = H_1 + H_2 - H_{12}}{I = H1 + H2 - H12}.
#' \describe{
#'   \item{`vi`}{Variation of information (Meila 2007),
#'     \eqn{2 H_{12} - H_1 - H_2}{2 H12 - H1 - H2}: the information, in bits,
#'     lost and gained in going from one partition to the other. A distance
#'     (it obeys the triangle inequality); 0 for identical partitions, at
#'     most \eqn{\log_2 n}{log2(n)}.}
#'   \item{`nvi`}{Normalised joint variation of information (Sukumaran &
#'     Meila 2024), \eqn{VI / H_{12}}{VI / H12}: a distance between 0
#'     (identical partitions) and 1 (no shared information); 0 when both
#'     partitions are a single group.}
#'   \item{`ami`}{Adjusted mutual information (Vinh et al. 2010),
#'     \eqn{(I - E[I]) / (\max(H_1, H_2) - E[I])}{(I - E[I]) / (max(H1, H2) - E[I])},
#'     where \eqn{E[I]}{E[I]} is the expected mutual information of two
#'     partitions with the same group sizes under random assignment
#'     (hypergeometric model): 1 for identical partitions, about 0 for
#'     unrelated ones, and possibly negative. Defined as 1 when both
#'     partitions are identical and the index is otherwise undefined, and
#'     `NA` when it is undefined for different partitions.}
#'   \item{`cond_entropy`}{The two conditional entropies, in bits:
#'     `h_1_given_2` \eqn{= H_{12} - H_2}{= H12 - H2}, the information needed
#'     to know the group of a sample in the first partition once its group in
#'     the second is known, and `h_2_given_1` \eqn{= H_{12} - H_1}{= H12 - H1}.
#'     Their sum is `vi`. They show the direction of the disagreement:
#'     `h_1_given_2` is 0 when every group of the second partition lies
#'     within a group of the first, so that the second only splits groups of
#'     the first, and large when the first splits the groups of the second.}
#' }
#' All indices are computed from the cross-tabulation of the two partitions,
#' so the cost grows linearly with the number of samples.
#'
#' Rtax and mCtax, the per-partition indices of LIMES, are computed by
#' [delim_summary()].
#'
#' @return A [tbl_df][tibble::tbl_df] with one row per pair of partitions and
#'   columns `delim_1`, `delim_2`, `n`, `n_groups_1`, `n_groups_2` and one
#'   column per index (two, `h_1_given_2` and `h_2_given_1`, for
#'   `"cond_entropy"`).
#'
#' @references
#' Ducasse J., Ung V., Lecointre G., Miralles A. 2020. LIMES: a tool for
#' comparing species partition. \emph{Bioinformatics} 36: 2282-2283.
#' \doi{10.1093/bioinformatics/btz911}
#'
#' Miralles A., Vences M. 2013. New metrics for comparison of taxonomies
#' reveal striking discrepancies among species delimitation methods in
#' \emph{Madascincus} lizards. \emph{PLoS ONE} 8: e68242.
#' \doi{10.1371/journal.pone.0068242}
#'
#' Ahrens D., Fujisawa T., Krammer H. J., Eberle J., Fabrizi S., Vogler A. P.
#' 2016. Rarity and Incomplete Sampling in DNA-Based Species Delimitation.
#' \emph{Systematic Biology} 65 (3): 478-494. \doi{10.1093/sysbio/syw002}
#'
#' Hubert L., Arabie P. 1985. Comparing partitions. \emph{Journal of
#' Classification} 2: 193-218. \doi{10.1007/BF01908075}
#'
#' Rand W. M. 1971. Objective criteria for the evaluation of clustering
#' methods. \emph{Journal of the American Statistical Association} 66:
#' 846-850. \doi{10.1080/01621459.1971.10482356}
#'
#' Meila M. 2007. Comparing clusterings - an information based distance.
#' \emph{Journal of Multivariate Analysis} 98: 873-895.
#' \doi{10.1016/j.jmva.2006.11.013}
#'
#' Vinh N. X., Epps J., Bailey J. 2010. Information theoretic measures for
#' clusterings comparison: variants, properties, normalization and
#' correction for chance. \emph{Journal of Machine Learning Research} 11:
#' 2837-2854.
#'
#' Sukumaran J., Meila M. 2024. Piikun: an information theoretic toolkit for
#' analysis and visualization of species delimitation metric space.
#' \emph{BMC Bioinformatics} 25: 385. \doi{10.1186/s12859-024-05997-y}
#'
#' @seealso [delim_summary()], [match_ratio()], [delim_consensus()],
#'   [read_spart()].
#'
#' @examples
#' delim_compare(geophagus_delims)
#'
#' @export
delim_compare <- function(delim, index = c("match_ratio", "ctax", "rand", "adj_rand", "jaccard",
                                           "vi", "nvi", "ami", "cond_entropy"),
                          common = FALSE) {
  index <- match.arg(index, several.ok = TRUE)
  .check_delim_table(delim, min_parts = 2L)
  if (isTRUE(common)) delim <- .common_samples(delim)

  parts <- names(delim)[-1]
  pairs <- utils::combn(parts, 2L, simplify = FALSE)
  rows <- lapply(pairs, function(p) {
    a <- delim[[p[1]]]
    b <- delim[[p[2]]]
    keep <- !is.na(a) & !is.na(b)
    r <- .partition_indices(as.character(a[keep]), as.character(b[keep]), ami = "ami" %in% index)
    cols <- unlist(lapply(index, function(i) if (i == "cond_entropy") c("h_1_given_2", "h_2_given_1") else i))
    tibble::tibble(delim_1 = p[1], delim_2 = p[2], n = sum(keep),
                   n_groups_1 = r$k1, n_groups_2 = r$k2,
                   !!!r[cols])
  })
  dplyr::bind_rows(rows)
}


#' Agreement indices of two partitions (same samples, no NA)
#' @keywords internal
#' @noRd
.partition_indices <- function(a, b, ami = FALSE) {
  ct <- table(a, b)
  nij <- as.vector(ct[ct > 0])
  ai <- rowSums(ct)
  bj <- colSums(ct)
  pairs <- function(x) sum(as.double(x) * (as.double(x) - 1) / 2)
  n <- length(a)
  total <- as.double(n) * (n - 1) / 2
  s_ij <- pairs(nij)
  s_a <- pairs(ai)
  s_b <- pairs(bj)

  # groups identical in both: n_ij equals both group sizes
  idx <- which(ct > 0, arr.ind = TRUE)
  m <- sum(ct[idx] == ai[idx[, 1]] & ct[idx] == bj[idx[, 2]])
  k1 <- length(ai)
  k2 <- length(bj)

  rand <- if (total > 0) (total + 2 * s_ij - s_a - s_b) / total else NA_real_
  expected <- if (total > 0) s_a * s_b / total else NA_real_
  denom <- (s_a + s_b) / 2 - expected
  adj_rand <- if (is.na(denom)) NA_real_
              else if (denom != 0) (s_ij - expected) / denom
              else if (s_ij == s_a && s_ij == s_b) 1
              else NA_real_
  union <- s_a + s_b - s_ij
  jaccard <- if (union > 0) s_ij / union else 1

  # Ctax (LIMES): boundaries of the finest common coarsening (components of
  # the groups linked by shared samples) over those of the common refinement
  # (non-empty intersections of groups)
  n_meet <- nrow(idx)
  n_join <- length(unique(.components(k1 + k2, idx[, 1], k1 + idx[, 2])))
  ctax <- if (n_meet > 1) (n_join - 1) / (n_meet - 1) else NA_real_

  # information-theoretic indices, in bits
  h <- function(x) {
    x <- as.double(x[x > 0]) / n
    -sum(x * log2(x))
  }
  h1 <- h(ai)
  h2 <- h(bj)
  h12 <- h(nij)
  vi <- max(2 * h12 - h1 - h2, 0)
  same <- k1 == k2 && n_meet == k1   # identical partitions
  nvi <- if (h12 > 0) vi / h12 else 0
  ami_v <- NA_real_
  if (ami) {
    mi <- h1 + h2 - h12
    emi <- .expected_mi(ai, bj, n)
    denom <- max(h1, h2) - emi
    ami_v <- if (abs(denom) > 1e-12) (mi - emi) / denom else if (same) 1 else NA_real_
  }

  list(k1 = k1, k2 = k2,
       match_ratio = if (k1 + k2 > 0) 2 * m / (k1 + k2) else NA_real_,
       ctax = ctax, rand = rand, adj_rand = adj_rand, jaccard = jaccard,
       vi = vi, nvi = nvi, ami = ami_v,
       h_1_given_2 = max(h12 - h2, 0), h_2_given_1 = max(h12 - h1, 0))
}


#' Expected mutual information (bits) of two partitions with group sizes `a`
#' and `b` under random assignment (hypergeometric model; Vinh et al. 2010)
#' @keywords internal
#' @noRd
.expected_mi <- function(a, b, n) {
  a <- as.double(a)
  b <- as.double(b)
  emi <- 0
  for (x in a) for (y in b) {
    lo <- max(1, x + y - n)
    hi <- min(x, y)
    if (lo > hi) next
    k <- lo:hi
    lp <- lchoose(y, k) + lchoose(n - y, x - k) - lchoose(n, x)
    emi <- emi + sum(k / n * log2(n * k / (x * y)) * exp(lp))
  }
  emi
}


#' Summarise Species Delimitation Partitions
#'
#' @description
#' `delim_summary()` gives, for each partition in a table of species
#' delimitations, its number of groups, its entropy and the per-partition
#' indices of LIMES (Ducasse et al. 2020): Rtax and mCtax.
#'
#' @inheritParams delim_compare
#'
#' @details
#' As in LIMES, samples without a group in every partition are removed
#' first. Then, for a partition into \eqn{k} groups:
#' \describe{
#'   \item{`rtax`}{Relative taxonomic resolving power (Miralles & Vences
#'     2013): its \eqn{k - 1} species boundaries divided by the number of
#'     boundaries proposed by any partition of the table, i.e. by the number
#'     of groups of their common refinement (the distinct combinations of
#'     groups across all partitions) minus one. It therefore depends on the
#'     other partitions in the table. `NA` when that refinement is a single
#'     group.}
#'   \item{`mctax`}{Mean Ctax of the partition with every other partition
#'     (see [delim_compare()]), skipping undefined values; `NA` when there is
#'     none.}
#'   \item{`entropy`}{Entropy of the partition in bits,
#'     \eqn{-\sum_i (a_i/n) \log_2 (a_i/n)}{-sum(a_i/n log2(a_i/n))} for groups
#'     of \eqn{a_i} of the \eqn{n} samples: 0 for a single group,
#'     \eqn{\log_2 k}{log2(k)} for \eqn{k} groups of equal size, and
#'     \eqn{\log_2 n}{log2(n)} when every sample is its own group. Unlike
#'     Rtax, it does not depend on the other partitions, and it grows with
#'     the number of groups and with the evenness of their sizes.}
#' }
#'
#' @return A [tbl_df][tibble::tbl_df] with one row per partition and the
#'   columns `delim`, `n` (samples used), `n_groups`, `rtax`, `mctax` and
#'   `entropy`.
#'
#' @inherit delim_compare references
#' @seealso [delim_compare()].
#'
#' @examples
#' delim_summary(geophagus_delims)
#'
#' @export
delim_summary <- function(delim) {
  .check_delim_table(delim, min_parts = 1L)
  delim <- .common_samples(delim)
  parts <- names(delim)[-1]
  x <- lapply(delim[-1], as.character)

  k <- vapply(x, function(v) length(unique(v)), integer(1))
  n_meet <- nrow(unique(as.data.frame(x, stringsAsFactors = FALSE)))
  rtax <- if (n_meet > 1) (k - 1) / (n_meet - 1) else rep(NA_real_, length(k))

  mctax <- rep(NA_real_, length(parts))
  if (length(parts) > 1L) {
    ct <- matrix(NA_real_, length(parts), length(parts))
    for (i in seq_len(length(parts) - 1L)) for (j in (i + 1L):length(parts))
      ct[i, j] <- ct[j, i] <- .partition_indices(x[[i]], x[[j]])$ctax
    mctax <- apply(ct, 1L, function(v) if (all(is.na(v))) NA_real_ else mean(v, na.rm = TRUE))
  }

  entropy <- vapply(x, function(v) {
    p <- as.double(table(v)) / length(v)
    -sum(p * log2(p))
  }, numeric(1))

  n_samples <- nrow(delim)
  tibble::tibble(delim = parts, n = n_samples, n_groups = unname(k),
                 rtax = unname(rtax), mctax = mctax, entropy = unname(entropy))
}


#' Check a labels + partitions table
#' @keywords internal
#' @noRd
.check_delim_table <- function(delim, min_parts) {
  if (!is.data.frame(delim) || names(delim)[1] != "labels" || ncol(delim) < min_parts + 1L)
    cli::cli_abort(c("{.arg delim} must be a data frame with a first column {.field labels} and at least {min_parts} partition column{?s}.",
                     "i" = "Use the output of {.fn delim_join}, of a {.fn *_tbl} function or of {.fn read_spart}."),
                   call = rlang::caller_env())
  invisible(delim)
}

#' Keep the samples with a group in every partition
#' @keywords internal
#' @noRd
.common_samples <- function(delim) {
  keep <- stats::complete.cases(delim[-1])
  if (!all(keep))
    cli::cli_inform(c("i" = "Removing {sum(!keep)} sample{?s} without a group in every partition: {.val {delim$labels[!keep]}}."))
  delim[keep, , drop = FALSE]
}
