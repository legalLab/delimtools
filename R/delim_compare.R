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
#'   `"rand"`, `"adj_rand"` and `"jaccard"`. Default: all.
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
#' All indices are computed from the cross-tabulation of the two partitions,
#' so the cost grows linearly with the number of samples.
#'
#' Rtax and mCtax, the per-partition indices of LIMES, are computed by
#' [delim_summary()].
#'
#' @return A [tbl_df][tibble::tbl_df] with one row per pair of partitions and
#'   columns `delim_1`, `delim_2`, `n`, `n_groups_1`, `n_groups_2` and one
#'   column per index.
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
#' @seealso [delim_summary()], [match_ratio()], [delim_consensus()],
#'   [read_spart()].
#'
#' @examples
#' delim_compare(geophagus_delims)
#'
#' @export
delim_compare <- function(delim, index = c("match_ratio", "ctax", "rand", "adj_rand", "jaccard"),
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
    r <- .partition_indices(as.character(a[keep]), as.character(b[keep]))
    tibble::tibble(delim_1 = p[1], delim_2 = p[2], n = sum(keep),
                   n_groups_1 = r$k1, n_groups_2 = r$k2,
                   !!!r[index])
  })
  dplyr::bind_rows(rows)
}


#' Agreement indices of two partitions (same samples, no NA)
#' @keywords internal
#' @noRd
.partition_indices <- function(a, b) {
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

  list(k1 = k1, k2 = k2,
       match_ratio = if (k1 + k2 > 0) 2 * m / (k1 + k2) else NA_real_,
       ctax = ctax, rand = rand, adj_rand = adj_rand, jaccard = jaccard)
}


#' Summarise Species Delimitation Partitions
#'
#' @description
#' `delim_summary()` gives, for each partition in a table of species
#' delimitations, its number of groups and the per-partition indices of
#' LIMES (Ducasse et al. 2020): Rtax and mCtax.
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
#' }
#'
#' @return A [tbl_df][tibble::tbl_df] with one row per partition and the
#'   columns `delim`, `n` (samples used), `n_groups`, `rtax` and `mctax`.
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

  n_samples <- nrow(delim)
  tibble::tibble(delim = parts, n = n_samples, n_groups = unname(k),
                 rtax = unname(rtax), mctax = mctax)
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
