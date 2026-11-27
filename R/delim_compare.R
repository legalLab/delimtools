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
#' @param index Indices to compute; any of `"match_ratio"`, `"rand"`,
#'   `"adj_rand"` and `"jaccard"`. Default: all.
#'
#' @details
#' For each pair of partitions, only the samples with a group in both are
#' used (column `n`). With \eqn{n_{ij}} the number of samples in group
#' \eqn{i} of the first partition and group \eqn{j} of the second,
#' \eqn{a_i} and \eqn{b_j} the group sizes, and \eqn{N} the number of pairs
#' of samples:
#' \describe{
#'   \item{`match_ratio`}{\eqn{2 m / (k_1 + k_2)}, where \eqn{m} is the
#'     number of groups identical in both partitions and \eqn{k_1}, \eqn{k_2}
#'     the numbers of groups (Ahrens et al. 2016). Same value as
#'     [match_ratio()], without rounding.}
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
#' The indices of Miralles & Vences (2013) (Ctax, Rtax) and mCtax, also
#' reported by LIMES, are not implemented.
#'
#' @return A [tbl_df][tibble::tbl_df] with one row per pair of partitions and
#'   columns `delim_1`, `delim_2`, `n`, `n_groups_1`, `n_groups_2` and one
#'   column per index.
#'
#' @references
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
#' @seealso [match_ratio()], [delim_consensus()], [read_spart()].
#'
#' @examples
#' delim_compare(geophagus_delims)
#'
#' @export
delim_compare <- function(delim, index = c("match_ratio", "rand", "adj_rand", "jaccard")) {
  index <- match.arg(index, several.ok = TRUE)
  if (!is.data.frame(delim) || ncol(delim) < 3L || names(delim)[1] != "labels")
    stop("'delim' must be a data frame with a first column 'labels' and at ",
         "least two partition columns.", call. = FALSE)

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

  list(k1 = k1, k2 = k2,
       match_ratio = if (k1 + k2 > 0) 2 * m / (k1 + k2) else NA_real_,
       rand = rand, adj_rand = adj_rand, jaccard = jaccard)
}
