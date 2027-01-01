#' Bootstrapping DNA Sequences
#'
#' @description
#' `boot_dna()` generates a random bootstrap alignment for confidence interval estimation
#' as in [locmin_ci()], [abgd_ci()], [asap_ci()], [tcs_ci()], [kot_ci()] and [resl_ci()].
#' These functions make their own bootstrap alignments, so `boot_dna()` is only needed to use such alignments elsewhere.
#'
#' @param dna an aligned [DNAbin][ape::DNAbin] object (a matrix, or a list of
#'   sequences of the same length), or a path to an aligned FASTA file.
#' @param block integer. Number of columns to be resampled together. Default to 1.
#'
#' @details
#' The columns of the alignment are resampled with replacement, singly or in
#' blocks of `block` contiguous columns (the last block of an alignment whose
#' length is not a multiple of `block` is shorter); blocks are drawn until the
#' bootstrap alignment has as many columns as the original.
#'
#' The alignment must pass the overlap check of [abgd()] and the other
#' distance-based methods: every two sequences overlap. A bootstrap
#' alignment can still lose every column shared by two sequences that
#' overlap by few sites, or every column of a short sequence; their distance
#' is then undefined. Such a bootstrap alignment is discarded and the
#' columns are drawn again, until a bootstrap alignment can be kept; a
#' warning says how many were discarded. As every two sequences overlap,
#' all of them share at least one column, and a draw that includes it is
#' always kept, so most draws are (about 63 percent or more). After 10
#' discarded draws in a row, `boot_dna()` warns that the dataset is fragile,
#' naming the two sequences with the shortest overlap, and stops.
#' [locmin_ci()] does the same for each of its bootstrap alignments.
#'
#' @return a [DNAbin][ape::DNAbin] matrix, with the attribute `discarded`:
#'   the number of bootstrap alignments discarded before it was drawn.
#'
#' @author
#' Pedro S. Bittencourt, Tomas Hrbek
#'
#' @examples
#' boot <- boot_dna(geophagus)
#'
#' @export
boot_dna <- function(dna, block = 1) {
  dna <- .read_aligned_dna(dna, arg = "dna")
  .check_block(block, ncol(dna))
  span <- .check_overlap(dna, arg = "dna")
  b <- .boot_draw(dna, span, block)
  .warn_discarded(b$discarded)
  out <- b$dna
  attr(out, "discarded") <- sum(b$discarded)
  return(out)
}
