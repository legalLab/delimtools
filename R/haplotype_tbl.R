#' Summarise Haplotypes Down to One Row
#'
#' @description
#' `haplotype_tbl()` returns a [tbl_df][tibble::tbl_df] summarising
#' all unique haplotype frequencies and duplicates into a single row.
#'
#' @param dna an aligned object of class [DNAbin][ape::DNAbin] (a matrix, or
#'   a list of sequences of equal length).
#' @inheritParams hap_collapse_aligned
#' @param verbose logical. Report the number of haplotypes, the sequences
#'   compatible with more than one haplotype and the haplotypes that keep
#'   ambiguous sites.
#' @param clean,collapseSubstrings Deprecated and ignored. The sequences are
#'   no longer cleaned: ambiguity codes are used by the IUPAC rules, and a
#'   shorter sequence collapses into a longer one unless `terminal_gaps =
#'   "gap"`.
#'
#' @details
#' `haplotype_tbl()` collapses the aligned sequences into haplotypes with
#' [hap_collapse_aligned()] and returns its table of haplotypes. Each row of
#' the tibble has a unique haplotype, its frequency and all its collapsed
#' duplicates in a flattened string.
#'
#' Two sequences are the same haplotype when they share at least one base at
#' every site of the alignment by the IUPAC codes (`N` matches any base, a
#' gap only a gap), leading and trailing gaps being missing data. By default
#' (`overlap = "nested"`) a sequence joins a haplotype only if it lies within
#' the span of the haplotype, the rule of the earlier versions; see
#' [hap_collapse_aligned()] for the rules and the other options.
#'
#' In earlier versions, `haplotype_tbl()` deleted the non-ACGT
#' characters with [clean_dna()] and collapsed the degapped sequences with
#' [hap_collapse()]. A sequence differing from another only by an `N` or an
#' ambiguity code was then a separate haplotype; it now joins it. Trees
#' built on the earlier haplotypes can have tips that are now collapsed
#' sequences (in `geophagus`, GU701785.1, collapsed into MH780911.1).
#'
#' @return
#' an object of class [tbl_df][tibble::tbl_df] with the columns `labels`
#' (the haplotype, named after its sequence with the most resolved sites),
#' `n_seqs` (its number of sequences), `collapsed` (its other sequences,
#' separated by `", "`, or `NA`) and `n_ambiguous` (its number of sites
#' without a single resolved base), ordered by decreasing `n_seqs`.
#'
#' @author
#' Rupert A. Collins, Pedro S. Bittencourt, Tomas Hrbek.
#'
#' @seealso [hap_collapse_aligned()], [collapse_others()], [morph_tbl()].
#'
#' @examples
#'
#' # get haplotype table
#' haplotype_tbl(geophagus)
#'
#' # also collapse partial sequences that overlap on at least 80% of the sites
#' haplotype_tbl(geophagus, overlap = "partial", verbose = FALSE)
#'
#' @export
haplotype_tbl <- function(dna, terminal_gaps = c("missing", "gap"),
                          overlap = c("nested", "partial"), min_overlap = 0.8,
                          ties = c("largest", "separate"),
                          drop_ambiguous = FALSE, verbose = TRUE,
                          clean, collapseSubstrings) {
  if (!missing(clean) || !missing(collapseSubstrings)) {
    cli::cli_warn(c(
      "{.arg clean} and {.arg collapseSubstrings} are deprecated and ignored.",
      "i" = "{.fn haplotype_tbl} now uses {.fn hap_collapse_aligned}; see {.arg terminal_gaps} and {.arg overlap}."
    ))
  }
  haps <- hap_collapse_aligned(dna, terminal_gaps = terminal_gaps, overlap = overlap,
                               min_overlap = min_overlap, ties = ties,
                               drop_ambiguous = drop_ambiguous, verbose = verbose)
  return(attr(haps, "haplotypes"))
}
