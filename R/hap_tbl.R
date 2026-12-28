#' Summarise Haplotypes Down to One Row
#'
#' @description
#' `hap_tbl()` returns a [tbl_df][tibble::tbl_df] summarising
#' all unique haplotype frequencies and duplicates into a single row. Its
#' name matches the `hap_tbl` argument of [morph_tbl()], [delim_misid()],
#' [delim_autoplot()] and [collapse_others()], which takes its output.
#'
#' `haplotype_tbl()` is the original name of the same function, soon to be
#' deprecated; it also accepts the deprecated arguments `clean` and
#' `collapseSubstrings`.
#'
#' @param dna an aligned object of class [DNAbin][ape::DNAbin] (a matrix, or
#'   a list of sequences of equal length).
#' @inheritParams collapse_haps_aligned
#' @param verbose logical. Report the number of haplotypes, the sequences
#'   compatible with more than one haplotype and the haplotypes that keep
#'   ambiguous sites.
#' @param clean,collapseSubstrings Deprecated and ignored. The sequences are
#'   no longer cleaned: ambiguity codes are used by the IUPAC rules, and a
#'   shorter sequence collapses into a longer one unless `terminal_gaps =
#'   "gap"`.
#'
#' @details
#' `hap_tbl()` collapses the aligned sequences into haplotypes with
#' [collapse_haps_aligned()] and returns its table of haplotypes. Each row of
#' the tibble has a unique haplotype, its frequency and all its collapsed
#' duplicates in a flattened string.
#'
#' Two sequences are the same haplotype when they share at least one base at
#' every site of the alignment by the IUPAC codes (`N` matches any base, a
#' gap only a gap), leading and trailing gaps being missing data. By default
#' (`overlap = "nested"`) a sequence joins a haplotype only if it lies within
#' the span of the haplotype, the rule of the earlier versions; see
#' [collapse_haps_aligned()] for the rules and the other options.
#'
#' In earlier versions, `haplotype_tbl()` deleted the non-ACGT
#' characters with [clean_dna()] and collapsed the degapped sequences with
#' [collapse_haps()]. A sequence differing from another only by an `N` or an
#' ambiguity code was then a separate haplotype.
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
#' @seealso [collapse_haps_aligned()], [collapse_others()], [morph_tbl()].
#'
#' @examples
#'
#' # get haplotype table
#' hap_tbl(geophagus)
#'
#' # the same, original, soon to be deprecated name
#' haplotype_tbl(geophagus, verbose = FALSE)
#'
#' # also collapse partial sequences that overlap on at least 80% of the sites
#' hap_tbl(geophagus, overlap = "partial", verbose = FALSE)
#'
#' @export
hap_tbl <- function(dna, terminal_gaps = c("missing", "gap"),
                    overlap = c("nested", "partial"), min_overlap = 0.8,
                    ties = c("largest", "separate"),
                    drop_ambiguous = FALSE, verbose = TRUE) {
  haps <- collapse_haps_aligned(dna, terminal_gaps = terminal_gaps, overlap = overlap,
                               min_overlap = min_overlap, ties = ties,
                               drop_ambiguous = drop_ambiguous, verbose = verbose)
  return(attr(haps, "haplotypes"))
}

#' @rdname hap_tbl
#' @export
haplotype_tbl <- function(dna, terminal_gaps = c("missing", "gap"),
                          overlap = c("nested", "partial"), min_overlap = 0.8,
                          ties = c("largest", "separate"),
                          drop_ambiguous = FALSE, verbose = TRUE,
                          clean, collapseSubstrings) {
  if (!missing(clean) || !missing(collapseSubstrings)) {
    cli::cli_warn(c(
      "{.arg clean} and {.arg collapseSubstrings} are deprecated and ignored.",
      "i" = "{.fn haplotype_tbl} now uses {.fn collapse_haps_aligned}; see {.arg terminal_gaps} and {.arg overlap}."
    ))
  }
  hap_tbl(dna, terminal_gaps = terminal_gaps, overlap = overlap,
          min_overlap = min_overlap, ties = ties,
          drop_ambiguous = drop_ambiguous, verbose = verbose)
}
