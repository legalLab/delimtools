#' Collapse An Alignment Into A Table of Haplotypes and Their Metadata
#'
#' @description
#' `collapse_haps_tbl()` collapses an alignment into haplotypes with
#' [collapse_haps_aligned()] and returns their table, one row per haplotype.
#' On its own it gives the output of [hap_tbl()]. Given sequence metadata
#' (`data`), the column of `data` holding the sequence names (`labels`) and
#' the columns to summarise (`cols`), it also flattens the metadata of each
#' haplotype, as [collapse_others()] does, in one step.
#'
#' @param dna An aligned [DNAbin][ape::DNAbin] object: a matrix, or a list of
#'   sequences of the same length.
#' @param data Optional. A [tbl_df][tibble::tbl_df] (or data frame) of
#'   sequence metadata, one row per sequence. Required with `labels` and
#'   `cols`.
#' @param labels Optional. The column of `data` holding the sequence names, as
#'   in `rownames(dna)`, given as a string or unquoted.
#' @param cols Optional. A character vector of the columns of `data` to
#'   summarise.
#' @inheritParams collapse_haps_aligned
#'
#' @details
#' Without `data`, `labels` and `cols`, `collapse_haps_tbl(dna, ...)` is
#' `hap_tbl(dna, ...)`. With them, it is
#' `collapse_others(data, hap_tbl(dna, ...), labels, cols)`: for each column
#' in `cols`, a column `collapsed_<col>` holds the value of the haplotype's
#' own sequence when nothing was collapsed into it, and otherwise the unique
#' values of its sequences, separated by `", "`. See [collapse_others()] for
#' the details and [collapse_haps_aligned()] for the collapsing rules.
#'
#' `data`, `labels` and `cols` must be given together. Sequences of `dna`
#' missing from `data` get `NA`.
#'
#' @return
#' A [tbl_df][tibble::tbl_df] with one row per haplotype, ordered by
#' decreasing `n_seqs`, with the columns `labels`, `n_seqs`, `collapsed` and
#' `n_ambiguous` of [hap_tbl()] and, with `data`, `labels` and `cols`, one
#' column `collapsed_<col>` per column in `cols`. It can be given as `hap_tbl`
#' to [morph_tbl()], [delim_misid()], [delim_autoplot()] and [unite_haps()].
#'
#' @author
#' Tomas Hrbek.
#'
#' @seealso [hap_tbl()], [collapse_others()], [collapse_haps_aligned()].
#'
#' @examples
#' # the haplotype table, as hap_tbl()
#' collapse_haps_tbl(geophagus)
#'
#' # with the countries and species of the sequences of each haplotype
#' collapse_haps_tbl(geophagus, geophagus_info, "gbAccession",
#'                   c("country", "scientificName"), verbose = FALSE)
#'
#' # the same table in two steps
#' haps <- hap_tbl(geophagus, verbose = FALSE)
#' collapse_others(geophagus_info, haps, "gbAccession", c("country", "scientificName"))
#'
#' @export
collapse_haps_tbl <- function(dna, data = NULL, labels = NULL, cols = NULL,
                              terminal_gaps = c("missing", "gap"),
                              overlap = c("nested", "partial"), min_overlap = 0.8,
                              ties = c("largest", "separate"),
                              drop_ambiguous = FALSE, verbose = TRUE) {
  labels <- rlang::enquo(labels)
  given <- c(data = !is.null(data), labels = !rlang::quo_is_null(labels), cols = !is.null(cols))
  if (any(given) && !all(given)) {
    cli::cli_abort(c(
      "{.arg data}, {.arg labels} and {.arg cols} must be given together.",
      "x" = "Missing: {.arg {names(given)[!given]}}."
    ))
  }
  if (all(given)) {
    if (!is.data.frame(data)) {
      cli::cli_abort("{.arg data} must be a data frame, not {.cls {class(data)}}.")
    }
    labels <- tidyselect::vars_pull(names(data), !!labels)
    if (!is.character(cols) || !length(cols) || anyNA(cols)) {
      cli::cli_abort("{.arg cols} must be a character vector of column names.")
    }
    absent <- setdiff(cols, names(data))
    if (length(absent)) {
      cli::cli_abort("{.arg cols} not found in {.arg data}: {.val {absent}}.")
    }
  }

  haps <- hap_tbl(dna, terminal_gaps = terminal_gaps, overlap = overlap,
                  min_overlap = min_overlap, ties = ties,
                  drop_ambiguous = drop_ambiguous, verbose = verbose)
  if (!all(given)) return(haps)
  collapse_others(data, haps, labels, cols)
}
