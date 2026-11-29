#' Summarise Haplotype Metadata Down to One Row
#'
#' @description
#' `collapse_others()` returns a [tbl_df][tibble::tbl_df] summarising
#' all unique haplotype frequencies, duplicates and selected metadata into a single row.
#'
#' @param data An object of class [tbl_df][tibble::tbl_df] containing sequence metadata.
#' @param hap_tbl Output from [haplotype_tbl].
#' @param labels Column name which contains sequence names.
#' @param cols A character vector of variables to collapse.
#'
#' @details
#' `collapse_others()` is a helper function to summarise metadata along with
#' [haplotype_tbl]. For any given `cols`, `collapse_others()` flattens its content
#' by unique haplotypes and its duplicates in `hap_tbl`.
#'
#' @return
#' an object of class [tbl_df][tibble::tbl_df].
#'
#' @author
#' Pedro S. Bittencourt, Rupert A. Collins.
#'
#' @examples
#' # summarise haplotypes
#' hap_tbl <- haplotype_tbl(geophagus)
#'
#' # summarise country
#' others_df <- collapse_others(geophagus_info, hap_tbl, "gbAccession", "country")
#'
#' @export
collapse_others <- function(data, hap_tbl, labels, cols) {
  long <- .hap_long(hap_tbl)
  ids <- as.character(dplyr::pull(data, {{ labels }}))
  first <- long$status == "haplotype"
  out <- hap_tbl
  for (col in cols) {
    value <- dplyr::pull(data, col)[match(long$sequence, ids)]
    x <- value[first]                                 # the haplotype's own value
    y <- split(value[!first], factor(long$labels[!first], levels = long$labels[first]))
    out[[paste0("collapsed_", col)]] <- vapply(seq_along(x), function(i) {
      yi <- y[[i]]
      # as before: the own value when nothing is collapsed or the first
      # collapsed sequence has no value; otherwise the unique values
      if (!length(yi) || is.na(yi[1])) as.character(x[i]) else paste(unique(c(x[i], yi)), collapse = ", ")
    }, character(1))
  }
  dplyr::relocate(out, "collapsed", .after = "n_seqs")
}
