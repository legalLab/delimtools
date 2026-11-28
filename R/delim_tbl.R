#' Generating a Delimitation Hypothesis Table
#'
#' @description
#' `delim_tbl()` returns species partition hypothesis estimated from a prior delimitation hypothesis supplied by the user.
#'
#' @param labels Vector of unique sequence ID labels.
#' @param sppVector Vector of corresponding morphological species delimitation groups.
#' @param delimname Character. Name of the partition column, ideally one that
#'   reflects the taxonomic hypothesis. Default `NULL`, which names it
#'   `"delim"` with a warning.
#'
#' @details
#' `delim_tbl()` uses information in a species name vector to label each unique sample with a number corresponding to this name.
#'
#' @return
#' an object of class [tbl_df][tibble::tbl_df].
#'
#' @author
#' Rupert A. Collins
#'
#' @examples
#'
#' # create a tibble
#' delim_df <- delim_tbl(
#'   labels = geophagus_info$gbAccession,
#'   sppVector = geophagus_info$scientificName,
#'   delimname = "SNAPPER"
#' )
#'
#' # check
#' delim_df
#'
#' @export
delim_tbl <- function(labels, sppVector, delimname = NULL) {
  if (missing(labels) | missing(sppVector)) {
    cli::cli_abort("Please provide a vector of sample IDs and/or species identifiers.")
  }

  if (is.null(delimname)) {
    delimname <- "delim"
    cli::cli_warn("{.arg delimname} is NULL, so the column is named {.val delim}. Consider using a name that reflects your taxonomic hypothesis, such as {.val snapper}.")
  }
  if (!is.character(delimname) || length(delimname) != 1L || is.na(delimname) || !nzchar(delimname)) {
    cli::cli_abort("{.arg delimname} must be a single non-empty string.")
  }
  dname <- rlang::sym(delimname)

  if (length(labels) != length(sppVector)) {
    cli::cli_abort("{.arg labels} and {.arg sppVector} must have the same length.")
  }

  delim <- tibble::tibble(labels = as.character(labels), sppVector = as.character(sppVector)) |>
    dplyr::group_by(sppVector) |>
    dplyr::mutate(!!dname := dplyr::cur_group_id()) |>
    dplyr::ungroup() |>
    dplyr::select(-sppVector)

  return(delim)
}
