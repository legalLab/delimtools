# tcs_tbl.R -- turns tcs() results into the standard partition tibble.

#' Turns TCS Results into a Tibble
#'
#' @description
#' `tcs_tbl()` turns the output of [tcs()] into a [tbl_df][tibble::tbl_df]
#' matching the output of the other `*_tbl()` functions.
#'
#' @param x An object of class `"tcs"`, from [tcs()].
#' @param haps Optional. A vector of sample labels to keep.
#' @param delimname Character. Name of the partition column. Default: `"tcs"`.
#'
#' @return A [tbl_df][tibble::tbl_df] with the columns `labels` and
#'   `delimname`.
#'
#' @author
#' Tomas Hrbek
#'
#' @seealso [tcs()], [join_delim()].
#'
#' @examples
#' \donttest{
#' fas <- system.file("extdata", "geophagus_ali.fasta", package = "delimtools")
#' tcs_tbl(tcs(fas))
#' }
#'
#' @export
tcs_tbl <- function(x, haps = NULL, delimname = "tcs") {
  if (!inherits(x, "tcs"))
    cli::cli_abort(c("Input data must have class {.cls tcs}.",
                     "x" = "You've supplied an input of class {.cls {class(x)}}.",
                     "i" = "You can create a {.cls tcs} object by running {.fn tcs}."))
  out <- .as_delim_tbl(names(x$partition), x$partition, delimname)
  if (!is.null(haps)) {
    absent <- setdiff(haps, out$labels)
    if (length(absent))
      cli::cli_warn(c("{length(absent)} label{?s} in {.arg haps} {?is/are} not in {.arg x}:",
                      "i" = "{.val {absent}}"))
    out <- out[out$labels %in% haps, ]
  }
  out
}
