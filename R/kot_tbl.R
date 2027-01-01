# kot_tbl.R -- turns kot() results into the standard partition tibble.

#' Turns K/\eqn{\theta}{θ} Results into a Tibble
#'
#' @description
#' `kot_tbl()` turns the output of [kot()] into a [tbl_df][tibble::tbl_df]
#' matching the output of the other `*_tbl()` functions.
#'
#' @param x An object of class `"kot"`, from [kot()].
#' @param haps Optional. A vector of sample labels to keep.
#' @param delimname Character. Name of the partition column. Default: `"kot"`.
#'
#' @return A [tbl_df][tibble::tbl_df] with the columns `labels` and
#'   `delimname`.
#'
#' @author
#' Tomas Hrbek
#'
#' @seealso [kot()], [join_delim()].
#'
#' @examples
#' \donttest{
#' fas <- system.file("extdata", "geophagus_ali.fasta", package = "delimtools")
#' kot_tbl(kot(fas))
#' }
#'
#' @export
kot_tbl <- function(x, haps = NULL, delimname = "kot") {
  if (!inherits(x, "kot"))
    cli::cli_abort(c("Input data must have class {.cls kot}.",
                     "x" = "You've supplied an input of class {.cls {class(x)}}.",
                     "i" = "You can create a {.cls kot} object by running {.fn kot}."))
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
