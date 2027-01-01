# resl_tbl.R -- turns resl() results into the standard partition tibble.

#' Turns RESL-like Clustering Results into a Tibble
#'
#' @description
#' `resl_tbl()` turns the output of [resl()] into a [tbl_df][tibble::tbl_df]
#' matching the output of the other `*_tbl()` functions.
#'
#' @param x An object of class `"resl"`, from [resl()].
#' @param haps Optional. A vector of sample labels to keep.
#' @param delimname Character. Name of the partition column. Default:
#'   `"resl"`.
#' @param type `"refined"` (default) for the final clusters, or
#'   `"single_linkage"` for the single-linkage OTUs before refinement.
#'
#' @return A [tbl_df][tibble::tbl_df] with the columns `labels` and
#'   `delimname`.
#'
#' @author
#' Tomas Hrbek
#'
#' @seealso [resl()], [join_delim()].
#'
#' @examples
#' \donttest{
#' fas <- system.file("extdata", "geophagus_ali.fasta", package = "delimtools")
#' resl_tbl(resl(fas))
#' }
#'
#' @export
resl_tbl <- function(x, haps = NULL, delimname = "resl", type = c("refined", "single_linkage")) {
  type <- match.arg(type)
  if (!inherits(x, "resl"))
    cli::cli_abort(c("Input data must have class {.cls resl}.",
                     "x" = "You've supplied an input of class {.cls {class(x)}}.",
                     "i" = "You can create a {.cls resl} object by running {.fn resl}."))
  part <- if (type == "refined") x$partition else x$otu
  out <- .as_delim_tbl(names(part), part, delimname)
  if (!is.null(haps)) {
    absent <- setdiff(haps, out$labels)
    if (length(absent))
      cli::cli_warn(c("{length(absent)} label{?s} in {.arg haps} {?is/are} not in {.arg x}:",
                      "i" = "{.val {absent}}"))
    out <- out[out$labels %in% haps, ]
  }
  out
}
