# delineate_tbl.R -- turns delineate() results into the standard partition
# tibble.

#' Turns DELINEATE Results into a Tibble
#'
#' @description
#' `delineate_tbl()` turns a partition from [delineate()] into a
#' [tbl_df][tibble::tbl_df] matching the output of the other `*_tbl()`
#' functions.
#'
#' @param x An object of class `"delineate"`, from [delineate()].
#' @param rank Which partition to return, by rank. Default: `1` (the most
#'   probable).
#' @param haps Optional. A vector of labels to keep.
#' @param delimname Character. Name of the partition column. Default:
#'   `"delineate"`.
#' @param names If `FALSE` (default), species are numbered `1, 2, ...`, as
#'   in the other `*_tbl()` functions, so the result can be combined with
#'   them by [join_delim()]. If `TRUE`, species carry names: those of the
#'   known species, and `new_1`, `new_2`, ... for the others.
#'
#' @details
#' Species are numbered in the order of the partition, which lists the
#' species of the known species first by tip order. With `names = TRUE`,
#' species containing tips of a known species take its name and the others
#' are named `new_1`, `new_2`, ... If the tree was made with [unit_tree()], the
#' tibble has one row per sample of the original tree (each taking the
#' species of its group); otherwise one row per tip.
#'
#' @return A [tbl_df][tibble::tbl_df] with the columns `labels` and
#'   `delimname`.
#'
#' @author
#' Tomas Hrbek
#'
#' @seealso [delineate()], [unit_tree()], [join_delim()].
#'
#' @examples
#' tr <- ape::read.tree(text = "((a:1,b:1):4,((c:2,d:2):1,(e:0.5,f:0.5):2.5):2);")
#' known <- data.frame(labels = c("a", "b", "c", "d"),
#'                     species = c("sp1", "sp1", "sp2", "sp2"))
#' res <- delineate(tr, known)
#' delineate_tbl(res)
#' delineate_tbl(res, names = TRUE)
#'
#' @export
delineate_tbl <- function(x, rank = 1L, haps = NULL, delimname = "delineate", names = FALSE) {
  if (!inherits(x, "delineate"))
    cli::cli_abort(c("Input data must have class {.cls delineate}.",
                     "x" = "You've supplied an input of class {.cls {class(x)}}.",
                     "i" = "You can create a {.cls delineate} object by running {.fn delineate}."))
  if (!nrow(x$partitions))
    cli::cli_abort(c("{.arg x} holds no partitions: they were not enumerated.",
                     "i" = "Rerun {.fn delineate} with a larger {.arg max_memory}, or use {.field marginal}."))
  if (!is.numeric(rank) || length(rank) != 1L || rank < 1 || rank > nrow(x$partitions))
    cli::cli_abort("{.arg rank} must be between 1 and {nrow(x$partitions)}.")

  species <- x$partitions$species[[rank]]
  tips <- unlist(species)
  name <- character(length(tips))
  n_new <- 0L
  pos <- 0L
  for (s in species) {
    k <- unique(stats::na.omit(x$known[s]))
    nm <- if (length(k)) k[1] else { n_new <- n_new + 1L; paste0("new_", n_new) }
    name[pos + seq_along(s)] <- nm
    pos <- pos + length(s)
  }
  if (!is.logical(names) || length(names) != 1L || is.na(names))
    cli::cli_abort("{.arg names} must be {.code TRUE} or {.code FALSE}.")
  if (!names) name <- match(name, unique(name))
  sp_of_tip <- stats::setNames(name, tips)

  units <- attr(x$tree, "units")
  out <- if (is.null(units)) {
    .as_delim_tbl(x$tree$tip.label, unname(sp_of_tip[x$tree$tip.label]), delimname)
  } else {
    .as_delim_tbl(names(units), unname(sp_of_tip[units]), delimname)
  }
  if (!is.null(haps)) {
    absent <- setdiff(haps, out$labels)
    if (length(absent))
      cli::cli_warn(c("{length(absent)} label{?s} in {.arg haps} {?is/are} not in {.arg x}:",
                      "i" = "{.val {absent}}"))
    out <- out[out$labels %in% haps, ]
  }
  out
}
