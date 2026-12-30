#' Boostrapping DNA sequences
#'
#' @description
#' `boot_dna()` generates a random bootstrap alignment for confidence interval estimation
#' using [locmin_ci()] and the functions of [distance_ci]. Thus, it is meant to be an internal function of this package.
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
#' @author Pedro S. Bittencourt, Tomas Hrbek
#'
#' @examples
#' boot <- boot_dna(geophagus)
#'
#' @keywords internal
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


#' Draw bootstrap alignments until one can be kept
#'
#' @param dist_fun Optional function computing the distances of a bootstrap
#'   alignment; a draw whose distances include `NA` or `NaN` is discarded too.
#' @param max_tries Discarded draws allowed before stopping.
#' @return A list with `dna`, `dist` (`NULL` without `dist_fun`) and
#'   `discarded`, the number of draws discarded for each reason (`empty`: a
#'   sequence kept no column; `apart`: two sequences kept no column in
#'   common; `undefined`: a pair had no distance).
#' @keywords internal
#' @noRd
.boot_draw <- function(dna, span, block = 1, dist_fun = NULL, max_tries = 10L,
                       call = rlang::caller_env()) {
  discarded <- c(empty = 0L, apart = 0L, undefined = 0L)
  repeat {
    b <- .boot_alignment(dna, span, block)
    d <- NULL
    if (b$ok && !is.null(dist_fun)) {
      d <- dist_fun(b$dna)
      if (anyNA(d)) b$reason <- "undefined"
    }
    if (is.null(b$reason)) return(list(dna = b$dna, dist = d, discarded = discarded))
    discarded[b$reason] <- discarded[b$reason] + 1L
    if (sum(discarded) >= max_tries) .stop_fragile(span, discarded, max_tries, call = call)
  }
}


#' Warn that the dataset is fragile, and stop
#'
#' Called when `max_tries` bootstrap alignments in a row were discarded. The
#' warning names the pair of sequences with the shortest overlap, the usual
#' cause.
#' @keywords internal
#' @noRd
.stop_fragile <- function(span, discarded, max_tries, call = rlang::caller_env()) {
  s <- span$start
  e <- span$end
  ov <- outer(e, e, pmin) - outer(s, s, pmax) + 1L
  diag(ov) <- .Machine$integer.max
  ij <- arrayInd(which.min(ov), dim(ov))
  k <- ov[ij]
  pair <- span$label[ij]
  why <- c(empty = "a sequence kept no column", apart = "two sequences kept no column in common",
           undefined = "a pair had no distance")
  hit <- discarded > 0L
  reasons <- paste(paste0(discarded[hit], " because ", why[names(discarded)[hit]]), collapse = "; ")
  cli::cli_warn(c(
    "The dataset is fragile: {max_tries} bootstrap alignments in a row had to be discarded.",
    "i" = "{reasons}.",
    "i" = "Its shortest overlap is {k} site{?s}, between {.val {pair[1]}} and {.val {pair[2]}}; sequences that overlap by so few sites lose the columns they share in many bootstrap alignments, and their distances rest on very few sites."
  ))
  cli::cli_abort(c(
    "No bootstrap alignment could be kept after {max_tries} draws.",
    "i" = "Remove the sequences that overlap the others by very few sites, or use a smaller {.arg block}."
  ), call = call)
}


#' Warn about discarded bootstrap alignments
#'
#' @param discarded Counts by reason, from `.boot_draw()` (summed over the
#'   replicates in `locmin_ci()`).
#' @param kept Number of bootstrap alignments kept, for the message.
#' @keywords internal
#' @noRd
.warn_discarded <- function(discarded, kept = 1L) {
  n <- sum(discarded)
  if (n == 0L) return(invisible(NULL))
  why <- c(empty = "a sequence kept no column", apart = "two sequences kept no column in common",
           undefined = "a pair had no distance")
  hit <- discarded > 0L
  reasons <- paste(paste0(discarded[hit], " because ", why[names(discarded)[hit]]), collapse = "; ")
  kept_txt <- if (kept == 1L) "before one could be kept" else paste0("and drawn again, to keep ", kept)
  cli::cli_warn(c("{n} bootstrap alignment{?s} {cli::qty(n)}{?was/were} discarded {kept_txt}.",
                  "i" = "{reasons}.",
                  "i" = "Their distances would be undefined. Sequences that overlap by few sites are the usual cause."))
}


#' Check the block length of a bootstrap
#' @keywords internal
#' @noRd
.check_block <- function(block, n_col, call = rlang::caller_env()) {
  if (!is.numeric(block) || length(block) != 1L || is.na(block) || block < 1 ||
      block != round(block) || block > n_col) {
    cli::cli_abort(c("{.arg block} must be a whole number between 1 and the number of columns ({n_col}).",
                     "x" = "You've supplied {.val {block}}."), call = call)
  }
  invisible(as.integer(block))
}


#' One bootstrap alignment, checked for overlap
#'
#' The columns are drawn with replacement, singly (`sample.int()`, as
#' before) or in blocks, and the bootstrap alignment keeps them in the order
#' drawn. Whether two sequences still overlap depends only on which columns
#' were drawn: they do if a drawn column lies within both of their spans in
#' the original (`span`, from `.check_overlap()`). The drawn columns are
#' sorted for this check alone, so it is a binary search per sequence and
#' costs no pass over the sequences.
#'
#' @param dna Aligned `DNAbin` matrix that passed `.check_overlap()`.
#' @param span Its span table.
#' @return A list with `dna` (the bootstrap alignment), `ok`, and `reason`
#'   (`"empty"` or `"apart"` when not `ok`).
#' @keywords internal
#' @noRd
.boot_alignment <- function(dna, span, block = 1) {
  n_col <- ncol(dna)
  if (block > 1) {
    blocks <- split(seq_len(n_col), ceiling(seq_len(n_col) / block))
    cols <- integer(0)
    while (length(cols) < n_col) {
      cols <- c(cols, unlist(sample(blocks, length(blocks), replace = TRUE), use.names = FALSE))
    }
    cols <- cols[seq_len(n_col)]
  } else {
    cols <- sample.int(n_col, replace = TRUE)
  }
  out <- list(dna = dna[, cols], ok = TRUE, reason = NULL)

  # drawn columns within each sequence's span: ranks in the sorted columns
  sorted <- sort(cols)
  s <- findInterval(span$start - 1L, sorted) + 1L # first drawn column >= start
  e <- findInterval(span$end, sorted)             # last drawn column <= end
  empty <- s > e
  if (any(empty)) {
    out$ok <- FALSE
    out$reason <- "empty"
    return(out)
  }
  n <- length(s)
  if (any(n - findInterval(e, sort(s)) > 0L)) {  # one ends before the other begins
    out$ok <- FALSE
    out$reason <- "apart"
  }
  out
}
