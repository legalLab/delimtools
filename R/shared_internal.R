# shared_internal.R -- internal building blocks shared by delimitation methods
#
# .dna_dist()       pairwise distances (and raw counts) from src/dist_r.cpp
#                   (ABGD's distance models, bit-parallel counts), for any
#                   aligned DNAbin or FASTA path
# .components()     connected components of a graph given as an edge list
#                   (union-find in C++)
# .single_linkage() groups of a distance matrix linked at a threshold
# .as_delim_tbl()   the standard output of the *_tbl() functions: a tibble
#                   of `labels` plus one partition column
# .hap_long()       one row per sequence of the haplotypes of hap_tbl()
#                   or collapse_others(): its haplotype and status


#' Pairwise distances from the C++ distance engine
#'
#' @param x Aligned \code{DNAbin} or path to an aligned FASTA file.
#' @param model \code{"simple"}, \code{"JC69"}, \code{"K80"} or \code{"TN93"},
#'   as in [abgd()].
#' @param ts_tv,k80_method As in [abgd()].
#' @param counts If \code{TRUE}, also return the integer matrices
#'   \code{diff} (sites counted as a difference) and \code{sites} (sites with
#'   no gap or N in either sequence; the diagonal holds each sequence's own
#'   count) and \code{gap_base} (sites where one sequence has a gap and the
#'   other a base, for gaps as a fifth state), \code{acgt_sites} (sites
#'   where both have A, C, G or T) and \code{acgt_diff} (those that differ),
#'   the counts of a raw p-distance with pairwise deletion (only with
#'   \code{acgt = TRUE}).
#' @param acgt With \code{counts}, also return \code{acgt_sites} and
#'   \code{acgt_diff} (extra cost).
#' @return A list with the numeric matrix \code{dist} and, if requested,
#'   \code{diff}, \code{sites}, \code{gap_base}, \code{acgt_sites} and
#'   \code{acgt_diff}; all with sequence names as dimnames.
#' @keywords internal
#' @noRd
.dna_dist <- function(x, model = "JC69", ts_tv = 2, k80_method = c("formula", "ml"),
                      counts = FALSE, acgt = FALSE) {
  k80_method <- match.arg(k80_method)
  method_int <- switch(model,
    "K80"    = if (k80_method == "ml") 0L else 4L,
    "JC69"   = 1L,
    "TN93"   = 2L,
    "simple" = 3L,
    cli::cli_abort("{.arg model} must be {.val K80}, {.val JC69}, {.val TN93} or {.val simple}.", call = NULL)
  )
  dna <- .read_aligned_dna(x)
  labs <- rownames(dna)
  if (anyDuplicated(labs))
    cli::cli_abort(c("Sequence names must be unique.",
                     "x" = "Duplicated: {.val {unique(labs[duplicated(labs)])}}"), call = NULL)

  ch <- toupper(as.character(dna))
  ch[ch == "?"] <- "N"   # ape's unknown base
  seqs <- apply(ch, 1L, paste, collapse = "")

  utils::capture.output(   # the engine reports progress on the console
    res <- .Call(dist_call, unname(seqs), labs, method_int,
                 as.double(ts_tv),
                 if (!isTRUE(counts)) 0L else if (isTRUE(acgt)) 2L else 1L)
  )
  dn <- list(labs, labs)
  dimnames(res$dist) <- dn
  if (isTRUE(counts)) {
    dimnames(res$diff) <- dn
    dimnames(res$sites) <- dn
    dimnames(res$gap_base) <- dn
    if (isTRUE(acgt)) {
      dimnames(res$acgt_sites) <- dn
      dimnames(res$acgt_diff) <- dn
    } else {
      res$acgt_sites <- NULL
      res$acgt_diff <- NULL
    }
    res
  } else {
    res["dist"]
  }
}


#' Connected components of a graph
#'
#' @param n Number of nodes.
#' @param from,to Integer vectors of 1-based edge ends.
#' @return Integer vector of length \code{n}: the component of each node,
#'   numbered in order of first appearance.
#' @keywords internal
#' @noRd
.components <- function(n, from = integer(0), to = integer(0)) {
  .Call(components_call, as.integer(n), as.integer(from), as.integer(to))
}


#' Single-linkage groups at a threshold
#'
#' Two sequences are in the same group when a chain of pairs with distance
#' \code{<= threshold} (or \code{< threshold} if \code{strict}) links them.
#'
#' @param d Square distance matrix or \code{dist} object.
#' @param threshold Numeric threshold.
#' @param strict Use \code{<} instead of \code{<=}.
#' @return Integer vector of groups, named by the labels of \code{d}.
#' @keywords internal
#' @noRd
.single_linkage <- function(d, threshold, strict = FALSE) {
  d <- as.matrix(d)
  if (nrow(d) != ncol(d)) cli::cli_abort("{.arg d} must be a square distance matrix.", call = NULL)
  linked <- if (strict) d < threshold else d <= threshold
  linked[lower.tri(linked, diag = TRUE)] <- FALSE
  e <- which(linked, arr.ind = TRUE)
  g <- .components(nrow(d), e[, 1L], e[, 2L])
  names(g) <- rownames(d)
  g
}


#' Standard partition tibble of the *_tbl() functions
#'
#' @param labels Character vector of sample labels.
#' @param groups Vector of group ids, one per label.
#' @param delimname Name of the partition column.
#' @return A tibble with columns \code{labels} and \code{delimname}.
#' @keywords internal
#' @noRd
.as_delim_tbl <- function(labels, groups, delimname) {
  if (length(labels) != length(groups))
    cli::cli_abort("{.arg labels} and {.arg groups} differ in length.", call = NULL)
  dname <- rlang::sym(delimname)
  tibble::tibble(labels = as.character(labels), !!dname := unname(groups))
}


#' Report a line written by a C++ engine
#'
#' Called from C++ (shared_r.h: r_printf(), r_warnf()) for every line the
#' engines write: type 0 is a message, shown as written
#' (`cli::cli_verbatim()`, which keeps column spacing), 1 a warning. Braces
#' in the text are never interpreted by cli.
#' @keywords internal
#' @noRd
.cpp_message <- function(text, type = 0L) {
  if (identical(type, 1L)) cli::cli_warn("{text}") else cli::cli_verbatim(text)
  invisible(NULL)
}


#' Sequences of each haplotype, one row per sequence
#'
#' The single parser of the `collapsed` column of [hap_tbl()], used by
#' [collapse_others()], [unite_haps()], [get_delim_cols()], [morph_tbl()] and
#' the haplotype tip labels of [delim_autoplot()].
#'
#' @param hap_tbl Output of [hap_tbl()] or [collapse_others()].
#' @return A tibble with one row per sequence: `labels` (its haplotype),
#'   `sequence` and `status` (`"haplotype"` for the haplotype itself,
#'   `"collapsed"` for a sequence collapsed into it). The haplotypes come
#'   first, in the order of `hap_tbl`, then the collapsed sequences, by
#'   haplotype and in the order of `collapsed`.
#' @keywords internal
#' @noRd
.hap_long <- function(hap_tbl) {
  if (!is.data.frame(hap_tbl) || !all(c("labels", "collapsed") %in% names(hap_tbl))) {
    cli::cli_abort(c("{.arg hap_tbl} must be the output of {.fn hap_tbl} or {.fn collapse_others}.",
      "i" = "It needs the columns {.field labels} and {.field collapsed}."
    ), call = rlang::caller_env())
  }
  hap <- as.character(hap_tbl$labels)
  col <- as.character(hap_tbl$collapsed)
  seqs <- lapply(col, function(x) if (is.na(x)) character(0) else strsplit(x, ", ", fixed = TRUE)[[1]])
  tibble::tibble(
    labels = c(hap, rep(hap, lengths(seqs))),
    sequence = c(hap, unlist(seqs, use.names = FALSE)),
    status = rep(c("haplotype", "collapsed"), c(length(hap), sum(lengths(seqs))))
  )
}


#' Consensus method of the delimitation plots
#'
#' Checks the arguments `consensus`, `n_match` and `level` of
#' [delim_autoplot()] and [delim_autoplot2()] and gives the method of
#' [delim_consensus()] to use, or `NULL` for no consensus.
#'
#' @param consensus `FALSE` (no consensus), `TRUE` (`"frequency"`, or
#'   `"majority"` if `n_match` is given, as in [delim_consensus()]) or the
#'   name of a method of [delim_consensus()].
#' @param n_match,level As in [delim_consensus()]; `NULL` for its default.
#' @param call The calling function, for error messages.
#' @return A method name, or `NULL`.
#' @keywords internal
#' @noRd
.delim_plot_method <- function(consensus, n_match = NULL, level = NULL,
                               call = rlang::caller_env()) {
  methods <- c("frequency", "majority", "loose", "greedy", "adams")
  if (isFALSE(consensus)) {
    if (!is.null(n_match) || !is.null(level))
      cli::cli_warn("{.arg n_match} and {.arg level} are only used with a consensus; with {.code consensus = FALSE} they are ignored.",
                    call = call)
    return(NULL)
  }
  if (isTRUE(consensus)) {
    method <- if (is.null(n_match)) "frequency" else "majority"
  } else if (is.character(consensus) && length(consensus) == 1L && !is.na(consensus)) {
    method <- rlang::arg_match0(consensus, methods, arg_nm = "consensus", error_call = call)
  } else {
    cli::cli_abort(c("{.arg consensus} must be {.code TRUE}, {.code FALSE} or the name of a consensus method.",
                     "i" = "The methods are {.val {methods}}; see {.fn delim_consensus}."),
                   call = call)
  }
  if (!is.null(level)) {
    rlang::arg_match0(level, c("support", "fine", "coarse"), arg_nm = "level", error_call = call)
    if (method %in% c("majority", "adams"))
      cli::cli_warn("{.arg level} is not used by the {.val {method}} consensus; it is ignored.", call = call)
  }
  method
}

#' Adds the column `consensus` to `delim` (method from .delim_plot_method()),
#' or returns `delim` unchanged if `method` is `NULL`.
#' @keywords internal
#' @noRd
.delim_plot_consensus <- function(delim, method, n_match = NULL, level = NULL) {
  if (is.null(method)) return(delim)
  if (is.null(level)) level <- "support"
  delimtools::delim_consensus(delim, n_match = n_match, method = method, level = level)
}
