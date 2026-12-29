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


#' Sequenced span of each aligned sequence
#'
#' The 5' and 3' ends of an aligned sequence that hold only `-`, `?` or `N`
#' are missing data (not sequenced); in a clean alignment they are `-`.
#' Within the span, `-` is a deletion and `?` or `N` an ambiguous base (in a
#' clean alignment `N`).
#'
#' @param dna Aligned `DNAbin` matrix, with row names.
#' @return A data frame with `label`, `start` and `end` (the columns of the
#'   first and last base; `NA` for a sequence without a base), `end_ambig`
#'   (`?` or `N` in the missing ends) and `inner_q` (`?` within the span).
#' @keywords internal
#' @noRd
.seq_span <- function(dna) {
  ch <- toupper(as.character(dna))
  if (!is.matrix(ch)) ch <- matrix(ch, nrow = 1L)
  nc <- ncol(ch)
  base <- ch != "-" & ch != "?" & ch != "N"
  has <- rowSums(base) > 0L
  start <- max.col(base + 0L, ties.method = "first")
  end <- nc + 1L - max.col(base[, nc:1L, drop = FALSE] + 0L, ties.method = "first")
  start[!has] <- NA_integer_
  end[!has] <- NA_integer_
  cols <- col(ch)
  inside <- cols >= start & cols <= end          # start, end recycled by row
  inside[is.na(inside)] <- FALSE
  lab <- rownames(dna)
  if (is.null(lab)) lab <- paste0("seq", seq_len(nrow(ch)))
  data.frame(label = lab, start = as.integer(start), end = as.integer(end),
             end_ambig = rowSums((ch == "?" | ch == "N") & !inside) > 0L,
             inner_q = rowSums(ch == "?" & inside) > 0L,
             row.names = NULL, stringsAsFactors = FALSE)
}


#' Escape braces for cli
#' @keywords internal
#' @noRd
.cli_esc <- function(x) gsub("}", "}}", gsub("{", "{{", x, fixed = TRUE), fixed = TRUE)

#' Names for a report line: the first `m`, then how many more
#' @keywords internal
#' @noRd
.some_names <- function(x, m = 5L) {
  if (length(x) > m) paste0(paste(x[seq_len(m)], collapse = ", "), " and ", length(x) - m, " more")
  else paste(x, collapse = ", ")
}


#' Stop if any two sequences of an alignment do not overlap
#'
#' Two aligned sequences overlap when their sequenced spans (see
#' `.seq_span()`) share at least one column; otherwise their distance is
#' undefined. The non-overlapping pairs form a graph; sequences with the
#' same set of non-overlapping partners form a group, and the report lists
#' the groups, which groups do not overlap which, and the largest set of
#' sequences that all overlap one another (those covering the most covered
#' column: spans that overlap pairwise share a column).
#'
#' Also informs when `?` or `N` code the missing ends (best coded `-`) or
#' `?` codes ambiguous bases within a sequence (best coded `N`), and stops
#' if a sequence has no base.
#'
#' @param dna Aligned `DNAbin` matrix, with row names.
#' @param arg Name of the argument, for the messages.
#' @return The span table of `.seq_span()`, invisibly.
#' @keywords internal
#' @noRd
.check_overlap <- function(dna, arg = "x", call = rlang::caller_env()) {
  sp <- .seq_span(dna)
  lab <- sp$label
  if (any(sp$end_ambig)) {
    n_amb <- sum(sp$end_ambig)
    cli::cli_inform(c("i" = "{n_amb} sequence{?s} of {.arg {arg}} {cli::qty(n_amb)}{?has/have} {.val ?} or {.val N} at {?its/their} 5' or 3' end: taken as missing data (the ends of an aligned sequence are best coded {.val -})."))
  }
  if (any(sp$inner_q)) {
    n_q <- sum(sp$inner_q)
    cli::cli_inform(c("i" = "{n_q} sequence{?s} of {.arg {arg}} {cli::qty(n_q)}{?has/have} {.val ?} within {cli::qty(n_q)}{?it/them}: taken as ambiguous bases (best coded {.val N})."))
  }
  empty <- is.na(sp$start)
  if (any(empty)) {
    n_e <- sum(empty)
    cli::cli_abort(c("{n_e} sequence{?s} of {.arg {arg}} {cli::qty(n_e)}{?has/have} no base (only {.val -}, {.val ?} or {.val N}).",
                     "x" = "{.val {lab[empty]}}",
                     "i" = "Remove {cli::qty(n_e)}{?it/them} (for example with {.fn drop_sequences}) and run again."),
                   call = call)
  }

  s <- sp$start
  e <- sp$end
  n <- length(s)
  right <- n - findInterval(e, sort(s))       # sequences starting after this one ends
  if (!any(right > 0L)) return(invisible(sp))
  left <- findInterval(s - 1L, sort(e))       # sequences ending before this one starts
  n_pairs <- sum(right)

  # sequences with the same counts have the same non-overlapping partners
  inv <- which(right > 0L | left > 0L)
  key <- paste(right[inv], left[inv])
  grp_first <- tapply(s[inv], key, min)
  keys <- names(sort(grp_first))
  members <- lapply(keys, function(k) inv[key == k])
  rep_i <- vapply(members, `[`, integer(1), 1L)
  apart <- outer(e[rep_i], s[rep_i], `<`)
  apart <- apart | t(apart)
  ng <- length(keys)

  lines <- vapply(seq_len(ng), function(g) {
    m <- members[[g]]
    sprintf("Group %d: %d sequence%s, sites %d-%d (%s); does not overlap group%s %s.",
            g, length(m), if (length(m) > 1L) "s" else "", min(s[m]), max(e[m]),
            .some_names(lab[m]), if (sum(apart[g, ]) > 1L) "s" else "",
            paste(which(apart[g, ]), collapse = ", "))
  }, character(1))
  max_lines <- 10L
  if (ng > max_lines) {
    lines <- c(lines[seq_len(max_lines)], sprintf("... and %d more groups.", ng - max_lines))
  }

  cover <- cumsum(tabulate(s, ncol(dna) + 1L) - tabulate(e + 1L, ncol(dna) + 1L))
  best <- which.max(cover)
  keep <- s <= best & e >= best

  left_out <- .some_names(lab[!keep], 10L)
  cli::cli_abort(c(
    "{n_pairs} pair{?s} of sequences of {.arg {arg}} {cli::qty(n_pairs)}do{?es/} not overlap (one ends before the other begins), so {cli::qty(n_pairs)}{?its/their} distance{?s} can't be computed.",
    "Groups of sequences that do not overlap:",
    stats::setNames(.cli_esc(lines), rep("*", length(lines))),
    "i" = "Remove one group of each pair that does not overlap (for example with {.fn drop_sequences}), and run again.",
    "i" = "The largest set of sequences that all overlap one another has {sum(keep)} of the {n} (those covering site {best}); it leaves out {left_out}."
  ), call = call)
}


#' Warn about pairs of aligned sequences that overlap by few sites
#'
#' @param span The span table of `.check_overlap()`.
#' @param min_overlap Minimum number of columns.
#' @param method Name of the method, for the message.
#' @keywords internal
#' @noRd
.warn_short_overlap <- function(span, min_overlap, arg = "x", method = "TCS") {
  if (is.null(span) || min_overlap <= 0 || nrow(span) < 2L) return(invisible(NULL))
  s <- span$start
  e <- span$end
  ov <- outer(e, e, pmin) - outer(s, s, pmax) + 1L
  short <- ov < min_overlap & upper.tri(ov)
  if (!any(short)) return(invisible(NULL))
  idx <- which(short, arr.ind = TRUE)
  o <- order(ov[idx])
  idx <- idx[o, , drop = FALSE]
  shown <- utils::head(seq_len(nrow(idx)), 10L)
  lines <- sprintf("%s and %s: %d site%s", span$label[idx[shown, 1]], span$label[idx[shown, 2]],
                   ov[idx[shown, , drop = FALSE]], ifelse(ov[idx[shown, , drop = FALSE]] == 1L, "", "s"))
  if (nrow(idx) > length(shown)) lines <- c(lines, sprintf("... and %d more pairs.", nrow(idx) - length(shown)))
  cli::cli_warn(c(
    "{nrow(idx)} pair{?s} of sequences of {.arg {arg}} {cli::qty(nrow(idx))}overlap{?s/} by fewer than {min_overlap} sites.",
    "i" = "{method} counts differences, so a short overlap gives few differences and can join sequences that belong to different networks.",
    stats::setNames(.cli_esc(lines), rep("*", length(lines)))
  ))
  invisible(idx)
}


#' Stop if a distance matrix has pairs without a distance
#'
#' For the functions that take distances rather than sequences. Pairs with
#' an `NA` or `NaN` distance (usually sequences that do not overlap in the
#' alignment) form a graph; sequences with the same set of such partners
#' form a group, and the report lists the groups and which groups have no
#' distance to which.
#'
#' @param d A `dist` object.
#' @keywords internal
#' @noRd
.check_dist_defined <- function(d, arg = "distobj", call = rlang::caller_env()) {
  if (!anyNA(d)) return(invisible(NULL))
  m <- is.na(as.matrix(d))
  diag(m) <- FALSE
  lab <- rownames(m)
  if (is.null(lab)) lab <- as.character(seq_len(nrow(m)))
  n_pairs <- sum(m[upper.tri(m)])
  inv <- which(rowSums(m) > 0L)
  key <- apply(m[inv, , drop = FALSE], 1L, function(r) paste(which(r), collapse = ","))
  keys <- unique(key)
  members <- lapply(keys, function(k) inv[key == k])
  rep_i <- vapply(members, `[`, integer(1), 1L)
  apart <- m[rep_i, rep_i, drop = FALSE]
  ng <- length(keys)
  lines <- vapply(seq_len(ng), function(g) {
    mm <- members[[g]]
    sprintf("Group %d: %d sequence%s (%s); no distance to group%s %s.",
            g, length(mm), if (length(mm) > 1L) "s" else "", .some_names(lab[mm]),
            if (sum(apart[g, ]) > 1L) "s" else "", paste(which(apart[g, ]), collapse = ", "))
  }, character(1))
  if (ng > 10L) lines <- c(lines[1:10], sprintf("... and %d more groups.", ng - 10L))
  cli::cli_abort(c(
    "{n_pairs} pair{?s} of sequences in {.arg {arg}} {cli::qty(n_pairs)}{?has/have} no distance ({.val NA} or {.val NaN}), usually because the sequences do not overlap in the alignment.",
    "Groups of sequences without a distance between them:",
    stats::setNames(.cli_esc(lines), rep("*", length(lines))),
    "i" = "Remove one group of each pair from the alignment (for example with {.fn drop_sequences}), and compute the distances again."
  ), call = call)
}
