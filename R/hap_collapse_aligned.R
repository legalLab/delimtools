#' Collapse An Alignment Into Haplotypes Using IUPAC Codes
#'
#' @description
#' `hap_collapse_aligned()` collapses the sequences of an alignment into
#' haplotypes, merging sequences whose bases are compatible at every site
#' under the IUPAC nucleotide codes, and returns an alignment of the merged
#' haplotypes. The alignment is used as it is: there is no need to clean it
#' first.
#'
#' @param dna An aligned [DNAbin][ape::DNAbin] object: a matrix, or a list of
#'   sequences of the same length.
#' @param terminal_gaps How to read the gaps at the ends of a sequence
#'   (alignment padding). `"missing"` (default): as missing data, so a shorter
#'   sequence can be collapsed into a longer one. `"gap"`: as gaps, like
#'   internal gaps.
#' @param overlap Which partial sequences can be collapsed together.
#'   `"nested"` (default), the rule of [hap_collapse()]: a sequence can join a
#'   haplotype only if it lies within the haplotype's span (from its first to
#'   its last site with data), so a shorter sequence joins a longer one but
#'   two sequences that each extend beyond the other stay separate.
#'   `"partial"`: in addition, sequences that overlap without one containing
#'   the other can be collapsed, if they share data on at least `min_overlap`
#'   of the alignment sites; the merged sequence then covers both. A sequence
#'   within the haplotype's span joins it whatever its length, as with
#'   `"nested"`.
#' @param min_overlap With `overlap = "partial"`, the smallest overlap, as a
#'   fraction of the alignment length, for a sequence that extends beyond a
#'   haplotype to join it: the number of sites where both have data (anything
#'   but missing ends and `?`). Default `0.8`. Not used with `"nested"`.
#' @param ties What to do with a sequence compatible with more than one
#'   haplotype. `"largest"` (default): it joins the haplotype with the most
#'   sequences (the earliest one if tied). `"separate"`: it starts a
#'   haplotype of its own.
#' @param drop_ambiguous Logical. Should the haplotypes that keep ambiguous
#'   sites after collapsing be removed from the result? Default `FALSE`: they
#'   are kept and reported.
#' @param verbose Logical. Report the haplotypes with ambiguous sites, the
#'   sequences compatible with more than one haplotype and the removed
#'   haplotypes. Default `TRUE`.
#'
#' @details
#' Each character of the alignment stands for a set of possible states: A, C,
#' G and T for themselves; R, Y, S, W, K and M for two bases; B, D, H and V
#' for three; N for any base; `-` inside a sequence for a gap (an indel); and
#' `?` for anything, a gap included. With `terminal_gaps = "missing"`, the
#' gaps before the first and after the last base of a sequence are read as
#' `?`. Two sequences are compatible when their sets overlap at every site;
#' their merged sequence holds, at each site, the overlap of the two sets.
#' So R and A give A, N and C give C, `?` and T give T, and A and G, R and Y,
#' or a base and an internal gap are incompatible.
#'
#' With the default `overlap = "nested"`, a sequence must also lie within the
#' span of the haplotype it joins, as in [hap_collapse()]; the only difference
#' from [hap_collapse()] is then the reading of ambiguity codes and internal
#' gaps, which [hap_collapse()] deletes before comparing the sequences. With
#' `overlap = "partial"`, two partial sequences that are identical where they
#' overlap are collapsed into a sequence that covers both, which no single
#' sequence was observed to have; `min_overlap` limits this to long overlaps.
#'
#' Compatibility is not transitive (A can be compatible with B and B with C
#' while A and C are not), so the result depends on the order in which the
#' sequences are taken. They are taken from the one with the most sites
#' resolved to a single base to the one with the fewest (in their original
#' order when tied). Each sequence is compared with the merged sequences of
#' the haplotypes found so far: it starts a new haplotype if it is compatible
#' with none, and otherwise joins one (see `ties`), whose merged sequence is
#' updated. A haplotype is named after its first sequence, the one with the
#' most resolved sites.
#'
#' Because the sequences are compared site by site and not degapped, two
#' identical sequences that are aligned differently stay separate.
#'
#' A haplotype keeps an ambiguous site when no sequence in it resolves the
#' site to a single base (an N, an ambiguity code, or an internal `?` in all
#' its sequences); missing ends do not count. These haplotypes are reported
#' and, with `drop_ambiguous = TRUE`, removed.
#'
#' The computation uses the bit encoding of [DNAbin][ape::DNAbin], in which
#' each code is the set of bases it stands for, so compatibility and merging
#' are bitwise operations.
#'
#' @return
#' An aligned [DNAbin][ape::DNAbin] matrix with one row per haplotype (its
#' merged sequence), ordered by decreasing number of sequences, with the
#' attributes:
#' \describe{
#'   \item{`haplotypes`}{A [tbl_df][tibble::tbl_df] in the format of
#'     [haplotype_tbl()]: `labels` (the haplotype), `n_seqs`, `collapsed`
#'     (the other sequences, separated by `", "`, or `NA`), and
#'     `n_ambiguous`, its number of ambiguous sites. It can be given as
#'     `hap_tbl` to [morph_tbl()], [delim_misid()], [delim_autoplot()] and
#'     [collapse_others()]. With `drop_ambiguous = TRUE`, the removed
#'     haplotypes are not in it.}
#'   \item{`assignments`}{A [tbl_df][tibble::tbl_df] with one row per input
#'     sequence: `sequence`, `haplotype` (`NA` if its haplotype was
#'     removed), `n_compatible` (the number of haplotypes it was compatible
#'     with when it was assigned; more than 1 marks an arbitrary choice), and
#'     `removed`.}
#' }
#'
#' @author
#' Tomas Hrbek.
#'
#' @seealso [hap_collapse()], [haplotype_tbl()].
#'
#' @examples
#' # IUPAC codes, a shorter sequence and two misaligned copies
#' x <- ape::as.DNAbin(list(
#'   s1 = strsplit("acgtacgtac", "")[[1]],
#'   s2 = strsplit("acgtrcgtac", "")[[1]],   # R (A or G) where s1 has A
#'   s3 = strsplit("---tacgtac", "")[[1]],   # shorter
#'   s4 = strsplit("acgtacgtnn", "")[[1]],   # Ns at the end
#'   s5 = strsplit("cgtacgtac-", "")[[1]],   # s1 shifted by one site
#'   s6 = strsplit("acgtccgtan", "")[[1]]    # differs from s1 at site 5
#' ))
#' h <- hap_collapse_aligned(x)
#' as.character(h)
#' attr(h, "haplotypes")
#' attr(h, "assignments")
#'
#' # the geophagus alignment
#' g <- hap_collapse_aligned(geophagus)
#' attr(g, "haplotypes")
#'
#' # also collapse partial sequences that overlap on at least 80% of the sites
#' g2 <- hap_collapse_aligned(geophagus, overlap = "partial")
#' nrow(g2)
#'
#' @export
hap_collapse_aligned <- function(dna, terminal_gaps = c("missing", "gap"),
                                 overlap = c("nested", "partial"), min_overlap = 0.8,
                                 ties = c("largest", "separate"),
                                 drop_ambiguous = FALSE, verbose = TRUE) {
  terminal_gaps <- match.arg(terminal_gaps)
  overlap <- match.arg(overlap)
  ties <- match.arg(ties)
  if (!is.numeric(min_overlap) || length(min_overlap) != 1L || is.na(min_overlap) ||
      min_overlap < 0 || min_overlap > 1) {
    cli::cli_abort("{.arg min_overlap} must be a single number between 0 and 1.")
  }
  if (!inherits(dna, "DNAbin")) {
    cli::cli_abort("{.arg dna} must be an aligned {.cls DNAbin} object, not {.cls {class(dna)}}.")
  }
  for (nm in c("drop_ambiguous", "verbose")) {
    x <- get(nm)
    if (!is.logical(x) || length(x) != 1L || is.na(x)) cli::cli_abort("{.arg {nm}} must be {.code TRUE} or {.code FALSE}.")
  }
  if (!is.matrix(dna)) {
    len <- lengths(dna)
    if (length(unique(len)) > 1L) {
      cli::cli_abort(c("{.arg dna} must be aligned: its sequences have different lengths ({min(len)} to {max(len)}).",
                       "i" = "Align them first, or use {.fn hap_collapse} for unaligned sequences."))
    }
    dna <- as.matrix(dna)
  }
  labs <- rownames(dna)
  if (is.null(labs) || anyDuplicated(labs) || anyNA(labs)) {
    cli::cli_abort("The sequences of {.arg dna} must have unique names.")
  }
  n <- nrow(dna)
  L <- ncol(dna)
  byte <- matrix(as.integer(unclass(dna)), n, L)

  # bitwise AND keeping the dimensions of x (bitwAnd() drops them)
  band <- function(x, y) {
    r <- bitwAnd(x, y)
    dim(r) <- dim(x)
    r
  }

  # state sets: high nibble = bases (A 0x80, G 0x40, C 0x20, T 0x10), 0x04 = gap
  ANY <- 0xF4L
  set <- band(byte, 0xF0L)
  set[byte == 0x04] <- 0x04
  set[byte == 0x02] <- ANY
  if (terminal_gaps == "missing") {
    for (i in seq_len(n)) {
      inside <- which(bitwAnd(byte[i, ], 0xF0) > 0)       # sites with a base or code
      ends <- if (length(inside)) c(seq_len(min(inside) - 1L), seq_len(L)[seq_len(L) > max(inside)]) else seq_len(L)
      set[i, ends[byte[i, ends] == 0x04]] <- ANY
    }
  }
  # resolved sites (a single base) give the order
  single <- set %in% c(0x80, 0x40, 0x20, 0x10)
  dim(single) <- dim(set)
  ord <- order(-rowSums(single), seq_len(n))

  # greedy collapsing against the merged sequences of the haplotypes
  hap_set <- matrix(0L, 0L, L)
  hap_first <- integer(0)
  hap_size <- integer(0)
  hap_of <- integer(n)
  n_compat <- integer(n)
  for (i in ord) {
    compatible <- integer(0)
    if (nrow(hap_set)) {
      row_i <- matrix(set[i, ], nrow(hap_set), L, byrow = TRUE)
      ov <- band(hap_set, row_i)
      compatible <- which(rowSums(ov == 0L) == 0L)
      data_i <- set[i, ] != ANY
      if (length(compatible)) {
        # nested: the sequence's span lies within the haplotype's span
        span_i <- if (any(data_i)) range(which(data_i)) else NULL
        inside <- vapply(compatible, function(h) {
          dh <- which(hap_set[h, ] != ANY)
          is.null(span_i) || (length(dh) > 0L && span_i[1] >= min(dh) && span_i[2] <= max(dh))
        }, logical(1))
        if (overlap == "partial") {
          # partial: also sequences extending beyond the haplotype, if the
          # overlap is long enough
          shared <- rowSums(hap_set[compatible, , drop = FALSE] != ANY &
                              matrix(data_i, length(compatible), L, byrow = TRUE))
          inside <- inside | shared >= min_overlap * L
        }
        compatible <- compatible[inside]
      }
    }
    n_compat[i] <- length(compatible)
    if (!length(compatible) || (length(compatible) > 1L && ties == "separate")) {
      hap_set <- rbind(hap_set, set[i, ])
      hap_first <- c(hap_first, i)
      hap_size <- c(hap_size, 1L)
      hap_of[i] <- nrow(hap_set)
    } else {
      h <- compatible[which.max(hap_size[compatible])]
      hap_set[h, ] <- bitwAnd(hap_set[h, ], set[i, ])
      hap_size[h] <- hap_size[h] + 1L
      hap_of[i] <- h
    }
  }

  # merged sets back to DNAbin bytes
  to_byte <- function(s) {
    b <- s
    b[s %in% c(0x80, 0x40, 0x20, 0x10)] <- s[s %in% c(0x80, 0x40, 0x20, 0x10)] + 0x08L
    b[s == ANY] <- 0x02
    inside <- which(bitwAnd(s, 0xF0) > 0 & s != ANY)
    missing_ends <- s == ANY & (seq_along(s) < min(c(inside, Inf)) | seq_along(s) > max(c(inside, -Inf)))
    b[missing_ends] <- 0x04
    list(byte = b, ambiguous = sum(!missing_ends & !(s %in% c(0x80, 0x40, 0x20, 0x10, 0x04))))
  }
  conv <- lapply(seq_len(nrow(hap_set)), function(h) to_byte(hap_set[h, ]))
  n_amb <- vapply(conv, `[[`, integer(1), "ambiguous")

  # haplotypes ordered by size, then by creation
  hord <- order(-hap_size, seq_along(hap_size))
  hap_names <- labs[hap_first]
  members <- lapply(seq_along(hap_first), function(h) {
    m <- which(hap_of == h)
    m <- m[order(match(m, ord))]          # in collapsing order, the first is the haplotype
    labs[setdiff(m, hap_first[h])]
  })
  haplotypes <- tibble::tibble(
    labels = hap_names[hord],
    n_seqs = hap_size[hord],
    collapsed = vapply(members[hord], function(m) if (length(m)) paste(m, collapse = ", ") else NA_character_, character(1)),
    n_ambiguous = n_amb[hord]
  )
  removed_hap <- if (drop_ambiguous) haplotypes$labels[haplotypes$n_ambiguous > 0L] else character(0)
  assignments <- tibble::tibble(
    sequence = labs,
    haplotype = hap_names[hap_of],
    n_compatible = n_compat,
    removed = hap_names[hap_of] %in% removed_hap
  )
  assignments$haplotype[assignments$removed] <- NA_character_

  out_bytes <- do.call(rbind, lapply(conv[hord], `[[`, "byte"))
  collapsed_alignment <- matrix(as.raw(out_bytes), nrow(out_bytes), L, dimnames = list(haplotypes$labels, colnames(dna)))
  class(collapsed_alignment) <- "DNAbin"

  if (verbose) {
    amb <- haplotypes[haplotypes$n_ambiguous > 0L, ]
    multi <- assignments$sequence[n_compat > 1L]
    cli::cli_inform(c("i" = "{n} sequence{?s} collapsed into {nrow(haplotypes)} haplotype{?s}."))
    if (length(multi)) {
      cli::cli_inform(c("!" = "{length(multi)} sequence{?s} {?was/were} compatible with more than one haplotype ({.code ties = \"{ties}\"}): {.val {utils::head(multi, 10)}}{if (length(multi) > 10) ', ...'}. See {.code attr(x, \"assignments\")}."))
    }
    if (nrow(amb)) {
      cli::cli_inform(c("!" = "{nrow(amb)} haplotype{?s} {?keeps/keep} ambiguous sites after collapsing{if (drop_ambiguous) ' and {?is/are} removed' else ''}: {.val {paste0(amb$labels, ' (', amb$n_ambiguous, ')')}}."))
    }
  }
  if (length(removed_hap)) {
    keep <- !haplotypes$labels %in% removed_hap
    collapsed_alignment <- collapsed_alignment[keep, , drop = FALSE]
    haplotypes <- haplotypes[keep, ]
  }
  attr(collapsed_alignment, "haplotypes") <- haplotypes
  attr(collapsed_alignment, "assignments") <- assignments
  return(collapsed_alignment)
}
