# diagnostic_chars.R -- diagnostic nucleotide characters of the groups of a
# species delimitation (single sites; cf. CAOS, MolD, DeSignate).


#' Diagnostic Characters of Delimited Species
#'
#' @description
#' `diagnostic_chars()` finds, for each group (species, cluster) of a
#' delimitation, the alignment positions at which its character states
#' never occur in any sequence outside the group, so that any sequence
#' with a known base there can be assigned to (or excluded from) the group.
#'
#' @param x Path to an aligned FASTA file, or an aligned `DNAbin` object.
#' @param delim A data frame with a first column `labels` and one or more
#'   partition columns: the output of a `*_tbl()` function, of
#'   [delim_join()] or of [delim_consensus()].
#' @param group Name of the partition column to use. Default: the only
#'   partition column, or `"consensus"` when `delim` has one.
#' @param gaps `"state"` (default) treats a gap as a fifth character state,
#'   so indels can be diagnostic (important for rDNA and other non-coding
#'   markers); `"missing"` treats gaps as missing data. In both cases gaps
#'   at the start and end of a sequence (unsequenced ends) are missing.
#' @param polymorphic If `TRUE` (default), a site at which the group has
#'   several states is diagnostic when none of them occurs outside the
#'   group. If `FALSE`, only sites where the group is fixed for one state
#'   are reported (CAOS "pure" characters).
#' @param unassigned What to do with sequences without a group in `group`
#'   (`NA`, e.g. no consensus in [delim_consensus()]): `"compare"` (default)
#'   keeps them as sequences outside every group, so a character shared
#'   with them is not diagnostic; `"ignore"` leaves them out of all
#'   comparisons. Sequences of `x` that are not in `delim` (e.g. when
#'   `delim` holds one sequence per haplotype) are always left out, with a
#'   message.
#'
#' @details
#' States are read from the alignment as follows: A, C, G, T and the gap
#' (`-`, with `gaps = "state"`) are states; an IUPAC ambiguity code stands
#' for any of its bases; N, `?`, gaps at the ends of a sequence (and all
#' gaps, with `gaps = "missing"`) are missing data. A position is diagnostic for a
#' group when
#' \itemize{
#'   \item at least one member of the group has a known state there;
#'   \item no sequence outside the group has, or could have (through an
#'     ambiguity code), any of the group's states there;
#'   \item every member with an ambiguity code there could only have one of
#'     the group's states.
#' }
#' Members with missing data at a diagnostic position are counted in
#' `n_missing`: the position cannot identify them.
#'
#' Groups with a single sequence get the positions where that sequence
#' differs from all others (autapomorphies). Only single positions are
#' searched (the "pure" characters of CAOS when `polymorphic = FALSE`);
#' combinations of positions that are jointly diagnostic (as in MolD or
#' DeSignate) are not.
#'
#' Sequences with no group (`NA` in `group`) are a group without a
#' consensus delimitation: no diagnostic characters are computed for them;
#' a message lists them, and they are returned in the attribute
#' `"no_consensus"`.
#'
#' @return An object of class `"diagnostic_chars"`: a named list with one
#'   [tbl_df][tibble::tbl_df] per group, with the columns `position`,
#'   `state` (the group's state or states, e.g. `"A"`, `"A/G"` or `"-"`),
#'   `other_states` (the states found outside the group), `fixed` (`TRUE`
#'   when the group has a single state), `n` (members) and `n_missing`
#'   (members with missing data there). A group without diagnostic
#'   characters has a tibble with no rows. The attribute `"no_consensus"`
#'   holds the labels of the sequences without a group.
#'
#' @seealso [delim_consensus()], [delim_join()].
#'
#' @examples
#' \donttest{
#' fas <- system.file("extdata", "geophagus.fasta", package = "delimtools")
#' cons <- delim_consensus(geophagus_delims, n_match = 6)
#' dc <- diagnostic_chars(fas, cons)
#' dc
#' dc[[1]]
#' }
#'
#' @export
diagnostic_chars <- function(x, delim, group = NULL, gaps = c("state", "missing"),
                             polymorphic = TRUE, unassigned = c("compare", "ignore")) {
  gaps <- match.arg(gaps)
  unassigned <- match.arg(unassigned)
  .check_delim_table(delim, min_parts = 1L)
  if (!is.logical(polymorphic) || length(polymorphic) != 1L || is.na(polymorphic))
    cli::cli_abort("{.arg polymorphic} must be {.code TRUE} or {.code FALSE}.")

  parts <- names(delim)[-1]
  if (is.null(group)) {
    group <- if (length(parts) == 1L) parts else if ("consensus" %in% parts) "consensus" else
      cli::cli_abort(c("{.arg delim} has several partition columns: choose one with {.arg group}.",
                       "i" = "Columns: {.val {parts}}."))
  }
  if (!is.character(group) || length(group) != 1L || !group %in% parts)
    cli::cli_abort(c("{.arg group} must be the name of a partition column of {.arg delim}.",
                     "i" = "Columns: {.val {parts}}."))

  dna <- .read_aligned_dna(x)
  if (gaps == "state") dna <- .end_gaps_missing(dna)
  labs <- rownames(dna)
  dl <- as.character(delim$labels)
  if (anyDuplicated(dl))
    cli::cli_abort("Labels in {.arg delim} must be unique.")
  absent <- setdiff(dl, labs)
  if (length(absent))
    cli::cli_abort(c("{length(absent)} label{?s} of {.arg delim} {?is/are} not in {.arg x}.",
                     "x" = "{.val {absent}}"))

  not_in_delim <- setdiff(labs, dl)
  if (length(not_in_delim)) {
    n_out <- length(not_in_delim)
    cli::cli_inform(c("i" = "{n_out} sequence{?s} of {.arg x} {?is/are} not in {.arg delim} and {?is/are} left out."))
    dna <- dna[labs %in% dl, , drop = FALSE]
    labs <- rownames(dna)
  }
  g <- as.character(delim[[group]])[match(labs, dl)]   # NA: no group
  no_cons <- labs[is.na(g)]
  if (length(no_cons)) {
    n_nc <- length(no_cons)
    cli::cli_inform(c("!" = "{n_nc} sequence{?s} {?has/have} no consensus delimitation in {.field {group}}, so no diagnostic characters are given for {cli::qty(n_nc)}{?it/them}{if (unassigned == 'compare') ' (they still count as sequences outside every group)' else ''}:",
                      " " = "{.val {no_cons}}"))
  }

  keep <- !is.na(g) | unassigned == "compare"
  codes <- .state_codes(dna[keep, , drop = FALSE], gaps)
  g <- g[keep]

  # per state: which sequences have it exactly / could have it
  bits <- if (gaps == "state") c(A = 8L, G = 4L, C = 2L, T = 1L, `-` = 16L) else
    c(A = 8L, G = 4L, C = 2L, T = 1L)
  exact <- lapply(bits, function(b) codes == b)
  possible <- lapply(bits, function(b) matrix(bitwAnd(codes, b) > 0L, nrow = nrow(codes)))
  possible_total <- lapply(possible, colSums)

  groups <- unique(g[!is.na(g)])
  out <- lapply(groups, function(k) {
    ins <- which(g == k)
    n_in <- length(ins)
    has <- vapply(exact, function(m) colSums(m[ins, , drop = FALSE]) > 0, logical(ncol(codes)))
    if (!is.matrix(has)) has <- matrix(has, nrow = ncol(codes))
    could_in <- vapply(possible, function(m) colSums(m[ins, , drop = FALSE]), numeric(ncol(codes)))
    if (!is.matrix(could_in)) could_in <- matrix(could_in, nrow = ncol(codes))
    could_out <- vapply(seq_along(bits), function(b) possible_total[[b]] - could_in[, b],
                        numeric(ncol(codes)))
    if (!is.matrix(could_out)) could_out <- matrix(could_out, nrow = ncol(codes))

    gmask <- as.integer(has %*% bits)                   # group's exact states, as bits
    n_states <- rowSums(has)
    clash <- rowSums(has & could_out > 0) > 0            # a group state possible outside
    # members with an ambiguity code outside the group's states
    sub <- codes[ins, , drop = FALSE]
    outside_mask <- matrix(bitwAnd(sub, bitwNot(rep(gmask, each = n_in))), nrow = n_in)
    amb_bad <- colSums(sub > 0L & outside_mask > 0L) > 0
    ok <- n_states > 0 & !clash & !amb_bad
    if (!polymorphic) ok <- ok & n_states == 1L

    pos <- which(ok)
    other <- could_out[pos, , drop = FALSE] > 0
    tibble::tibble(
      position = pos,
      state = apply(has[pos, , drop = FALSE], 1L, function(r) paste(names(bits)[r], collapse = "/")),
      other_states = apply(other, 1L, function(r) paste(names(bits)[r], collapse = "/")),
      fixed = n_states[pos] == 1L,
      n = n_in,
      n_missing = as.integer(colSums(sub[, pos, drop = FALSE] == 0L))
    )
  })
  names(out) <- groups
  structure(out, no_consensus = no_cons, group = group, class = "diagnostic_chars")
}


#' @export
print.diagnostic_chars <- function(x, ...) {
  cli::cat_line(cli::style_bold("Diagnostic characters"), " (partition: ", attr(x, "group"), ")")
  n_diag <- vapply(x, nrow, integer(1))
  n_seq <- vapply(x, function(t) if (nrow(t)) t$n[1] else NA_integer_, integer(1))
  cli::cat_line("  groups:                    ", length(x))
  cli::cat_line("  groups with characters:    ", sum(n_diag > 0))
  cli::cat_line("  groups without characters: ", sum(n_diag == 0),
                if (any(n_diag == 0)) paste0(" (", paste(names(x)[n_diag == 0], collapse = ", "), ")") else "")
  nc <- attr(x, "no_consensus")
  if (length(nc))
    cli::cat_line("  no consensus delimitation: ", length(nc),
                  " sequence", if (length(nc) > 1) "s", ", no diagnostic characters")
  shown <- utils::head(order(-n_diag), 10)
  cli::cat_line("  characters per group:")
  for (i in shown)
    cli::cat_line("    ", format(names(x)[i], width = max(nchar(names(x)[shown]))), "  ",
                  n_diag[i])
  if (length(x) > 10) cli::cat_line("    ... ", length(x) - 10, " more groups")
  invisible(x)
}


#' Character-state codes of an alignment
#'
#' One integer per sequence and site: bits A = 8, G = 4, C = 2, T = 1 (from
#' the high nibble of ape's DNAbin byte; ambiguity codes set several bits),
#' 16 for a gap when gaps are a state, 0 for missing data (N, ?, gaps).
#' @keywords internal
#' @noRd
.state_codes <- function(dna, gaps = "missing") {
  b <- as.integer(unclass(as.matrix(dna)))
  code <- b %/% 16L                       # A 8, G 4, C 2, T 1, IUPAC: several bits
  code[code == 15L] <- 0L                 # N: missing
  if (gaps == "state") code[b == 4L] <- 16L
  matrix(code, nrow = nrow(dna), dimnames = dimnames(dna))
}
