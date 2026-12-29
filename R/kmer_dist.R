#' Distances Between Unaligned Sequences From k-mers and Banded Alignment
#'
#' @description
#' `kmer_dist()` computes the pairwise distances of unaligned DNA sequences,
#' such as the amplicon sequence variants of an environmental DNA study,
#' without a multiple alignment. Every pair is first compared by its shared
#' k-mers, which is fast; the pairs that the k-mers place close together are
#' then aligned with an exact banded pairwise alignment, which gives their
#' exact number of differences. Distant pairs keep the k-mer estimate.
#'
#' @param x The sequences: an unaligned [DNAbin][ape::DNAbin] list, an
#'   aligned `DNAbin` matrix (its gaps are removed), a path to a FASTA file
#'   (aligned or not), or a named character vector of sequences.
#' @param k The k-mer length. Default `8`, suited to sequences of 100 to
#'   300 bp; see Details.
#' @param threshold Pairs whose k-mer distance is at most `threshold` are
#'   aligned. Default `0.08`, which in tests gave exact distances to every
#'   pair up to 5% apart (see Details). Set it well above the distances that
#'   matter for the analysis, since the k-mer distance can overestimate them;
#'   `Inf` aligns every pair.
#' @param band The half-width of the alignment band, in sites: the
#'   alignment may depart by up to `band` sites from the offset of the two
#'   sequences given by their shared k-mers, which allows indels of up to
#'   `band` sites in all. Default `16`.
#' @param model The distance: `"raw"` (default), the proportion of
#'   differing sites (the uncorrected p-distance); `"JC69"`, its Jukes and
#'   Cantor (1969) correction; `"K80"`, Kimura's (1980) two-parameter
#'   distance; or `"TN93"`, the Tamura and Nei (1993) distance. See Details.
#' @param indels How gaps in the pairwise alignment count. `"ignore"`
#'   (default): the sites with a gap are left out, as with pairwise deletion
#'   in [ape::dist.dna()]. `"count"`: each gap site is a difference, so a
#'   sequence differing from another only by an indel is at a distance
#'   greater than 0. Only with `model = "raw"` or `"JC69"`.
#' @param scores The alignment scores: a named vector of whole numbers with
#'   `match` (positive), `mismatch`, `gap_open` and `gap_extend` (negative).
#'   A gap of length l costs `gap_open + l * gap_extend`. End gaps are free.
#'   The defaults gave the most exact distances both on simulated amplicons
#'   with indels and on the `geophagus` alignment; a cheaper gap opening
#'   lets the alignment trade a few mismatches near the end of a sequence
#'   for a gap.
#' @param details Logical. Also return a table of every pair, with how its
#'   distance was obtained. Default `FALSE`.
#' @param verbose Logical. Report the number of pairs aligned. Default
#'   `TRUE`.
#'
#' @details
#' **k-mer step.** The k-mers of a sequence are its substrings of length
#' `k` made only of A, C, G and T (those holding an ambiguity code or N are
#' skipped). The most common offset of the k-mers two sequences share (the
#' position of a k-mer in one minus its position in the other) places them
#' against each other, which gives their overlap. The containment C is the
#' fraction of the k-mers within the overlap that both share, out of the
#' sequence with fewer k-mers there. A k-mer is shared only if none of its
#' `k` sites differs, which happens with probability \eqn{(1 - p)^k}, so the
#' k-mer distance is \eqn{p = 1 - C^{1/k}} (Fan et al. 2015; Ondov et al.
#' 2016). Counting only the overlap, rather than all k-mers as the Jaccard
#' index does, makes a partial sequence, or one starting elsewhere in the
#' gene, comparable with the others. Pairs that share no k-mer get the
#' k-mer distance 1.
#'
#' **Alignment step.** A pair with a k-mer distance of at most `threshold`
#' is aligned by global alignment with affine gap costs (Gotoh 1982) and free
#' end gaps, so either sequence may overhang the other, computed only within
#' `band` sites of the offset found by the k-mers. Over the aligned sites
#' between the first and last site where
#' both sequences have a base, the distance is the number of sites with
#' different bases divided by the number of sites where both have A, C, G
#' or T; sites with an ambiguity code are not counted. Sequences too short
#' for a single k-mer are always aligned.
#'
#' **Models.** For an aligned pair, with P the proportion of transitions
#' (P1 for A-G, P2 for C-T), Q that of transversions and p = P + Q, over its
#' compared sites:
#' \itemize{
#'   \item `"raw"`: p.
#'   \item `"JC69"`: \eqn{-\frac{3}{4}\ln(1 - \frac{4}{3}p)}.
#'   \item `"K80"`: Kimura's (1980) closed form,
#'     \eqn{-\frac{1}{2}\ln(1 - 2P - Q) - \frac{1}{4}\ln(1 - 2Q)}, with the
#'     transition/transversion ratio of each pair, as in [ape::dist.dna()].
#'   \item `"TN93"`: Tamura and Nei (1993), from P1, P2, Q and the base
#'     frequencies of the two sequences at their compared sites (as in
#'     [abgd()]; [ape::dist.dna()] uses those of the whole alignment).
#' }
#' A pair not aligned has only its k-mer distance p. For `"K80"` and
#' `"TN93"`, p is split into A-G transitions, C-T transitions and
#' transversions in the proportions of all substitutions found in the
#' aligned pairs (the attribute `kmer_classes`; the Jukes-Cantor proportions
#' 1/6, 1/6 and 2/3 if no aligned pair differs), and `"TN93"` takes the base
#' frequencies of the two whole sequences. As these proportions come mostly
#' from close pairs, which have relatively more transitions, the corrections
#' of the distant pairs are approximate. A pair too divergent for the model
#' (a logarithm of a number <= 0) gets `NaN`, with a warning.
#'
#' **Choosing `k`.** Each difference removes up to `k` k-mers, of only
#' \eqn{L - k + 1} in a sequence of length L, and a short `k` gives chance
#' matches. In tests on 100 to 240 bp windows of the `geophagus` COI
#' alignment, k = 6 to 8 gave the most accurate k-mer distances, which were
#' within one difference of the true count for about 94% of the pairs with
#' up to 10 differences, but exact for only about 55 to 65%.
#'
#' **Choosing `threshold`.** In the same tests (k = 8), the k-mer distance
#' of the pairs at most 3% apart was at most 0.04, and of those at most 5%
#' apart at most 0.077 (0.06 for 170 and 240 bp). With the default of 0.08,
#' every pair up to 5% apart was aligned, and all aligned distances matched
#' those of the alignment. On the whole `geophagus` alignment (sequences of
#' 505 to 690 bp), aligning every pair gave the counts of the multiple
#' alignment for 99.95% of the pairs. With simulated indels, 98.5% of the pairs up to 5%
#' apart got the distance of the simulated alignment; the others were pairs
#' with two nearby indels, which the pairwise alignment replaces by
#' mismatches when that scores higher. Conversely, for distant pairs (more
#' than about 10% apart), the best pairwise alignment may place two gaps
#' where a multiple alignment has mismatches (21 of 62,481 pairs in a
#' 100 bp window).
#'
#' **Cost.** The k-mer step compares every pair, so the time and the memory
#' of the result grow with the square of the number of sequences; each
#' aligned pair costs about `L * (2 * band + 1)` cells. For about 350
#' sequences (61,000 pairs), the k-mer step took 0.1 to 0.2 s and aligning
#' every pair 1 s at 100 bp and 3.5 s at 240 bp.
#'
#' Two sequences overlapping by only a few sites are aligned (and may get a
#' distance of 0) if they pass `threshold`; the `sites` column of the
#' `details` table shows the overlap.
#'
#' **Overlap.** Two sequences that do not overlap have no distance, but
#' their k-mer distance would be large and look valid (chance matches give
#' fragments of COI that share no site a distance of about 0.45). So before
#' computing any distance, `kmer_dist()` checks that every two sequences
#' overlap, as [abgd()], [asap()], [tcs()], [kot()] and [resl()] do, and
#' stops with a report of the groups of sequences that do not. Sequences of
#' the same length are taken as an alignment: the 5' and 3' ends that hold
#' only `-`, `?` or `N` are missing data, and two sequences overlap over the
#' sites between the later start and the earlier end. Unaligned sequences
#' are first placed against each other by the offsets of the k-mers (k = 8)
#' that they share, counting a pair only when at least 4 k-mers agree on its
#' offset; a sequence that cannot be placed this way is aligned against the
#' longest sequence. The check also stops if a sequence cannot be placed, or
#' is in the opposite orientation to the others (reverse complement).
#'
#' @return
#' A [dist][stats::dist] object, with the sequence names as labels and the
#' attributes `n_aligned` (the number of pairs aligned) and, for `"K80"`
#' and `"TN93"`, `kmer_classes` (see Details). With
#' `details = TRUE`, a list with `dist` and `pairs`, a
#' [tbl_df][tibble::tbl_df] with one row per pair: `seq1`, `seq2`,
#' `distance`, `method` (`"alignment"` or `"kmer"`), `containment`, and for
#' the aligned pairs `diff`, `transitions`, `sites` and `gaps` (the gap
#' sites inside the alignment).
#'
#' @references
#' Fan H, Ives AR, Surget-Groba Y, Cannon CH (2015). An assembly and
#' alignment-free method of phylogeny reconstruction from next-generation
#' sequencing data. *BMC Genomics* 16: 522.
#'
#' Jukes TH, Cantor CR (1969). Evolution of protein molecules. In Munro HN
#' (ed.), *Mammalian Protein Metabolism*, pp. 21-132. Academic Press.
#'
#' Kimura M (1980). A simple method for estimating evolutionary rates of
#' base substitutions through comparative studies of nucleotide sequences.
#' *Journal of Molecular Evolution* 16: 111-120.
#'
#' Tamura K, Nei M (1993). Estimation of the number of nucleotide
#' substitutions in the control region of mitochondrial DNA in humans and
#' chimpanzees. *Molecular Biology and Evolution* 10: 512-526.
#'
#' Gotoh O (1982). An improved algorithm for matching biological sequences.
#' *Journal of Molecular Biology* 162: 705-708.
#'
#' Ondov BD, Treangen TJ, Melsted P, et al. (2016). Mash: fast genome and
#' metagenome distance estimation using MinHash. *Genome Biology* 17: 132.
#'
#' @author
#' Tomas Hrbek.
#'
#' @seealso [ape::dist.dna()] for aligned sequences.
#'
#' @examples
#' # unaligned sequences: 80 sequences of the geophagus alignment without gaps
#' seqs <- ape::del.gaps(geophagus)[1:80]
#' d <- kmer_dist(seqs)
#' attr(d, "n_aligned")
#'
#' # a short amplicon: 170 bp of each sequence
#' short <- ape::as.DNAbin(lapply(as.character(seqs), function(s) s[101:270]))
#' res <- kmer_dist(short, details = TRUE, verbose = FALSE)
#' table(res$pairs$method)
#' res$pairs[res$pairs$method == "alignment" & res$pairs$distance > 0, ]
#'
#' # Kimura's two-parameter distance
#' d_k80 <- kmer_dist(short, model = "K80", verbose = FALSE)
#' attr(d_k80, "kmer_classes")
#'
#' # single-linkage clusters at 2%
#' cl <- cutree(hclust(res$dist, method = "single"), h = 0.02)
#' length(unique(cl))
#'
#' @export
kmer_dist <- function(x, k = 8, threshold = 0.08, band = 16,
                      model = c("raw", "JC69", "K80", "TN93"), indels = c("ignore", "count"),
                      scores = c(match = 2, mismatch = -5, gap_open = -12, gap_extend = -2),
                      details = FALSE, verbose = TRUE) {
  model <- match.arg(model)
  indels <- match.arg(indels)
  settings <- .kmer_settings(k = k, threshold = threshold, band = band, scores = scores)
  for (a in c("details", "verbose")) {
    v <- get(a)
    if (!is.logical(v) || length(v) != 1L || is.na(v)) cli::cli_abort("{.arg {a}} must be {.code TRUE} or {.code FALSE}.")
  }
  if (indels == "count" && model %in% c("K80", "TN93")) {
    cli::cli_abort(c("{.code indels = \"count\"} can be used only with {.code model = \"raw\"} or {.val JC69}.",
                     "i" = "Gaps are not substitutions, so they have no place in {.val {model}}."))
  }

  if (is.character(x) && length(x) == 1L && !is.na(x) && file.exists(x)) {
    x <- tryCatch(ape::read.FASTA(x, type = "DNA"),
                  error = function(e) cli::cli_abort(c("{.arg x} could not be read as a FASTA file.",
                                                       "x" = "{conditionMessage(e)}")))
  }
  seqs <- .unaligned_seqs(x)
  if (length(seqs) < 2L) cli::cli_abort("{.arg x} must hold at least two sequences.")
  .kmer_dist_check(x, seqs)          # stops if two sequences do not overlap
  res <- .kmer_run(seqs, settings, model = model, indels = indels, counts = details)
  labs <- res$labels
  n <- length(labs)
  p <- res$p
  d <- res$d
  n_al <- sum(res$aligned)

  if (verbose) .kmer_report(res, settings)
  .kmer_warn(res, model)

  out <- structure(d, Size = n, Labels = labs, Diag = FALSE, Upper = FALSE,
                   method = paste0("kmer_dist (k = ", settings$k, ", ", model, ")"),
                   call = match.call(), class = "dist")
  attr(out, "n_aligned") <- n_al
  if (model %in% c("K80", "TN93")) {
    attr(out, "kmer_classes") <- stats::setNames(res$kmer_classes, c("AG", "CT", "transversions"))
  }
  if (!details) return(out)

  idx <- which(lower.tri(matrix(0, n, n)), arr.ind = TRUE)
  pairs <- tibble::tibble(
    seq1 = labs[idx[, 2]],
    seq2 = labs[idx[, 1]],
    distance = d,
    method = ifelse(res$aligned, "alignment", "kmer"),
    containment = res$containment,
    diff = res$diff,
    transitions = res$transitions,
    sites = res$sites,
    gaps = res$gaps
  )
  list(dist = out, pairs = pairs)
}


#' Overlap check of the input of kmer_dist()
#'
#' Sequences of the same length (a `DNAbin` matrix, or a list or character
#' vector of equal lengths) are an alignment and get `.check_overlap()`;
#' others are placed by their k-mers with `.check_overlap_unaligned()`, as
#' in `.delim_input()`.
#'
#' @param x The input of [kmer_dist()], already read if it was a file.
#' @param seqs Its ungapped sequences, from `.unaligned_seqs()`.
#' @keywords internal
#' @noRd
.kmer_dist_check <- function(x, seqs, arg = "x", call = rlang::caller_env()) {
  dna <- NULL
  if (inherits(x, "DNAbin")) {
    if (is.matrix(x) || length(unique(lengths(x))) == 1L) dna <- .read_aligned_dna(x, arg = arg)
  } else if (is.character(x) && length(unique(nchar(x))) == 1L) {
    m <- do.call(rbind, strsplit(tolower(x), "", fixed = TRUE))
    rownames(m) <- names(seqs)
    dna <- ape::as.DNAbin(m)
  }
  if (is.null(dna)) .check_overlap_unaligned(seqs, arg = arg, call = call)
  else .check_overlap(dna, arg = arg, call = call)
  invisible(NULL)
}


#' Checked settings of the k-mer and alignment steps
#'
#' @return A list with `k`, `threshold`, `band` and `scores` (in the order
#'   match, mismatch, gap_open, gap_extend).
#' @keywords internal
#' @noRd
.kmer_settings <- function(k = 8, threshold = 0.08, band = 16,
                           scores = c(match = 2, mismatch = -5, gap_open = -12, gap_extend = -2),
                           call = rlang::caller_env()) {
  if (!is.numeric(k) || length(k) != 1L || is.na(k) || k != round(k) || k < 3 || k > 32) {
    cli::cli_abort("{.arg k} must be a whole number between 3 and 32.", call = call)
  }
  if (!is.numeric(threshold) || length(threshold) != 1L || is.na(threshold) || threshold < 0) {
    cli::cli_abort("{.arg threshold} must be a single non-negative number (or {.code Inf}).", call = call)
  }
  if (!is.numeric(band) || length(band) != 1L || is.na(band) || band != round(band) || band < 0) {
    cli::cli_abort("{.arg band} must be a non-negative whole number.", call = call)
  }
  nm <- c("match", "mismatch", "gap_open", "gap_extend")
  if (!is.numeric(scores) || !setequal(names(scores), nm) || anyNA(scores) ||
      any(scores != round(scores))) {
    cli::cli_abort("{.arg scores} must be a named vector of whole numbers: {.val {nm}}.", call = call)
  }
  scores <- scores[nm]
  if (scores[["match"]] <= 0 || any(scores[-1] >= 0)) {
    cli::cli_abort("{.arg scores}: {.field match} must be positive and the others negative.", call = call)
  }
  list(k = as.integer(k), threshold = as.double(threshold), band = as.integer(band), scores = scores)
}

#' Run the k-mer and alignment engine
#'
#' @param seqs Named character vector of ungapped upper-case sequences.
#' @return The list of `kmer_dist_call()` (vectors in `dist` order) plus
#'   `labels` and `lengths` (the sequence lengths).
#' @keywords internal
#' @noRd
.kmer_run <- function(seqs, settings, model = "raw", indels = "ignore", counts = FALSE) {
  res <- .Call(kmer_dist_call, unname(seqs), settings$k, settings$threshold,
               settings$band, as.integer(settings$scores), as.integer(indels == "count"),
               match(model, c("raw", "JC69", "K80", "TN93")) - 1L, as.integer(counts))
  res$labels <- names(seqs)
  res$lengths <- nchar(seqs)
  res
}

#' Square matrix, with the sequence names, from a vector in `dist` order
#' @keywords internal
#' @noRd
.kmer_matrix <- function(v, labels, diag = 0) {
  n <- length(labels)
  m <- matrix(diag, n, n, dimnames = list(labels, labels))
  m[lower.tri(m)] <- v
  m[upper.tri(m)] <- t(m)[upper.tri(m)]
  m
}

#' Report the number of pairs aligned
#' @keywords internal
#' @noRd
.kmer_report <- function(res, settings) {
  n <- length(res$labels)
  n_pairs <- length(res$p)
  n_al <- sum(res$aligned)
  n_none <- sum(!res$aligned & res$p >= 1, na.rm = TRUE)
  cli::cli_inform(c("i" = "{n} sequences, {n_pairs} pair{?s}: {n_al} aligned (k-mer distance <= {settings$threshold}), {n_pairs - n_al} from {settings$k}-mers{if (n_none) paste0(' (', n_none, ' sharing none)') else ''}."))
}

#' Warn about pairs without a distance
#' @keywords internal
#' @noRd
.kmer_warn <- function(res, model) {
  p <- res$p
  if (anyNA(p)) {
    cli::cli_warn("{sum(is.na(p))} pair{?s} could not be compared (no site with a base in both); their distance is {.val NA}.")
  }
  n_sat <- sum(is.nan(res$d) & !is.na(p))
  if (n_sat) {
    cli::cli_warn("{n_sat} pair{?s} {?is/are} too divergent for the {model} correction; their distance is {.val NaN}.")
  }
}


#' Sequences for a distance-based delimitation: aligned, or for kmer_dist()
#'
#' Reads `x` (a FASTA path or a `DNAbin`). If the sequences differ in length
#' (an unaligned FASTA file or `DNAbin` list), or `kmer = TRUE`, returns them
#' ungapped for the k-mer method, with a message when they were found to be
#' unaligned; otherwise the aligned `DNAbin` matrix, as `.read_aligned_dna()`.
#'
#' An alignment is checked with `.check_overlap()`, and unaligned sequences
#' with `.check_overlap_unaligned()`, which place them by their shared
#' k-mers; both stop if two sequences do not overlap.
#'
#' @return A list with `kmer` (logical), either `dna` (aligned matrix) or
#'   `seqs` (named character vector of ungapped upper-case sequences), and
#'   `span` (the sequenced span of each sequence: columns of the
#'   alignment, or approximate positions for unaligned sequences).
#' @keywords internal
#' @noRd
.delim_input <- function(x, kmer = FALSE, arg = "x", call = rlang::caller_env()) {
  if (!is.logical(kmer) || length(kmer) != 1L || is.na(kmer)) {
    cli::cli_abort("{.arg kmer} must be {.code TRUE} or {.code FALSE}.", call = call)
  }
  if (is.character(x) && length(x) == 1L && !is.na(x)) {
    if (!file.exists(x)) cli::cli_abort("File not found: {.file {x}}.", call = call)
    x <- tryCatch(ape::read.FASTA(x, type = "DNA"),
                  error = function(e) cli::cli_abort(c("{.arg {arg}} could not be read as a FASTA file.",
                                                       "x" = "{conditionMessage(e)}"), call = call))
  } else if (!inherits(x, "DNAbin")) {
    cli::cli_abort(c("{.arg {arg}} must be a path to a FASTA file or a {.cls DNAbin} object.",
                     "x" = "You've supplied an input of class {.cls {class(x)}}; distance matrices are not accepted."),
                   call = call)
  }
  unaligned <- !is.matrix(x) && length(unique(lengths(x))) > 1L
  if (unaligned) {
    cli::cli_inform(c("i" = "The sequences of {.arg {arg}} are not aligned (they differ in length).",
                      "i" = "Computing the distances with {.fn kmer_dist} (k-mers and pairwise alignment)."))
    if (is.null(names(x))) names(x) <- paste0("seq", seq_along(x))
    seqs <- .unaligned_seqs(x, arg = arg)
    span <- .check_overlap_unaligned(seqs, arg = arg, call = call)
    return(list(kmer = TRUE, seqs = seqs, span = span))
  }
  # an alignment: every pair of sequences must overlap, with k-mers or not
  dna <- .read_aligned_dna(x, arg = arg)
  span <- .check_overlap(dna, arg = arg, call = call)
  if (kmer) return(list(kmer = TRUE, seqs = .unaligned_seqs(dna, arg = arg), span = span))
  list(kmer = FALSE, dna = dna, span = span)
}

#' k-mer distances for a delimitation method
#'
#' @param kmer_args List of `k`, `threshold`, `band` and `scores` for
#'   [kmer_dist()].
#' @param fill Replace the distances that are not finite (pairs too
#'   divergent for the model, or without comparable sites) by the largest
#'   finite distance, with a message.
#' @return The list of `.kmer_run()` plus `dist`, the square matrix of
#'   distances.
#' @keywords internal
#' @noRd
.delim_kmer <- function(seqs, kmer_args = list(), model = "raw", indels = "ignore",
                        counts = FALSE, fill = TRUE, threshold_min = NULL,
                        call = rlang::caller_env()) {
  if (!is.list(kmer_args) || (length(kmer_args) && (is.null(names(kmer_args)) ||
      !all(names(kmer_args) %in% c("k", "threshold", "band", "scores"))))) {
    cli::cli_abort(c("{.arg kmer_args} must be a named list of arguments of {.fn kmer_dist}.",
                     "i" = "Allowed: {.arg k}, {.arg threshold}, {.arg band}, {.arg scores}."), call = call)
  }
  if (!is.null(threshold_min) && is.null(kmer_args$threshold)) {
    kmer_args$threshold <- max(0.08, threshold_min)
  }
  settings <- do.call(.kmer_settings, c(kmer_args, list(call = call)))
  if (length(seqs) < 2L) cli::cli_abort("At least two sequences are needed.", call = call)
  res <- .kmer_run(seqs, settings, model = model, indels = indels, counts = counts)
  .kmer_report(res, settings)
  d <- res$d
  bad <- !is.finite(d)
  if (fill && any(bad)) {
    top <- if (any(!bad)) max(d[!bad]) else 1
    cli::cli_inform(c("!" = "{sum(bad)} pair{?s} without a finite {model} distance (too divergent, or nothing to compare) {?was/were} given the largest distance, {signif(top, 4)}."))
    d[bad] <- top
  }
  res$dist <- .kmer_matrix(d, res$labels)
  res$settings <- settings
  res
}


#' Ungapped upper-case sequences from the inputs of kmer_dist()
#'
#' @return A named character vector, one sequence per element.
#' @keywords internal
#' @noRd
.unaligned_seqs <- function(x, arg = "x") {
  if (is.character(x) && length(x) == 1L && !is.na(x) && file.exists(x)) {
    x <- tryCatch(ape::read.FASTA(x, type = "DNA"),
                  error = function(e) cli::cli_abort(c("{.arg {arg}} could not be read as a FASTA file.",
                                                       "x" = "{conditionMessage(e)}"), call = NULL))
  }
  if (inherits(x, "DNAbin")) {
    ch <- as.character(if (is.matrix(x)) as.list(x) else x)
    if (!is.list(ch)) ch <- list(ch)
    seqs <- vapply(ch, function(s) paste(s, collapse = ""), character(1))
    names(seqs) <- names(ch)
  } else if (is.character(x)) {
    seqs <- x
  } else {
    cli::cli_abort("{.arg {arg}} must be a {.cls DNAbin} object, a path to a FASTA file or a named character vector, not {.cls {class(x)}}.",
                   call = NULL)
  }
  if (is.null(names(seqs)) || anyNA(names(seqs)) || any(names(seqs) == "")) {
    cli::cli_abort("The sequences of {.arg {arg}} must be named.", call = NULL)
  }
  if (anyDuplicated(names(seqs))) {
    cli::cli_abort(c("Sequence names must be unique.",
                     "x" = "Duplicated: {.val {unique(names(seqs)[duplicated(names(seqs))])}}"), call = NULL)
  }
  seqs <- toupper(gsub("[-.]", "", seqs))
  if (anyNA(seqs) || any(grepl("[^ACGTURYSWKMBDHVN?]", seqs))) {
    cli::cli_abort("{.arg {arg}} holds characters that are not IUPAC nucleotide codes.", call = NULL)
  }
  seqs
}
