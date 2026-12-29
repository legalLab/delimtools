# tcs.R -- statistical parsimony networks (TCS; Templeton et al. 1992,
# Clement et al. 2000) as a species delimitation method.
#
# Only the partition into networks is computed: two sequences are in the
# same network when a chain of sequences, each differing from the next at no
# more than the connection limit, links them. The networks themselves
# (intermediate haplotypes, loops) are not reconstructed; they do not change
# the partition.


#' Statistical Parsimony Networks (TCS) Delimitation
#'
#' @description
#' `tcs()` delimits species as the separate statistical parsimony networks
#' of Templeton et al. (1992), as computed by TCS (Clement et al. 2000):
#' sequences are joined when they differ at no more sites than the 95 percent
#' connection limit, and every group of sequences joined this way, directly
#' or through other sequences, is one network.
#'
#' @param x Path to a FASTA file, or a `DNAbin` object: aligned, or
#'   unaligned (see `kmer`).
#' @param prob Probability of parsimony defining the connection limit, in
#'   \[0.01, 0.99\]. Default: `0.95`.
#' @param gaps How gaps are counted: `"missing"` (default) ignores sites
#'   where either sequence has a gap; `"fifth"` counts a gap against a base
#'   as one difference. With `"fifth"`, gaps at the start and end of each
#'   sequence (unsequenced ends) are still treated as missing.
#' @param conlimit Optional. A connection limit (number of differences) to
#'   use instead of the one computed from `prob`.
#' @param seqlength Number of sites used to compute the connection limit.
#'   Default: the alignment length, as in `haplotypes::parsimnet()` (with
#'   the k-mer distances, the length of the longest sequence).
#' @param kmer Logical. Count the differences with [kmer_dist()] (k-mers and
#'   pairwise alignment of the ungapped sequences) even when `x` is aligned.
#'   Default `FALSE`: an alignment is used as it is, as before. Unaligned
#'   sequences (a FASTA file or `DNAbin` list whose sequences differ in
#'   length) always use [kmer_dist()], with a message. Sequences of the same
#'   length are taken as aligned, so set `kmer = TRUE` for unaligned
#'   sequences that happen to have the same length (such as trimmed
#'   amplicons). See Details.
#' @param kmer_args A named list of arguments for [kmer_dist()]: `k`,
#'   `threshold`, `band` and `scores`. Default: its defaults, except that
#'   `threshold` is raised to twice the connection limit over the length of
#'   the shortest sequence when that is larger than 0.08.
#' @param min_overlap Minimum overlap, in sites, of two aligned sequences.
#'   Pairs that overlap by fewer sites give a warning (see Details).
#'   Default: `100`; `0` turns the warning off.
#'
#' @details
#' The number of differences between two sequences is counted at the sites
#' where neither has an N (or a gap, with `gaps = "missing"`). IUPAC
#' ambiguity codes count as a difference only when they share no base with
#' the other sequence, as in [abgd()] with `model = "simple"`.
#'
#' The connection limit is the largest number of differences \eqn{j} for
#' which the probability of parsimony, the product over \eqn{i = 1 \ldots j}
#' of \eqn{1 - E(q \mid i)} of Templeton et al. (1992), is at least `prob`.
#' \eqn{E(q \mid i)} is the posterior mean of the per-site probability of a
#' substitution given \eqn{i} differences among `seqlength` sites. This is
#' the computation of `haplotypes::parsimnet()`; the integrals are taken on
#' a log scale, so that they stay accurate for long alignments.
#'
#' With the k-mer distances, the pairs whose k-mer distance is at most the
#' `threshold` of [kmer_dist()] are aligned, and their differences are
#' counted exactly over the sites where both have A, C, G or T (with
#' `gaps = "fifth"`, plus the gap sites inside the pairwise alignment). The
#' `threshold` is set high enough for every pair within the connection
#' limit to be aligned; for the other pairs, the number of differences is
#' estimated as the k-mer distance times the length of the shorter
#' sequence.
#'
#' Networks are only a partition here: intermediate haplotypes and loops are
#' not reconstructed. Identical sequences need not be collapsed first, as
#' they are always in the same network.
#'
#' Differences from `haplotypes::parsimnet()`:
#' \itemize{
#'   \item it integrates over \[0, 1\] directly and misses the narrow peak of
#'     the likelihood, so its probabilities of parsimony are inaccurate
#'     (posterior means of q off by 1 percent to several-fold). Its connection limits
#'     still agree up to about 700 sites, but differ for some lengths, e.g.
#'     345 sites (8 differences instead of 7) and 1,000 sites or more.
#'   \item with gaps as a fifth state it counts the gaps of unsequenced ends
#'     as differences; `tcs()` treats them as missing.
#'   \item it fails to build the networks of alignments with many gaps,
#'     which `tcs()` does not need to do.
#' }
#' With the same connection limit and gaps as missing, the numbers of
#' differences and the networks are identical.
#'
#' **Overlap.** In an alignment, the 5' and 3' ends of a sequence that hold
#' only `-`, `?` or `N` are missing data (best coded `-`); within the
#' sequence, `-` is a deletion and `?` or `N` an ambiguous base (best coded
#' `N`). Two sequences overlap over the sites between the later start and
#' the earlier end. If any two do not overlap, their number of differences
#' is undefined, and `tcs()` stops, listing the groups of sequences that do
#' not overlap: one group of each such pair must be removed. As TCS counts
#' differences rather than proportions, a short overlap gives few
#' differences and can join sequences of different networks, so pairs that
#' overlap by fewer than `min_overlap` sites give a warning.
#' Unaligned sequences have no common sites, so they are first placed
#' against each other by the offsets of the k-mers (k = 8) that they share,
#' counting a pair only when at least 4 k-mers agree on its offset; a
#' sequence that cannot be placed this way is aligned against the longest
#' sequence. The analysis also stops if a sequence cannot be placed, or is
#' in the opposite orientation to the others (reverse complement); the
#' positions in the report are then approximate.
#'
#' @return An object of class `"tcs"`: a list with
#' \describe{
#'   \item{`partition`}{Integer vector of network numbers, named by sample.}
#'   \item{`n_networks`}{Number of networks.}
#'   \item{`conlimit`}{Connection limit used (number of differences).}
#'   \item{`prob_parsimony`}{Probability of parsimony for 1, 2, ...
#'     `conlimit` differences (empty when `conlimit` is given).}
#'   \item{`prob`, `gaps`, `seqlength`}{The settings used.}
#'   \item{`diff`}{Integer matrix of pairwise numbers of differences.}
#'   \item{`kmer`}{`TRUE` if the differences were counted with
#'     [kmer_dist()].}
#' }
#'
#' @author 
#' Tomas Hrbek
#' 
#' @references
#' Templeton A. R., Crandall K. A., Sing C. F. 1992. A cladistic analysis of
#' phenotypic associations with haplotypes inferred from restriction
#' endonuclease mapping and DNA sequence data. III. Cladogram estimation.
#' \emph{Genetics} 132: 619-633. \doi{10.1093/genetics/132.2.619}
#'
#' Clement M., Posada D., Crandall K. A. 2000. TCS: a computer program to
#' estimate gene genealogies. \emph{Molecular Ecology} 9: 1657-1659.
#' \doi{10.1046/j.1365-294x.2000.01020.x}
#'
#' @seealso [tcs_tbl()], [parsimnet_tbl()].
#'
#' @examples
#' \dontrun{
#' # an aligned FASTA file
#' fas <- system.file("extdata", "geophagus_ali.fasta", package = "delimtools")
#' res <- tcs(fas)
#' res
#'
#' # the same alignment as a DNAbin object
#' seqs <- ape::read.FASTA(fas)
#' res <- tcs(seqs)
#' tcs_tbl(res)
#'
#' # unaligned sequences, as a DNAbin object: the distances are computed
#' # with kmer_dist()
#' unali <- system.file("extdata", "geophagus.fasta", package = "delimtools")
#' seqs_unali <- ape::read.FASTA(unali)
#' res_unali <- tcs(seqs_unali)
#' tcs_tbl(res_unali)
#' # the unaligned FASTA file is also accepted: tcs(unali); and
#' # tcs(seqs, kmer = TRUE) uses kmer_dist() on the alignment
#' }
#'
#' @export
tcs <- function(x, prob = 0.95, gaps = c("missing", "fifth"), conlimit = NULL,
                seqlength = NULL, kmer = FALSE, kmer_args = list(), min_overlap = 100) {
  gaps <- match.arg(gaps)
  if (!is.numeric(min_overlap) || length(min_overlap) != 1L || is.na(min_overlap) || min_overlap < 0)
    cli::cli_abort(c("{.arg min_overlap} must be a single non-negative number.",
                     "x" = "You've supplied {.val {min_overlap}}."))
  if (!is.numeric(prob) || length(prob) != 1L || is.na(prob) || prob < 0.01 || prob > 0.99)
    cli::cli_abort(c("{.arg prob} must be a single number in [0.01, 0.99].",
                     "x" = "You've supplied {.val {prob}}."))
  if (!is.null(conlimit) && !missing(prob))
    cli::cli_warn(c("{.arg prob} is ignored when {.arg conlimit} is given.",
                    "i" = "Using a connection limit of {.val {conlimit}} difference{?s}."))

  input <- .delim_input(x, kmer)
  .warn_short_overlap(input$span, min_overlap)
  if (input$kmer) {
    if (is.null(seqlength)) seqlength <- max(nchar(input$seqs))
  } else {
    dna <- input$dna
    if (gaps == "fifth") dna <- .end_gaps_missing(dna)
    if (is.null(seqlength)) seqlength <- ncol(dna)
  }
  if (!is.numeric(seqlength) || length(seqlength) != 1L || is.na(seqlength) || seqlength < 2)
    cli::cli_abort(c("{.arg seqlength} must be a single number >= 2.",
                     "x" = "You've supplied {.val {seqlength}}."))

  if (is.null(conlimit)) {
    probs <- .tcs_parsimony_probs(seqlength, prob)
    conlim <- length(probs)
  } else {
    if (!is.numeric(conlimit) || length(conlimit) != 1L || is.na(conlimit) || conlimit < 0)
      cli::cli_abort(c("{.arg conlimit} must be a single non-negative number.",
                       "x" = "You've supplied {.val {conlimit}}."))
    probs <- numeric(0)
    conlim <- conlimit
  }

  if (input$kmer) {
    diff <- .tcs_diff_kmer(input$seqs, kmer_args, conlim, gaps)
  } else {
    cnt <- .dna_dist(dna, model = "simple", counts = TRUE)
    diff <- cnt$diff
    if (gaps == "fifth") diff <- diff + cnt$gap_base
  }

  part <- .single_linkage(diff, conlim)
  structure(
    list(partition = part, n_networks = length(unique(part)), conlimit = conlim,
         prob_parsimony = probs, prob = if (is.null(conlimit)) prob else NA_real_,
         gaps = gaps, seqlength = seqlength, diff = diff, kmer = input$kmer),
    class = "tcs"
  )
}


#' @export
print.tcs <- function(x, ...) {
  limit <- if (!is.na(x$prob))
    cli::format_inline("{x$conlimit} differences ({100 * x$prob}% probability of ",
                       "parsimony, {x$seqlength} sites)")
  else
    cli::format_inline("{x$conlimit} differences (given)")
  cli::cat_line(cli::style_bold("Statistical parsimony networks (TCS)"))
  cli::cat_line("  samples:          ", length(x$partition))
  cli::cat_line("  connection limit: ", limit)
  cli::cat_line("  gaps:             ", x$gaps)
  cli::cat_line("  networks:         ", x$n_networks)
  invisible(x)
}


#' Numbers of differences from kmer_dist()
#'
#' Exact for the aligned pairs (plus their internal gap sites with gaps as a
#' fifth state); for the others, the k-mer distance times the length of the
#' shorter sequence, rounded. `threshold` defaults to at least twice the
#' connection limit over the shortest sequence, so that every pair within
#' the limit is aligned.
#' @keywords internal
#' @noRd
.tcs_diff_kmer <- function(seqs, kmer_args, conlim, gaps) {
  lab <- names(seqs)
  if (length(seqs) == 1L) return(matrix(0L, 1L, 1L, dimnames = list(lab, lab)))
  km <- .delim_kmer(seqs, kmer_args, model = "raw",
                    indels = if (gaps == "fifth") "count" else "ignore",
                    counts = TRUE, fill = FALSE,
                    threshold_min = if (is.finite(conlim)) 2 * conlim / min(nchar(seqs)) else Inf,
                    call = rlang::caller_env())
  len <- nchar(seqs)
  n <- length(seqs)
  idx <- which(lower.tri(matrix(0, n, n)), arr.ind = TRUE)
  est <- round(km$p * pmin(len[idx[, 1]], len[idx[, 2]]))
  exact <- km$diff + if (gaps == "fifth") km$gaps else 0L
  v <- ifelse(km$aligned, exact, est)
  d <- .kmer_matrix(as.integer(v), lab, diag = 0L)
  storage.mode(d) <- "integer"
  d
}

#' Probabilities of parsimony up to the connection limit
#'
#' Templeton et al. (1992), with b = 2 and r = 1 as in
#' haplotypes::parsimnet(): P(j) = prod_{i <= j} (1 - E(q | i, m = S - i)),
#' where the posterior of q is proportional to
#'   L(q) = (2q)^(i-1) (1-q)^(2m+1) (1 - q/2) (2 - 3q/2)^(i-1) (1-q)^2.
#' Returns P(1), ..., P(conlimit): the values that are >= prob.
#' @keywords internal
#' @noRd
.tcs_parsimony_probs <- function(seqlength, prob = 0.95) {
  out <- numeric(0)
  cum <- 1
  for (j in seq_len(seqlength - 1)) {
    eq <- .tcs_posterior_q(j, seqlength - j)
    cum <- cum * (1 - eq)
    if (!is.finite(cum) || cum < prob) break
    out <- c(out, cum)
  }
  out
}

#' Posterior mean of q given j differences and m = S - j identical sites
#' @keywords internal
#' @noRd
.tcs_posterior_q <- function(j, m) {
  logL <- function(q) {
    l <- (2 * m + 3) * log1p(-q) + log1p(-q / 2)
    if (j > 1) l <- l + (j - 1) * (log(2 * q) + log(2 - 1.5 * q))
    l
  }
  # logL is concave on (0, 1): find its maximum, then integrate the scaled
  # likelihood only where it is within exp(-60) of the maximum
  eps <- 1e-300
  qmax <- if (j == 1) eps else stats::optimize(logL, c(eps, 1 - 1e-12), maximum = TRUE,
                                               tol = 1e-12)$maximum
  lmax <- logL(qmax)
  f <- function(q) exp(logL(q) - lmax)
  edge <- function(lo, hi) {
    if (logL(hi) - lmax > -60) return(hi)
    stats::uniroot(function(q) logL(q) - lmax + 60, c(lo, hi), tol = 1e-14)$root
  }
  hi <- edge(qmax, 1 - 1e-12)
  lo <- if (j == 1) 0 else if (logL(eps) - lmax > -60) 0 else
    stats::uniroot(function(q) logL(q) - lmax + 60, c(eps, qmax), tol = 1e-14)$root
  num <- stats::integrate(function(q) q * f(q), lo, qmax, rel.tol = 1e-10)$value +
    stats::integrate(function(q) q * f(q), qmax, hi, rel.tol = 1e-10)$value
  den <- stats::integrate(f, lo, qmax, rel.tol = 1e-10)$value +
    stats::integrate(f, qmax, hi, rel.tol = 1e-10)$value
  num / den
}

#' Treat the missing ends of each sequence as missing (N)
#'
#' The ends outside the sequenced span of `.seq_span()` (runs of `-`, `?`
#' or `N`) become `n`, so that gaps there are not counted as deletions.
#' @keywords internal
#' @noRd
.end_gaps_missing <- function(dna) {
  ch <- as.character(dna)
  sp <- .seq_span(dna)
  cols <- col(ch)
  ends <- cols < sp$start | cols > sp$end        # start, end recycled by row
  ends[is.na(ends)] <- TRUE
  ch[ends] <- "n"
  ape::as.DNAbin(ch)
}
