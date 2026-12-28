# asap.R
# R wrapper for the original ASAP algorithm (Puillandre, Brouillet & Achaz 2021)
# Default parameters mirror those of asap.c main():
#   slope_weight     = 0.1   (line 688, orig: pond_pente)
#   score_weight     = 0.5   (line 689, orig: pond_score)
#   replicates       = 1000  (line 690)
#   pvalue_threshold = 0.001 (line 691, orig: seuil_pvalue)
#   len_seq      = 600   (line 694, overridden if DNAbin is provided)
#   modelo       = Simple_Dist (index 3 in meth[], line 645)


# =============================================================================
# Simple_Dist -- faithful to distancesimple() in oldfns.c
# d(a,b) = v / (L - ncor)   [no Laplace correction, as in the original]
# Executed in C++ via .Call() for performance equivalent to the original
# =============================================================================

#' @keywords internal
.dist_simple <- function(dnabin) {
  mat_char <- toupper(as.character(as.matrix(dnabin)))
  taxa     <- rownames(mat_char)
  nseq     <- nrow(mat_char)
  L        <- ncol(mat_char)

  # Flat vector of ASCII codes (row-major: sequence a × position i)
  seq_ints <- utf8ToInt(
    paste(apply(mat_char, 1L, paste, collapse = ""), collapse = "")
  )

  # Call C: returns npairs = nseq*(nseq-1)/2 distances
  dist_vec <- .Call(asap_dist_call,
                    as.integer(seq_ints),
                    as.integer(nseq),
                    as.integer(L))

  # Rebuild symmetric matrix (order a>b, a*(a-1)/2+b zero-based)
  d_mat <- matrix(0.0, nseq, nseq, dimnames = list(taxa, taxa))
  k <- 1L
  for (a in seq_len(nseq)) {
    for (b in seq_len(a - 1L)) {
      d_mat[a, b] <- d_mat[b, a] <- dist_vec[k]
      k <- k + 1L
    }
  }
  d_mat
}


# =============================================================================
# .asap_check_overlap -- reject sequence pairs with no shared informative site
# Mirrors abgd's check_compat() guard: a pair that shares no non-gap/non-N
# site has an undefined distance under every model (the "simple" C path
# falls back to 1.0 to avoid crashing; ape::dist.dna() returns NaN, which
# would otherwise be silently zeroed out below as if the pair were
# identical). Caught here, up front, with a clear error instead.
# =============================================================================

#' @keywords internal
.asap_check_overlap <- function(x) {
  mat   <- toupper(as.character(as.matrix(x)))
  nseq  <- nrow(mat)
  taxa  <- rownames(mat)
  if (is.null(taxa)) taxa <- paste0("seq", seq_len(nseq))
  valid <- matrix(!(mat %in% c("-", "N", "+")), nrow = nseq)

  bad <- character(0)
  for (i in seq_len(nseq - 1L)) {
    for (j in seq.int(i + 1L, nseq)) {
      if (!any(valid[i, ] & valid[j, ]))
        bad <- c(bad, paste0(taxa[i], " and ", taxa[j]))
    }
  }

  if (length(bad) > 0)
    cli::cli_abort(c(
      "ASAP: {length(bad)} sequence pair{?s} share{?s/} no site without a gap or N, so {?its/their} distance can't be computed:",
      "x" = "{.val {bad}}",
      "i" = "Check your alignment for sparse or disjoint regions."
    ), call = NULL)

  invisible(TRUE)
}


# =============================================================================
# Converts symmetric matrix to lower-triangular vector
# order: a=1..n, b=0..(a-1) -> a*(a-1)/2 + b  (zero-based, same as C)
# =============================================================================

#' @keywords internal
.mat_to_lower_vec <- function(mat) {
  n   <- nrow(mat)
  vec <- numeric(n * (n - 1L) / 2L)
  k   <- 1L
  for (a in seq_len(n)) {
    for (b in seq_len(a - 1L)) {
      vec[k] <- mat[a, b]
      k <- k + 1L
    }
  }
  vec
}


# =============================================================================
# .read_aligned_dna -- shared input validation for asap() and abgd()
# Accepts a path to an aligned FASTA file or an ape::DNAbin matrix.
# Distance matrices are deliberately rejected.
# =============================================================================

#' @keywords internal
.read_aligned_dna <- function(x, arg = "x") {
  if (!requireNamespace("ape", quietly = TRUE))
    cli::cli_abort("Package {.pkg ape} is required.", call = NULL)

  if (is.character(x) && length(x) == 1L && !is.na(x)) {
    if (!file.exists(x))
      cli::cli_abort("File not found: {.file {x}}.", call = NULL)
    x <- tryCatch(
      ape::read.dna(x, format = "fasta"),
      error = function(e)
        cli::cli_abort(c("{.arg {arg}} could not be read as a FASTA file.",
                         "x" = "{conditionMessage(e)}"), call = NULL)
    )
  } else if (!inherits(x, "DNAbin")) {
    cli::cli_abort(c("{.arg {arg}} must be a path to an aligned FASTA file or a {.cls DNAbin} object.",
                     "x" = "You've supplied an input of class {.cls {class(x)}}; distance matrices are not accepted."),
                   call = NULL)
  }

  if (!is.matrix(x)) {
    # DNAbin objects can be stored in list form (e.g. from ape::read.FASTA())
    # even when every sequence has the same length -- list-vs-matrix is a
    # storage detail, not an alignment property. as.matrix.DNAbin() itself
    # errors iff the sequences actually differ in length, which is the real
    # "not aligned" condition.
    x <- tryCatch(
      as.matrix(x),
      error = function(e)
        cli::cli_abort("Sequences in {.arg {arg}} are not aligned (they differ in length).",
                       call = NULL)
    )
  }
  if (is.null(rownames(x)))
    rownames(x) <- paste0("seq", seq_len(nrow(x)))
  x
}


# =============================================================================
# asap() -- main function
# =============================================================================

#' ASAP -- Assemble Species by Automatic Partitions
#'
#' Delimits species from aligned sequences using the
#' algorithm of Puillandre, Brouillet & Achaz (2021). The computation is done
#' by a C++ port of the original C code (asap_core.c, asap_common.c) that
#' reproduces its results exactly; only the Python/graphical dependencies are
#' replaced.
#'
#' @param x Path to a FASTA file, or a \code{DNAbin} (ape) object. Distance
#'   matrices are not accepted; distances are calculated internally from the
#'   sequences. Unaligned sequences (a FASTA file or \code{DNAbin} list
#'   whose sequences differ in length) are accepted: a message says so and
#'   the distances are computed with [kmer_dist()] (see \code{kmer}).
#' @param model Distance model.
#'   \code{"simple"} (default) uses Simple_Dist, identical to the ASAP
#'   original default. Any model from \code{ape::dist.dna()} is also accepted.
#' @param len_seq Sequence length for the coalescent simulations. Inferred
#'   from the alignment length when \code{NULL} (default).
#' @param replicates Coalescent replicates. Default: \code{1000}.
#' @param pvalue_threshold P-value threshold. Default: \code{0.001}.
#' @param slope_weight Slope window weight. Default: \code{0.1}.
#' @param score_weight Weight of the p-value rank in the ASAP-score. Default: \code{0.5}.
#' @param pairwise.deletion Passed to \code{ape::dist.dna()}. Default: \code{TRUE}.
#' @param kmer Logical. Compute the distances with [kmer_dist()] (k-mers and
#'   pairwise alignment of the ungapped sequences) even when \code{x} is
#'   aligned. Default \code{FALSE}: an alignment is used as it is, as
#'   before. Unaligned sequences always use [kmer_dist()]. Sequences of the
#'   same length are taken as aligned, so set \code{kmer = TRUE} for
#'   unaligned sequences that happen to have the same length (such as
#'   trimmed amplicons). With the k-mer distances, \code{model} can be
#'   \code{"simple"} (the uncorrected p-distance, as ASAP's), \code{"raw"},
#'   \code{"JC69"}, \code{"K80"} or \code{"TN93"}; \code{len_seq} defaults to
#'   the length of the longest sequence; and a pair too divergent for the
#'   model, or without comparable sites, gets the largest distance, with a
#'   message.
#' @param kmer_args A named list of arguments for [kmer_dist()]: \code{k},
#'   \code{threshold}, \code{band} and \code{scores}. Default: its defaults.
#'
#' @return A list of class \code{"asap"} with:
#' \describe{
#'   \item{\code{partitions}}{data.frame sorted by ascending ASAP-score.}
#'   \item{\code{best}}{List with the best partition (rank 1).}
#'   \item{\code{dist_matrix}}{Distance matrix used.}
#'   \item{\code{taxa}}{Sequence names.}
#'   \item{\code{kmer}}{\code{TRUE} if the distances were computed with
#'     [kmer_dist()].}
#' }
#'
#' @author 
#' Pedro S. Bittencourt, Tomas Hrbek
#' 
#' @section AI Disclaimer: 
#' 
#' This function was written with assistance of AI coding agent (Claude Code Opus 5.5).
#' Correctness was validated by comparing against original software, on a suite 
#' of real sequence datasets, and manual code review. All validation and output
#' verification was made by the authors.
#' 
#' @section Source Code:
#' N. Puillandre,  A. Lambert,  S. Brouillet,  G. Achaz (ASAP C engine)
#'
#' @references
#' Puillandre N, Brouillet S, Achaz G (2021). ASAP: assemble species by
#' automatic partitions. \emph{Molecular Ecology Resources}, 21(2),
#' 609-620. \doi{10.1111/1755-0998.13281}
#'
#' @examples
#' \dontrun{
#' # an aligned FASTA file
#' fas <- system.file("extdata", "geophagus_ali.fasta", package = "delimtools")
#' res <- asap(fas)
#' print(res)
#' best_partition(res)$n_groups   # number of groups of the best partition
#'
#' # the same alignment as a DNAbin object
#' seqs <- ape::read.FASTA(fas)
#' res <- asap(seqs)
#' asap_tbl(res)
#'
#' # unaligned sequences, as a DNAbin object: the distances are computed
#' # with kmer_dist()
#' unali <- system.file("extdata", "geophagus.fasta", package = "delimtools")
#' seqs_unali <- ape::read.FASTA(unali)
#' res_unali <- asap(seqs_unali)
#' asap_tbl(res_unali)
#' # the unaligned FASTA file is also accepted: asap(unali); and
#' # asap(seqs, kmer = TRUE) uses kmer_dist() on the alignment
#' }
#'
#' @export
asap <- function(x,
                 model             = "simple",
                 len_seq           = NULL,
                 replicates        = 1000L,
                 pvalue_threshold  = 0.001,
                 slope_weight      = 0.1,
                 score_weight      = 0.5,
                 pairwise.deletion = TRUE,
                 kmer              = FALSE,
                 kmer_args         = list()) {

  # --- 1. Read/validate sequences and compute distance matrix ---
  input <- .delim_input(x, kmer)
  if (input$kmer) {
    km_model <- if (model %in% c("simple", "raw")) "raw" else model
    if (!km_model %in% c("raw", "JC69", "K80", "TN93"))
      cli::cli_abort(c("{.arg model} {.val {model}} is not available with the k-mer distances.",
                       "i" = "Use {.val simple}, {.val raw}, {.val JC69}, {.val K80} or {.val TN93}."))
    if (is.null(len_seq)) len_seq <- max(nchar(input$seqs))
    mat <- .delim_kmer(input$seqs, kmer_args, model = km_model)$dist
  } else {
    x <- input$dna
    .asap_check_overlap(x)
    if (is.null(len_seq)) len_seq <- ncol(x)
    if (model == "simple") {
      mat <- .dist_simple(x)
    } else {
      mat <- as.matrix(
        ape::dist.dna(x, model = model, pairwise.deletion = pairwise.deletion)
      )
    }
  }

  mat[!is.finite(mat)] <- 0
  n <- nrow(mat)
  if (n < 3L) cli::cli_abort("ASAP requires at least 3 sequences.")

  taxa <- rownames(mat)
  if (is.null(taxa)) taxa <- paste0("seq", seq_len(n))

  if (is.null(len_seq) || len_seq <= 0L) len_seq <- 600L

  # --- 2. Lower-triangular vector ---
  dist_vec <- .mat_to_lower_vec(mat)

  # --- 3. Call the ASAP engine (C++ port of the original C core) ---
  raw <- .Call(asap_run_call,
               as.double(dist_vec),
               as.integer(n),
               as.integer(len_seq),
               as.integer(replicates),
               as.double(pvalue_threshold),
               as.double(slope_weight),
               as.double(score_weight))

  if (is.null(raw) || length(raw[[1L]]) == 0L) {
    cli::cli_warn("ASAP found no partitions.")
    return(structure(
      list(partitions = data.frame(), best = NULL,
           dist_matrix = mat, taxa = taxa, kmer = input$kmer),
      class = "asap"
    ))
  }

  # --- 4. Build data.frame (already sorted by rank_general in C) ---
  parts <- data.frame(
    rank       = as.integer(raw$rank),
    nbgroups   = as.integer(raw$nbgroups),
    nbspecRec  = as.integer(raw$nbspecRec),
    dist       = raw$dist,
    d_jump     = raw$d_jump,
    proba      = raw$proba,
    intra      = raw$intra,
    inter      = raw$inter,
    slope      = raw$slope,
    asap_score = raw$asap_score,
    stringsAsFactors = FALSE
  )

  # --- 5. Best partition (rank 1) ---
  best <- .build_best(parts, mat, taxa)

  structure(
    list(partitions  = parts,
         best        = best,
         dist_matrix = mat,
         taxa        = taxa,
         kmer        = input$kmer),
    class = "asap"
  )
}


# =============================================================================
# .build_best
# =============================================================================

#' @keywords internal
.build_best <- function(parts, mat, taxa) {
  if (nrow(parts) == 0L) return(NULL)
  row <- parts[1L, ]
  partition <- .build_partition(mat, row$d_jump)
  names(partition) <- taxa
  list(
    n_groups   = row$nbgroups,
    asap_score = row$asap_score,
    proba      = row$proba,
    dist       = row$dist,
    d_jump     = row$d_jump,
    intra      = row$intra,
    inter      = row$inter,
    slope      = row$slope,
    partition  = partition
  )
}


# =============================================================================
# .build_partition -- Union-Find with threshold = d_jump
# =============================================================================

#' @keywords internal
.build_partition <- function(mat, threshold) {
  n      <- nrow(mat)
  parent <- seq_len(n)

  find <- function(x) {
    while (parent[x] != x) {
      parent[x] <<- parent[parent[x]]
      x <- parent[x]
    }
    x
  }

  for (i in seq_len(n)) {
    for (j in seq_len(i - 1L)) {
      if (mat[i, j] < threshold) {
        ri <- find(i); rj <- find(j)
        if (ri != rj) parent[ri] <- rj
      }
    }
  }

  roots   <- vapply(seq_len(n), find, integer(1L))
  uid     <- unique(roots)
  mapping <- setNames(seq_along(uid), uid)
  unname(mapping[as.character(roots)])
}


# =============================================================================
# S3 methods
# =============================================================================

#' @export
print.asap <- function(x, n_best = 10L, ...) {
  cli::cat_line("=== ASAP -- Assemble Species by Automatic Partitions ===")
  cli::cat_line()
  cli::cat_line(sprintf("Sequences  : %d", nrow(x$dist_matrix)))
  cli::cat_line(sprintf("Partitions : %d (showing top %d by ASAP-score)",
                        nrow(x$partitions), min(n_best, nrow(x$partitions))))
  cli::cat_line()

  if (nrow(x$partitions) == 0L) {
    cli::cat_line("No partitions found.")
    return(invisible(x))
  }

  cli::cat_line(sprintf("%-5s  %-8s  %-11s  %-10s  %-10s  %-10s  %s",
                        "Rank", "Groups", "Dist.", "p-value",
                        "pi_intra", "pi_inter", "ASAP-score"))
  cli::cat_line(strrep("-", 74))

  nb <- min(nrow(x$partitions), as.integer(n_best))
  for (k in seq_len(nb)) {
    r  <- x$partitions[k, ]
    mk <- if (k == 1L) " *" else ""
    cli::cat_line(sprintf("%-5d  %-8d  %-11.6f  %-10.4e  %-10.6f  %-10.6f  %.1f%s",
                          r$rank, r$nbgroups, r$dist, r$proba,
                          r$intra, r$inter, r$asap_score, mk))
  }

  cli::cat_line()
  cli::cat_line("* = best partition (lowest ASAP-score)")
  if (!is.null(x$best)) {
    cli::cat_line()
    cli::cat_line(sprintf("Best: %d groups  |  ASAP-score = %.1f  |  p = %.4e",
                          x$best$n_groups, x$best$asap_score, x$best$proba))
  }
  invisible(x)
}

#' @export
summary.asap <- function(object, ...) print(object, ...)


# =============================================================================
# best_partition
# =============================================================================

#' @rdname best_partition
#' @param rank Integer. Rank of the partition to return (1 = best ASAP score).
#'   If \code{NULL} (default), returns rank 1.
#' @export
best_partition.asap <- function(x, rank = NULL, ...) {
  if (!inherits(x, "asap"))
    cli::cli_abort(c("Input data must have class {.cls asap}.",
                     "i" = "You can create an {.cls asap} object by running {.fn asap}."))

  parts <- x$partitions
  if (is.null(parts) || nrow(parts) == 0L) cli::cli_abort("No partitions available.")

  if (!is.null(rank)) {
    rank <- as.integer(rank)
    if (rank < 1L || rank > nrow(parts))
      cli::cli_abort("{.arg rank} must be between 1 and {nrow(parts)}.")
    row <- parts[rank, ]
  } else {
    row <- parts[1L, ]
  }

  partition <- .build_partition(x$dist_matrix, row$d_jump)
  names(partition) <- x$taxa

  list(
    n_groups   = row$nbgroups,
    asap_score = row$asap_score,
    proba      = row$proba,
    dist       = row$dist,
    d_jump     = row$d_jump,
    intra      = row$intra,
    inter      = row$inter,
    slope      = row$slope,
    partition  = partition
  )
}
