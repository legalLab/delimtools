# abgd.R -- R interface for the original ABGD by G. Achaz
# All calculations are performed by the C++ port of the original C code
# (src/abgd_core.cpp + src/abgd_io.cpp), which reproduces its results exactly.
# This file organizes inputs/outputs and exposes the API to the user.


# =============================================================================
# MAIN FUNCTION: abgd()
# =============================================================================

#' Automatic Barcode Gap Discovery (ABGD)
#'
#' Delimits species using the original algorithm of Puillandre et al. (2012).
#' All computation (distances, gap detection, partitioning and recursion) is
#' performed by a C++ port of the original C code of G. Achaz via \code{.Call()}.
#'
#' @param x Path to a FASTA file, or a \code{DNAbin} (ape) object. Distance
#'   matrices are not accepted; distances are calculated internally from the
#'   sequences. An aligned \code{DNAbin} object is exported to a temporary
#'   FASTA file and processed by the ABGD engine. Unaligned sequences (a
#'   FASTA file or \code{DNAbin} list whose sequences differ in length) are
#'   accepted: a message says so and the distances are computed with
#'   [kmer_dist()] (see \code{kmer}).
#' @param model Distance model:
#'   \describe{
#'     \item{\code{"simple"}}{p-distance with Laplace correction --
#'       equivalent to \code{-d 3} in the original ABGD.
#'       \strong{Use this to replicate \code{abgd -a -d 3}.}}
#'     \item{\code{"JC69"}}{Jukes-Cantor (original default, \code{-d 1}).}
#'     \item{\code{"K80"}}{Kimura 2-parameter. How it is computed is set by
#'       \code{k80_method}.}
#'     \item{\code{"TN93"}}{Tamura-Nei 1993 (\code{-d 2}), using the base
#'       frequencies of each pair and only the sites where both sequences
#'       have an unambiguous base. This model is broken in the original ABGD
#'       (every distance is \code{NaN}) and was fixed in delimtools 0.4.3.9001,
#'       so its results cannot be compared with the original program.}
#'   }
#' @param kmer Logical. Compute the distances with [kmer_dist()] (k-mers and
#'   pairwise alignment of the ungapped sequences) even when \code{x} is
#'   aligned. Default \code{FALSE}: an alignment is used as it is, as
#'   before. Unaligned sequences always use [kmer_dist()]. Sequences of the
#'   same length are taken as aligned, so set \code{kmer = TRUE} for
#'   unaligned sequences that happen to have the same length (such as
#'   trimmed amplicons). With the k-mer distances, \code{"simple"} is
#'   \eqn{(d + 1) / (s + 1)} for the aligned pairs (d differences over s
#'   sites, as in ABGD) and the k-mer distance for the others; \code{"JC69"},
#'   \code{"K80"} (closed form only) and \code{"TN93"} are those of
#'   [kmer_dist()]; and a pair too divergent for the model gets the largest
#'   distance, with a message, instead of an error.
#' @param kmer_args A named list of arguments for [kmer_dist()]: \code{k},
#'   \code{threshold}, \code{band} and \code{scores}. Default: its defaults,
#'   except that \code{threshold} is at least twice \code{prior_max}, since
#'   ABGD uses the whole distribution of distances up to \code{prior_max}
#'   (with the default 0.1, pairs up to 0.2 apart are aligned).
#' @param prior_min Minimum prior for intraspecific divergence (\code{-p}).
#'   Default: \code{0.001}.
#' @param prior_max Maximum prior for intraspecific divergence (\code{-P}).
#'   Default: \code{0.1}.
#' @param prior_steps Number of steps in \eqn{[p,P]} (\code{-n}).
#'   Default: \code{10}.
#' @param min_slope_increase Minimum slope increase factor (\code{-X}).
#'   Default: \code{1.5}.
#' @param ts_tv Transition/transversion ratio for K80 (\code{-t}), used
#'   only with \code{k80_method = "ml"}. Default: \code{2.0}.
#' @param k80_method How K80 distances are computed (ignored for the other
#'   models):
#'   \describe{
#'     \item{\code{"formula"}}{(default) Kimura's (1980) closed form,
#'       \eqn{d = -\frac{1}{2}\ln(1 - 2P - Q) - \frac{1}{4}\ln(1 - 2Q)}{d =
#'       -1/2 ln(1 - 2P - Q) - 1/4 ln(1 - 2Q)}, where \eqn{P} and \eqn{Q}
#'       are the proportions of transitions and transversions. The
#'       transition/transversion ratio is estimated from each pair, as in
#'       \code{ape::dist.dna(model = "K80")} and MEGA, so \code{ts_tv} is not
#'       used. A pair too divergent for the formula (\eqn{2P + Q \ge 1}{2P + Q
#'       >= 1} or \eqn{Q \ge 1/2}{Q >= 1/2}) gives an error. This option has
#'       no counterpart in the original ABGD.}
#'     \item{\code{"ml"}}{The maximum-likelihood distance with the ratio fixed
#'       at \code{ts_tv}, found by the stepwise search of the original ABGD.
#'       \strong{Use this to replicate \code{abgd -d 0}}; results are
#'       identical to the original program.}
#'   }
#'   Sites where either sequence has a gap are excluded in both cases. The
#'   two methods give distances that typically differ by 1 to 4 percent, which can
#'   change the partitions.
#'
#' @details
#' **Overlap.** In an alignment, the 5' and 3' ends of a sequence that
#' hold only `-`, `?` or `N` are missing data (best coded `-`); within the
#' sequence, `-` is a deletion and `?` or `N` an ambiguous base (best coded
#' `N`). Two sequences overlap over the sites between the later start and
#' the earlier end. If any two do not overlap, their distance is undefined,
#' and `abgd()` stops, listing the groups of sequences that do not
#' overlap, which groups do not overlap which, and the largest set of
#' sequences that all overlap one another: one group of each such pair must
#' be removed.
#' Unaligned sequences have no common sites, so they are first placed
#' against each other by the offsets of the k-mers (k = 8) that they share,
#' counting a pair only when at least 4 k-mers agree on its offset; a
#' sequence that cannot be placed this way is aligned against the longest
#' sequence. The analysis also stops if a sequence cannot be placed, or is
#' in the opposite orientation to the others (reverse complement); the
#' positions in the report are then approximate.
#'
#' @return A named list with the following elements:
#' \describe{
#'   \item{\code{initial}}{A data.frame with one row per prior (initial
#'     partition): \code{prior}, \code{n_groups}, \code{partition}.}
#'   \item{\code{recursive}}{A data.frame with one row per prior (recursive
#'     partition): \code{prior}, \code{n_groups}, \code{partition}.}
#'   \item{\code{dist_matrix}}{Numeric distance matrix (nseq x nseq).}
#'   \item{\code{taxa}}{Character vector of sequence names.}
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
#' N. Puillandre,  A. Lambert,  S. Brouillet,  G. Achaz (ABGD C engine)
#'
#' @references 
#' Puillandre N, Lambert A, Brouillet S, Achaz G (2012). ABGD, Automatic
#' Barcode Gap Discovery for primary species delimitation.
#' \emph{Molecular Ecology}, 21(8), 1864--1877.
#' \doi{10.1111/j.1365-294X.2011.05239.x}
#'
#' @examples
#' \dontrun{
#' # an aligned FASTA file
#' fas <- system.file("extdata", "geophagus_ali.fasta", package = "delimtools")
#' res <- abgd(fas)   # model = "simple" is equivalent to abgd -a -d 3
#' res$initial[, c("prior", "n_groups")]
#' res$recursive[, c("prior", "n_groups")]
#'
#' # the same alignment as a DNAbin object
#' seqs <- ape::read.FASTA(fas)
#' res <- abgd(seqs)
#' abgd_tbl(res)
#'
#' # unaligned sequences, as a DNAbin object: the distances are computed
#' # with kmer_dist()
#' unali <- system.file("extdata", "geophagus.fasta", package = "delimtools")
#' seqs_unali <- ape::read.FASTA(unali)
#' res_unali <- abgd(seqs_unali)
#' abgd_tbl(res_unali)
#' # the unaligned FASTA file is also accepted: abgd(unali); and
#' # abgd(seqs, kmer = TRUE) uses kmer_dist() on the alignment
#' }
#'
#' @export
abgd <- function(x,
                 model              = "simple",
                 prior_min          = 0.001,
                 prior_max          = 0.1,
                 prior_steps        = 10L,
                 min_slope_increase = 1.5,
                 ts_tv              = 2.0,
                 k80_method         = c("formula", "ml"),
                 kmer               = FALSE,
                 kmer_args          = list()) {

  k80_method <- match.arg(k80_method)
  method_int <- switch(model,
    "K80"    = if (k80_method == "ml") 0L else 4L,
    "JC69"   = 1L,
    "TN93"   = 2L,
    "simple" = 3L,
    cli::cli_abort("{.arg model} must be {.val K80}, {.val JC69}, {.val TN93} or {.val simple}.")
  )
  if (model == "K80" && k80_method == "formula" && !missing(ts_tv))
    cli::cli_warn(c("{.arg ts_tv} is ignored when {.code k80_method = \"formula\"}.",
                    "i" = "Use {.code k80_method = \"ml\"} to fix the transition/transversion ratio."))

  # Validate input (FASTA path or DNAbin); the C code reads an aligned
  # FASTA file, or a Phylip distance matrix (the k-mer distances)
  input <- .delim_input(x, kmer)
  if (input$kmer) {
    if (model == "K80" && k80_method == "ml")
      cli::cli_abort(c("{.code k80_method = \"ml\"} is not available with the k-mer distances.",
                       "i" = "Use {.code k80_method = \"formula\"}."))
    # ABGD reads the whole distribution of distances up to prior_max, so
    # the pairs up to twice prior_max apart are aligned by default
    km <- .delim_kmer(input$seqs, kmer_args,
                      model = if (model == "simple") "raw" else model,
                      counts = model == "simple", threshold_min = 2 * prior_max)
    dm <- km$dist
    if (model == "simple") {
      # ABGD's simple distance, (d + 1) / (s + 1), for the aligned pairs
      v <- dm[lower.tri(dm)]
      al <- km$aligned
      v[al] <- (km$diff[al] + 1) / (km$sites[al] + 1)
      dm[lower.tri(dm)] <- v
      dm[upper.tri(dm)] <- t(dm)[upper.tri(dm)]
    }
    file <- tempfile(fileext = ".phy")
    on.exit(unlink(file), add = TRUE)
    # placeholder names: the engine reads a name up to the first space
    ids <- paste0("s", seq_len(nrow(dm)))
    lines <- c(as.character(nrow(dm)),
               paste(ids, apply(dm, 1L, function(r) paste(formatC(r, digits = 12, format = "g"), collapse = " "))))
    writeLines(lines, file)
  } else {
    dna <- input$dna
    # ? is an ambiguous base, which the engine reads only as N
    u <- unclass(dna)
    if (any(u == as.raw(2))) {                       # ape's codes: ? 02, N f0
      u[u == as.raw(2)] <- as.raw(240)
      dna <- structure(u, class = "DNAbin")
    }
    file <- tempfile(fileext = ".fasta")
    ape::write.dna(dna, file, format = "fasta", colsep = "", nbcol = -1)
    on.exit(unlink(file), add = TRUE)
  }

  raw <- .Call(abgd_run_call,
               normalizePath(file),
               as.double(prior_min),
               as.double(prior_max),
               as.integer(prior_steps),
               as.integer(method_int),
               as.double(min_slope_increase),
               as.double(ts_tv))

  taxa   <- if (input$kmer) km$labels[match(raw$names, ids)] else raw$names
  np     <- length(raw$priors)

  # Add sequence names to partitions
  parts_init <- lapply(raw$initial,  function(p) { names(p) <- taxa; p })
  parts_rec  <- lapply(raw$recursive, function(p) { names(p) <- taxa; p })

  df_init <- data.frame(
    prior    = raw$priors,
    n_groups = raw$n_init,
    stringsAsFactors = FALSE
  )
  df_init$partition <- parts_init

  df_rec <- data.frame(
    prior    = raw$priors,
    n_groups = raw$n_rec,
    stringsAsFactors = FALSE
  )
  df_rec$partition <- parts_rec

  # Distance matrix with rownames/colnames
  dm <- raw$dist_matrix
  rownames(dm) <- colnames(dm) <- taxa

  structure(
    list(
      initial     = df_init,
      recursive   = df_rec,
      dist_matrix = dm,
      taxa        = taxa,
      kmer        = input$kmer
    ),
    class = "abgd"
  )
}

#' @export
print.abgd <- function(x, ...) {
  rec  <- x$recursive
  best <- if (any(rec$n_groups > 1L)) best_partition(x) else NULL
  cli::cat_line(cli::style_bold("Automatic Barcode Gap Discovery (ABGD)"))
  cli::cat_line("  samples:        ", length(x$taxa))
  cli::cat_line("  distances:      ", if (isTRUE(x$kmer)) "k-mers (kmer_dist())" else "alignment")
  cli::cat_line("  best partition: ",
                if (is.null(best)) "none with more than 1 group"
                else paste0(best$n_groups, " groups (recursive)"))
  cli::cat_line("  groups at each prior:")
  cli::cat_line(sprintf("    %-10s  %7s  %9s", "prior", "initial", "recursive"))
  # the priors of the best partition
  mark <- if (is.null(best)) rep(FALSE, nrow(rec)) else
    rec$prior >= best$prior_range[[1L]] & rec$prior <= best$prior_range[[2L]]
  for (i in seq_len(nrow(rec)))
    cli::cat_line(sprintf("    %-10s  %7d  %9d%s", format(signif(rec$prior[[i]], 3)),
                          x$initial$n_groups[[i]], rec$n_groups[[i]], if (mark[[i]]) " *" else ""))
  if (!is.null(best)) cli::cat_line("  * = best partition")
  invisible(x)
}

#' @export
summary.abgd <- function(object, ...) print(object, ...)


# =============================================================================
# BEST PARTITION -- S3 generic + abgd method
# =============================================================================

#' Select the Best Partition from a Delimitation Result
#'
#' Generic function to extract the most informative partition from an ABGD or
#' ASAP result object.
#'
#' @param x A delimitation result object (\code{"abgd"} or \code{"asap"}).
#' @param ... Additional arguments passed to methods.
#' @return A named list describing the selected partition. See method
#'   documentation for details.
#'
#' @author
#' Pedro S. Bittencourt
#'
#' @export
best_partition <- function(x, ...) UseMethod("best_partition")

#' @rdname best_partition
#' @param pass Which pass to use: \code{"recursive"} (default) or
#'   \code{"initial"}.
#' @examples
#' \dontrun{
#' fas <- system.file("extdata", "geophagus_ali.fasta", package = "delimtools")
#' best <- best_partition(abgd(fas))
#' best$n_groups
#' best_partition(asap(fas))$n_groups
#' }
#' @export
best_partition.abgd <- function(x, pass = c("recursive", "initial"), ...) {
  pass <- match.arg(pass)
  df   <- if (pass == "recursive") x$recursive else x$initial

  df_inf <- df[df$n_groups > 1L, ]
  if (nrow(df_inf) == 0L)
    cli::cli_abort("No partition with more than 1 group was found.")

  rle_res <- rle(df_inf$n_groups)
  ends    <- cumsum(rle_res$lengths)
  starts  <- ends - rle_res$lengths + 1L

  plateau_df <- data.frame(
    n_groups       = rle_res$values,
    plateau_length = rle_res$lengths,
    prior_min      = df_inf$prior[starts],
    prior_max      = df_inf$prior[ends],
    stringsAsFactors = FALSE
  )
  plateau_df <- plateau_df[order(-plateau_df$plateau_length,
                                  plateau_df$prior_min), ]

  best_run   <- which.max(rle_res$lengths)
  best_start <- starts[best_run]

  list(
    n_groups       = rle_res$values[best_run],
    prior_range    = c(df_inf$prior[starts[best_run]],
                       df_inf$prior[ends[best_run]]),
    plateau_length = rle_res$lengths[best_run],
    partition      = df_inf$partition[[best_start]],
    summary        = plateau_df
  )
}
