#' Turns Local Minima Results into a Tibble
#'
#' @description
#' `locmin_tbl()` processes output from [tclust][spider::tclust] into an object of 
#' class [tbl_df][tibble::tbl_df].
#'
#' @param distobj A distance object (usually from [dist.dna][ape::dist.dna]).
#' @param threshold Distance cutoff for clustering: `NULL` (default), the
#' first local minimum of `distobj`, found by
#' [localMinima][spider::localMinima] and reported in a message, as in [locmin_ci()]; or a number, a fixed cutoff. Up to
#' 0.4.3.9042 the default was 0.01.
#' @param haps Optional. A vector of haplotypes to keep into the [tbl_df][tibble::tbl_df].
#' @param delimname Character. String to rename the delimitation method in the table. Default to 'locmin'.
#'
#' @details
#' `spider` package uses [localMinima][spider::localMinima] to
#' determine possible thresholds for any distance matrix and [tclust][spider::tclust]
#' to cluster samples within a given `threshold` into species partitions.
#' `locmin_tbl()` turns these inputs into a tibble which matches
#' the output from [gmyc_tbl] and [bgmyc_tbl]. It forms the groups of
#' [tclust][spider::tclust] (single linkage of the pairs closer than
#' `threshold`), numbered and ordered as `tclust()` gives them, with a
#' faster union-find of its own, so [locmin_ci()] can delimit many
#' bootstrap alignments.
#'
#' **Distances.** `locmin_tbl()` clusters the distances it is given and
#' cannot check the sequences behind them. If `distobj` has pairs without a
#' distance (`NA` or `NaN`), usually sequences that do not overlap in the
#' alignment, it stops, listing the groups of sequences without a distance
#' between them: one group of each such pair must be removed from the
#' alignment. [localMinima][spider::localMinima] fails on such a matrix
#' too ("'x' contains missing values").
#'
#' [kmer_dist()] checks that every two sequences overlap before computing
#' any distance, so none of its distances comes from sequences that do not
#' overlap. Distances computed elsewhere, such as with
#' [dist.dna][ape::dist.dna], are not checked. A matrix whose distances are
#' all finite can still give a wrong threshold and wrong clusters, without
#' any message:
#' \itemize{
#'   \item two sequences that overlap by only a few sites get a distance
#'     from those sites alone, with [kmer_dist()] too (two COI fragments
#'     sharing 10 sites of `geophagus` got 0.1 from
#'     [dist.dna][ape::dist.dna], for sequences 0.063 apart over their
#'     whole length);
#'   \item with `pairwise.deletion = FALSE`, the default of
#'     [dist.dna][ape::dist.dna], only the sites without a gap or N in any
#'     sequence are used: 345 of the 690 of `geophagus`, which moves its
#'     first local minimum from 0.0068 to 0.0098;
#'   \item undefined distances replaced by a number (for example
#'     `d[is.na(d)] <- 0`) are not detected.
#' }
#' With an alignment, use `pairwise.deletion = TRUE`, or compute the
#' distances with [kmer_dist()]; with either, check that the sequences
#' overlap over enough sites.
#'
#' @return
#' An object of class [tbl_df][tibble::tbl_df].
#'
#' @author
#' Samuel Brown.
#' 
#' @source
#' Brown S.D.J., Collins R.A., Boyer S., Lefort M.-C., Malumbres-Olarte J., Vink C.J., 
#' Cruickshank, R.H. 2012. Spider: An R package for the analysis of species identity 
#' and evolution, with particular reference to DNA barcoding. 
#' Molecular Ecology Resources, 12: 562-565.
#'
#' @examples
#' # create a distance matrix
#' mat <- ape::dist.dna(geophagus, model = "raw", pairwise.deletion = TRUE)
#' 
#' # run Local Minima
#' locmin_res <- spider::localMinima(mat)
#' 
#' # create a tibble
#' locmin_df <- locmin_tbl(mat, 
#'                         threshold = locmin_res$localMinima[1], 
#'                         haps = ape::as.phylo(geophagus_beast)$tip.label)
#'
#' # check
#' locmin_df 
#'
#' @export
locmin_tbl <- function(distobj, threshold = NULL, haps = NULL, delimname = "locmin"){
  
  dname <- rlang::sym(delimname)
  
  if(methods::is(distobj, "dist")){
    
    .check_dist_defined(distobj)
    if (is.null(threshold)) {
      threshold <- .first_local_min(distobj)
      if (is.na(threshold)) {
        cli::cli_abort("The distances of {.arg distobj} have no local minimum: give {.arg threshold} as a number.")
      }
      cli::cli_inform("Using the first local minimum of {.arg distobj}, {.val {signif(threshold, 4)}}, as {.arg threshold}.")
    } else if (!is.numeric(threshold) || length(threshold) != 1L || is.na(threshold) || threshold < 0) {
      cli::cli_abort(c("{.arg threshold} must be one non-negative number, or {.code NULL} for the first local minimum.",
                       "x" = "You've supplied {.val {threshold}}."))
    }
    labs <- labels(distobj)
    # single linkage at distances below the threshold: the groups of
    # spider::tclust(), in the same order, by union-find (much faster)
    g <- .single_linkage(distobj, threshold, strict = TRUE)
    ord <- order(g, seq_along(g))
    locmin_df <- tibble::tibble(labels = labs[ord],
                                !!dname := g[ord])
  } else {
    
    cli::cli_abort(c("Input data must have class {.cls dist}.",
                     "i" = "You've supplied an input of class {.cls {class(distobj)}}."))
  }
  
  if(!is.null(haps)){
    
    locmin_df <- locmin_df |>
      dplyr::filter(.data$labels %in% haps)
    
  }
  
  return(locmin_df)
}


#' First local minimum of a distance matrix
#'
#' @param d A `dist` object without undefined distances.
#' @return The first local minimum of `spider::localMinima()`, or `NA` if
#'   there is none.
#' @keywords internal
#' @noRd
.first_local_min <- function(d) {
  # quietly(): localMinima() prints its result
  res <- purrr::quietly(spider::localMinima)(d)$result$localMinima
  if (length(res)) res[[1]] else NA_real_
}
