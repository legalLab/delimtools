#' Generating a Morphological Delimitation Table
#'
#' @description
#' `morph_tbl()` returns species partition hypothesis estimated from a prior taxonomic identifications supplied by the user.
#'
#' @param labels Vector of unique sequence ID labels.
#' @param sppVector Vector of corresponding morphological species delimitation groups.
#' @param delimname Character. String to rename the delimitation method in the table. Default to 'morph'.
#' @param collapse Logical. Should the sequences be collapsed into haplotypes
#' and haplotypes with more than one name be flagged? Default `TRUE`, which
#' needs `dna` or `hap_tbl`. With `FALSE`, the table has one row per sequence.
#' @param dna An object of class [DNAbin][ape::DNAbin] holding the sequences
#' named in `labels`, collapsed into haplotypes with [haplotype_tbl()] when
#' `collapse = TRUE`.
#' @param hap_tbl Output from [haplotype_tbl()], used instead of `dna` when
#' the haplotypes have already been computed.
#'
#' @details
#' `morph_tbl()` uses information in a species name vector to label each unique sample with a number corresponding to this name.
#'
#' Species delimitations are usually run on unique haplotypes, and the
#' sequences collapsed into one haplotype may carry different names. By
#' default (`collapse = TRUE`), `morph_tbl()` collapses the sequences into
#' haplotypes ([haplotype_tbl()]) and gathers the names of each haplotype
#' ([collapse_others()]). The table then has one row per haplotype, with the
#' group of its name; a haplotype whose sequences carry more than one name
#' has an ambiguous name and gets no group (`NA`), which [delim_autoplot()]
#' and [delim_autoplot2()] draw as an "X". A message lists these haplotypes
#' and their names. Groups are numbered as without haplotypes, by the sorted
#' names of all sequences. [delim_join()] keeps the `NA` values rather than
#' dropping the samples.
#'
#' With `collapse = FALSE`, the table has one row per sequence, as in
#' earlier versions, and `dna` and `hap_tbl` are not used.
#'
#' @return
#' an object of class [tbl_df][tibble::tbl_df].
#'
#' @author
#' Rupert A. Collins
#'
#' @examples
#'
#' # one row per haplotype; haplotypes whose sequences carry different names
#' # are set to NA
#' morph_df <- morph_tbl(
#'   labels = geophagus_info$gbAccession,
#'   sppVector = geophagus_info$scientificName,
#'   dna = geophagus
#' )
#'
#' # check
#' morph_df
#' morph_df[is.na(morph_df$morph), ]
#'
#' # one row per sequence
#' morph_seq <- morph_tbl(
#'   labels = geophagus_info$gbAccession,
#'   sppVector = geophagus_info$scientificName,
#'   collapse = FALSE
#' )
#'
#' @export
morph_tbl <- function(labels, sppVector, delimname = "morph", collapse = TRUE,
                      dna = NULL, hap_tbl = NULL) {
  dname <- rlang::sym(delimname)

  if (missing(labels) | missing(sppVector)) {
    cli::cli_abort("Please provide a vector of sample IDs and/or species identifiers.")
  }

  if (length(labels) != length(sppVector)) {
    cli::cli_abort("{.arg labels} and {.arg sppVector} must have the same length.")
  }

  data <- tibble::tibble(labels = as.character(labels), sppVector = as.character(sppVector))
  delim <- data |>
    dplyr::group_by(sppVector) |>
    dplyr::mutate(!!dname := dplyr::cur_group_id()) |>
    dplyr::ungroup() |>
    dplyr::select(-sppVector)

  if (!is.logical(collapse) || length(collapse) != 1L || is.na(collapse)) {
    cli::cli_abort("{.arg collapse} must be {.code TRUE} or {.code FALSE}.")
  }
  if (!collapse) {
    return(delim)
  }
  if (is.null(dna) && is.null(hap_tbl)) {
    cli::cli_abort(c("{.arg collapse = TRUE} needs the sequences ({.arg dna}) or their haplotypes ({.arg hap_tbl}).",
      "i" = "Give {.arg dna} or {.arg hap_tbl}, or use {.code collapse = FALSE} for one row per sequence."
    ))
  }

  # collapse the sequences into haplotypes and gather the names of each
  if (is.null(hap_tbl)) {
    if (!inherits(dna, "DNAbin")) {
      cli::cli_abort(c("{.arg dna} must be an object of class {.cls DNAbin}.",
        "i" = "You've supplied an object of class {.cls {class(dna)}}."
      ))
    }
    hap_tbl <- haplotype_tbl(dna)
  }
  if (!is.data.frame(hap_tbl) || !all(c("labels", "n_seqs", "collapsed") %in% names(hap_tbl))) {
    cli::cli_abort("{.arg hap_tbl} must be the output of {.fn haplotype_tbl}.")
  }
  haps <- collapse_others(data, hap_tbl[c("labels", "n_seqs", "collapsed")], "labels", "sppVector")

  no_name <- setdiff(c(haps$labels, unlist(strsplit(stats::na.omit(haps$collapsed), ", ", fixed = TRUE))),
                     data$labels)
  if (length(no_name)) {
    cli::cli_warn("{length(no_name)} sequence{?s} of the haplotypes {?is/are} not in {.arg labels} and {?has/have} no name: {.val {utils::head(no_name, 5)}}{if (length(no_name) > 5) ', ...'}.")
  }

  # names of each haplotype (NA: no sequence with a name)
  hap_names <- lapply(strsplit(haps$collapsed_sppVector, ", ", fixed = TRUE), function(x) unique(x[!is.na(x) & x != "NA"]))
  ambiguous <- lengths(hap_names) > 1L
  group_of <- stats::setNames(delim[[delimname]], data$sppVector)
  group <- vapply(hap_names, function(x) if (length(x) == 1L) group_of[[x]] else NA_integer_, integer(1))

  if (any(ambiguous)) {
    amb <- paste0(haps$labels[ambiguous], " (", vapply(hap_names[ambiguous], function(x) paste(sort(x), collapse = ", "), ""), ")")
    cli::cli_inform(c("i" = "{sum(ambiguous)} haplotype{?s} with more than one name {?is/are} set to {.val NA}: {amb}."))
  }

  morph_df <- tibble::tibble(labels = haps$labels, !!dname := group)
  
  return(morph_df)
}
