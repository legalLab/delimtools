#' Generating a Morphological Delimitation Table
#'
#' @description
#' `morph_tbl()` returns species partition hypothesis estimated from a prior taxonomic identifications supplied by the user.
#'
#' @param labels Vector of unique sequence ID labels.
#' @param sppVector Vector of corresponding morphological species delimitation groups.
#' @param delimname Character. String to rename the delimitation method in the table. Default to 'morph'.
#' @param dna An object of class [DNAbin][ape::DNAbin] holding the sequences
#' named in `labels` (optional). If given, they are collapsed into haplotypes
#' with [hap_tbl()].
#' @param hap_tbl Output from [hap_tbl()] (optional), used instead of `dna`
#' when the haplotypes have already been computed.
#'
#' @details
#' `morph_tbl()` uses information in a species name vector to label each unique sample with a number corresponding to this name.
#'
#' Species delimitations are usually run on unique haplotypes, and the
#' sequences collapsed into one haplotype may carry different names. With
#' `dna` or `hap_tbl`, `morph_tbl()` collapses the sequences into
#' haplotypes ([hap_tbl()]) and gathers the names of all the sequences
#' of each haplotype, as [collapse_others()] does. The table then has one row
#' per haplotype, with the group of its name; a haplotype whose sequences
#' carry more than one name
#' has an ambiguous name and gets no group (`NA`), which [delim_autoplot()]
#' and [delim_autoplot2()] draw as an "X". A message lists these haplotypes
#' and their names. Groups are numbered as without haplotypes, by the sorted
#' names of all sequences. [join_delim()] keeps the `NA` values rather than
#' dropping the samples.
#'
#' Without `dna` and `hap_tbl`, nothing is collapsed: the table has one row per label, and each has
#' the group of its own name. `morph_tbl()` then cannot know which haplotypes
#' are shared by several species: they get the species of their own label
#' instead of `NA`, and [delim_autoplot()] and [delim_autoplot2()] may not show
#' the species correctly. A warning says so. Give `dna` or `hap_tbl` if the
#' table is to be plotted.
#'
#' @return
#' an object of class [tbl_df][tibble::tbl_df]. Its attribute `morph` holds the
#' name of the column, by which [delim_autoplot()] and [delim_autoplot2()] know
#' the morphological delimitation and leave it out of the consensus.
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
#' # without the sequences: one row per label, with a warning
#' morph_seq <- morph_tbl(
#'   labels = geophagus_info$gbAccession,
#'   sppVector = geophagus_info$scientificName
#' )
#'
#' @export
morph_tbl <- function(labels, sppVector, delimname = "morph",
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

  if (is.null(dna) && is.null(hap_tbl)) {
    cli::cli_warn(c("Neither {.arg dna} nor {.arg hap_tbl} was given: each label gets the species of its own name.",
      "!" = "Haplotypes shared by several species cannot be recognised, so {.fn delim_autoplot} and {.fn delim_autoplot2} may not show the species correctly.",
      "i" = "To plot the table, run {.fn morph_tbl} with {.arg dna} or {.arg hap_tbl}."
    ))
    attr(delim, "morph") <- delimname
    return(delim)
  }

  # collapse the sequences into haplotypes and gather the names of each
  if (is.null(hap_tbl)) {
    if (!inherits(dna, "DNAbin")) {
      cli::cli_abort(c("{.arg dna} must be an object of class {.cls DNAbin}.",
        "i" = "You've supplied an object of class {.cls {class(dna)}}."
      ))
    }
    hap_tbl <- hap_tbl(dna)
  }
  long <- .hap_long(hap_tbl)
  long$name <- data$sppVector[match(long$sequence, data$labels)]

  no_name <- long$sequence[is.na(long$name)]
  if (length(no_name)) {
    cli::cli_warn("{length(no_name)} sequence{?s} of the haplotypes {?is/are} not in {.arg labels} and {?has/have} no name: {.val {utils::head(no_name, 5)}}{if (length(no_name) > 5) ', ...'}.")
  }

  # names of each haplotype, in order of appearance
  hap_names <- lapply(split(long$name, factor(long$labels, levels = unique(long$labels))),
                      function(x) unique(x[!is.na(x)]))
  haps <- tibble::tibble(labels = names(hap_names))
  ambiguous <- lengths(hap_names) > 1L
  group_of <- stats::setNames(delim[[delimname]], data$sppVector)
  group <- vapply(hap_names, function(x) if (length(x) == 1L) group_of[[x]] else NA_integer_, integer(1),
                  USE.NAMES = FALSE)

  if (any(ambiguous)) {
    amb <- paste0(haps$labels[ambiguous], " (", vapply(hap_names[ambiguous], function(x) paste(sort(x), collapse = ", "), ""), ")")
    cli::cli_inform(c("i" = "{sum(ambiguous)} haplotype{?s} with more than one name {?is/are} set to {.val NA}: {amb}."))
  }

  morph_df <- tibble::tibble(labels = haps$labels, !!dname := group)
  # tells the plots which column to leave out of the consensus
  attr(morph_df, "morph") <- delimname
  
  return(morph_df)
}
