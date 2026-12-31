#' Join Multiple Species Delimitation Methods Outputs
#'
#' @description
#' `join_delim()` returns a [tbl_df][tibble::tbl_df] of species delimitation
#' outputs whose partitions are consistent across different methods.
#' `delim_join()` is the original name of the same function, soon to be
#' deprecated.
#'
#' @param delim A [list][base::list] or [data.frame][base::data.frame] of multiple
#' species delimitation methods outputs.
#' 
#' @param return Which type of output to be returned if there are missing values 
#' within any of the species partitions used as input for analysis. Default to "df".
#'
#' @details
#' `join_delim()` is a helper function to join multiple lists or columns of species
#' delimitation outputs into a single [tbl_df][tibble::tbl_df] while keeping consistent
#' identifications across multiple methods. Species delimitation outputs are in general a
#' list or data frame of sample labels and its species partitions (Species 1, Species 2, etc.). These
#' partition names may be or not the same across two or more methods. `join_delim()` standardizes
#' partition names across two or more species delimitation outputs while keeping its underlying structure intact.
#'
#' With a list, samples absent from any of the tables are dropped (and
#' logged in `removed`). A sample present in a table with no group (`NA`),
#' such as a haplotype whose sequences carry different names in
#' [morph_tbl()], is kept, with `NA` in that column;
#' [delim_autoplot()] draws it as an "X". With a data frame, rows with
#' missing values are dropped.
#'
#' @return
#' an object of class [tbl_df][tibble::tbl_df].
#'
#' @author
#' Pedro S. Bittencourt, Rupert A. Collins.
#'
#' @examples
#' 
#' \donttest{
#' ## run GMYC
#' gmyc_res <- try( gmyc(ape::as.phylo(geophagus_beast), method = "single") )
#'
#' # create a tibble
#' gmyc_df <- try( gmyc_tbl(gmyc_res) )
#'
#' ## run bGMYC
#' bgmyc_res <- try( bgmyc(ape::as.phylo(geophagus_beast),
#'   mcmc = 11000,
#'   burnin = 1000,
#'   thinning = 100,
#'   t1 = 2,
#'   t2 = ape::Ntip(ape::as.phylo(geophagus_beast)),
#'   start = c(1, 0.5, 50)
#' )
#')
#' # create a tibble
#' bgmyc_df <- try( bgmyc_tbl(bgmyc_res, ppcutoff = 0.05) )
#'
#' ## LocMin
#'
#' # create a distance matrix
#' mat <- try( ape::dist.dna(geophagus, model = "raw", pairwise.deletion = TRUE) )
#'
#' # estimate local minima from `mat`
#' locmin_res <- try( spider::localMinima(mat) )
#'
#' # create a tibble
#' locmin_df <- try( locmin_tbl(mat,
#'   threshold = locmin_res$localMinima[1],
#'   haps = ape::as.phylo(geophagus_beast)$tip.label
#' )
#')
#' # join delimitations
#' all_delims <- try( join_delim(list(gmyc_df, bgmyc_df, locmin_df)) )
#'
#' # check
#' try(all_delims)
#' 
#' }
#'
#' @export
join_delim <- function(delim, return = c("both", "df", "removed")) {
  
  # detect if user explicitly supplied `return`
  return_supplied <- "return" %in% names(match.call())
  
  # specify default behavior if return not specified
  if (!return_supplied) {
    return <- "df"
  } else {
    return <- match.arg(return)
  }
  
  removed_tbl <- tibble::tibble(sample = character(), delimitation = character())
  
  # delim is a list
  list_input <- methods::is(delim, "list") && !is.data.frame(delim)
  # columns made by morph_tbl(), which the plots leave out of the consensus
  morph <- if (list_input) unlist(lapply(delim, attr, "morph")) else attr(delim, "morph")
  if (list_input) {
    # run consistency diagnostics across the raw inputs (dimensions, labels,
    # duplicated labels, missing or non-numeric values). check_delim() now
    # warns rather than aborts, so this is safe to run unconditionally and
    # only surfaces issues - it does not gate the logic below, which relies
    # on the actual post-join NA pattern in `delim_wide` instead.
    if (length(delim) >= 2) {
      delimtools::check_delim(delim)
    }
    
    # convert to wide format
    delim_wide <- delim |>
      purrr::reduce(dplyr::full_join, by = "labels")
    delim_ordr <- colnames(delim_wide)
    
    # samples absent from a table are dropped; a sample present with an NA
    # group (for example, a haplotype with an ambiguous name in morph_tbl())
    # is kept, with NA in that column
    absent <- lapply(delim, function(d) !(delim_wide$labels %in% d$labels))
    if (any(unlist(absent))) {
      # build removal log
      for (k in seq_along(delim)) {
        missing_ids <- delim_wide$labels[absent[[k]]]
        if (length(missing_ids) > 0) {
          for (col in setdiff(colnames(delim[[k]]), "labels")) {
            removed_tbl <- dplyr::bind_rows(removed_tbl, tibble::tibble(sample = missing_ids, delimitation = col))
          }
        }
      }

      # warning
      cli::cli_alert_info("Removing individuals with missing delimitations: {removed_tbl$sample} in {removed_tbl$delimitation}")

      # drop rows absent from any table
      delim <- delim_wide[!Reduce(`|`, absent), , drop = FALSE]
    } else {
      delim <- delim_wide
    }
    kept_na <- colSums(is.na(delim[, -1, drop = FALSE]))
    if (any(kept_na > 0)) {
      cli::cli_alert_info("Keeping samples without a group ({.val NA}): {paste0(names(kept_na)[kept_na > 0], ' (', kept_na[kept_na > 0], ')')}")
    }
  }

  # delim is data.frame
  if (!list_input && methods::is(delim, "data.frame")) {
    delim_ordr <- colnames(delim)
    if (anyNA(delim)) {
      na_mat <- is.na(delim)
      
      # build removal log
      for (col in colnames(delim)[-1]) {
        missing_ids <- delim$labels[is.na(delim[[col]])]
        if (length(missing_ids) > 0) {
          removed_tbl <- dplyr::bind_rows(removed_tbl, tibble::tibble(sample = missing_ids, delimitation = col))
        }
      }
      
      # warning
      cli::cli_alert_info("Removing individuals with missing data: {removed_tbl$sample} in {removed_tbl$delimitation}")
      
      # drop rows with NA
      delim <- delim |>
        tidyr::drop_na()
    }
  }
  
  # one group per method and partition value; groups are taken in the order
  # of "<method><value>" (as in earlier versions), and the method name is
  # kept as it is rather than recovered from that string
  methods <- setdiff(colnames(delim), "labels")
  n <- nrow(delim)
  g_method <- rep(methods, each = n)
  g_value <- unlist(lapply(methods, function(m) as.character(delim[[m]])), use.names = FALSE)
  g_label <- rep(as.character(delim$labels), length(methods))
  g_id <- paste(g_method, g_value, sep = "\r")
  ok <- !is.na(g_value)
  ids <- unique(g_id[ok])
  ids <- ids[order(paste0(g_method, g_value)[match(ids, g_id)], g_method[match(ids, g_id)],
                   method = "radix")]
  members <- split(g_label[ok], factor(g_id[ok], levels = ids))

  # groups with the same samples get the same name, numbered by first appearance
  set_key <- vapply(members, function(x) paste(sort(x), collapse = "\r"), "")
  sp <- paste0("sp", match(set_key, unique(set_key)))

  # rows in order of first appearance in the groups, as in earlier versions
  row_labels <- unique(c(unlist(members, use.names = FALSE), as.character(delim$labels)))
  sp_of <- stats::setNames(sp, ids)
  cols <- lapply(methods, function(m) {
    i <- match(row_labels, as.character(delim$labels))
    unname(sp_of[paste(m, as.character(delim[[m]][i]), sep = "\r")])
  })
  names(cols) <- methods
  delim_df <- tibble::tibble(labels = delim$labels[match(row_labels, as.character(delim$labels))],
                             !!!cols) |>
    dplyr::select(tidyselect::any_of(delim_ordr), tidyselect::everything())
  morph <- intersect(morph, names(delim_df))
  if (length(morph)) attr(delim_df, "morph") <- morph

  # return zeallot compatible using a switch
  switch(return,
         both = list(delim_df = delim_df, removed = removed_tbl),
         df = delim_df,
         removed = removed_tbl)
 
}

#' @rdname join_delim
#' @export
delim_join <- function(delim, return = c("both", "df", "removed")) {
  if (missing(return)) join_delim(delim) else join_delim(delim, return = return)
}
