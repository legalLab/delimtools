#' Unite Haplotype Summaries with Species Delimitation Outputs
#' 
#' @description
#' `unite_haps()` returns a single [tbl_df][tibble::tbl_df] combining all
#' results from [hap_tbl] or [collapse_others] with results from [delim_join]
#' or [delim_consensus].
#'
#' `hap_unite()` is the original name of the same function, soon to be
#' deprecated.
#' 
#' @param hap_tbl output from [hap_tbl] or [collapse_others]. 
#' @param delim output from [delim_join] or [delim_consensus].
#' 
#' @details
#' Many functions in this package relies on the usage of unique haplotypes due to 
#' known issues when using identical or duplicated sequences for species delimitation analysis. 
#' Thus, these outputs will very often refer only to unique haplotypes within a given dataset, 
#' which can be determined by using functions like [collapse_haps_aligned] or [collapse_haps]. Assuming that a 
#' duplicated or identical sequence should share the same properties as the first 
#' sequence of the group has, `unite_haps()` combines the output of [hap_tbl] 
#' with the output of [delim_join]. Alternativelly, one may use [collapse_others] and
#' [delim_consensus] as well. This output may be used for downstream analysis or 
#' to determine in which cluster a given sequence belongs.
#' 
#' @return
#' an object of class [tbl_df][tibble::tbl_df].
#' 
#' @author
#' Pedro S. Bittencourt
#' 
#' @examples
#' 
#' # get haplotype table
#' hap_tbl <- hap_tbl(geophagus)
#' 
#' # unite
#' unite_haps(hap_tbl, geophagus_delims)
#' 
#' @export
unite_haps <- function(hap_tbl, delim){
  
  delim <- delim |>
    dplyr::mutate(status= "haplotype")
  
  collapsed_df <- .hap_long(hap_tbl) |>
    dplyr::filter(.data$status == "collapsed") |>
    dplyr::select(tidyselect::all_of(c("labels", collapsed = "sequence"))) |>
    dplyr::left_join(delim, by= "labels") |>
    dplyr::select(-labels) |>
    dplyr::rename(labels= "collapsed") |>
    dplyr::mutate(status= "collapsed")
  
  all_haps <- dplyr::left_join(hap_tbl, delim, by= "labels") |>
    dplyr::bind_rows(collapsed_df)
  
  return(all_haps)
}

#' @rdname unite_haps
#' @export
hap_unite <- function(hap_tbl, delim) {
  unite_haps(hap_tbl, delim)
}
