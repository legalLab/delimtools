#' Turns GMYC Results Into a Tibble
#'
#' @description
#' `gmyc_tbl()` processes output from [gmyc()][gmyc] into an
#' object of class \code{\link[tibble]{tbl_df}}.
#'
#' @param gmyc_res Output from [gmyc()][gmyc].
#' @param delimname Character. String to rename the delimitation method in the table. Default to 'gmyc'.
#' @param second_peak Logical. If `TRUE`, use the second peak of the likelihood
#'   instead of the best threshold, as `summary(gmyc_res, second_peak = TRUE)`
#'   does; an error if there is no second peak. Default to `FALSE`.
#'
#' @details
#' [gmyc()][gmyc] finds the threshold time with the highest likelihood. `gmyc_tbl()`
#' gives the species at that threshold, each cluster and each remaining single
#' sample, as a tibble which matches the output from [bgmyc_tbl] and [locmin_tbl].
#'
#' @return
#' An object of class [tbl_df][tibble::tbl_df].
#'
#' @author
#' Pedro S. Bittencourt, Tomas Hrbek
#' 
#' @source
#' Pons J., Barraclough T. G., Gomez-Zurita J., Cardoso A., Duran D. P., Hazell S., 
#' Kamoun S., Sumlin W. D., Vogler A. P. 2006. Sequence-based species delimitation for 
#' the DNA taxonomy of undescribed insects. Systematic Biology. 55:595-609.
#' 
#' Monaghan M. T., Wild R., Elliot M., Fujisawa T., Balke M., Inward D. J. G., Lees D. C., Ranaivosolo R.,
#' Eggleton P., Barraclough T. G., Vogler A. P. 2009. Accelerated species inventory 
#' on Madagascar using coalescent-based models of species delineation. 
#' Systematic Biology. 58:298-311.
#' 
#' Fujisawa T., Barraclough T. G. 2013. Delimiting Species Using Single-Locus Data 
#' and the Generalized Mixed Yule Coalescent Approach: A Revised Method and Evaluation 
#' on Simulated Data Sets. Systematic Biology. 62(5):707–724.
#'
#' @examples
#' 
#' \donttest{
#' # run GMYC
#' gmyc_res <- try( gmyc(ape::as.phylo(geophagus_beast)) )
#'
#' # create a tibble
#' gmyc_df <- try( gmyc_tbl(gmyc_res) )
#' 
#' # check
#' try(gmyc_df)
#'}
#'
#' @export
gmyc_tbl <- function(gmyc_res, delimname = "gmyc", second_peak = FALSE){
  
  dname <- rlang::sym(delimname)

  if(methods::is(gmyc_res, "gmyc")){

    gmyc_spec <- .spec_list(gmyc_res, second_peak = second_peak)

    gmyc_tbl <- tibble::tibble(labels= as.character(gmyc_spec$sample_name),
                               !!dname:= as.integer(gmyc_spec$GMYC_spec))
    
    return(gmyc_tbl)

  } else {

    cli::cli_abort(c("Input data must have class {.cls gmyc}.",
                     "i" = "You've supplied an input of class {.cls {class(gmyc_res)}}."))
  }
}
