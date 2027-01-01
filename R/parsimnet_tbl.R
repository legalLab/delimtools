#' Turns haplotypes::parsimnet Results into a Tibble
#'
#' @description
#' `parsimnet_tbl()` turns the statistical parsimony networks computed by
#' `haplotypes::parsimnet()` into a [tbl_df][tibble::tbl_df] matching the
#' output of the other `*_tbl()` functions. For a native computation, see
#' [tcs()] and [tcs_tbl()].
#'
#' @param dna The `DNAbin` object given (after conversion with
#'   `haplotypes::as.dna()`) to `haplotypes::parsimnet()`.
#' @param parsimnet An object of class `Parsimnet`, from
#'   `haplotypes::parsimnet()`.
#' @param delimname Character. Name of the partition column. Default:
#'   `"parsimnet"`.
#'
#' @return A [tbl_df][tibble::tbl_df] with the columns `labels` and
#'   `delimname`.
#'
#' @author
#' Pedro S. Bittencourt
#'
#' @seealso [tcs()], [tcs_tbl()].
#'
#' @examples
#' \dontrun{
#' dna <- ape::read.FASTA(system.file("extdata", "geophagus_ali.fasta",
#'                                    package = "delimtools"))
#' net <- haplotypes::parsimnet(haplotypes::as.dna(as.matrix(dna)))
#' parsimnet_tbl(dna, net)
#' }
#'
#' @export
parsimnet_tbl <- function(dna, parsimnet, delimname = "parsimnet"){

  dname <- rlang::sym(delimname)

  if(!methods::is(dna, "DNAbin")){

    cli::cli_abort(c("Input data must have class {.cls DNAbin}.",
                     "x" = "You've supplied an input of class {.cls {class(dna)}}.",
                     "i" = "Try importing your input file using {.pkg ape} {.fn read.FASTA}."))
  }

  if(!methods::is(parsimnet, "Parsimnet")){

    cli::cli_abort(c("Input data must have class {.cls Parsimnet}.",
                     "x" = "You've supplied an input of class {.cls {class(parsimnet)}}.",
                     "i" = "You can create a {.cls Parsimnet} object by running
                     {.fn haplotypes::parsimnet}."))
  }

  labs <- if (is.matrix(dna)) rownames(dna) else names(dna)

  row_id <- unlist(parsimnet@rowindex) |> unname()

  row_group <- rep(names(parsimnet@rowindex), sapply(parsimnet@rowindex, length)) |>
    stringr::str_remove_all("net") |>
    as.numeric()

  parsimnet_tbl <- tibble::tibble(labels= labs[row_id], !!dname:= row_group)

  return(parsimnet_tbl)
}
