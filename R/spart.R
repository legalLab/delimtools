# spart.R
# Minimal reader for the SPART matricial text format (as opposed to SPART-XML),
# used to let abgd_tbl() and asap_tbl() accept a results file exported in SPART
# format, in addition to each tool's own native webserver/CLI output format.
# Grammar follows SpartParserMatricial in
# https://github.com/iTaxoTools/SpartParser (src/itaxotools/spart_parser/main.py).
# Only the fields abgd_tbl()/asap_tbl() and read_spart() need are parsed:
# N_spartitions and the Individual_assignment block. Concordances, locations,
# individual/subset/spartition scores and SPART-XML are out of scope.
# write_spart() writes the same matricial format, following Spart.toMatricial
# of the same parser.

#' @keywords internal
.is_spart_file <- function(path) {
  lines <- readLines(path, n = 5L, warn = FALSE)
  nonblank <- trimws(lines)
  nonblank <- nonblank[nzchar(nonblank)]
  if (length(nonblank) == 0) return(FALSE)
  grepl("^begin\\s+spart\\s*;", nonblank[1], ignore.case = TRUE)
}

#' @keywords internal
.read_spart <- function(path, delimname = "delim", keep_labels = FALSE) {
  lines <- readLines(path, warn = FALSE)

  get_field <- function(key) {
    pat <- paste0("^\\s*", key, "\\s*=\\s*(.*)$")
    hit <- grep(pat, lines, ignore.case = TRUE, value = TRUE)
    if (length(hit) == 0) return(NULL)
    sub(pat, "\\1", hit[1], ignore.case = TRUE)
  }

  # --- N_spartitions = <n> : <label1> [,<score>] / <label2> / ... / <labelN>;
  spart_field <- get_field("N_spartitions")
  if (is.null(spart_field))
    cli::cli_abort("SPART file {.file {path}} is missing {.field N_spartitions}.", call = NULL)
  spart_field <- sub(";\\s*$", "", trimws(spart_field))
  spart_parts <- strsplit(spart_field, ":", fixed = TRUE)[[1]]
  n_spart <- as.integer(trimws(spart_parts[1]))
  spart_labels <- trimws(strsplit(spart_parts[2], "/", fixed = TRUE)[[1]])
  # drop an optional ",<spartition score>" suffix on each label
  spart_labels <- trimws(vapply(
    strsplit(spart_labels, ",", fixed = TRUE), `[`, character(1L), 1L
  ))

  # --- Individual_assignment block: one "label : v1 / v2 / ... / vN" row per
  # individual, the block ends either at a bare ';' line or at a data row
  # whose last character is ';'.
  start <- grep("^\\s*individual_assignment\\s*=\\s*$", lines, ignore.case = TRUE)
  if (length(start) == 0)
    cli::cli_abort("SPART file {.file {path}} is missing an {.field Individual_assignment} block.", call = NULL)

  labels      <- character(0)
  assignments <- list()
  i <- start[1] + 1L
  while (i <= length(lines)) {
    raw <- trimws(lines[i])
    if (raw == ";") break
    if (raw == "") { i <- i + 1L; next }

    last <- substr(raw, nchar(raw), nchar(raw)) == ";"
    if (last) raw <- substr(raw, 1L, nchar(raw) - 1L)

    colon <- regexpr(":", raw, fixed = TRUE)[1]
    if (colon < 0)
      cli::cli_abort(c("Malformed {.field Individual_assignment} row (no {.code :}) in {.file {path}}:",
                       "x" = "{raw}"), call = NULL)
    label <- trimws(substr(raw, 1L, colon - 1L))
    vals <- trimws(strsplit(substr(raw, colon + 1L, nchar(raw)), "/", fixed = TRUE)[[1]])

    if (label %in% labels)
      cli::cli_abort("SPART file {.file {path}} lists individual {.val {label}} more than once in {.field Individual_assignment}.",
                     call = NULL)
    labels <- c(labels, label)
    assignments[[label]] <- vals

    if (last) break
    i <- i + 1L
  }

  if (length(labels) == 0)
    cli::cli_abort("The {.field Individual_assignment} block of SPART file {.file {path}} is empty.", call = NULL)

  mat <- do.call(rbind, assignments)
  colnames(mat) <- if (n_spart == 1L) delimname else paste0(delimname, "_", seq_len(n_spart))

  # Every real-world ABGD/ASAP/GMYC/PTP-exported SPART file uses plain integer
  # subset numbers; SPART itself allows arbitrary subset labels and "?" for
  # missing, so only coerce a column to integer when every value round-trips.
  cols <- lapply(seq_len(ncol(mat)), function(j) {
    x <- mat[, j]
    x[x == "?"] <- NA
    nums <- suppressWarnings(as.integer(x))
    if (all(is.na(nums) == is.na(x))) nums else x
  })
  names(cols) <- colnames(mat)

  out <- tibble::tibble(labels = labels, !!!cols)
  # read_spart() names the columns after the spartitions
  if (keep_labels) attr(out, "spartition_labels") <- spart_labels
  out
}


#' Read Species Partitions from a SPART File
#'
#' @description
#' `read_spart()` reads a file in the matricial (text) SPART format
#' (Miralles et al. 2022), as written by iTaxoTools, LIMES, ABGD, ASAP and
#' [write_spart()], into the tibble used by [delim_join()].
#'
#' @param file Path to a matricial SPART file. SPART-XML is not supported.
#' @param delimname Optional. Column names for the partitions: `NULL`
#'   (default) uses the spartition labels of the file; a string `x` gives
#'   `x` for a single spartition and `x_1`, `x_2`, ... otherwise.
#'
#' @details
#' Each spartition becomes one column. Subset numbers are returned as
#' integers when they all are integers, and as character otherwise; `?`
#' (an individual missing from a spartition) becomes `NA`. Scores,
#' concordances and other optional blocks are ignored.
#'
#' @return A [tbl_df][tibble::tbl_df] with a `labels` column and one column
#'   per spartition.
#'
#' @seealso [write_spart()], [delim_join()], [delim_compare()].
#'
#' @references
#' Miralles A., Ducasse J., Brouillet S., et al. 2022. SPART: A versatile and standardized data
#' exchange format for species partition information. \emph{Molecular Ecology
#' Resources} 22: 430-438. \doi{10.1111/1755-0998.13470}
#'
#' @examples
#' f <- tempfile(fileext = ".spart")
#' write_spart(geophagus_delims, f, project_name = "geophagus")
#' read_spart(f)
#'
#' @export
read_spart <- function(file, delimname = NULL) {
  if (!is.character(file) || length(file) != 1L || !file.exists(file))
    cli::cli_abort("{.arg file} must be the path to an existing SPART file.")
  if (!.is_spart_file(file))
    cli::cli_abort("{.file {file}} is not a matricial SPART file (no {.code begin spart;}).")
  out <- .read_spart(file, delimname = if (is.null(delimname)) "delim" else delimname,
                     keep_labels = is.null(delimname))
  if (is.null(delimname)) {
    labs <- attr(out, "spartition_labels")
    attr(out, "spartition_labels") <- NULL
    names(out) <- make.unique(c("labels", labs))
  }
  out
}


#' Write Species Partitions to a SPART File
#'
#' @description
#' `write_spart()` writes one or more species partitions in the matricial
#' (text) SPART format (Miralles et al. 2022), readable by iTaxoTools, LIMES
#' and [read_spart()].
#'
#' @param delim A data frame whose first column is `labels` and whose other
#'   columns are partitions, such as the output of [delim_join()], of any
#'   `*_tbl()` function or of [read_spart()].
#' @param file Path of the file to write.
#' @param project_name Project name written to the file.
#' @param date Date written to the file. Default: the current time.
#'
#' @details
#' Each partition column becomes one spartition, labelled with the column
#' name. Groups are renumbered `1, 2, ...` within each spartition, in order
#' of first appearance, as SPART requires integer subsets; the groupings are
#' unchanged. `NA` is written as `?` (individual not in that spartition).
#'
#' SPART separates fields with `:`, `/`, `;` and `,`, so sample labels and
#' column names may not contain these characters, nor `=`; labels may not
#' start or end with spaces.
#'
#' @return The path of the file, invisibly.
#'
#' @inherit read_spart references
#' @seealso [read_spart()], [delim_join()].
#'
#' @examples
#' f <- tempfile(fileext = ".spart")
#' write_spart(geophagus_delims, f, project_name = "geophagus")
#' cat(readLines(f, n = 8), sep = "\n")
#'
#' @export
write_spart <- function(delim, file, project_name = "delimtools", date = Sys.time()) {
  if (!is.data.frame(delim) || ncol(delim) < 2L || names(delim)[1] != "labels")
    cli::cli_abort("{.arg delim} must be a data frame with a first column {.field labels} and at least one partition column.")
  labels <- as.character(delim$labels)
  parts <- names(delim)[-1]
  if (anyNA(labels) || anyDuplicated(labels))
    cli::cli_abort("{.field labels} must be unique and not missing.")

  bad_chars <- "[:/;,=\n\r]"
  check <- function(x, what) {
    bad <- x[grepl(bad_chars, x) | x != trimws(x) | !nzchar(x)]
    if (length(bad))
      cli::cli_abort(c("{what} cannot be written to SPART: they contain one of {.code : / ; , =} or leading/trailing spaces, or are empty.",
                       "x" = "{.val {utils::head(bad, 5)}}"), call = rlang::caller_env(2))
  }
  check(labels, "Some labels")
  check(parts, "Some partition names")
  check(project_name, "The project name")

  # renumber each partition 1..k in order of first appearance
  ids <- lapply(delim[-1], function(x) {
    x <- as.character(x)
    id <- match(x, unique(x[!is.na(x)]))
    out <- as.character(id)
    out[is.na(id)] <- "?"
    list(id = out, n_subsets = length(unique(id[!is.na(id)])),
         n_individuals = sum(!is.na(id)))
  })

  date_str <- if (inherits(date, "POSIXt")) format(date, "%Y-%m-%dT%H:%M:%S")
              else as.character(date)
  assign_mat <- vapply(ids, `[[`, character(length(labels)), "id")
  if (!is.matrix(assign_mat)) assign_mat <- matrix(assign_mat, nrow = length(labels))
  rows <- paste0(labels, " : ", apply(assign_mat, 1L, paste, collapse = " / "))
  rows[length(rows)] <- paste0(rows[length(rows)], " ;")

  lines <- c(
    "begin spart;",
    paste0("Project_name = ", project_name, ";"),
    paste0("Date = ", date_str, ";"),
    paste0("N_spartitions = ", length(parts), " : ",
           paste(parts, collapse = " / "), ";"),
    paste0("N_individuals = ",
           paste(vapply(ids, `[[`, integer(1), "n_individuals"), collapse = " / "), ";"),
    paste0("N_subsets = ",
           paste(vapply(ids, `[[`, integer(1), "n_subsets"), collapse = " / "), ";"),
    "Individual_assignment = ",
    rows,
    "end;"
  )
  writeLines(lines, file)
  invisible(file)
}
