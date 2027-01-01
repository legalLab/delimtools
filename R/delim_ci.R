# The print method of the class `delim_ci`, the result of all the *_ci()
# functions. Their shared code is in shared_internal.R.

#' @export
print.delim_ci <- function(x, ...) {
  cs <- attr(x, "count_summary")
  gs <- attr(x, "group_support")
  ss <- attr(x, "sample_support")
  # after a change of rows or columns the summaries no longer describe the table
  has_obs <- !is.null(cs) && !is.na(cs$observed)
  if (is.null(cs) || is.null(gs) || ncol(x) != 2L + has_obs || !identical(x$labels, ss$labels)) {
    class(x) <- setdiff(class(x), "delim_ci")
    print(x, ...)
    return(invisible(x))
  }
  reps <- attr(x, "reps")
  info <- attr(x, "delimitation")
  one <- info[["data"]]
  many <- info[["replicates"]]
  each <- sub("s$", "", many)
  thr <- attr(x, "threshold")
  thr_boot <- if (has_obs) thr[-1L] else thr
  cli::cat_line(info[["title"]], " with ", reps, " ", many)
  cli::cat_line("  Threshold: ", info[["threshold"]], " ",
                if (info[["refit"]] == "yes")
                  paste0(if (has_obs) paste0(signif(thr[[1L]], 4), " in the ", one, "; "),
                         "found again for each ", each, ", ",
                         signif(min(thr_boot), 4), " to ", signif(max(thr_boot), 4))
                else paste0(signif(thr[[1L]], 4), ", the same for every ", each))
  cli::cat_line("  Groups: ", if (has_obs) paste0(cs$observed, " in the ", one, "; "),
                info[["kind"]], " mean ", round(cs$mean, 1),
                ", median ", cs$median, ", SD ", round(cs$sd, 1))
  cli::cat_line("    ", round(100 * cs$conf_level), "% interval ", cs$lower, "-", cs$upper,
                ", range ", cs$min, "-", cs$max)
  cg <- gs[gs$consensus, ]
  cli::cat_line("  Consensus (", attr(x, "method"),
                if (!is.null(attr(x, "n_match"))) paste0(", in at least ", attr(x, "n_match"), " of ", reps),
                "): ",
                sum(gs$consensus), " groups; ", sum(is.na(ss$consensus)), " samples without consensus")
  if (nrow(cg)) {
    cli::cat_line("    support of its groups ", round(100 * min(cg$support)), "-",
                  round(100 * max(cg$support)), "%; ", sum(cg$support > 0.5), " in more than half")
  }
  og <- if (has_obs) gs[gs$observed, ] else gs
  cli::cat_line("  Support of the ", nrow(og), " groups of the ", if (has_obs) one else "consensus", ": ",
                sum(og$support >= 0.95), " at 95% or more, ", sum(og$support >= 0.7),
                " at 70% or more, ", sum(og$support >= 0.5), " at 50% or more")
  cli::cat_line("  Mean Jaccard: ", sum(og$jaccard >= 0.75), " stable (0.75 or more), ",
                sum(og$jaccard > 0.5 & og$jaccard < 0.75), " doubtful, ",
                sum(og$jaccard <= 0.5), " dissolved (0.5 or less)")
  d <- sum(attr(x, "discarded"))
  if (d > 0) cli::cat_line("  Bootstrap alignments discarded and drawn again: ", d)
  cli::cat_line("  Details: attr(x, \"group_support\"), attr(x, \"sample_support\")")
  y <- x
  class(y) <- setdiff(class(y), "delim_ci")
  print(y, ...)
  invisible(x)
}
