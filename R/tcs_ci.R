#' @rdname distance_ci
#' @order 4
#' @export
tcs_ci <- function(dna, block = 1, reps = 100, haps = NULL,
                   method = c("frequency", "majority", "loose", "greedy", "adams"),
                   level = c("support", "fine", "coarse"),
                   n_match = NULL, conf_level = 0.95, plot = TRUE,
                   delimname = "tcs", plot_file = NULL, ...) {
  dots <- .check_ci_dots(list(...), "tcs_ci")
  delimit <- function(x, args) {
    r <- do.call(tcs, c(list(x), args))
    list(group = r$partition, threshold = r$conlimit)
  }
  # the overlaps are those of the alignment, whose warning is enough
  boot_dots <- dots
  boot_dots$min_overlap <- 0
  observe <- function(dna, d) delimit(dna, dots)
  fit <- function(x, d, thr) delimit(x, boot_dots)

  .delim_ci(dna, block, reps, haps, if (missing(method)) NULL else method, level, n_match,
            conf_level, plot, delimname, plot_file, title = "TCS", thr_name = "connection limit",
            observe = observe, fit = fit, dist_fun = .pairs_comparable,
            # after resampling, the missing ends of a sequence are no longer at
            # its ends, where tcs(gaps = "fifth") knows them from deletions
            prep = .end_gaps_missing, unaligned = "tcs(dna)")
}
