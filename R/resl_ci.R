#' @rdname distance_ci
#' @order 6
#' @export
resl_ci <- function(dna, block = 1, reps = 100, threshold = 0.022, haps = NULL,
                    method = c("frequency", "majority", "loose", "greedy", "adams"),
                    level = c("support", "fine", "coarse"),
                    n_match = NULL, conf_level = 0.95, plot = TRUE,
                    delimname = "resl", plot_file = NULL, ...) {
  dots <- .check_ci_dots(list(...), "resl_ci")
  delimit <- function(x) {
    r <- do.call(resl, c(list(x, threshold = threshold), dots))
    list(group = r$partition, threshold = threshold)
  }
  observe <- function(dna, d) delimit(dna)
  fit <- function(x, d, thr) delimit(x)

  .delim_ci(dna, block, reps, haps, if (missing(method)) NULL else method, level, n_match,
            conf_level, plot, delimname, plot_file, title = "RESL", thr_name = "distance",
            observe = observe, fit = fit, dist_fun = .pairs_comparable,
            unaligned = "resl(dna)")
}
