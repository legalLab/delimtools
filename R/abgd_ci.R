#' @rdname distance_ci
#' @order 2
#' @export
abgd_ci <- function(dna, block = 1, reps = 100, threshold = NULL, haps = NULL,
                    method = c("frequency", "majority", "loose", "greedy", "adams"),
                    level = c("support", "fine", "coarse"),
                    n_match = NULL, conf_level = 0.95, plot = TRUE,
                    delimname = "abgd", plot_file = NULL, type = c("recursive", "initial"), ...) {
  dots <- .check_ci_dots(list(...), "abgd_ci")
  type <- match.arg(type)
  multiple <- .check_ci_threshold(threshold)
  run <- function(x) do.call(abgd, c(list(x), dots))
  one_group <- function(a) stats::setNames(rep(1L, length(a$taxa)), a$taxa)
  # the partition at the prior nearest to p on the logarithmic grid; ABGD
  # stops at the first prior that gives one group
  at_prior <- function(a, p) {
    k <- a[[type]]
    beyond <- log(p) - log(max(k$prior)) > 1e-6
    if (beyond && k$n_groups[nrow(k)] == 1L) return(list(group = one_group(a), threshold = p))
    i <- which.min(abs(log(k$prior) - log(p)))
    list(group = k$partition[[i]], threshold = k$prior[i])
  }
  best <- function(a) {
    if (all(a[[type]]$n_groups <= 1L)) {
      return(list(group = one_group(a), threshold = a[[type]]$prior[1L]))
    }
    b <- best_partition(a, pass = type)
    list(group = b$partition, threshold = b$prior_range[1L])
  }

  observe <- function(dna, d) {
    a <- run(dna)
    if (is.numeric(threshold)) return(at_prior(a, threshold))
    o <- best(a)
    if (!multiple) {
      cli::cli_inform("Using the prior of the best partition of {.arg dna}, {.val {signif(o$threshold, 4)}}, as {.arg threshold}.")
    }
    o
  }
  fit <- function(x, d, thr) if (multiple) best(run(x)) else at_prior(run(x), thr)

  .delim_ci(dna, block, reps, haps, if (missing(method)) NULL else method, level, n_match,
            conf_level, plot, delimname, plot_file, title = "ABGD", thr_name = "prior",
            observe = observe, fit = fit, dist_fun = .pairs_comparable,
            refit = multiple, unaligned = "abgd(dna)")
}
