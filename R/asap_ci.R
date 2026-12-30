#' @rdname distance_ci
#' @order 3
#' @export
asap_ci <- function(dna, block = 1, reps = 100, threshold = NULL, haps = NULL,
                    method = c("frequency", "majority", "loose", "greedy", "adams"),
                    level = c("support", "fine", "coarse"),
                    n_match = NULL, conf_level = 0.95, plot = TRUE,
                    delimname = "asap", plot_file = NULL, ...) {
  dots <- .check_ci_dots(list(...), "asap_ci")
  multiple <- .check_ci_threshold(threshold)
  run <- function(x) do.call(asap, c(list(x), dots))
  model <- if (is.null(dots$model)) "simple" else dots$model
  deletion <- if (is.null(dots$pairwise.deletion)) TRUE else dots$pairwise.deletion
  # ASAP's partition at a distance: single linkage of the pairs closer than it
  at_dist <- function(m, thr) list(group = .single_linkage(m, thr, strict = TRUE), threshold = thr)
  best <- function(x) {
    a <- run(x)
    if (is.null(a$best)) {
      return(list(group = stats::setNames(rep(1L, length(a$taxa)), a$taxa), threshold = NA_real_))
    }
    at_dist(a$dist_matrix, a$best$d_jump)
  }

  observe <- function(dna, d) {
    if (is.numeric(threshold)) return(at_dist(.asap_dist(dna, model, deletion), threshold))
    o <- best(dna)
    if (is.na(o$threshold)) {
      cli::cli_abort("ASAP found no partition of {.arg dna}: give {.arg threshold} as a number.", call = NULL)
    }
    if (!multiple) {
      cli::cli_inform("Using the distance of the best partition of {.arg dna}, {.val {signif(o$threshold, 4)}}, as {.arg threshold}.")
    }
    o
  }
  fit <- function(x, d, thr) if (multiple) best(x) else at_dist(.asap_dist(x, model, deletion), thr)

  .delim_ci(dna, block, reps, haps, if (missing(method)) NULL else method, level, n_match,
            conf_level, plot, delimname, plot_file, title = "ASAP", thr_name = "distance",
            observe = observe, fit = fit, dist_fun = .pairs_comparable,
            refit = multiple, unaligned = "asap(dna)")
}
