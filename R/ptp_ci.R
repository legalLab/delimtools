#' @rdname mptp_ci
#' @export
ptp_ci <- function(bootstraps, tree = NULL, method = c("single", "multi"),
                   minbr = 0.0001, n_trees = Inf, haps = NULL,
                   consensus = c("frequency", "majority", "loose", "greedy", "adams"),
                   level = c("support", "fine", "coarse"),
                   n_match = NULL, conf_level = 0.95, plot = TRUE,
                   delimname = "ptp", plot_file = NULL, ...) {
  .check_mptp_dots(list(...), "ptp_ci")
  method <- match.arg(method)
  mptp_ci(bootstraps, tree = tree, method = method, minbr = minbr,
          n_trees = n_trees, haps = haps,
          consensus = if (missing(consensus)) NULL else consensus, level = level,
          n_match = n_match, conf_level = conf_level, plot = plot,
          delimname = delimname, plot_file = plot_file, ...)
}
