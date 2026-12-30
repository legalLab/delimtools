# The core shared by the bootstraps of delimitations.
#
# .ci_summary() turns the delimitations of the data and of its bootstrap
# replicates into the result: names of the groups, consensus, numbers of
# groups, support and figure. It is used by all of them: by mptp_ci() and
# ptp_ci(), whose replicates are bootstrap trees, by gmyc_ci() and bgmyc_ci(),
# whose replicates are posterior trees, and through .delim_ci() by
# the distance-based ones, locmin_ci(), abgd_ci(), asap_ci(), tcs_ci(),
# kot_ci() and resl_ci(), whose replicates are resampled alignments.
#
# Each of these functions gives .delim_ci() two functions: `observe`, which
# delimits the alignment and finds the threshold, and `fit`, which delimits
# one bootstrap alignment at that threshold (or, with threshold =
# "multiple", at one of its own). The input and overlap checks and the
# bootstrap alignments are common.


# Help page shared by abgd_ci(), asap_ci(), tcs_ci(), kot_ci() and resl_ci(),
# each in its own file; locmin_ci() has its own page.

#' Bootstrap Confidence and Group Support for Distance-Based Delimitations
#'
#' @description
#' `abgd_ci()`, `asap_ci()`, `tcs_ci()`, `kot_ci()` and `resl_ci()` do for
#' [abgd()], [asap()], [tcs()], [kot()] and [resl()] what [locmin_ci()] does
#' for Local Minima: they delimit species on an alignment, then on `reps`
#' bootstrap alignments ([boot_dna()]), and give the number of groups with
#' its interval, the consensus of the bootstrap delimitations
#' ([delim_consensus()]), and the support of each group.
#'
#' @inheritParams locmin_ci
#' @param threshold The threshold of the method, used for the alignment and
#'   for every bootstrap alignment.
#'   * `abgd_ci()`: the prior maximal distance within species (one of those
#'     analysed by [abgd()]; the nearest is used).
#'   * `asap_ci()`: the distance below which sequences are joined.
#'
#'   For both, `NULL` (default) takes that of the best partition of the
#'   alignment ([best_partition()]), and `"multiple"` lets the method choose
#'   its best partition again for each bootstrap alignment.
#'   * `kot_ci()`: the K/\eqn{\theta}{theta} ratio of [kot()] (default 4).
#'   * `resl_ci()`: the distance threshold of [resl()] (default 0.022).
#' @param type For `abgd_ci()`: the `"recursive"` (default) or `"initial"`
#'   partitions of [abgd()].
#' @param ... Further arguments of [abgd()], [asap()], [tcs()], [kot()] or
#'   [resl()], such as `model`. Not `kmer` or `kmer_args`, as the bootstrap
#'   needs the columns of an alignment.
#'
#' @details
#' The analysis, its checks, the consensus and the support are those of
#' [locmin_ci()], whose help page explains them; only the delimitation
#' differs. Two sequences without a site where both have A, C, G or T cannot
#' be compared: they stop the analysis if in the alignment, and discard a
#' bootstrap alignment, which is drawn again.
#'
#' **Threshold.** As in [locmin_ci()], the threshold of the alignment is
#' used for every bootstrap alignment, so the results show how the groups
#' vary with the sites sampled and not with the choice of the threshold:
#' * ABGD analyses a series of priors, and [best_partition()] takes that of
#'   the longest run of priors with the same number of groups. The first
#'   prior of the run is kept: every bootstrap alignment is delimited by
#'   [abgd()] and its partition at that prior is taken. The barcode gap
#'   itself is found again for each. ABGD stops at the first prior that
#'   gives one group, so a bootstrap alignment without a partition at that
#'   prior is taken as one group.
#' * ASAP ranks the partitions at a series of distances. The distance of the
#'   best one is kept (`d_jump` in the result of [asap()]), and every
#'   bootstrap alignment is partitioned at that distance, without ranking.
#' * TCS has a connection limit that depends only on the length of the
#'   alignment and `prob`, so it is the same for every bootstrap alignment.
#' * K/\eqn{\theta}{theta} and RESL have a fixed threshold. For K/theta, K,
#'   theta and, unless `tree` is given, the tree are computed again for each
#'   bootstrap alignment.
#'
#' With `threshold = "multiple"`, `abgd_ci()` and `asap_ci()` choose the best
#' partition of each bootstrap alignment. The choice often jumps between
#' coarse and fine partitions, which gives wide intervals and low support.
#' `asap_ci()` then draws random numbers for the tests of ASAP too, so use
#' [set.seed()] to repeat a result.
#'
#' **Warnings.** The messages of the methods are not shown for the bootstrap
#' alignments; their warnings are shown once, with the number of bootstrap
#' alignments that gave them. The warning of [tcs()] about short overlaps
#' (`min_overlap`) is given for the alignment only.
#'
#' **The interval need not be centred on the alignment.** Resampling adds
#' noise to the distances. Methods that join sequences through chains of
#' close pairs (TCS, ASAP, Local Minima) then tend to join groups, and give
#' fewer of them than the alignment; K/\eqn{\theta}{theta} can give more, as
#' haplotypes that become identical lower \eqn{\theta}{theta}.
#'
#' **Time.** Every bootstrap alignment is a new analysis: 100 of them for the
#' 354 sequences of [geophagus] take about 30 s to 1 min.
#'
#' @return
#' An object of class `delim_ci`, a [tbl_df][tibble::tbl_df] with the columns
#' `labels`, `delimname` and `"{delimname}_consensus"`, and the attributes
#' described in [locmin_ci()]. `threshold` holds the priors for `abgd_ci()`,
#' the distances for `asap_ci()` and `resl_ci()`, the connection limits for
#' `tcs_ci()` and the ratios for `kot_ci()`.
#'
#' @author
#' Tomas Hrbek.
#'
#' @seealso [locmin_ci()], [mptp_ci()] for PTP and mPTP on bootstrap trees,
#'   [gmyc_ci()] and [bgmyc_ci()] for GMYC and bGMYC.
#'
#' @examples
#' \donttest{
#' ci <- tcs_ci(geophagus, reps = 10, plot = FALSE)
#' ci
#' attr(ci, "group_support")
#' }
#' @name distance_ci
#' @order 1
NULL


#' Bootstrap, consensus and support of a distance-based delimitation
#'
#' @param observe `function(dna, d)`: a list with `group` (the groups of the
#'   alignment, named by sample) and `threshold`.
#' @param fit `function(x, d, threshold)`: the same for a bootstrap
#'   alignment `x`, with the threshold of the alignment.
#' @param dist_fun Distances of an alignment, `d` above; `NA` or `NaN` for a
#'   pair that cannot be compared, which discards a bootstrap alignment.
#' @param prep Optional function applied to the alignment before resampling.
#' @param title,thr_name Names of the method and of its threshold, for print.
#' @param refit Is the threshold found again for each bootstrap alignment?
#' @param method `NULL` if not given by the user.
#' @return See `locmin_ci()`.
#' @keywords internal
#' @noRd
.delim_ci <- function(dna, block, reps, haps, method, level, n_match, conf_level,
                      plot, delimname, plot_file, title, thr_name, observe, fit, dist_fun,
                      prep = NULL, refit = FALSE, unaligned, call = rlang::caller_env()) {
  dna <- .read_aligned_dna(dna, arg = "dna", hint = c(
    "x" = "The bootstrap resamples the columns of an alignment, which unaligned sequences do not have.",
    "i" = "Align the sequences first to get the interval, the consensus and the group support.",
    "i" = paste0("To only delimit them, without a bootstrap, use {.code ", unaligned, "}.")
  ))
  .check_block(block, ncol(dna), call = call)
  reps <- .check_count(reps, "reps", min = 2L, call = call)
  opt <- .check_ci_args(method, level, n_match, conf_level, delimname, plot_file, reps, call = call)

  span <- .check_overlap(dna, arg = "dna")
  d_obs <- dist_fun(dna)
  .check_dist_defined(d_obs, arg = "dna")

  # delimitation of the alignment, then of each bootstrap alignment
  o <- observe(dna, d_obs)
  obs <- o$group
  if (!is.null(haps)) obs <- obs[names(obs) %in% haps]
  if (!length(obs)) cli::cli_abort("No label of {.arg haps} is in {.arg dna}.", call = call)
  labs <- names(obs)

  x0 <- if (is.null(prep)) dna else prep(dna)
  discarded <- c(empty = 0L, apart = 0L, undefined = 0L)
  thr_boot <- numeric(reps)
  boot <- vector("list", reps)
  warned <- character(0)
  for (r in seq_len(reps)) {
    b <- .boot_draw(x0, span, block, dist_fun = dist_fun, call = call)
    discarded <- discarded + b$discarded
    f <- .fit_quietly(fit(b$dna, b$dist, o$threshold))
    warned <- c(warned, f$warnings)
    thr_boot[r] <- f$value$threshold
    boot[[r]] <- unname(f$value$group[match(labs, names(f$value$group))])
  }
  .warn_discarded(discarded, kept = reps)
  .warn_replicates(warned, reps, "bootstrap alignments")

  out <- .ci_summary(labs, unname(obs), boot, opt, plot = plot, title = title,
                     threshold = c(o$threshold, thr_boot), thr_name = thr_name, refit = refit,
                     data_name = "alignment", boot_name = "bootstrap alignments")
  attr(out, "block") <- block
  attr(out, "discarded") <- discarded
  out
}


#' Check the arguments common to all the bootstraps of delimitations
#'
#' @param method Consensus method, `NULL` if not given by the user.
#' @param reps Number of replicates.
#' @param arg Name of the argument of the consensus method.
#' @return A list with the checked values.
#' @keywords internal
#' @noRd
.check_ci_args <- function(method, level, n_match, conf_level, delimname, plot_file, reps,
                           arg = "method", call = rlang::caller_env()) {
  if (is.null(method)) method <- if (is.null(n_match)) "frequency" else "majority"
  method <- rlang::arg_match0(method, c("frequency", "majority", "loose", "greedy", "adams"),
                              arg_nm = arg, error_call = call)
  level <- match.arg(level, c("support", "fine", "coarse"))
  if (method == "majority") {
    if (is.null(n_match)) n_match <- floor(reps / 2) + 1L
    n_match <- .check_count(n_match, "n_match", min = 1L, max = reps, call = call)
  } else if (!is.null(n_match)) {
    cli::cli_warn("{.arg n_match} is only used by {.code {arg} = \"majority\"}, and is ignored.")
    n_match <- NULL
  }
  if (!is.numeric(conf_level) || length(conf_level) != 1L || is.na(conf_level) ||
      conf_level <= 0 || conf_level >= 1) {
    cli::cli_abort("{.arg conf_level} must be one number between 0 and 1.", call = call)
  }
  if (!is.character(delimname) || length(delimname) != 1L || is.na(delimname) ||
      delimname %in% c("labels", "")) {
    cli::cli_abort("{.arg delimname} must be one name other than {.val labels}.", call = call)
  }
  list(method = method, level = level, n_match = n_match, conf_level = conf_level,
       delimname = delimname, plot_file = .check_plot_file(plot_file, call = call))
}


#' Delimit one bootstrap replicate without its messages and warnings
#'
#' They would come once per replicate: messages are dropped, and the first
#' lines of the warnings returned (the bullets below them are advice).
#' @return A list with `value` and `warnings`.
#' @keywords internal
#' @noRd
.fit_quietly <- function(expr) {
  msg <- character(0)
  value <- withCallingHandlers(
    expr,
    message = function(m) invokeRestart("muffleMessage"),
    warning = function(w) {
      msg <<- c(msg, strsplit(conditionMessage(w), "\n")[[1L]][1L])
      invokeRestart("muffleWarning")
    })
  list(value = value, warnings = unique(msg))
}


#' Give each distinct warning of the replicates once, with its number
#' @keywords internal
#' @noRd
.warn_replicates <- function(warned, reps, boot_name) {
  if (!length(warned)) return(invisible(NULL))
  tab <- sort(table(warned), decreasing = TRUE)
  txt <- .cli_esc(paste0(as.vector(tab), " of ", reps, ": ", names(tab)))
  cli::cli_warn(c("Warnings in the delimitation of the {boot_name}:",
                  stats::setNames(utils::head(txt, 5L), rep("i", min(5L, length(txt))))))
}


#' Consensus, numbers of groups, support and figure of bootstrap delimitations
#'
#' @param labs Sample labels.
#' @param obs Groups of the samples in the delimitation of the data, or
#'   `NULL` if there is none: the support is then that of the consensus.
#' @param boot List of the groups of the samples in each replicate.
#' @param opt Result of `.check_ci_args()`.
#' @param threshold Thresholds of the data (if delimited) and the replicates.
#' @param title,thr_name Names of the method and of its threshold, for print.
#' @param refit Is the threshold found again for each replicate?
#' @param data_name,boot_name Names of the data and the replicates, for print.
#' @param index Numbers of the replicates, for their names.
#' @return See `locmin_ci()`.
#' @keywords internal
#' @noRd
.ci_summary <- function(labs, obs, boot, opt, plot, title, threshold, thr_name, refit,
                        data_name, boot_name, index = seq_along(boot)) {
  reps <- length(boot)
  has_obs <- !is.null(obs)
  # one table, so that join_delim() names every group the same way
  kind <- sub(" .*", "", boot_name)
  boot_names <- paste0(if (kind == "posterior") "post_" else "boot_", index)
  names(boot) <- boot_names
  all_names <- c(if (has_obs) "observed", boot_names)
  wide <- tibble::tibble(labels = labs, !!!c(if (has_obs) list(observed = obs), boot))
  joined <- join_delim(wide)
  # numbered from the groups of the data, then those of the replicates
  old <- unique(unlist(joined[, all_names], use.names = FALSE))
  joined[-1L] <- lapply(joined[-1L], function(g) paste0("sp", match(g, old)))
  reps_tbl <- joined[, c("labels", boot_names)]

  cons <- suppressMessages(delim_consensus(reps_tbl, n_match = opt$n_match, method = opt$method, level = opt$level))
  consensus <- cons$consensus[match(joined$labels, cons$labels)]
  # "adams" makes and names groups of its own: give those that a
  # delimitation has their name there, and the others new names
  if (opt$method == "adams") {
    set_of <- function(g) vapply(split(joined$labels, g), function(m) paste(sort(m), collapse = "\r"), "")
    known <- unlist(lapply(unname(as.list(joined[-1L])), set_of))
    sets <- set_of(consensus)
    nm <- names(known)[match(sets, known)]
    nm[is.na(nm)] <- paste0("sp", length(old) + seq_len(sum(is.na(nm))))
    consensus <- nm[match(consensus, names(sets))]
  }

  # numbers of groups
  counts <- vapply(joined[, all_names], function(x) length(unique(x)), integer(1))
  bc <- counts[boot_names]
  conf_level <- opt$conf_level
  q <- stats::quantile(bc, c((1 - conf_level) / 2, 1 - (1 - conf_level) / 2), names = FALSE, type = 1)
  count_summary <- tibble::tibble(observed = if (has_obs) counts[[1L]] else NA_integer_, mean = mean(bc), median = stats::median(bc),
                                  sd = stats::sd(bc), lower = q[1], upper = q[2],
                                  min = min(bc), max = max(bc), conf_level = conf_level)

  # support of groups and samples
  sup <- .group_support(joined$labels, if (has_obs) joined$observed, consensus, reps_tbl[, boot_names])

  out <- tibble::tibble(labels = joined$labels)
  if (has_obs) out[[opt$delimname]] <- joined$observed
  out[[paste0(opt$delimname, "_consensus")]] <- consensus
  words <- c(title = title, threshold = thr_name, refit = if (refit) "yes" else "no",
             data = data_name, replicates = boot_name, kind = kind)

  fig <- NULL
  if (isTRUE(plot) || !is.null(opt$plot_file)) {
    shown <- if (has_obs) sup$groups[sup$groups$observed, ] else sup$groups
    fig <- .delim_ci_plot(bc, count_summary, shown, words)
    if (isTRUE(plot) && !is.null(fig)) print(fig)
    if (!is.null(opt$plot_file)) .save_delim_ci_plot(fig, opt$plot_file, nrow(shown))
  }

  class(out) <- c("delim_ci", class(out))
  attr(out, "counts") <- stats::setNames(as.integer(counts), all_names)
  attr(out, "count_summary") <- count_summary
  attr(out, "group_support") <- sup$groups
  attr(out, "sample_support") <- sup$samples
  attr(out, "replicates") <- reps_tbl
  attr(out, "threshold") <- stats::setNames(threshold, all_names)
  attr(out, "method") <- opt$method
  attr(out, "n_match") <- opt$n_match
  attr(out, "reps") <- reps
  attr(out, "plot") <- fig
  attr(out, "delimitation") <- words
  out
}


#' Arguments that do not apply to a bootstrap of an alignment
#' @keywords internal
#' @noRd
.check_ci_dots <- function(dots, fun, call = rlang::caller_env()) {
  bad <- intersect(names(dots), c("kmer", "kmer_args", "x"))
  if (length(bad)) {
    cli::cli_abort(c("{.arg {bad}} cannot be given to {.fn {fun}}.",
                     "i" = "It delimits the alignment {.arg dna}, and needs its columns."), call = call)
  }
  invisible(dots)
}


#' Threshold argument of the methods that choose one from the data
#' @keywords internal
#' @noRd
.check_ci_threshold <- function(threshold, call = rlang::caller_env()) {
  if (!is.null(threshold) && !identical(threshold, "multiple") &&
      (!is.numeric(threshold) || length(threshold) != 1L || is.na(threshold) || threshold <= 0)) {
    cli::cli_abort(c("{.arg threshold} must be a positive number, {.code NULL} or {.val multiple}.",
                     "x" = "You've supplied {.val {threshold}}."), call = call)
  }
  identical(threshold, "multiple")
}


#' Can every two sequences be compared?
#'
#' The `dist_fun` of the methods that compute their own distances: 0, or `NA`
#' for two sequences without a site where both have A, C, G or T.
#' @keywords internal
#' @noRd
.pairs_comparable <- function(dna) {
  # the engine names its distance in a message, for every bootstrap alignment
  n <- tryCatch(suppressMessages(.dna_dist(dna, model = "simple", counts = TRUE, acgt = TRUE))$acgt_sites,
                error = function(e) {
                  if (grepl("no common site", conditionMessage(e))) return(NULL)
                  stop(e)
                })
  if (is.null(n)) return(NA_real_)
  n[] <- ifelse(n > 0, 0, NA_real_)
  stats::as.dist(n)
}


#' Check a whole number argument
#' @keywords internal
#' @noRd
.check_count <- function(x, arg, min = 1L, max = Inf, call = rlang::caller_env()) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || x != round(x) || x < min || x > max) {
    rng <- if (is.finite(max)) paste0("between ", min, " and ", max) else paste0(min, " or more")
    cli::cli_abort(c("{.arg {arg}} must be a whole number {rng}.",
                     "x" = "You've supplied {.val {x}}."), call = call)
  }
  as.integer(x)
}


#' Bootstrap support of groups and samples
#'
#' @param labels Sample labels.
#' @param observed,consensus Group names of the samples (`NA` allowed in
#'   `consensus`), named as in `boot` (from `join_delim()`). If `observed` is
#'   `NULL`, the support of a sample is that of its consensus group.
#' @param boot Data frame of bootstrap partitions, one column each.
#' @return A list with the tibbles `groups` and `samples`.
#' @keywords internal
#' @noRd
.group_support <- function(labels, observed, consensus, boot) {
  boot <- as.data.frame(boot)
  reps <- ncol(boot)
  ref <- if (is.null(observed)) consensus else observed
  groups <- unique(c(observed, stats::na.omit(consensus)))
  # members of each group, from whichever partition has it
  members <- lapply(groups, function(g) {
    m <- labels[observed %in% g]
    if (!length(m)) m <- labels[consensus %in% g]
    m
  })
  names(members) <- groups
  size <- lengths(members)
  n <- length(labels)
  idx <- lapply(members, match, labels)

  found <- numeric(length(groups))
  jac <- numeric(length(groups))
  s_found <- numeric(n)
  s_jac <- numeric(n)
  ref_i <- match(ref, groups)
  for (r in seq_len(reps)) {
    b <- boot[[r]]
    found <- found + (groups %in% b)
    bsize <- table(b)
    # best Jaccard of each group with a bootstrap group
    jac <- jac + vapply(seq_along(groups), function(k) {
      tab <- table(b[idx[[k]]])
      max(tab / (size[[k]] + bsize[names(tab)] - tab))
    }, numeric(1))
    # each sample: its group against its bootstrap group
    s_found <- s_found + (b == ref)
    inter <- table(ref, b)
    a_i <- match(ref, rownames(inter))
    b_i <- match(b, colnames(inter))
    nab <- inter[cbind(a_i, b_i)]
    s_jac <- s_jac + nab / (size[ref_i] + as.vector(bsize[b]) - nab)
  }
  grp <- tibble::tibble(group = groups, n = unname(size), support = found / reps,
                        jaccard = jac / reps, observed = groups %in% observed,
                        consensus = groups %in% consensus)
  grp <- grp[order(!grp$observed, -grp$support, -grp$n), ]
  smp <- tibble::tibble(labels = labels, group = ref, consensus = consensus,
                        support = s_found / reps, jaccard = unname(s_jac) / reps)
  list(groups = grp, samples = smp)
}


#' Figure of the result of .ci_summary()
#'
#' @param bc Numbers of groups of the replicates.
#' @param g Support of the groups to draw.
#' @param words Names of the method and the data.
#' @keywords internal
#' @noRd
.delim_ci_plot <- function(bc, count_summary, g, words) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    cli::cli_inform("Install {.pkg ggplot2} to draw the bootstrap of a delimitation.")
    return(NULL)
  }
  bc <- tibble::tibble(groups = bc)
  cs <- count_summary
  has_obs <- !is.na(cs$observed)
  data_name <- paste0(toupper(substr(words[["data"]], 1, 1)), substring(words[["data"]], 2))
  p1 <- ggplot2::ggplot(bc, ggplot2::aes(x = .data$groups)) +
    ggplot2::annotate("rect", xmin = cs$lower - 0.5, xmax = cs$upper + 0.5,
                      ymin = -Inf, ymax = Inf, fill = "grey85") +
    ggplot2::geom_bar(fill = "grey35", width = 0.8) +
    (if (has_obs) ggplot2::geom_vline(xintercept = cs$observed, colour = "#C0392B", linewidth = 0.8)) +
    ggplot2::scale_x_continuous(breaks = function(l) {
      b <- pretty(l)
      b[b == round(b)]
    }) +
    ggplot2::labs(x = "Number of groups", y = paste(if (words[["kind"]] == "posterior") "Posterior" else "Bootstrap", "delimitations"),
                  title = "Number of groups",
                  subtitle = paste0(if (has_obs) paste0(data_name, ": ", cs$observed, " (line); "),
                                    round(100 * cs$conf_level), "% interval ", cs$lower, "-", cs$upper,
                                    " (shaded)")) +
    ggplot2::theme_minimal()
  g$label <- factor(paste0(g$group, " (", g$n, ")"), levels = rev(paste0(g$group, " (", g$n, ")")))
  g$in_consensus <- ifelse(g$consensus, "in the consensus", "not in the consensus")
  p2 <- ggplot2::ggplot(g, ggplot2::aes(y = .data$label)) +
    ggplot2::geom_col(ggplot2::aes(x = .data$support, fill = .data$in_consensus), width = 0.75) +
    ggplot2::geom_point(ggplot2::aes(x = .data$jaccard), shape = 21, fill = "white", size = 2) +
    ggplot2::scale_fill_manual(values = c("in the consensus" = "#2E86AB",
                                          "not in the consensus" = "grey70"), name = NULL) +
    ggplot2::scale_x_continuous(limits = c(0, 1)) +
    ggplot2::labs(x = "Support (bars) and mean Jaccard (points)", y = "Group (samples)",
                  title = paste("Groups of the", if (has_obs) words[["data"]] else "consensus")) +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "bottom")
  if (requireNamespace("patchwork", quietly = TRUE)) {
    return(patchwork::wrap_plots(p1, p2, ncol = 2) +
             patchwork::plot_annotation(title = words[["title"]]))
  }
  list(counts = p1, support = p2)
}


#' Check the path of the figure files, before the bootstrap
#' @return The path without the extension, or `NULL`.
#' @keywords internal
#' @noRd
.check_plot_file <- function(plot_file, call = rlang::caller_env()) {
  if (is.null(plot_file)) return(NULL)
  if (!is.character(plot_file) || length(plot_file) != 1L || is.na(plot_file)) {
    cli::cli_abort("{.arg plot_file} must be one path, or {.code NULL}.", call = call)
  }
  path <- sub("\\.(pdf|svg)$", "", path.expand(plot_file), ignore.case = TRUE)
  if (basename(path) == "" || grepl("[/\\\\]$", path) || dir.exists(path)) {
    cli::cli_abort(c("{.arg plot_file} must include the name of the file.",
                     "x" = "{.path {plot_file}} is a folder."), call = call)
  }
  if (!dir.exists(dirname(path))) {
    cli::cli_abort("The folder of {.arg plot_file} does not exist: {.path {dirname(path)}}.", call = call)
  }
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    cli::cli_abort("{.arg plot_file} needs the package {.pkg ggplot2}.", call = call)
  }
  if (!requireNamespace("svglite", quietly = TRUE)) {
    cli::cli_warn(c("The figure is saved only as PDF.",
                    "i" = "Install {.pkg svglite} to save it as SVG too."))
  }
  path
}


#' Save the figure as PDF and SVG
#'
#' @param fig The result of `.delim_ci_plot()`: one figure, or without
#'   patchwork a list of two, saved in files of their own.
#' @param path Path without extension.
#' @param n_groups Groups drawn, for the height.
#' @return The files, invisibly.
#' @keywords internal
#' @noRd
.save_delim_ci_plot <- function(fig, path, n_groups) {
  if (inherits(fig, "ggplot")) {
    figs <- stats::setNames(list(fig), path)
    width <- 12
  } else {
    figs <- stats::setNames(fig, paste0(path, "_", names(fig)))
    width <- 6
  }
  height <- max(6, 2 + 0.18 * n_groups)
  draw <- function(f) {
    on.exit(grDevices::dev.off())
    print(f)
  }
  files <- character(0)
  for (p in names(figs)) {
    pdf_file <- paste0(p, ".pdf")
    grDevices::pdf(pdf_file, width = width, height = height)
    draw(figs[[p]])
    files <- c(files, pdf_file)
    if (requireNamespace("svglite", quietly = TRUE)) {
      svg_file <- paste0(p, ".svg")
      svglite::svglite(svg_file, width = width, height = height)
      draw(figs[[p]])
      files <- c(files, svg_file)
    }
  }
  cli::cli_inform("Figure saved in {.file {files}}.")
  invisible(files)
}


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
