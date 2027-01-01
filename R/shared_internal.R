# shared_internal.R -- internal helpers used by more than one function
#
# A helper used by the functions of one file only is in that file. This file
# has two sections, each in groups:
#
#   1. Helpers of the confidence interval functions (*_ci())
#   2. Other helpers


# =============================================================================
# 1. HELPERS OF THE CONFIDENCE INTERVAL FUNCTIONS (*_ci())
# =============================================================================
#
# .ci_summary() turns the delimitations of the data and of its replicates into
# the result: names of the groups, consensus, numbers of groups, support and
# figure. All the *_ci() functions use it: mptp_ci() and ptp_ci(), whose
# replicates are bootstrap trees; gmyc_ci() and bgmyc_ci(), through
# .posterior_ci(), whose replicates are posterior trees; and locmin_ci(),
# abgd_ci(), asap_ci(), tcs_ci(), kot_ci() and resl_ci(), through .delim_ci(),
# whose replicates are resampled alignments.
#
# Each of the last six gives .delim_ci() two functions: `observe`, which
# delimits the alignment and finds the threshold, and `fit`, which delimits
# one bootstrap alignment at that threshold (or, with threshold =
# "multiple", at one of its own). The input and overlap checks and the
# bootstrap alignments are common.


# -- The result: consensus, numbers of groups, support and figure -------------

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


# -- Bootstrap alignments: locmin_ci() and the other distance-based ones ------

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


# -- Trees: mptp_ci(), ptp_ci(), gmyc_ci(), bgmyc_ci() ------------------------

#' Read one or more trees, as a list of phylo objects
#' @keywords internal
#' @noRd
.read_ci_trees <- function(x, arg, call = rlang::caller_env()) {
  if (is.character(x) && length(x) == 1L && !is.na(x)) {
    if (!file.exists(x)) cli::cli_abort("File not found: {.file {x}}.", call = call)
    path <- x
    nexus <- any(grepl("^\\s*#NEXUS", readLines(path, n = 1L, warn = FALSE), ignore.case = TRUE))
    x <- tryCatch(if (nexus) ape::read.nexus(path) else ape::read.tree(path),
                  error = function(e) NULL, warning = function(w) NULL)
    if (is.null(x)) {
      cli::cli_abort("{.arg {arg}} could not be read as a {if (nexus) 'NEXUS' else 'Newick'} file: {.file {path}}.", call = call)
    }
  }
  if (inherits(x, c("phylo", "treedata"))) x <- list(x)
  ok <- is.list(x) && length(x) > 0L
  if (ok) {
    # [[ ]] gives each tree of a multiPhylo its tip labels
    x <- lapply(seq_along(x), function(i) {
      if (inherits(x[[i]], "treedata")) ape::as.phylo(x[[i]]) else x[[i]]
    })
    ok <- all(vapply(x, inherits, NA, "phylo"))
  }
  if (!ok) {
    what <- if (arg == "tree") "a {.cls phylo} or a {.cls treedata} object"
            else "a {.cls multiPhylo} object or a list of trees"
    cli::cli_abort(paste0("{.arg {arg}} must be the path to a Newick or NEXUS file, ", what, "."), call = call)
  }
  x
}


#' Number of trees to analyse: a whole number of 2 or more, or Inf
#' @keywords internal
#' @noRd
.check_n_trees <- function(n_trees, call = rlang::caller_env()) {
  if (identical(n_trees, Inf)) return(Inf)
  .check_count(n_trees, "n_trees", min = 2L, call = call)
}


#' Check that the trees can be delimited and compared
#'
#' @param name What each of `boots` is called.
#' @param needs The kind of tree that the method needs.
#' @param ultrametric `NULL`, or the tolerance if they must be ultrametric.
#' @param long_tips Must the branches of the tips be longer than zero?
#' @param index Numbers of `boots`, for the messages.
#' @keywords internal
#' @noRd
.check_ci_trees <- function(boots, ml, name = "bootstrap tree", needs = "phylograms",
                            ultrametric = NULL, long_tips = FALSE, index = seq_along(boots),
                            call = rlang::caller_env()) {
  trees <- c(ml, boots)
  nm <- c(if (!is.null(ml)) "tree", paste(name, index))
  stop_if <- function(bad, problem, hint = NULL) {
    if (!any(bad)) return(invisible(NULL))
    which_bad <- nm[bad]
    more <- if (length(which_bad) > 5L) paste0(" and ", length(which_bad) - 5L, " more")
    cli::cli_abort(c(problem, "x" = paste0(paste(utils::head(which_bad, 5L), collapse = ", "), more, "."),
                     if (!is.null(hint)) c("i" = hint)), call = call)
  }
  stop_if(vapply(trees, function(t) is.null(t$edge.length) || anyNA(t$edge.length), NA),
          "Trees must have branch lengths.", paste0("The method needs ", needs, "."))
  tips <- lapply(trees, function(t) t$tip.label)
  stop_if(vapply(tips, function(t) anyDuplicated(t) > 0L, NA), "Tip labels of a tree must be unique.")
  stop_if(lengths(tips) < 3L, "Trees must have three or more tips.")
  bad <- !vapply(tips, setequal, NA, tips[[1L]])
  stop_if(bad, paste0("All trees must have the same tips as the ", if (is.null(ml)) "first." else "one in {.arg tree}."))
  stop_if(!vapply(trees, ape::is.binary, NA), "Trees must be binary: some have polytomies.",
          "Resolve them first, e.g. with {.code ape::multi2di()}.")
  if (!is.null(ultrametric)) {
    stop_if(!vapply(trees, ape::is.rooted, NA), "Trees must be rooted.")
    stop_if(!vapply(trees, ape::is.ultrametric, NA, tol = ultrametric), "Trees must be ultrametric.")
  }
  if (long_tips) {
    stop_if(vapply(trees, function(t) any(t$edge.length[t$edge[, 2L] <= length(t$tip.label)] == 0), NA),
            "The branches of the tips must be longer than zero.", "Use unique haplotypes.")
  }
}


#' Arguments that mptp_ci() does not take
#' @keywords internal
#' @noRd
.check_mptp_dots <- function(dots, fun, call = rlang::caller_env()) {
  now <- c(infile = "{.arg infile} is now {.arg tree}, after {.arg bootstraps}.",
           minbrlen = "{.arg minbrlen} is now {.arg minbr}, as in {.fn mptp}.",
           exe = "{.arg exe} is not needed: the delimitation is done by {.fn mptp}.",
           outfolder = "{.arg outfolder} is not needed: no file is written.",
           webserver = "{.arg webserver} is not used: the delimitation is done by {.fn mptp}.")
  nms <- names(dots)
  if (length(dots) && (is.null(nms) || any(nms == ""))) {
    cli::cli_abort("The arguments after {.arg plot_file} must be named.", call = call)
  }
  old <- intersect(nms, names(now))
  bad <- setdiff(nms, c("outgroup", "outgroup_crop", "pvalue", "seed", old))
  if (length(old) || length(bad)) {
    unknown <- c(old, bad)
    cli::cli_abort(c("{cli::qty(length(unknown))}Unknown argument{?s} of {.fn {fun}}: {.arg {unknown}}.",
                     stats::setNames(now[old], rep("i", length(old)))), call = call)
  }
  invisible(dots)
}


#' Delimit the posterior trees and summarise their delimitations
#'
#' @param fit `function(tr)`: a list with `group` (the groups of the tips,
#'   named), `threshold` and `passed`, whether its test is significant.
#' @param tol Tolerance of the ultrametricity.
#' @param tips Must the branches of the tips be longer than zero?
#' @return See `gmyc_ci()`.
#' @keywords internal
#' @noRd
.posterior_ci <- function(posterior, tree, fit, n_trees, haps, consensus, level, n_match,
                          conf_level, plot, delimname, plot_file, title, thr_name,
                          refit, tol, tips = FALSE, call = rlang::caller_env()) {
  n_trees <- .check_n_trees(n_trees, call = call)
  first <- "The posterior trees are the first argument, {.arg posterior}, and the point estimate is {.arg tree}."
  post <- .read_ci_trees(posterior, "posterior", call = call)
  reps <- length(post)
  if (reps < 2L) {
    cli::cli_abort(c("{.arg posterior} must have two or more trees.", "x" = "It has {reps}.",
                     "i" = first), call = call)
  }
  index <- .spaced(reps, n_trees)
  if (length(index) < reps) {
    cli::cli_inform("Using {length(index)} of the {reps} posterior trees, regularly spaced.")
    post <- post[index]
    reps <- length(post)
  }
  est <- NULL
  if (!is.null(tree)) {
    est <- .read_ci_trees(tree, "tree", call = call)
    if (length(est) != 1L) {
      cli::cli_abort(c("{.arg tree} must be one tree.", "x" = "It has {length(est)}.",
                       "i" = first), call = call)
    }
  }
  .check_ci_trees(post, est, name = "posterior tree", needs = "ultrametric trees", ultrametric = tol,
                  long_tips = tips, index = index, call = call)
  opt <- .check_ci_args(consensus, level, n_match, conf_level, delimname, plot_file, reps,
                        arg = "consensus", call = call)
  labs <- if (is.null(est)) post[[1L]]$tip.label else est[[1L]]$tip.label
  if (!is.null(haps)) labs <- labs[labs %in% haps]
  if (!length(labs)) cli::cli_abort("No label of {.arg haps} is in the trees.", call = call)

  o <- NULL
  if (!is.null(est)) {
    o <- fit(est[[1L]])
    if (!o$passed) {
      cli::cli_warn("The likelihood ratio test of {.arg tree} is not significant: its delimitation is one group.")
    }
  }
  res <- .map_trees(post, function(tr) .fit_quietly(fit(tr)))
  .warn_replicates(unlist(lapply(res, function(f) f$warnings)), reps, "posterior trees")
  res <- lapply(res, function(f) f$value)
  failed <- sum(!vapply(res, function(f) f$passed, NA))
  if (failed > 0L) {
    cli::cli_inform("The likelihood ratio test is not significant for {failed} of the {reps} posterior trees, whose delimitation is one group.")
  }

  pick <- function(f) unname(f$group[labs])
  .ci_summary(labs, if (!is.null(o)) pick(o), lapply(res, pick), opt, plot = plot,
              title = title, threshold = c(o$threshold, vapply(res, function(f) f$threshold, 0)),
              thr_name = thr_name, refit = refit, data_name = "tree", boot_name = "posterior trees", index = index)
}


#' Positions of `size` regularly spaced elements out of `n`, the last included
#' @keywords internal
#' @noRd
.spaced <- function(n, size) {
  if (n <= size) return(seq_len(n))
  as.integer(floor(seq_len(size) * n / size + 1e-9))
}


#' Apply a function to each tree, in parallel if the user has chosen a plan
#' @keywords internal
#' @noRd
.map_trees <- function(trees, f) {
  parallel <- requireNamespace("furrr", quietly = TRUE) &&
    requireNamespace("future", quietly = TRUE) &&
    !inherits(future::plan(), "sequential")
  if (!parallel) return(lapply(trees, f))
  furrr::future_map(trees, f, .options = furrr::furrr_options(seed = TRUE))
}


# =============================================================================
# 2. OTHER HELPERS
# =============================================================================


# -- Messages -----------------------------------------------------------------

#' Report a line written by a C++ engine
#'
#' Called from C++ (shared_r.h: r_printf(), r_warnf()) for every line the
#' engines write: type 0 is a message, shown as written
#' (`cli::cli_verbatim()`, which keeps column spacing), 1 a warning. Braces
#' in the text are never interpreted by cli.
#' @keywords internal
#' @noRd
.cpp_message <- function(text, type = 0L) {
  if (identical(type, 1L)) cli::cli_warn("{text}") else cli::cli_verbatim(text)
  invisible(NULL)
}


#' Escape braces for cli
#' @keywords internal
#' @noRd
.cli_esc <- function(x) gsub("}", "}}", gsub("{", "{{", x, fixed = TRUE), fixed = TRUE)


#' Names for a report line: the first `m`, then how many more
#' @keywords internal
#' @noRd
.some_names <- function(x, m = 5L) {
  if (length(x) > m) paste0(paste(x[seq_len(m)], collapse = ", "), " and ", length(x) - m, " more")
  else paste(x, collapse = ", ")
}


# -- Sequence input -----------------------------------------------------------

#' Aligned sequences, from a file or an object
#'
#' The input check of every function that needs an alignment: the path to an
#' aligned FASTA file or a `DNAbin` object. Distance matrices are deliberately
#' rejected.
#'
#' @param hint Further bullets for the "not aligned" error (cli markup).
#' @keywords internal
#' @noRd
.read_aligned_dna <- function(x, arg = "x", hint = NULL) {
  if (!requireNamespace("ape", quietly = TRUE))
    cli::cli_abort("Package {.pkg ape} is required.", call = NULL)

  if (is.character(x) && length(x) == 1L && !is.na(x)) {
    if (!file.exists(x))
      cli::cli_abort("File not found: {.file {x}}.", call = NULL)
    x <- tryCatch(
      ape::read.dna(x, format = "fasta"),
      error = function(e)
        cli::cli_abort(c("{.arg {arg}} could not be read as a FASTA file.",
                         "x" = "{conditionMessage(e)}"), call = NULL)
    )
  } else if (!inherits(x, "DNAbin")) {
    cli::cli_abort(c("{.arg {arg}} must be a path to an aligned FASTA file or a {.cls DNAbin} object.",
                     "x" = "You've supplied an input of class {.cls {class(x)}}; distance matrices are not accepted."),
                   call = NULL)
  }

  if (!is.matrix(x)) {
    # DNAbin objects can be stored in list form (e.g. from ape::read.FASTA())
    # even when every sequence has the same length -- list-vs-matrix is a
    # storage detail, not an alignment property. as.matrix.DNAbin() itself
    # errors iff the sequences actually differ in length, which is the real
    # "not aligned" condition.
    x <- tryCatch(
      as.matrix(x),
      error = function(e)
        cli::cli_abort(c("Sequences in {.arg {arg}} are not aligned (they differ in length).", hint),
                       call = NULL)
    )
  }
  if (is.null(rownames(x)))
    rownames(x) <- paste0("seq", seq_len(nrow(x)))
  x
}


#' Sequences for a distance-based delimitation: aligned, or for kmer_dist()
#'
#' Reads `x` (a FASTA path or a `DNAbin`). If the sequences differ in length
#' (an unaligned FASTA file or `DNAbin` list), or `kmer = TRUE`, returns them
#' ungapped for the k-mer method, with a message when they were found to be
#' unaligned; otherwise the aligned `DNAbin` matrix, as `.read_aligned_dna()`.
#'
#' An alignment is checked with `.check_overlap()`, and unaligned sequences
#' with `.check_overlap_unaligned()`, which place them by their shared
#' k-mers; both stop if two sequences do not overlap.
#'
#' @return A list with `kmer` (logical), either `dna` (aligned matrix) or
#'   `seqs` (named character vector of ungapped upper-case sequences), and
#'   `span` (the sequenced span of each sequence: columns of the
#'   alignment, or approximate positions for unaligned sequences).
#' @keywords internal
#' @noRd
.delim_input <- function(x, kmer = FALSE, arg = "x", call = rlang::caller_env()) {
  if (!is.logical(kmer) || length(kmer) != 1L || is.na(kmer)) {
    cli::cli_abort("{.arg kmer} must be {.code TRUE} or {.code FALSE}.", call = call)
  }
  if (is.character(x) && length(x) == 1L && !is.na(x)) {
    if (!file.exists(x)) cli::cli_abort("File not found: {.file {x}}.", call = call)
    x <- tryCatch(ape::read.FASTA(x, type = "DNA"),
                  error = function(e) cli::cli_abort(c("{.arg {arg}} could not be read as a FASTA file.",
                                                       "x" = "{conditionMessage(e)}"), call = call))
  } else if (!inherits(x, "DNAbin")) {
    cli::cli_abort(c("{.arg {arg}} must be a path to a FASTA file or a {.cls DNAbin} object.",
                     "x" = "You've supplied an input of class {.cls {class(x)}}; distance matrices are not accepted."),
                   call = call)
  }
  unaligned <- !is.matrix(x) && length(unique(lengths(x))) > 1L
  if (unaligned) {
    cli::cli_inform(c("i" = "The sequences of {.arg {arg}} are not aligned (they differ in length).",
                      "i" = "Computing the distances with {.fn kmer_dist} (k-mers and pairwise alignment)."))
    if (is.null(names(x))) names(x) <- paste0("seq", seq_along(x))
    seqs <- .unaligned_seqs(x, arg = arg)
    span <- .check_overlap_unaligned(seqs, arg = arg, call = call)
    return(list(kmer = TRUE, seqs = seqs, span = span))
  }
  # an alignment: every pair of sequences must overlap, with k-mers or not
  dna <- .read_aligned_dna(x, arg = arg)
  span <- .check_overlap(dna, arg = arg, call = call)
  if (kmer) return(list(kmer = TRUE, seqs = .unaligned_seqs(dna, arg = arg), span = span))
  list(kmer = FALSE, dna = dna, span = span)
}


#' Ungapped upper-case sequences from the inputs of kmer_dist()
#'
#' @return A named character vector, one sequence per element.
#' @keywords internal
#' @noRd
.unaligned_seqs <- function(x, arg = "x") {
  if (is.character(x) && length(x) == 1L && !is.na(x) && file.exists(x)) {
    x <- tryCatch(ape::read.FASTA(x, type = "DNA"),
                  error = function(e) cli::cli_abort(c("{.arg {arg}} could not be read as a FASTA file.",
                                                       "x" = "{conditionMessage(e)}"), call = NULL))
  }
  if (inherits(x, "DNAbin")) {
    ch <- as.character(if (is.matrix(x)) as.list(x) else x)
    if (!is.list(ch)) ch <- list(ch)
    seqs <- vapply(ch, function(s) paste(s, collapse = ""), character(1))
    names(seqs) <- names(ch)
  } else if (is.character(x)) {
    seqs <- x
  } else {
    cli::cli_abort("{.arg {arg}} must be a {.cls DNAbin} object, a path to a FASTA file or a named character vector, not {.cls {class(x)}}.",
                   call = NULL)
  }
  if (is.null(names(seqs)) || anyNA(names(seqs)) || any(names(seqs) == "")) {
    cli::cli_abort("The sequences of {.arg {arg}} must be named.", call = NULL)
  }
  if (anyDuplicated(names(seqs))) {
    cli::cli_abort(c("Sequence names must be unique.",
                     "x" = "Duplicated: {.val {unique(names(seqs)[duplicated(names(seqs))])}}"), call = NULL)
  }
  seqs <- toupper(gsub("[-.]", "", seqs))
  if (anyNA(seqs) || any(grepl("[^ACGTURYSWKMBDHVN?]", seqs))) {
    cli::cli_abort("{.arg {arg}} holds characters that are not IUPAC nucleotide codes.", call = NULL)
  }
  seqs
}


#' Treat the missing ends of each sequence as missing (N)
#'
#' The ends outside the sequenced span of `.seq_span()` (runs of `-`, `?`
#' or `N`) become `n`, so that gaps there are not counted as deletions.
#' @keywords internal
#' @noRd
.end_gaps_missing <- function(dna) {
  ch <- as.character(dna)
  sp <- .seq_span(dna)
  cols <- col(ch)
  ends <- cols < sp$start | cols > sp$end        # start, end recycled by row
  ends[is.na(ends)] <- TRUE
  ch[ends] <- "n"
  ape::as.DNAbin(ch)
}


# -- Overlap of the sequences -------------------------------------------------

#' Sequenced span of each aligned sequence
#'
#' The 5' and 3' ends of an aligned sequence that hold only `-`, `?` or `N`
#' are missing data (not sequenced); in a clean alignment they are `-`.
#' Within the span, `-` is a deletion and `?` or `N` an ambiguous base (in a
#' clean alignment `N`).
#'
#' @param dna Aligned `DNAbin` matrix, with row names.
#' @return A data frame with `label`, `start` and `end` (the columns of the
#'   first and last base; `NA` for a sequence without a base), `end_ambig`
#'   (`?` or `N` in the missing ends) and `inner_q` (`?` within the span).
#' @keywords internal
#' @noRd
.seq_span <- function(dna) {
  ch <- toupper(as.character(dna))
  if (!is.matrix(ch)) ch <- matrix(ch, nrow = 1L)
  nc <- ncol(ch)
  base <- ch != "-" & ch != "?" & ch != "N"
  has <- rowSums(base) > 0L
  start <- max.col(base + 0L, ties.method = "first")
  end <- nc + 1L - max.col(base[, nc:1L, drop = FALSE] + 0L, ties.method = "first")
  start[!has] <- NA_integer_
  end[!has] <- NA_integer_
  cols <- col(ch)
  inside <- cols >= start & cols <= end          # start, end recycled by row
  inside[is.na(inside)] <- FALSE
  lab <- rownames(dna)
  if (is.null(lab)) lab <- paste0("seq", seq_len(nrow(ch)))
  data.frame(label = lab, start = as.integer(start), end = as.integer(end),
             end_ambig = rowSums((ch == "?" | ch == "N") & !inside) > 0L,
             inner_q = rowSums(ch == "?" & inside) > 0L,
             row.names = NULL, stringsAsFactors = FALSE)
}


#' Stop if any two sequences of an alignment do not overlap
#'
#' Two aligned sequences overlap when their sequenced spans (see
#' `.seq_span()`) share at least one column; otherwise their distance is
#' undefined. The non-overlapping pairs form a graph; sequences with the
#' same set of non-overlapping partners form a group, and the report lists
#' the groups, which groups do not overlap which, and the largest set of
#' sequences that all overlap one another (those covering the most covered
#' column: spans that overlap pairwise share a column).
#'
#' Also informs when `?` or `N` code the missing ends (best coded `-`) or
#' `?` codes ambiguous bases within a sequence (best coded `N`), and stops
#' if a sequence has no base.
#'
#' @param dna Aligned `DNAbin` matrix, with row names.
#' @param arg Name of the argument, for the messages.
#' @return The span table of `.seq_span()`, invisibly.
#' @keywords internal
#' @noRd
.check_overlap <- function(dna, arg = "x", call = rlang::caller_env()) {
  sp <- .seq_span(dna)
  lab <- sp$label
  if (any(sp$end_ambig)) {
    n_amb <- sum(sp$end_ambig)
    cli::cli_inform(c("i" = "{n_amb} sequence{?s} of {.arg {arg}} {cli::qty(n_amb)}{?has/have} {.val ?} or {.val N} at {?its/their} 5' or 3' end: taken as missing data (the ends of an aligned sequence are best coded {.val -})."))
  }
  if (any(sp$inner_q)) {
    n_q <- sum(sp$inner_q)
    cli::cli_inform(c("i" = "{n_q} sequence{?s} of {.arg {arg}} {cli::qty(n_q)}{?has/have} {.val ?} within {cli::qty(n_q)}{?it/them}: taken as ambiguous bases (best coded {.val N})."))
  }
  empty <- is.na(sp$start)
  if (any(empty)) {
    n_e <- sum(empty)
    cli::cli_abort(c("{n_e} sequence{?s} of {.arg {arg}} {cli::qty(n_e)}{?has/have} no base (only {.val -}, {.val ?} or {.val N}).",
                     "x" = "{.val {lab[empty]}}",
                     "i" = "Remove {cli::qty(n_e)}{?it/them} (for example with {.fn drop_sequences}) and run again."),
                   call = call)
  }

  .stop_if_apart(lab, sp$start, sp$end, arg = arg, call = call)
  invisible(sp)
}


#' Stop if any two spans do not overlap, with the report of the groups
#'
#' @param lab Sequence names.
#' @param s,e First and last site (or position) of each sequence.
#' @param where How the sites are named in the report.
#' @param note An extra line for the report, or `NULL`.
#' @keywords internal
#' @noRd
.stop_if_apart <- function(lab, s, e, arg = "x", call = rlang::caller_env(),
                           where = "sites", note = NULL) {
  n <- length(s)
  right <- n - findInterval(e, sort(s))       # sequences starting after this one ends
  if (!any(right > 0L)) return(invisible(NULL))
  left <- findInterval(s - 1L, sort(e))       # sequences ending before this one starts
  n_pairs <- sum(right)

  # sequences with the same counts have the same non-overlapping partners
  inv <- which(right > 0L | left > 0L)
  key <- paste(right[inv], left[inv])
  grp_first <- tapply(s[inv], key, min)
  keys <- names(sort(grp_first))
  members <- lapply(keys, function(k) inv[key == k])
  rep_i <- vapply(members, `[`, integer(1), 1L)
  apart <- outer(e[rep_i], s[rep_i], `<`)
  apart <- apart | t(apart)
  ng <- length(keys)

  lines <- vapply(seq_len(ng), function(g) {
    m <- members[[g]]
    sprintf("Group %d: %d sequence%s, %s %d-%d (%s); does not overlap group%s %s.",
            g, length(m), if (length(m) > 1L) "s" else "", where, min(s[m]), max(e[m]),
            .some_names(lab[m]), if (sum(apart[g, ]) > 1L) "s" else "",
            paste(which(apart[g, ]), collapse = ", "))
  }, character(1))
  max_lines <- 10L
  if (ng > max_lines) {
    lines <- c(lines[seq_len(max_lines)], sprintf("... and %d more groups.", ng - max_lines))
  }

  top <- max(e)
  cover <- cumsum(tabulate(s, top + 1L) - tabulate(e + 1L, top + 1L))
  best <- which.max(cover)
  keep <- s <= best & e >= best
  left_out <- .some_names(lab[!keep], 10L)
  msg <- c(
    "{n_pairs} pair{?s} of sequences of {.arg {arg}} {cli::qty(n_pairs)}do{?es/} not overlap (one ends before the other begins), so {cli::qty(n_pairs)}{?its/their} distance{?s} can't be computed.",
    "Groups of sequences that do not overlap:",
    stats::setNames(.cli_esc(lines), rep("*", length(lines))),
    "i" = "Remove one group of each pair that does not overlap (for example with {.fn drop_sequences}), and run again.",
    "i" = "The largest set of sequences that all overlap one another has {sum(keep)} of the {n} (those covering {sub('s$', '', where)} {best}); it leaves out {left_out}."
  )
  if (!is.null(note)) msg <- c(msg, "i" = .cli_esc(note))
  cli::cli_abort(msg, call = call)
}


#' Warn about pairs of aligned sequences that overlap by few sites
#'
#' @param span The span table of `.check_overlap()`.
#' @param min_overlap Minimum number of columns.
#' @param method Name of the method, for the message.
#' @keywords internal
#' @noRd
.warn_short_overlap <- function(span, min_overlap, arg = "x", method = "TCS") {
  if (is.null(span) || min_overlap <= 0 || nrow(span) < 2L) return(invisible(NULL))
  s <- span$start
  e <- span$end
  ov <- outer(e, e, pmin) - outer(s, s, pmax) + 1L
  short <- ov < min_overlap & upper.tri(ov)
  if (!any(short)) return(invisible(NULL))
  idx <- which(short, arr.ind = TRUE)
  o <- order(ov[idx])
  idx <- idx[o, , drop = FALSE]
  shown <- utils::head(seq_len(nrow(idx)), 10L)
  lines <- sprintf("%s and %s: %d site%s", span$label[idx[shown, 1]], span$label[idx[shown, 2]],
                   ov[idx[shown, , drop = FALSE]], ifelse(ov[idx[shown, , drop = FALSE]] == 1L, "", "s"))
  if (nrow(idx) > length(shown)) lines <- c(lines, sprintf("... and %d more pairs.", nrow(idx) - length(shown)))
  cli::cli_warn(c(
    "{nrow(idx)} pair{?s} of sequences of {.arg {arg}} {cli::qty(nrow(idx))}overlap{?s/} by fewer than {min_overlap} sites.",
    "i" = "{method} counts differences, so a short overlap gives few differences and can join sequences that belong to different networks.",
    stats::setNames(.cli_esc(lines), rep("*", length(lines)))
  ))
  invisible(idx)
}


#' Stop if a distance matrix has pairs without a distance
#'
#' For the functions that take distances rather than sequences. Pairs with
#' an `NA` or `NaN` distance (usually sequences that do not overlap in the
#' alignment) form a graph; sequences with the same set of such partners
#' form a group, and the report lists the groups and which groups have no
#' distance to which.
#'
#' @param d A `dist` object.
#' @keywords internal
#' @noRd
.check_dist_defined <- function(d, arg = "distobj", call = rlang::caller_env()) {
  if (!anyNA(d)) return(invisible(NULL))
  m <- is.na(as.matrix(d))
  diag(m) <- FALSE
  lab <- rownames(m)
  if (is.null(lab)) lab <- as.character(seq_len(nrow(m)))
  n_pairs <- sum(m[upper.tri(m)])
  inv <- which(rowSums(m) > 0L)
  key <- apply(m[inv, , drop = FALSE], 1L, function(r) paste(which(r), collapse = ","))
  keys <- unique(key)
  members <- lapply(keys, function(k) inv[key == k])
  rep_i <- vapply(members, `[`, integer(1), 1L)
  apart <- m[rep_i, rep_i, drop = FALSE]
  ng <- length(keys)
  lines <- vapply(seq_len(ng), function(g) {
    mm <- members[[g]]
    sprintf("Group %d: %d sequence%s (%s); no distance to group%s %s.",
            g, length(mm), if (length(mm) > 1L) "s" else "", .some_names(lab[mm]),
            if (sum(apart[g, ]) > 1L) "s" else "", paste(which(apart[g, ]), collapse = ", "))
  }, character(1))
  if (ng > 10L) lines <- c(lines[1:10], sprintf("... and %d more groups.", ng - 10L))
  cli::cli_abort(c(
    "{n_pairs} pair{?s} of sequences in {.arg {arg}} {cli::qty(n_pairs)}{?has/have} no distance ({.val NA} or {.val NaN}), usually because the sequences do not overlap in the alignment.",
    "Groups of sequences without a distance between them:",
    stats::setNames(.cli_esc(lines), rep("*", length(lines))),
    "i" = "Remove one group of each pair from the alignment (for example with {.fn drop_sequences}), and compute the distances again."
  ), call = call)
}


#' Place unaligned sequences on one axis and check that they overlap
#'
#' Unaligned sequences have no common columns, so their positions are
#' inferred. The most common offset of the k-mers (k = 8) that two
#' sequences share places one against the other; it counts only when at
#' least `min_support` k-mers agree on it (chance matches between sequences
#' that do not overlap scatter over offsets, rarely more than one at the
#' same offset, whereas sequences up to about 35 percent apart keep many).
#' These pairs are the edges of a graph: from the longest sequence, a
#' maximum spanning tree (by support) gives each sequence its start. A
#' sequence that no such edge reaches is aligned against the longest
#' sequence (overlap alignment over every diagonal, scores `scores`), as it
#' is and reverse-complemented; it is placed if the alignment covers at
#' least `min_sites` sites with at most `max_p` differences (gap sites
#' counted as differences), and its own k-mer partners are then placed from
#' it. A sequence that shares more k-mers with another when
#' reverse-complemented (k-mers of inverted repeats can place it) is
#' reversed if its reverse complement aligns to that sequence, better than
#' it does. Reversed sequences (the minority orientation) and sequences
#' still not placed stop the analysis. Otherwise the spans (from the first
#' to the last base that is not `N` or `?`) go through the same check as an
#' alignment.
#'
#' @param seqs Named character vector of ungapped upper-case sequences.
#' @return A data frame with `label`, `start`, `end` (approximate
#'   positions, 1 at the first position of any sequence) and `placed`
#'   (`"root"`, `"kmer"` or `"alignment"`), invisibly.
#' @keywords internal
#' @noRd
.check_overlap_unaligned <- function(seqs, arg = "x", call = rlang::caller_env(),
                                     k = 8L, min_support = 4L, min_sites = 50L, max_p = 0.4,
                                     scores = c(1L, -1L, -4L, -1L)) {
  lab <- names(seqs)
  n <- length(seqs)
  len <- nchar(seqs)
  first <- as.integer(regexpr("[^N?]", seqs))                  # 1-based; -1 if none
  last <- len - nchar(sub(".*[^N?]", "", seqs))                # without trailing N or ?
  empty <- first < 0L
  if (any(empty)) {
    n_e <- sum(empty)
    cli::cli_abort(c("{n_e} sequence{?s} of {.arg {arg}} {cli::qty(n_e)}{?has/have} no base (only {.val N} or {.val ?}).",
                     "x" = "{.val {lab[empty]}}",
                     "i" = "Remove {cli::qty(n_e)}{?it/them} (for example with {.fn drop_sequences}) and run again."),
                   call = call)
  }
  blen <- last - first + 1L
  if (n < 2L) {
    return(invisible(data.frame(label = lab, start = 1L, end = blen, placed = "root")))
  }

  ko <- .Call(kmer_offsets_call, unname(seqs), as.integer(k))
  sym <- function(v) { m <- matrix(0L, n, n); m[lower.tri(m)] <- v; m + t(m) }
  S0 <- sym(ko$support)                        # forward support
  R0 <- sym(ko$support_rc)                     # support with one reverse-complemented
  O <- matrix(0L, n, n)                        # O[i, j]: position in j minus position in i
  O[lower.tri(O)] <- ko$offset
  O[upper.tri(O)] <- -t(O)[upper.tri(O)]
  aligns <- function(a, b) {                   # overlap alignment of b against a
    al <- .Call(kmer_align_call, a, b, as.integer(scores))
    p <- if (al[2L] + al[4L] > 0) (al[3L] + al[4L]) / (al[2L] + al[4L]) else 1
    list(ok = al[2L] >= min_sites && p <= max_p, p = p, offset = al[1L])
  }
  root <- which.max(blen)

  # ---- 1. orientation. Each pair votes forward or reverse by its larger
  # support; a maximum spanning tree on the margin |forward - reverse|
  # propagates the orientation (k-mers of inverted repeats give small
  # margins). The minority orientation is confirmed by alignment.
  M <- abs(S0 - R0)
  M[pmax(S0, R0) < min_support] <- 0L
  sg <- sign(S0 - R0)
  orient <- rep(NA_integer_, n)                # 1: as the longest; -1: reverse complement
  orient[root] <- 1L
  bm <- M[root, ]
  par <- rep(root, n)
  repeat {
    cand <- which(is.na(orient) & bm > 0)
    if (!length(cand)) break
    v <- cand[which.max(bm[cand])]
    orient[v] <- orient[par[v]] * sg[par[v], v]
    upd <- M[v, ] > bm & is.na(orient)
    bm[upd] <- M[v, upd]
    par[upd] <- v
  }
  known <- !is.na(orient)
  major <- if (sum(orient[known] == -1L) > sum(orient[known] == 1L)) -1L else 1L
  rev <- logical(n)
  for (v in which(known & orient != major)) {  # confirm against a partner of the majority
    mates <- which(known & orient == major)
    w <- mates[which.max(pmax(S0[v, mates], R0[v, mates]))]
    rv <- aligns(seqs[[w]], .revcomp_chr(seqs[[v]]))
    if (!rv$ok) next
    fv <- aligns(seqs[[w]], seqs[[v]])
    if (!fv$ok || rv$p < fv$p) rev[v] <- TRUE
  }
  .stop_reversed <- function(rev) {
    n_r <- sum(rev)
    cli::cli_abort(c(
      "{n_r} sequence{?s} of {.arg {arg}} {cli::qty(n_r)}{?is/are} in the opposite orientation to the others (reverse complement).",
      "x" = "{.val {lab[rev]}}",
      "i" = "Reverse-complement {cli::qty(n_r)}{?it/them} (for example with {.fn ape::complement}) and run again."
    ), call = call)
  }
  if (any(rev)) .stop_reversed(rev)

  # ---- 2. placement: a maximum spanning tree on the forward support, from
  # the longest sequence; a sequence it does not reach is aligned against
  # the longest, as it is and reverse-complemented
  S <- S0
  S[S < min_support] <- 0L
  start <- rep(NA_real_, n)                    # position of the first character of each sequence
  placed <- rep(NA_character_, n)
  failed <- logical(n)
  best <- numeric(n)
  parent <- integer(n)
  add <- function(v) {
    upd <- S[v, ] > best & is.na(placed)
    best[upd] <<- S[v, upd]
    parent[upd] <<- v
  }
  start[root] <- 0
  placed[root] <- "root"
  add(root)
  by_len <- order(-blen)
  repeat {
    cand <- which(is.na(placed) & best > 0)
    if (length(cand)) {
      v <- cand[which.max(best[cand])]
      p <- parent[v]
      start[v] <- start[p] - O[p, v]
      placed[v] <- "kmer"
      add(v)
      next
    }
    rest <- by_len[is.na(placed[by_len]) & !failed[by_len]]
    if (!length(rest)) break
    u <- rest[1L]
    fw <- aligns(seqs[[root]], seqs[[u]])
    if (fw$ok) {
      start[u] <- start[root] - fw$offset
      placed[u] <- "alignment"
      add(u)
    } else {
      if (aligns(seqs[[root]], .revcomp_chr(seqs[[u]]))$ok) rev[u] <- TRUE
      failed[u] <- TRUE
    }
  }
  if (any(rev)) .stop_reversed(rev)

  lost <- is.na(placed)
  if (any(lost)) {
    n_l <- sum(lost)
    cli::cli_abort(c(
      "{n_l} sequence{?s} of {.arg {arg}} could not be placed against the others, so {cli::qty(n_l)}{?its/their} overlap with them is unknown.",
      "x" = "{.val {lab[lost]}}",
      "i" = "{cli::qty(n_l)}{?It shares/They share} fewer than {min_support} k-mers at one offset with every placed sequence, and {cli::qty(n_l)}{?does/do} not align to the longest sequence ({.val {lab[root]}}), in either orientation, over at least {min_sites} sites with at most {100 * max_p}% differences.",
      "i" = "{cli::qty(n_l)}{?It/They} may not overlap the others, come from another region or gene, or be too divergent. Remove {cli::qty(n_l)}{?it/them} (for example with {.fn drop_sequences}), or align the sequences and use the alignment."
    ), call = call)
  }
  n_al <- sum(placed == "alignment")
  if (n_al) {
    cli::cli_inform(c("i" = "{n_al} sequence{?s} of {.arg {arg}} placed by alignment against the longest sequence ({.val {lab[root]}}), as {cli::qty(n_al)}{?it shares/they share} too few k-mers with the others."))
  }

  s <- start + first
  e <- start + last
  shift <- 1 - min(s)
  s <- as.integer(s + shift)
  e <- as.integer(e + shift)
  .stop_if_apart(lab, s, e, arg = arg, call = call, where = "positions",
                 note = "The sequences are not aligned: positions are approximate, from the offsets of their shared k-mers.")
  invisible(data.frame(label = lab, start = s, end = e, placed = placed, row.names = NULL,
                       stringsAsFactors = FALSE))
}


#' Reverse complement of a sequence string (IUPAC codes)
#' @keywords internal
#' @noRd
.revcomp_chr <- function(x) {
  chartr("ACGTURYKMBDHVN?", "TGCAAYRMKVHDBN?", intToUtf8(rev(utf8ToInt(x))))
}


# -- Distances and clustering -------------------------------------------------

#' Pairwise distances from the C++ distance engine
#'
#' @param x Aligned \code{DNAbin} or path to an aligned FASTA file.
#' @param model \code{"simple"}, \code{"JC69"}, \code{"K80"} or \code{"TN93"},
#'   as in [abgd()].
#' @param ts_tv,k80_method As in [abgd()].
#' @param counts If \code{TRUE}, also return the integer matrices
#'   \code{diff} (sites counted as a difference) and \code{sites} (sites with
#'   no gap or N in either sequence; the diagonal holds each sequence's own
#'   count) and \code{gap_base} (sites where one sequence has a gap and the
#'   other a base, for gaps as a fifth state), \code{acgt_sites} (sites
#'   where both have A, C, G or T) and \code{acgt_diff} (those that differ),
#'   the counts of a raw p-distance with pairwise deletion (only with
#'   \code{acgt = TRUE}).
#' @param acgt With \code{counts}, also return \code{acgt_sites} and
#'   \code{acgt_diff} (extra cost).
#' @return A list with the numeric matrix \code{dist} and, if requested,
#'   \code{diff}, \code{sites}, \code{gap_base}, \code{acgt_sites} and
#'   \code{acgt_diff}; all with sequence names as dimnames.
#' @keywords internal
#' @noRd
.dna_dist <- function(x, model = "JC69", ts_tv = 2, k80_method = c("formula", "ml"),
                      counts = FALSE, acgt = FALSE) {
  k80_method <- match.arg(k80_method)
  method_int <- switch(model,
    "K80"    = if (k80_method == "ml") 0L else 4L,
    "JC69"   = 1L,
    "TN93"   = 2L,
    "simple" = 3L,
    cli::cli_abort("{.arg model} must be {.val K80}, {.val JC69}, {.val TN93} or {.val simple}.", call = NULL)
  )
  dna <- .read_aligned_dna(x)
  labs <- rownames(dna)
  if (anyDuplicated(labs))
    cli::cli_abort(c("Sequence names must be unique.",
                     "x" = "Duplicated: {.val {unique(labs[duplicated(labs)])}}"), call = NULL)

  ch <- toupper(as.character(dna))
  ch[ch == "?"] <- "N"   # ape's unknown base
  seqs <- apply(ch, 1L, paste, collapse = "")

  utils::capture.output(   # the engine reports progress on the console
    res <- .Call(dist_call, unname(seqs), labs, method_int,
                 as.double(ts_tv),
                 if (!isTRUE(counts)) 0L else if (isTRUE(acgt)) 2L else 1L)
  )
  dn <- list(labs, labs)
  dimnames(res$dist) <- dn
  if (isTRUE(counts)) {
    dimnames(res$diff) <- dn
    dimnames(res$sites) <- dn
    dimnames(res$gap_base) <- dn
    if (isTRUE(acgt)) {
      dimnames(res$acgt_sites) <- dn
      dimnames(res$acgt_diff) <- dn
    } else {
      res$acgt_sites <- NULL
      res$acgt_diff <- NULL
    }
    res
  } else {
    res["dist"]
  }
}


#' Distances of asap() for an alignment
#' @keywords internal
#' @noRd
.asap_dist <- function(x, model = "simple", pairwise.deletion = TRUE) {
  mat <- if (model == "simple") .dist_simple(x)
         else as.matrix(ape::dist.dna(x, model = model, pairwise.deletion = pairwise.deletion))
  mat[!is.finite(mat)] <- 0
  mat
}


#' Simple distance of ASAP
#'
#' Faithful to distancesimple() in oldfns.c: d(a, b) = v / (L - ncor), with no
#' Laplace correction, as in the original. Runs in C++.
#' @keywords internal
#' @noRd
.dist_simple <- function(dnabin) {
  mat_char <- toupper(as.character(as.matrix(dnabin)))
  taxa     <- rownames(mat_char)
  nseq     <- nrow(mat_char)
  L        <- ncol(mat_char)

  # Flat vector of ASCII codes (row-major: sequence a × position i)
  seq_ints <- utf8ToInt(
    paste(apply(mat_char, 1L, paste, collapse = ""), collapse = "")
  )

  # Call C: returns npairs = nseq*(nseq-1)/2 distances
  dist_vec <- .Call(asap_dist_call,
                    as.integer(seq_ints),
                    as.integer(nseq),
                    as.integer(L))

  # Rebuild symmetric matrix (order a>b, a*(a-1)/2+b zero-based)
  d_mat <- matrix(0.0, nseq, nseq, dimnames = list(taxa, taxa))
  k <- 1L
  for (a in seq_len(nseq)) {
    for (b in seq_len(a - 1L)) {
      d_mat[a, b] <- d_mat[b, a] <- dist_vec[k]
      k <- k + 1L
    }
  }
  d_mat
}


#' k-mer distances for a delimitation method
#'
#' @param kmer_args List of `k`, `threshold`, `band` and `scores` for
#'   [kmer_dist()].
#' @param fill Replace the distances that are not finite (pairs too
#'   divergent for the model, or without comparable sites) by the largest
#'   finite distance, with a message.
#' @return The list of `.kmer_run()` plus `dist`, the square matrix of
#'   distances.
#' @keywords internal
#' @noRd
.delim_kmer <- function(seqs, kmer_args = list(), model = "raw", indels = "ignore",
                        counts = FALSE, fill = TRUE, threshold_min = NULL,
                        call = rlang::caller_env()) {
  if (!is.list(kmer_args) || (length(kmer_args) && (is.null(names(kmer_args)) ||
      !all(names(kmer_args) %in% c("k", "threshold", "band", "scores"))))) {
    cli::cli_abort(c("{.arg kmer_args} must be a named list of arguments of {.fn kmer_dist}.",
                     "i" = "Allowed: {.arg k}, {.arg threshold}, {.arg band}, {.arg scores}."), call = call)
  }
  if (!is.null(threshold_min) && is.null(kmer_args$threshold)) {
    kmer_args$threshold <- max(0.08, threshold_min)
  }
  settings <- do.call(.kmer_settings, c(kmer_args, list(call = call)))
  if (length(seqs) < 2L) cli::cli_abort("At least two sequences are needed.", call = call)
  res <- .kmer_run(seqs, settings, model = model, indels = indels, counts = counts)
  .kmer_report(res, settings)
  d <- res$d
  bad <- !is.finite(d)
  if (fill && any(bad)) {
    top <- if (any(!bad)) max(d[!bad]) else 1
    cli::cli_inform(c("!" = "{sum(bad)} pair{?s} without a finite {model} distance (too divergent, or nothing to compare) {?was/were} given the largest distance, {signif(top, 4)}."))
    d[bad] <- top
  }
  res$dist <- .kmer_matrix(d, res$labels)
  res$settings <- settings
  res
}


#' Checked settings of the k-mer and alignment steps
#'
#' @return A list with `k`, `threshold`, `band` and `scores` (in the order
#'   match, mismatch, gap_open, gap_extend).
#' @keywords internal
#' @noRd
.kmer_settings <- function(k = 8, threshold = 0.08, band = 16,
                           scores = c(match = 2, mismatch = -5, gap_open = -12, gap_extend = -2),
                           call = rlang::caller_env()) {
  if (!is.numeric(k) || length(k) != 1L || is.na(k) || k != round(k) || k < 3 || k > 32) {
    cli::cli_abort("{.arg k} must be a whole number between 3 and 32.", call = call)
  }
  if (!is.numeric(threshold) || length(threshold) != 1L || is.na(threshold) || threshold < 0) {
    cli::cli_abort("{.arg threshold} must be a single non-negative number (or {.code Inf}).", call = call)
  }
  if (!is.numeric(band) || length(band) != 1L || is.na(band) || band != round(band) || band < 0) {
    cli::cli_abort("{.arg band} must be a non-negative whole number.", call = call)
  }
  nm <- c("match", "mismatch", "gap_open", "gap_extend")
  if (!is.numeric(scores) || !setequal(names(scores), nm) || anyNA(scores) ||
      any(scores != round(scores))) {
    cli::cli_abort("{.arg scores} must be a named vector of whole numbers: {.val {nm}}.", call = call)
  }
  scores <- scores[nm]
  if (scores[["match"]] <= 0 || any(scores[-1] >= 0)) {
    cli::cli_abort("{.arg scores}: {.field match} must be positive and the others negative.", call = call)
  }
  list(k = as.integer(k), threshold = as.double(threshold), band = as.integer(band), scores = scores)
}


#' Run the k-mer and alignment engine
#'
#' @param seqs Named character vector of ungapped upper-case sequences.
#' @return The list of `kmer_dist_call()` (vectors in `dist` order) plus
#'   `labels` and `lengths` (the sequence lengths).
#' @keywords internal
#' @noRd
.kmer_run <- function(seqs, settings, model = "raw", indels = "ignore", counts = FALSE) {
  res <- .Call(kmer_dist_call, unname(seqs), settings$k, settings$threshold,
               settings$band, as.integer(settings$scores), as.integer(indels == "count"),
               match(model, c("raw", "JC69", "K80", "TN93")) - 1L, as.integer(counts))
  res$labels <- names(seqs)
  res$lengths <- nchar(seqs)
  res
}


#' Square matrix, with the sequence names, from a vector in `dist` order
#' @keywords internal
#' @noRd
.kmer_matrix <- function(v, labels, diag = 0) {
  n <- length(labels)
  m <- matrix(diag, n, n, dimnames = list(labels, labels))
  m[lower.tri(m)] <- v
  m[upper.tri(m)] <- t(m)[upper.tri(m)]
  m
}


#' Report the number of pairs aligned
#' @keywords internal
#' @noRd
.kmer_report <- function(res, settings) {
  n <- length(res$labels)
  n_pairs <- length(res$p)
  n_al <- sum(res$aligned)
  n_none <- sum(!res$aligned & res$p >= 1, na.rm = TRUE)
  cli::cli_inform(c("i" = "{n} sequences, {n_pairs} pair{?s}: {n_al} aligned (k-mer distance <= {settings$threshold}), {n_pairs - n_al} from {settings$k}-mers{if (n_none) paste0(' (', n_none, ' sharing none)') else ''}."))
}


#' Connected components of a graph
#'
#' @param n Number of nodes.
#' @param from,to Integer vectors of 1-based edge ends.
#' @return Integer vector of length \code{n}: the component of each node,
#'   numbered in order of first appearance.
#' @keywords internal
#' @noRd
.components <- function(n, from = integer(0), to = integer(0)) {
  .Call(components_call, as.integer(n), as.integer(from), as.integer(to))
}


#' Single-linkage groups at a threshold
#'
#' Two sequences are in the same group when a chain of pairs with distance
#' \code{<= threshold} (or \code{< threshold} if \code{strict}) links them.
#'
#' @param d Square distance matrix or \code{dist} object.
#' @param threshold Numeric threshold.
#' @param strict Use \code{<} instead of \code{<=}.
#' @return Integer vector of groups, named by the labels of \code{d}.
#' @keywords internal
#' @noRd
.single_linkage <- function(d, threshold, strict = FALSE) {
  d <- as.matrix(d)
  if (nrow(d) != ncol(d)) cli::cli_abort("{.arg d} must be a square distance matrix.", call = NULL)
  linked <- if (strict) d < threshold else d <= threshold
  linked[lower.tri(linked, diag = TRUE)] <- FALSE
  e <- which(linked, arr.ind = TRUE)
  g <- .components(nrow(d), e[, 1L], e[, 2L])
  names(g) <- rownames(d)
  g
}


#' First local minimum of a distance matrix
#'
#' @param d A `dist` object without undefined distances.
#' @return The first local minimum of `spider::localMinima()`, or `NA` if
#'   there is none.
#' @keywords internal
#' @noRd
.first_local_min <- function(d) {
  # quietly(): localMinima() prints its result
  res <- purrr::quietly(spider::localMinima)(d)$result$localMinima
  if (length(res)) res[[1]] else NA_real_
}


# -- Bootstrap alignments -----------------------------------------------------

#' Check the block length of a bootstrap
#' @keywords internal
#' @noRd
.check_block <- function(block, n_col, call = rlang::caller_env()) {
  if (!is.numeric(block) || length(block) != 1L || is.na(block) || block < 1 ||
      block != round(block) || block > n_col) {
    cli::cli_abort(c("{.arg block} must be a whole number between 1 and the number of columns ({n_col}).",
                     "x" = "You've supplied {.val {block}}."), call = call)
  }
  invisible(as.integer(block))
}


#' Draw bootstrap alignments until one can be kept
#'
#' @param dist_fun Optional function computing the distances of a bootstrap
#'   alignment; a draw whose distances include `NA` or `NaN` is discarded too.
#' @param max_tries Discarded draws allowed before stopping.
#' @return A list with `dna`, `dist` (`NULL` without `dist_fun`) and
#'   `discarded`, the number of draws discarded for each reason (`empty`: a
#'   sequence kept no column; `apart`: two sequences kept no column in
#'   common; `undefined`: a pair had no distance).
#' @keywords internal
#' @noRd
.boot_draw <- function(dna, span, block = 1, dist_fun = NULL, max_tries = 10L,
                       call = rlang::caller_env()) {
  discarded <- c(empty = 0L, apart = 0L, undefined = 0L)
  repeat {
    b <- .boot_alignment(dna, span, block)
    d <- NULL
    if (b$ok && !is.null(dist_fun)) {
      d <- dist_fun(b$dna)
      if (anyNA(d)) b$reason <- "undefined"
    }
    if (is.null(b$reason)) return(list(dna = b$dna, dist = d, discarded = discarded))
    discarded[b$reason] <- discarded[b$reason] + 1L
    if (sum(discarded) >= max_tries) .stop_fragile(span, discarded, max_tries, call = call)
  }
}


#' One bootstrap alignment, checked for overlap
#'
#' The columns are drawn with replacement, singly (`sample.int()`, as
#' before) or in blocks, and the bootstrap alignment keeps them in the order
#' drawn. Whether two sequences still overlap depends only on which columns
#' were drawn: they do if a drawn column lies within both of their spans in
#' the original (`span`, from `.check_overlap()`). The drawn columns are
#' sorted for this check alone, so it is a binary search per sequence and
#' costs no pass over the sequences.
#'
#' @param dna Aligned `DNAbin` matrix that passed `.check_overlap()`.
#' @param span Its span table.
#' @return A list with `dna` (the bootstrap alignment), `ok`, and `reason`
#'   (`"empty"` or `"apart"` when not `ok`).
#' @keywords internal
#' @noRd
.boot_alignment <- function(dna, span, block = 1) {
  n_col <- ncol(dna)
  if (block > 1) {
    blocks <- split(seq_len(n_col), ceiling(seq_len(n_col) / block))
    cols <- integer(0)
    while (length(cols) < n_col) {
      cols <- c(cols, unlist(sample(blocks, length(blocks), replace = TRUE), use.names = FALSE))
    }
    cols <- cols[seq_len(n_col)]
  } else {
    cols <- sample.int(n_col, replace = TRUE)
  }
  out <- list(dna = dna[, cols], ok = TRUE, reason = NULL)

  # drawn columns within each sequence's span: ranks in the sorted columns
  sorted <- sort(cols)
  s <- findInterval(span$start - 1L, sorted) + 1L # first drawn column >= start
  e <- findInterval(span$end, sorted)             # last drawn column <= end
  empty <- s > e
  if (any(empty)) {
    out$ok <- FALSE
    out$reason <- "empty"
    return(out)
  }
  n <- length(s)
  if (any(n - findInterval(e, sort(s)) > 0L)) {  # one ends before the other begins
    out$ok <- FALSE
    out$reason <- "apart"
  }
  out
}


#' Warn that the dataset is fragile, and stop
#'
#' Called when `max_tries` bootstrap alignments in a row were discarded. The
#' warning names the pair of sequences with the shortest overlap, the usual
#' cause.
#' @keywords internal
#' @noRd
.stop_fragile <- function(span, discarded, max_tries, call = rlang::caller_env()) {
  s <- span$start
  e <- span$end
  ov <- outer(e, e, pmin) - outer(s, s, pmax) + 1L
  diag(ov) <- .Machine$integer.max
  ij <- arrayInd(which.min(ov), dim(ov))
  k <- ov[ij]
  pair <- span$label[ij]
  why <- c(empty = "a sequence kept no column", apart = "two sequences kept no column in common",
           undefined = "a pair had no distance")
  hit <- discarded > 0L
  reasons <- paste(paste0(discarded[hit], " because ", why[names(discarded)[hit]]), collapse = "; ")
  cli::cli_warn(c(
    "The dataset is fragile: {max_tries} bootstrap alignments in a row had to be discarded.",
    "i" = "{reasons}.",
    "i" = "Its shortest overlap is {k} site{?s}, between {.val {pair[1]}} and {.val {pair[2]}}; sequences that overlap by so few sites lose the columns they share in many bootstrap alignments, and their distances rest on very few sites."
  ))
  cli::cli_abort(c(
    "No bootstrap alignment could be kept after {max_tries} draws.",
    "i" = "Remove the sequences that overlap the others by very few sites, or use a smaller {.arg block}."
  ), call = call)
}


#' Warn about discarded bootstrap alignments
#'
#' @param discarded Counts by reason, from `.boot_draw()` (summed over the
#'   replicates in `locmin_ci()`).
#' @param kept Number of bootstrap alignments kept, for the message.
#' @keywords internal
#' @noRd
.warn_discarded <- function(discarded, kept = 1L) {
  n <- sum(discarded)
  if (n == 0L) return(invisible(NULL))
  why <- c(empty = "a sequence kept no column", apart = "two sequences kept no column in common",
           undefined = "a pair had no distance")
  hit <- discarded > 0L
  reasons <- paste(paste0(discarded[hit], " because ", why[names(discarded)[hit]]), collapse = "; ")
  kept_txt <- if (kept == 1L) "before one could be kept" else paste0("and drawn again, to keep ", kept)
  cli::cli_warn(c("{n} bootstrap alignment{?s} {cli::qty(n)}{?was/were} discarded {kept_txt}.",
                  "i" = "{reasons}.",
                  "i" = "Their distances would be undefined. Sequences that overlap by few sites are the usual cause."))
}


# -- Trees and tree-based methods ---------------------------------------------

#' Tree input of the mPTP functions: a file path or an ape phylo
#' @keywords internal
#' @noRd
.resolve_tree_input <- function(tree, tmpfiles) {
  if (inherits(tree, "phylo")) {
    .mptp_validate_tree(tree)
    if (!requireNamespace("ape", quietly = TRUE))
      cli::cli_abort("Package {.pkg ape} is required to pass a {.cls phylo} object.", call = NULL)
    tmp <- tempfile(fileext = ".nwk")
    tmpfiles$path <- tmp
    ape::write.tree(tree, file = tmp)
    return(tmp)
  }
  if (!is.character(tree) || length(tree) != 1L)
    cli::cli_abort("{.arg tree} must be a file path (character), a {.cls phylo} or a {.cls treedata} object.", call = NULL)
  path <- normalizePath(tree, mustWork = TRUE)
  
  # Best-effort pre-check: a file ape can't parse is left to the C parser's
  # own error, so this never introduces a new failure mode for valid Newick
  # the R side happens not to understand.
  phy <- tryCatch(ape::read.tree(path), error = function(e) NULL)
  if (!is.null(phy)) .mptp_validate_tree(phy)
  
  path
}


#' Validate the tree of the mPTP functions (ape phylo)
#' @keywords internal
#' @noRd
.mptp_validate_tree <- function(tree) {
  if (!inherits(tree, "phylo"))
    cli::cli_abort(c("{.arg tree} must have class {.cls phylo}.",
                     "x" = "You've supplied an input of class {.cls {class(tree)}}."), call = NULL)
  
  dupes <- tree$tip.label[duplicated(tree$tip.label)]
  if (length(dupes) > 0)
    cli::cli_abort(c("Tip labels of {.arg tree} must be unique.",
                     "x" = "Duplicated: {.val {unique(dupes)}}"), call = NULL)
  
  if (length(tree$tip.label) < 3L)
    cli::cli_abort("mPTP requires at least 3 taxa.", call = NULL)
  
  if (!ape::is.binary(tree))
    cli::cli_abort(c("{.arg tree} is not fully binary (it contains polytomies), which mPTP's Newick parser cannot read.",
                     "i" = "Resolve polytomies first, e.g. with {.code ape::multi2di(tree)}."),
                   call = NULL)
  
  invisible(TRUE)
}


#' Unroot a rooted tree, to root it on the outgroup
#'
#' The engine uses the outgroup only for unrooted trees, so a rooted tree is
#' unrooted first. A file is returned as it is if there is nothing to unroot.
#' @keywords internal
#' @noRd
.mptp_unroot <- function(tree, outgroup, call = rlang::caller_env()) {
  phy <- tree
  if (is.character(tree)) {
    phy <- if (length(tree) == 1L && file.exists(tree))
      tryCatch(ape::read.tree(tree), error = function(e) NULL)
  }
  if (!inherits(phy, "phylo")) return(tree)
  .mptp_validate_tree(phy)
  free <- .root_free(list(phy), outgroup, has_tree = TRUE, call = call)[[1L]]
  if (ape::is.rooted(phy)) free else tree
}


#' Unroot the trees, to root them on an outgroup
#' @keywords internal
#' @noRd
.root_free <- function(trees, outgroup, has_tree, call = rlang::caller_env()) {
  if (!is.character(outgroup) || !length(outgroup) || anyNA(outgroup)) {
    cli::cli_abort("{.arg outgroup} must be one or more tip labels.", call = call)
  }
  # also accepts the comma-separated form of mptp()
  outgroup <- unlist(strsplit(outgroup, ",", fixed = TRUE))
  lost <- setdiff(outgroup, trees[[1L]]$tip.label)
  if (length(lost)) {
    where <- if (length(trees) == 1L) "{.arg tree}" else "the trees"
    cli::cli_abort(paste0("{.arg outgroup} is not in ", where, ": {.val {lost}}."), call = call)
  }
  trees <- lapply(trees, function(t) if (ape::is.rooted(t)) ape::unroot(t) else t)
  if (length(outgroup) > 1L) {
    ok <- vapply(trees, function(t) ape::is.monophyletic(t, outgroup, reroot = TRUE), NA)
    if (has_tree && !ok[1L]) {
      cli::cli_abort("{.arg outgroup} is not a clade in {.arg tree}, which cannot be rooted on it.", call = call)
    }
    if (!all(ok)) {
      cli::cli_abort(c("{.arg outgroup} is not a clade in {sum(!ok)} of the {length(ok) - has_tree} bootstrap trees, which cannot be rooted on it.",
                       "i" = "Give another outgroup, or a single tip."), call = call)
    }
  }
  trees
}


#' Say how the mPTP engine roots the tree
#' @keywords internal
#' @noRd
.mptp_rooting_notice <- function(tree, outgroup) {
  if (!is.null(outgroup)) return(invisible(NULL))

  phy <- if (inherits(tree, "phylo")) tree
         else tryCatch(ape::read.tree(tree), error = function(e) NULL)

  if (!is.null(phy) && !ape::is.rooted(phy))
    cli::cli_inform(c(
      "!" = "{.arg tree} is unrooted and no {.arg outgroup} was given: mPTP will root it automatically, using the tip with the single longest terminal branch as outgroup. This is not midpoint rooting.",
      "i" = "Consider rooting the tree yourself beforehand, or passing {.arg outgroup} explicitly, for a reproducible result."
    ))

  invisible(NULL)
}


#' Structured result of mptp() from the raw output of the engine
#' @keywords internal
#' @noRd
.build_mptp_ml <- function(raw, method) {
  asgn   <- raw$assignments
  sp_col <- if (method == "multi") "mptp" else "ptp"

  df <- setNames(
    data.frame(asgn$taxon, asgn$species, stringsAsFactors = FALSE),
    c("labels", sp_col)
  )

  structure(
    list(
      n_species   = raw$n_species,
      method      = method,
      null_logl   = raw$null_logl,
      best_logl   = raw$best_logl,
      pvalue      = raw$pvalue,
      lrt_passed  = isTRUE(raw$lrt_passed),
      edge_count  = raw$edge_count,
      total_edges = raw$total_edges,
      assignments = df
    ),
    class = "mptp_ml"
  )
}


#' All the tips in one group, if the likelihood ratio test is not significant
#'
#' The engine still gives the groups of a delimitation that the likelihood
#' ratio test rejects: put all the tips in one group, as `n_species` says.
#' @keywords internal
#' @noRd
.mptp_one_group <- function(result) {
  if (!result$lrt_passed) {
    result$assignments[[2L]][] <- 1L
    cli::cli_inform("The likelihood ratio test is not significant (p = {signif(result$pvalue, 3)}): all the tips are in one group.")
  }
  result
}


#' Times of the internal nodes of an ultrametric tree, for GMYC and bGMYC
#'
#' Negative, 0 being the present, and at most -1e-6. They are named by the
#' number of the node: `ape::branching.times()` gives them in this order, but
#' names them by the node labels, such as support values, if the tree has any.
#' @keywords internal
#' @noRd
.node_times <- function(tree) {
  bt <- -ape::branching.times(tree)
  names(bt) <- length(tree$tip.label) + seq_along(bt)
  bt[bt > -1e-6] <- -1e-6
  bt
}


#' Internal: numbers of the nodes of a tree with given tips below them
#'
#' For a tree that an engine may have rooted elsewhere, or cropped.
#' @param tree The `phylo` tree whose node numbers are wanted. Anything else
#'   (a file that ape cannot read) gives `NA`.
#' @param tips Tip labels, in the order of the engine.
#' @param first,last Positions in `tips` of the first and the last tip below
#'   each node; those between them are below it too.
#' @return A node number of `tree` for each `first`; `NA` if none of its nodes
#'   has exactly those tips, and for the root of an unrooted tree.
#' @keywords internal
#' @noRd
.match_nodes <- function(tree, tips, first, last) {
  if (!inherits(tree, "phylo")) return(rep(NA_integer_, length(first)))
  labels <- tree$tip.label
  # write.tree() changes some characters of the labels
  if (!all(tips %in% labels)) labels <- ape::checkLabel(labels)
  below <- lapply(ape::prop.part(tree), function(i) match(labels[i], tips))
  key   <- vapply(below, function(p) {
    if (anyNA(p) || max(p) - min(p) + 1L != length(p)) NA_character_
    else paste(min(p), max(p))
  }, "")
  if (!ape::is.rooted(tree)) key[[1L]] <- NA
  length(labels) + match(paste(first, last), key)
}

#' Internal: node labels that treeio moved to the data of a tree
#'
#' `treeio::read.newick(node.label = "support")` and `treeio::read.raxml()` take
#' the node labels of the file out of the `phylo` tree, and put them in the
#' column `support` or `bootstrap` of the data.
#' @param tree A `treedata` object.
#' @return A character vector named by node number, or `NULL` if the `phylo`
#'   tree has labels of its own, or the data has none of the columns.
#' @keywords internal
#' @noRd
.treedata_node_labels <- function(tree) {
  phy  <- ape::as.phylo(tree)
  data <- methods::slot(tree, "data")
  col  <- intersect(c("support", "bootstrap"), names(data))
  if (!is.null(phy$node.label) || !length(col) || !"node" %in% names(data)) return(NULL)
  value <- data[[col[[1L]]]]
  if (!is.atomic(value)) return(NULL)
  stats::setNames(as.character(value), data$node)
}

#' Internal: a `treedata` tree as `phylo`, with its node labels
#'
#' As `ape::as.phylo()`, but with the labels of `.treedata_node_labels()`.
#' @param tree A `treedata` object.
#' @return A `phylo` object.
#' @keywords internal
#' @noRd
.treedata_phylo <- function(tree) {
  phy    <- ape::as.phylo(tree)
  labels <- .treedata_node_labels(tree)
  if (!is.null(labels)) {
    labels <- unname(labels[as.character(length(phy$tip.label) + seq_len(phy$Nnode))])
    phy$node.label <- ifelse(is.na(labels), "", labels)
  }
  phy
}

#' Internal: inner nodes of a tree in postorder
#'
#' The order of the mPTP engine: the nodes below the first child, those below
#' the second, the node.
#' @param tree A binary rooted `phylo` tree.
#' @return Node numbers; the root is the last.
#' @keywords internal
#' @noRd
.node_order <- function(tree) {
  n_tips   <- length(tree$tip.label)
  children <- split(tree$edge[, 2L], factor(tree$edge[, 1L], n_tips + seq_len(tree$Nnode)))
  out   <- integer(tree$Nnode)
  stack <- n_tips + 1L
  for (i in rev(seq_along(out))) {
    node  <- stack[[length(stack)]]
    below <- children[[node - n_tips]]
    out[[i]] <- node
    stack <- c(stack[-length(stack)], below[below > n_tips])
  }
  out
}

#' Internal: a tip on each side of every inner node
#'
#' @param tree A binary rooted `phylo` tree.
#' @return A matrix with a row per inner node, in the order of the node
#'   numbers, and the numbers of two tips, one below each child.
#' @keywords internal
#' @noRd
.node_sides <- function(tree) {
  n_tips <- length(tree$tip.label)
  tip    <- c(seq_len(n_tips), integer(tree$Nnode))   # a tip below each node
  sides  <- matrix(0L, tree$Nnode, 2L)
  children <- split(tree$edge[, 2L], factor(tree$edge[, 1L], n_tips + seq_len(tree$Nnode)))
  for (node in .node_order(tree)) {
    below <- tip[children[[node - n_tips]]]
    sides[node - n_tips, ] <- below
    tip[[node]] <- below[[1L]]
  }
  sides
}

#' Internal: table of the support of the inner nodes
#'
#' For one threshold in time. The first columns and the order of the rows are
#' those of `mptp_support()`.
#' @param tree A binary rooted `phylo` tree.
#' @param support Support of each inner node, in the order of the node numbers.
#' @return A data frame with columns `node_label`, `support`, `node` and
#'   `species_support`: a node is the ancestor of a species if its parent is a
#'   speciation and it is not, and the parent of a speciation is always one, so
#'   this is the support of the parent minus that of the node.
#' @keywords internal
#' @noRd
.node_support <- function(tree, support) {
  node   <- .node_order(tree)
  i      <- node - length(tree$tip.label)
  label  <- if (is.null(tree$node.label)) rep("", length(i)) else as.character(tree$node.label)[i]
  none   <- is.na(label) | !nzchar(label)
  label[none] <- paste0("Inner_", seq_along(i))[none]
  parent <- tree$edge[match(node, tree$edge[, 2L]), 1L] - length(tree$tip.label)
  above  <- ifelse(is.na(parent), 1, support[parent])   # nothing is above the root
  data.frame(node_label = label, support = support[i], node = node,
             species_support = pmax(0, above - support[i]))
}

#' Internal: second likelihood peak of a GMYC result
#'
#' A peak is a maximum of the likelihood, over the thresholds in order, that
#' the next ones do not exceed until the running maximum has been the same for
#' more than 20 thresholds: the rule of `splits::summary.gmyc()`. The last peak
#' is normally the best threshold; this is the one before.
#' @param likelihood `likelihood` of a [gmyc()] result.
#' @return The position of the second peak, one integer; an error if there is
#'   only one peak.
#' @keywords internal
#' @noRd
.gmyc_second_peak <- function(likelihood, call = rlang::caller_env()) {
  runs  <- rle(cummax(likelihood))
  peaks <- runs$values[runs$lengths > 20L]
  if (length(peaks) < 2L)
    cli::cli_abort(c("The likelihood of this {.fn gmyc} result has no second peak.",
                     "i" = "Use {.code second_peak = FALSE}, the default, for the best threshold."),
                   call = call)
  match(peaks[[length(peaks) - 1L]], likelihood)
}

#' Internal: species of the tips in a GMYC result
#'
#' The groups of [gmyc_tbl()]: the tips under each MRCA node of the best
#' threshold are a species, and each remaining tip is a species of its own.
#' Same output as `splits::spec.list()`. Exported as `spec.list()` from 0.3.0
#' to 0.4.3.9057.
#' @param x A [gmyc()] result.
#' @param second_peak Use the second likelihood peak instead of the best
#'   threshold?
#' @return A data frame with one row per tip: `GMYC_spec`, the number of the
#'   species, and `sample_name`, the tip label.
#' @keywords internal
#' @noRd
.spec_list <- function(x, second_peak = FALSE, call = rlang::caller_env()) {
  tr     <- x$tree
  numtip <- length(tr$tip.label)
  best   <- if (second_peak) .gmyc_second_peak(x$likelihood, call) else which.max(x$likelihood)
  mrca   <- x$MRCA[[best]] + numtip

  tips_under <- function(node) {
    child <- tr$edge[tr$edge[, 1L] == node, 2L]
    unlist(lapply(child, function(ch) if (ch <= numtip) ch else tips_under(ch)))
  }

  groups  <- lapply(mrca, tips_under)
  grouped <- unlist(groups)
  single  <- setdiff(seq_len(numtip), grouped)
  data.frame(
    GMYC_spec   = as.numeric(c(rep(seq_along(groups), lengths(groups)),
                               length(groups) + seq_along(single))),
    sample_name = tr$tip.label[c(grouped, single)],
    stringsAsFactors = FALSE
  )
}


#' Internal: point-estimate partition from co-occurrence matrix
#'
#' @keywords internal
#' @noRd
.bgmyc_point <- function(probmat, tip_labels, ppcutoff, colname = "bgmyc") {
  n      <- nrow(probmat)
  parent <- seq_len(n)

  for (i in seq_len(n - 1L)) {
    for (j in (i + 1L):n) {
      if (probmat[i, j] >= ppcutoff) {
        ri <- i; while (parent[ri] != ri) ri <- parent[ri]
        rj <- j; while (parent[rj] != rj) rj <- parent[rj]
        if (ri != rj) parent[ri] <- rj
      }
    }
  }

  comp  <- vapply(seq_len(n),
                  function(x) { while (parent[x] != x) x <- parent[x]; x },
                  integer(1L))
  sp_id <- as.integer(factor(comp, levels = unique(comp)))

  stats::setNames(
    data.frame(tip_labels, sp_id, stringsAsFactors = FALSE),
    c("labels", colname)
  )
}


# -- Tables of delimitations and haplotypes -----------------------------------

#' Standard partition tibble of the *_tbl() functions
#'
#' @param labels Character vector of sample labels.
#' @param groups Vector of group ids, one per label.
#' @param delimname Name of the partition column.
#' @return A tibble with columns \code{labels} and \code{delimname}.
#' @keywords internal
#' @noRd
.as_delim_tbl <- function(labels, groups, delimname) {
  if (length(labels) != length(groups))
    cli::cli_abort("{.arg labels} and {.arg groups} differ in length.", call = NULL)
  dname <- rlang::sym(delimname)
  tibble::tibble(labels = as.character(labels), !!dname := unname(groups))
}


#' Check a labels + partitions table
#' @keywords internal
#' @noRd
.check_delim_table <- function(delim, min_parts) {
  if (!is.data.frame(delim) || names(delim)[1] != "labels" || ncol(delim) < min_parts + 1L)
    cli::cli_abort(c("{.arg delim} must be a data frame with a first column {.field labels} and at least {min_parts} partition column{?s}.",
                     "i" = "Use the output of {.fn join_delim}, of a {.fn *_tbl} function or of {.fn read_spart}."),
                   call = rlang::caller_env())
  invisible(delim)
}


#' Sequences of each haplotype, one row per sequence
#'
#' The single parser of the `collapsed` column of [hap_tbl()], used by
#' [collapse_others()], [unite_haps()], [get_delim_cols()], [morph_tbl()] and
#' the haplotype tip labels of [delim_autoplot()].
#'
#' @param hap_tbl Output of [hap_tbl()] or [collapse_others()].
#' @return A tibble with one row per sequence: `labels` (its haplotype),
#'   `sequence` and `status` (`"haplotype"` for the haplotype itself,
#'   `"collapsed"` for a sequence collapsed into it). The haplotypes come
#'   first, in the order of `hap_tbl`, then the collapsed sequences, by
#'   haplotype and in the order of `collapsed`.
#' @keywords internal
#' @noRd
.hap_long <- function(hap_tbl) {
  if (!is.data.frame(hap_tbl) || !all(c("labels", "collapsed") %in% names(hap_tbl))) {
    cli::cli_abort(c("{.arg hap_tbl} must be the output of {.fn hap_tbl} or {.fn collapse_others}.",
      "i" = "It needs the columns {.field labels} and {.field collapsed}."
    ), call = rlang::caller_env())
  }
  hap <- as.character(hap_tbl$labels)
  col <- as.character(hap_tbl$collapsed)
  seqs <- lapply(col, function(x) if (is.na(x)) character(0) else strsplit(x, ", ", fixed = TRUE)[[1]])
  tibble::tibble(
    labels = c(hap, rep(hap, lengths(seqs))),
    sequence = c(hap, unlist(seqs, use.names = FALSE)),
    status = rep(c("haplotype", "collapsed"), c(length(hap), sum(lengths(seqs))))
  )
}


#' Is the file in SPART matricial text format?
#' @keywords internal
#' @noRd
.is_spart_file <- function(path) {
  lines <- readLines(path, n = 5L, warn = FALSE)
  nonblank <- trimws(lines)
  nonblank <- nonblank[nzchar(nonblank)]
  if (length(nonblank) == 0) return(FALSE)
  grepl("^begin\\s+spart\\s*;", nonblank[1], ignore.case = TRUE)
}


#' Read a SPART matricial text file
#'
#' Minimal reader, for [read_spart()], and for [abgd_tbl()] and [asap_tbl()]
#' to accept a results file in this format. The grammar follows
#' SpartParserMatricial in https://github.com/iTaxoTools/SpartParser
#' (src/itaxotools/spart_parser/main.py). Only the fields needed are parsed:
#' N_spartitions and the Individual_assignment block. Concordances, locations,
#' individual/subset/spartition scores and SPART-XML are out of scope.
#' @keywords internal
#' @noRd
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


# -- Plots --------------------------------------------------------------------

#' Headings of the columns of [delim_autoplot()] and [delim_autoplot2()]
#'
#' Slants the names of the delimitations above the columns, and leaves a margin
#' at the right for those that lean out of the panel.
#'
#' @param methods Names of the columns, in the order plotted.
#' @return A `ggplot2` theme.
#' @noRd
.delim_plot_headings <- function(methods) {
  # points that each name reaches beyond the last column: about 2.5 per
  # character, less the columns at its right (at least 10 each)
  beyond <- 2.5 * nchar(methods) - 10 * (length(methods) - seq_along(methods))
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(color = "black", size = 10),
    axis.text.x.top = ggplot2::element_text(angle = 60, hjust = 0, vjust = 0),
    plot.margin = ggplot2::margin(5.5, 5.5 + max(0, beyond), 5.5, 5.5)
  )
}

#' Consensus method of the delimitation plots
#'
#' Checks the arguments `consensus`, `n_match` and `level` of
#' [delim_autoplot()] and [delim_autoplot2()] and gives the method of
#' [delim_consensus()] to use, or `NULL` for no consensus.
#'
#' @param consensus `FALSE` (no consensus), `TRUE` (`"frequency"`, or
#'   `"majority"` if `n_match` is given, as in [delim_consensus()]) or the
#'   name of a method of [delim_consensus()].
#' @param n_match,level As in [delim_consensus()]; `NULL` for its default.
#' @param call The calling function, for error messages.
#' @return A method name, or `NULL`.
#' @keywords internal
#' @noRd
.delim_plot_method <- function(consensus, n_match = NULL, level = NULL,
                               call = rlang::caller_env()) {
  methods <- c("frequency", "majority", "loose", "greedy", "adams")
  if (isFALSE(consensus)) {
    if (!is.null(n_match) || !is.null(level))
      cli::cli_warn("{.arg n_match} and {.arg level} are only used with a consensus; with {.code consensus = FALSE} they are ignored.",
                    call = call)
    return(NULL)
  }
  if (isTRUE(consensus)) {
    method <- if (is.null(n_match)) "frequency" else "majority"
  } else if (is.character(consensus) && length(consensus) == 1L && !is.na(consensus)) {
    method <- rlang::arg_match0(consensus, methods, arg_nm = "consensus", error_call = call)
  } else {
    cli::cli_abort(c("{.arg consensus} must be {.code TRUE}, {.code FALSE} or the name of a consensus method.",
                     "i" = "The methods are {.val {methods}}; see {.fn delim_consensus}."),
                   call = call)
  }
  if (!is.null(level)) {
    rlang::arg_match0(level, c("support", "fine", "coarse"), arg_nm = "level", error_call = call)
    if (method %in% c("majority", "adams"))
      cli::cli_warn("{.arg level} is not used by the {.val {method}} consensus; it is ignored.", call = call)
  }
  method
}


#' Consensus column of the delimitation plots
#'
#' Adds the column `consensus` to `delim` (method from .delim_plot_method()),
#' or returns `delim` unchanged if `method` is `NULL`. The columns in `exclude`
#' stay in the table but are not counted, with a message.
#' @keywords internal
#' @noRd
.delim_plot_consensus <- function(delim, method, n_match = NULL, level = NULL,
                                  exclude = character(0)) {
  if (is.null(method)) return(delim)
  if (is.null(level)) level <- "support"
  if (!length(exclude))
    return(delimtools::delim_consensus(delim, n_match = n_match, method = method, level = level))

  counted <- delim[setdiff(names(delim), exclude)]
  if (ncol(counted) < 2L) {
    cli::cli_warn(c("No consensus is drawn: {.arg delim} only has morphological delimitations ({.val {exclude}}).",
                    "i" = "Use {.code consensus_morph = TRUE} to count them."))
    return(delim)
  }
  cli::cli_inform(c("i" = "Not counted in the consensus: {.val {exclude}} (morphology). Use {.code consensus_morph = TRUE} to count all the delimitations."))
  cons <- delimtools::delim_consensus(counted, n_match = n_match, method = method, level = level)
  delim$consensus <- cons$consensus[match(delim$labels, cons$labels)]
  delim
}


#' Morphological columns to leave out of the consensus of the plots
#'
#' The columns recorded by [morph_tbl()] and [join_delim()] in the attribute
#' `morph` of `delim`, and any column named `morph`.
#' @param consensus_morph As in [delim_autoplot()]; `TRUE` leaves out none.
#' @return Column names of `delim`.
#' @keywords internal
#' @noRd
.delim_plot_morph <- function(delim, consensus_morph, call = rlang::caller_env()) {
  if (!is.logical(consensus_morph) || length(consensus_morph) != 1L || is.na(consensus_morph))
    cli::cli_abort("{.arg consensus_morph} must be {.code TRUE} or {.code FALSE}.", call = call)
  if (consensus_morph) return(character(0))
  setdiff(intersect(names(delim), c(attr(delim, "morph"), "morph")), "labels")
}


#' Tip labels listing the epithets of the sequences of each haplotype
#'
#' `tbl_labs` holds one row per sequence (column 1) with its epithet in column
#' `species_col` and the label to plot in column 2; `hap_tbl` is the output of
#' [hap_tbl()] or [collapse_others()]. Returns `labs`, the rows of `tbl_labs`
#' for the tips in `tips` with column 2 relabelled, and `set`, the sorted
#' epithets of each tip joined by ", ".
#' @keywords internal
#' @noRd
.delim_hap_labels <- function(tbl_labs, species_col, hap_tbl, tips) {
  long <- .hap_long(hap_tbl)
  members <- split(long$sequence, factor(long$labels, levels = unique(long$labels)))
  hap <- names(members)
  key <- as.character(tbl_labs[[1]])
  sp <- as.character(tbl_labs[[species_col]])

  labs <- tbl_labs[key %in% tips, , drop = FALSE]
  lab_key <- as.character(labs[[1]])
  lab_txt <- as.character(labs[[2]])
  set <- stats::setNames(character(length(lab_key)), lab_key)
  missing <- character(0)
  for (i in seq_along(lab_key)) {
    m <- if (lab_key[i] %in% hap) members[[lab_key[i]]] else lab_key[i]
    s <- sp[match(m, key)]
    missing <- c(missing, m[is.na(s)])
    s <- s[!is.na(s)]
    if (!length(s)) {
      set[i] <- NA_character_
      next
    }
    n <- table(factor(s, levels = unique(s)))
    n <- n[order(-n)]
    set[i] <- paste(sort(names(n)), collapse = ", ")
    txt <- paste0(names(n), " (", n, ")", collapse = ", ")
    own <- sp[match(lab_key[i], key)]
    lab_txt[i] <- if (!is.na(own) && grepl(own, lab_txt[i], fixed = TRUE)) {
      sub(own, txt, lab_txt[i], fixed = TRUE)
    } else {
      paste(lab_txt[i], "|", txt)
    }
  }
  if (length(missing)) {
    cli::cli_warn(c("{length(missing)} sequence{?s} of {.arg hap_tbl} {?is/are} not in {.arg tbl_labs} and {?is/are} left out of the tip labels.",
      "i" = "{.arg tbl_labs} should hold every sequence, not only the tips: {.val {utils::head(missing, 5)}}{if (length(missing) > 5) ', ...'}."
    ))
  }
  labs[[2]] <- lab_txt
  list(labs = labs, set = set)
}
