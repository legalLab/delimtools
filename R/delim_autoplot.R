#' Plot Phylogenetic Trees With Species Delimitation Partitions
#'
#' @description
#' `delim_autoplot()` returns a phylogenetic tree plotted using `ggtree` alongside
#' with a customized tile plot using [geom_tile][ggplot2::geom_tile] combined by 
#' [wrap_plots][patchwork::wrap_plots].
#'
#' @param delim Output from [join_delim].
#' @param tr A [treedata][tidytree::treedata-class] object. Both phylogram and
#' ultrametric trees are supported.
#' @param consensus The consensus of the delimitations ([delim_consensus()])
#' drawn as the last column: `FALSE` for none, or one of `"frequency"`
#' (frequency-difference consensus), `"majority"` (majority vote per
#' sample), `"loose"`, `"greedy"` or `"adams"`; see [delim_consensus()] for
#' the methods. `TRUE` (default) is `"frequency"`, or `"majority"` if
#' `n_match` is given.
#' @param n_match An integer. Threshold of the `"majority"` consensus; if
#' `NULL` (default), [delim_consensus()] sets one. Ignored, with a warning,
#' by the other methods.
#' @param level For the `"frequency"`, `"loose"` and `"greedy"` consensus:
#' how nested groups are resolved, `"support"`, `"fine"` or `"coarse"`. If
#' `NULL` (default), `"support"`. See [delim_consensus()].
#' @param delim_order A character vector of species delimitation names ordered by user.
#' Default to NULL.
#' @param tbl_labs A [tbl_df][tibble::tbl_df] of customized labels for tree plotting. The
#' first column must match tip labels of the `tr` object, while the second column
#' should have customized labels.
#' @param col_vec A color vector for species delimitation partitions. See
#' [delim_brewer] for customized color palette options.
#' @param widths A numeric vector containing the relative widths of the tree and
#' species delimitation bars. See [wrap_plots][patchwork::wrap_plots] for details.
#' Defaults to `c(0.5, 0.2)`.
#' @param hexpand Numeric. Expand xlim of tree by a ratio of x axis range. Useful if
#' tiplabels become truncated when plotting. Default to `0.1`.
#' @param species Column of `tbl_labs` holding the taxonomic epithet of each
#' sequence, given as a name (`"scientificName"` or `scientificName`) or a
#' position. Needed with `hap_tbl`.
#' @param hap_tbl Output from [hap_tbl()] or [collapse_others()]
#' (optional). If given, the tip label of each haplotype lists every epithet
#' (`species`) of the sequences collapsed into it, with the number of
#' sequences of each (also when it is 1), for example
#' `Geophagus_sveni (2), Geophagus_proximus (2)` or `Geophagus_neambi (1)`.
#' The epithet of the tip in its label (column 2 of `tbl_labs`) is replaced by
#' this list, which is appended if the label does not contain the epithet.
#' `tbl_labs` must then hold every sequence, not only the tips.
#' @param consensus_morph Logical. Should the morphological delimitations (the
#' columns made by [morph_tbl()]) take part in the consensus? If `FALSE`
#' (default), they are drawn but not counted; see Details.
#'
#' @details
#' `delim_autoplot()` is a wrapper for tree plotting with associated data implemented
#' using `ggtree`, `ggplot2`, and `patchwork`. Unless `consensus = FALSE`,
#' a consensus column, computed by [delim_consensus()] with the method given
#' in `consensus`, is plotted next to the species delimitations,
#' summarizing partitions across samples. Samples without a consensus are
#' marked with an "X". Consensus groups found in no delimitation (as the
#' `"adams"` consensus can give) have no colour in `col_vec` and are drawn
#' in grey.
#' An "X" also marks every sample without a group (`NA`) in a column of `delim`, with or
#' without `consensus`: for example, the samples left without a consensus in a column added
#' from [delim_consensus()].
#'
#' The consensus is that of the delimitation methods: the columns made by
#' [morph_tbl()], and any column named `morph`, are drawn but left out of its
#' calculation, with a message, as they hold the names given to the samples.
#' `n_match` then refers to the other columns. With `consensus_morph = TRUE`
#' they are counted as any other delimitation. [morph_tbl()] and
#' [join_delim()] record the names of these columns, so they are known also
#' when `delimname` was changed; a column renamed afterwards is not.
#'
#' The names of the delimitations are written slanted above their columns, so
#' that they do not overlap when there are many.
#'
#' Trees are often built from unique haplotypes ([hap_tbl()]), so a tip
#' can stand for sequences that carry different names. Give `hap_tbl` and
#' `species` to show all of them in the tip labels.
#'
#' @return
#' A `patchwork` object.
#'
#' @author
#' Pedro S. Bittencourt, Rupert A. Collins, Tomas Hrbek
#'
#' @examples
#' # view partitions using an ultrametric tree
#' p <- delim_autoplot(geophagus_delims, geophagus_beast)
#' p
#'
#' # view partitions using a phylogram
#' p1 <- delim_autoplot(geophagus_delims, geophagus_raxml)
#'
#' # the greedy consensus, or none
#' p_greedy <- delim_autoplot(geophagus_delims, geophagus_beast, consensus = "greedy")
#' p_none <- delim_autoplot(geophagus_delims, geophagus_beast, consensus = FALSE)
#'
#' # count the morphological species (column "morph") in the consensus
#' p_morph <- delim_autoplot(geophagus_delims, geophagus_beast, consensus_morph = TRUE)
#'
#' # show every epithet of the sequences collapsed into each haplotype
#' labs <- geophagus_info |>
#'   dplyr::mutate(labs = paste(gbAccession, "|", scientificName)) |>
#'   dplyr::select(gbAccession, labs, scientificName)
#' p2 <- delim_autoplot(geophagus_delims, geophagus_beast,
#'   tbl_labs = labs, species = "scientificName",
#'   hap_tbl = hap_tbl(geophagus, verbose = FALSE), hexpand = 0.5
#' )
#'
#' @export
delim_autoplot <- function(delim, tr, consensus = TRUE, n_match = NULL,
                           delim_order = NULL, tbl_labs = NULL, col_vec = NULL,
                           hexpand = 0.1, widths = c(0.5, 0.2),
                           species = NULL, hap_tbl = NULL, level = NULL,
                           consensus_morph = FALSE) {
  
  # check if `patchwork` is installed
  rlang::check_installed("patchwork", reason = "to run `delim_autoplot` properly.")
  cons_method <- .delim_plot_method(consensus, n_match, level)
  not_counted <- .delim_plot_morph(delim, consensus_morph)

  if (!methods::is(tr, "treedata")) {
    cli::cli_abort(c("Tree file must be from class {.cls treedata}.",
      "i" = "You've supplied a tree file of class {.cls {class(tr)}}",
      "i" = "You may convert your tree file by using {.fun tidytree::as.treedata}"
    ))
  }

  if (!is.null(hap_tbl)) {
    if (is.null(tbl_labs) || !is.data.frame(tbl_labs) || ncol(tbl_labs) < 2L) {
      cli::cli_abort(c("{.arg hap_tbl} needs {.arg tbl_labs}: a data frame with at least two columns.",
        "i" = "The first holds the sequence names, the second the labels to plot; {.arg species} names the column with the epithets."
      ))
    }
    if (rlang::quo_is_null(rlang::enquo(species))) {
      cli::cli_abort("{.arg hap_tbl} needs {.arg species}, the column of {.arg tbl_labs} with the epithet of each sequence.")
    }
    species_col <- tidyselect::eval_select(rlang::enquo(species), tbl_labs, allow_rename = FALSE)
    if (length(species_col) != 1L) {
      cli::cli_abort("{.arg species} must select one column of {.arg tbl_labs}, not {length(species_col)}.")
    }
    tbl_labs <- .delim_hap_labels(tbl_labs, species_col, hap_tbl, tidytree::tip.label(tr))$labs
  }

  if (is.null(tbl_labs)) {
    tbl_labs <- tibble::tibble(
      label = tidytree::tip.label(tr),
      labs = .data$label
    )

    cli::cli_warn("{cli::col_yellow({cli::symbol$warning})} Argument {.arg tbl_labs} not provided. Using tiplabels instead.")
  }

  if (ape::is.ultrametric(tr@phylo)) {
    p <- ggtree::ggtree(tr, ladderize = TRUE, color = "grey50", size = 1) %<+% tbl_labs

    pp <- p +
      ggtree::hexpand(ratio = hexpand) +
      ggtree::geom_tiplab(ggplot2::aes(label = get(colnames(tbl_labs)[2])), size = 3.5) +
      ggtree::geom_point2(ggplot2::aes(subset = !is.na(.data$posterior) & .data$posterior >= 0.95))
  } else {
    p <- ggtree::ggtree(tr, ladderize = TRUE, color = "grey50", size = 1) %<+% tbl_labs

    pp <- p +
      ggtree::hexpand(ratio = hexpand) +
      ggtree::geom_tiplab(ggplot2::aes(label = get(colnames(tbl_labs)[2])), size = 3.5, align = TRUE) +
      ggtree::geom_point2(ggplot2::aes(subset = !.data$isTip & .data$support >= 75))
  }

  if (is.null(delim_order)) {
    delim_order <- colnames(delim)[-1]

    cli::cli_warn("{cli::col_yellow({cli::symbol$warning})} Argument {.arg delim_order} not provided.
                  Using default order from {.arg {deparse(substitute(delim))}}.")
  }

  if (is.null(col_vec)) {
    cli::cli_warn(c("{cli::col_yellow({cli::symbol$warning})} Argument {.arg col_vec} not provided.
                  Customizing one using {.fn delim_brewer}.",
      "i" = "Please use {.fn delimtools::delim_brewer} to create even better colour palettes!"
    ))

    col_vec <- suppressWarnings(delimtools::delim_brewer(delim, package = NULL, palette = NULL, seed = NULL))
  }

  # reorder, add the consensus and turn into long format
  delim <- delim |>
    dplyr::arrange(match(labels, ggtree::get_taxa_name(pp))) |>
    .delim_plot_consensus(cons_method, n_match = n_match, level = level, exclude = not_counted)
  delim_long <- delim |>
    dplyr::relocate(tidyselect::all_of(delim_order), .after = labels) |>
    tidyr::pivot_longer(
      cols = -labels,
      names_to = "method",
      values_to = "spp",
      cols_vary = "fastest"
    ) |>
    dplyr::mutate(
      method = as.factor(.data$method) |> forcats::fct_inorder(),
      spp = as.factor(.data$spp) |> forcats::fct_inorder(),
      label = labels,
      labels = as.factor(.data$labels) |> forcats::fct_inorder() |> forcats::fct_rev()
    )

  # consensus groups found in no delimitation (such as those of "adams") have
  # no colour in `col_vec`: they come last and are drawn in grey
  if ("consensus" %in% names(delim)) {
    groups <- unique(stats::na.omit(unlist(lapply(delim[setdiff(names(delim), c("labels", "consensus"))], as.character))))
    new <- setdiff(unique(stats::na.omit(as.character(delim$consensus))), groups)
    if (length(new)) {
      delim_long$spp <- forcats::fct_relevel(delim_long$spp, new, after = Inf)
      n_col <- nlevels(delim_long$spp) - length(new)
      col_vec <- c(utils::head(col_vec, n_col), rep("grey50", length(new)))
      cli::cli_inform(c("i" = "{length(new)} consensus group{?s} {?is/are} found in no delimitation and {?is/are} drawn in grey."))
    }
  }

  delim_tile <- ggplot2::ggplot(delim_long, ggplot2::aes(x = .data$method, y = .data$labels, color = .data$spp, fill = .data$spp)) +
    ggplot2::geom_tile(data = ~ subset(., !is.na(spp)), width = 0.5, show.legend = FALSE) +
    ggplot2::geom_point(data = ~ subset(., is.na(spp)), shape = 4, color = "black", show.legend = FALSE) +
    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = c(0, 0))) +
    ggplot2::scale_x_discrete(position = "top", expand = ggplot2::expansion(add = c(0, 0.5))) +
    ggplot2::scale_fill_manual(values = col_vec, na.value = "transparent") +
    ggplot2::scale_color_manual(values = col_vec, na.value = "transparent") +
    ggplot2::theme(
      axis.title = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_blank(),
      axis.ticks.x = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      panel.background = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank()
    ) +
    .delim_plot_headings(levels(delim_long$method))

  pp2 <- pp +
    ggplot2::coord_cartesian(xlim = ggfun::xrange(pp), ylim = ggfun::yrange(delim_tile), expand = FALSE) +
    ggtree::geom_treescale(color = "grey50", linesize = 1, fontsize = 3, y = ggfun::yrange(delim_tile)[1])

  x <- patchwork::wrap_plots(pp2, delim_tile, widths = widths)

  return(x)
}
