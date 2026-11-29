#' Plot Phylogenetic Trees With Species Delimitation Partitions
#'
#' @description
#' `delim_autoplot2()` returns a phylogenetic tree plotted using `ggtree`
#' alongside the species delimitations, drawn as points joined by lines
#' ([geom_point][ggplot2::geom_point], [geom_line][ggplot2::geom_line]), and
#' combined by [wrap_plots][patchwork::wrap_plots].
#'
#' @inheritParams delim_autoplot
#' @param species Column of `tbl_labs` holding the species name of each
#'   sample, given as a name (`"scientificName"` or `scientificName`) or a
#'   position.
#' @param hap_tbl Output from [haplotype_tbl()] or [collapse_others()]
#'   (optional). If given, the tip label of each haplotype lists every
#'   epithet (`species`) of the sequences collapsed into it, as in
#'   [delim_autoplot()], and the lines are broken where this set of epithets
#'   changes. `tbl_labs` must then hold every sequence, not only the tips.
#'
#' @details
#' `delim_autoplot2()` is a wrapper for tree plotting with associated data implemented
#' using `ggtree`, `ggplot2`, and `patchwork`. If `consensus = TRUE`, a consensus bar will be plotted next to the species delimitation plot,
#' summarizing partitions across samples. If no consensus is reached, an "X" will be plotted instead.
#' An "X" also marks every sample without a group (`NA`) in a column of `delim`, with or
#' without `consensus`: for example, the samples left without a consensus in a column added
#' from [delim_consensus()].
#' This function is a modified version of [delim_autoplot] which plots
#' species partitions using a black and grey color scheme: a species is drawn
#' in black if its samples are monophyletic in `tr` and in grey if they are
#' not. Single-sample species count as monophyletic. If `tr` is unrooted, a
#' species is monophyletic if it is one side of a split of the tree (see
#' [ape::is.monophyletic()]). Samples absent from `tr` are ignored in the test.
#'
#' In each column, the samples of a species are joined by a line, which is
#' broken where the species name in `species` changes: a delimited species
#' that lumps several named species is drawn as several segments.
#' 
#' @return
#' A `patchwork` object.
#'
#' @author
#' Pedro S. Bittencourt, Rupert A. Collins.
#'
#' @examples
#' # create labels
#' labs <- geophagus_info |> dplyr::select(gbAccession, scientificName)
#'
#' # view partitions using an ultrametric tree
#' p <- delim_autoplot2(geophagus_delims,
#'   geophagus_beast,
#'   tbl_labs = labs,
#'   species = "scientificName"
#' )
#' p
#'
#' # view partitions using a phylogram
#' p1 <- delim_autoplot2(geophagus_delims,
#'   geophagus_raxml,
#'   tbl_labs = labs,
#'   species = "scientificName"
#' )
#'
#' # show every epithet of the sequences collapsed into each haplotype
#' p2 <- delim_autoplot2(geophagus_delims,
#'   geophagus_beast,
#'   tbl_labs = labs,
#'   species = "scientificName",
#'   hap_tbl = haplotype_tbl(geophagus, verbose = FALSE),
#'   hexpand = 0.5
#' )
#'
#' @export
#'
delim_autoplot2 <- function(delim, tr, consensus = TRUE, n_match = NULL,
                            delim_order = NULL, tbl_labs, species,
                            hexpand = 0.1, widths = c(0.5, 0.2), hap_tbl = NULL) {
  
  # check if `patchwork` is installed
  rlang::check_installed("patchwork", reason = "to run `delim_autoplot` properly.")

  if (!methods::is(tr, "treedata")) {
    cli::cli_abort(c("Tree file must be from class {.cls treedata}.",
      "i" = "You've supplied a tree file of class {.cls {class(tr)}}",
      "i" = "You may convert your tree file by using {.fun tidytree::as.treedata}"
    ))
  }

  if (missing(tbl_labs) || is.null(tbl_labs)) {
    cli::cli_abort("Argument {.arg tbl_labs} not provided. Please provide one or use {.fn delim_autoplot} instead.")
  }
  if (!is.data.frame(tbl_labs) || ncol(tbl_labs) < 2L) {
    cli::cli_abort(c("{.arg tbl_labs} must be a data frame with at least two columns.",
      "i" = "The first holds the tip labels of {.arg tr}, the second the labels to plot."
    ))
  }

  if (missing(species) || rlang::quo_is_null(rlang::enquo(species))) {
    cli::cli_abort("Argument {.arg species} not provided. Please provide one or use {.fn delim_autoplot} instead.")
  }
  species_col <- tidyselect::eval_select(rlang::enquo(species), tbl_labs, allow_rename = FALSE)
  if (length(species_col) != 1L) {
    cli::cli_abort("{.arg species} must select one column of {.arg tbl_labs}, not {length(species_col)}.")
  }
  if (!is.null(hap_tbl)) {
    hl <- .delim_hap_labels(tbl_labs, species_col, hap_tbl, tidytree::tip.label(tr))
    tbl_labs <- hl$labs
    species_of <- unname(hl$set[match(delim$labels, names(hl$set))])
  } else {
    species_of <- tbl_labs[[species_col]][match(delim$labels, tbl_labs[[1]])]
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

    cli::cli_warn("Argument {.arg delim_order} not provided. Using default order from {.arg delim}.")
  }

  if (consensus == TRUE) {
    # reorder and turn into long format
    delim_long <- delim |>
      dplyr::mutate(species = species_of) |>
      dplyr::arrange(match(.data$labels, ggtree::get_taxa_name(pp))) |>
      delimtools::delim_consensus(n_match = n_match) |>
      dplyr::relocate(tidyselect::all_of(delim_order), .after = labels) |>
      tidyr::pivot_longer(
        cols = c(-labels, -species),
        names_to = "method",
        values_to = "spp",
        cols_vary = "fastest"
      ) |>
      dplyr::mutate(
        method = as.factor(.data$method) |> forcats::fct_inorder(),
        spp = as.factor(.data$spp) |> forcats::fct_inorder(),
        label = labels,
        labels = as.factor(.data$labels) |> forcats::fct_inorder() |> forcats::fct_rev()
      ) |>
      dplyr::group_by(.data$spp) |>
      dplyr::mutate(interaction = interaction(.data$method, .data$species, .data$spp)) |>
      dplyr::ungroup() |>
      dplyr::group_by(.data$method) |>
      dplyr::arrange(.data$labels, .by_group = TRUE) |>
      dplyr::mutate(is_monophyletic = .delim_is_monophyletic(tr@phylo, .data$label, .data$spp)) |>
      dplyr::ungroup()

    # delim plot
    delim_tile_bw <- ggplot2::ggplot(delim_long, ggplot2::aes(x = .data$method, y = .data$labels, fill = .data$is_monophyletic, color = .data$is_monophyletic, group = .data$interaction)) +
      ggplot2::geom_line(lineend = "round", linejoin = "round", linewidth = 5, show.legend = FALSE) +
      ggplot2::geom_point(data = ~ subset(., !is.na(spp)), shape = 21, size = 4.2, show.legend = FALSE) +
      ggplot2::geom_point(data = ~ subset(., is.na(spp)), shape = 4, color = "black", show.legend = FALSE) +
      ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = c(0.5, 0.5))) +
      ggplot2::scale_x_discrete(position = "top", expand = ggplot2::expansion(add = c(0.5, 0.5))) +
      ggplot2::scale_fill_manual(values = c("FALSE" = "grey80", "TRUE" = "black"), na.value = "transparent") +
      ggplot2::scale_colour_manual(values = c("FALSE" = "grey80", "TRUE" = "black"), na.value = "transparent") +
      ggplot2::theme(
        axis.title = ggplot2::element_blank(),
        axis.text.y = ggplot2::element_blank(),
        axis.text.x = ggplot2::element_text(color = "black", size = 10),
        axis.ticks.x = ggplot2::element_blank(),
        axis.ticks.y = ggplot2::element_blank(),
        panel.background = ggplot2::element_blank(),
        panel.grid.major = ggplot2::element_blank(),
        panel.grid.minor = ggplot2::element_blank()
      )

    # rescale tree plot
    pp2 <- pp +
      ggplot2::coord_cartesian(xlim = ggfun::xrange(pp), ylim = ggfun::yrange(delim_tile_bw), expand = FALSE) +
      ggtree::geom_treescale(color = "grey50", linesize = 1, fontsize = 3, y = ggfun::yrange(delim_tile_bw)[1])
  } else {
    delim_long <- delim |>
      dplyr::mutate(species = species_of) |>
      dplyr::arrange(match(.data$labels, ggtree::get_taxa_name(pp))) |>
      dplyr::relocate(tidyselect::all_of(delim_order), .after = labels) |>
      tidyr::pivot_longer(
        cols = c(-labels, -species),
        names_to = "method",
        values_to = "spp",
        cols_vary = "fastest"
      ) |>
      dplyr::mutate(
        method = as.factor(.data$method) |> forcats::fct_inorder(),
        spp = as.factor(.data$spp) |> forcats::fct_inorder(),
        label = labels,
        labels = as.factor(.data$labels) |> forcats::fct_inorder() |> forcats::fct_rev()
      ) |>
      dplyr::group_by(.data$spp) |>
      dplyr::mutate(interaction = interaction(.data$method, .data$species, .data$spp)) |>
      dplyr::ungroup() |>
      dplyr::group_by(.data$method) |>
      dplyr::arrange(.data$labels, .by_group = TRUE) |>
      dplyr::mutate(is_monophyletic = .delim_is_monophyletic(tr@phylo, .data$label, .data$spp)) |>
      dplyr::ungroup()

    # delim plot
    delim_tile_bw <- ggplot2::ggplot(delim_long, ggplot2::aes(x = .data$method, y = .data$labels, fill = .data$is_monophyletic, color = .data$is_monophyletic, group = .data$interaction)) +
      ggplot2::geom_line(lineend = "round", linejoin = "round", linewidth = 5, show.legend = FALSE) +
      ggplot2::geom_point(data = ~ subset(., !is.na(spp)), shape = 21, size = 4.2, show.legend = FALSE) +
      ggplot2::geom_point(data = ~ subset(., is.na(spp)), shape = 4, color = "black", show.legend = FALSE) +
      ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = c(0.5, 0.5))) +
      ggplot2::scale_x_discrete(position = "top", expand = ggplot2::expansion(add = c(0.5, 0.5))) +
      ggplot2::scale_fill_manual(values = c("FALSE" = "grey80", "TRUE" = "black"), na.value = "transparent") +
      ggplot2::scale_colour_manual(values = c("FALSE" = "grey80", "TRUE" = "black"), na.value = "transparent") +
      ggplot2::theme(
        axis.title = ggplot2::element_blank(),
        axis.text.y = ggplot2::element_blank(),
        axis.text.x = ggplot2::element_text(color = "black", size = 10),
        axis.ticks.x = ggplot2::element_blank(),
        axis.ticks.y = ggplot2::element_blank(),
        panel.background = ggplot2::element_blank(),
        panel.grid.major = ggplot2::element_blank(),
        panel.grid.minor = ggplot2::element_blank()
      )

    # rescale tree plot
    pp2 <- pp +
      ggplot2::coord_cartesian(xlim = ggfun::xrange(pp), ylim = ggfun::yrange(delim_tile_bw), expand = FALSE) +
      ggtree::geom_treescale(color = "grey50", linesize = 1, fontsize = 3, y = ggfun::yrange(delim_tile_bw)[1])
  }

  x <- patchwork::wrap_plots(pp2, delim_tile_bw, widths = widths)

  return(x)
}

# TRUE for the rows whose group (in `groups`) is monophyletic in `phy`, by
# the topology rather than by the tip order of the plot; NA where the group is
# NA or the label is not a tip of `phy`.
.delim_is_monophyletic <- function(phy, labels, groups) {
  labels <- as.character(labels)
  groups <- as.character(groups)
  out <- rep(NA, length(labels))
  ok <- !is.na(groups) & labels %in% phy$tip.label
  reroot <- !ape::is.rooted(phy)
  for (g in unique(groups[ok])) {
    i <- ok & groups == g
    tips <- unique(labels[i])
    out[i] <- length(tips) == 1L || ape::is.monophyletic(phy, tips, reroot = reroot)
  }
  out
}
