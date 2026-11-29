#' Plot Phylogenetic Trees With Species Delimitation Partitions
#'
#' @description
#' `delim_autoplot()` returns a phylogenetic tree plotted using `ggtree` alongside
#' with a customized tile plot using [geom_tile][ggplot2::geom_tile] combined by 
#' [wrap_plots][patchwork::wrap_plots].
#'
#' @param delim Output from [delim_join].
#' @param tr A [treedata][tidytree::treedata-class] object. Both phylogram and
#' ultrametric trees are supported.
#' @param consensus Logical. Should a consensus be estimated with
#' [delim_consensus()]? By default it is the frequency-difference consensus;
#' giving `n_match` selects the majority vote.
#' @param n_match An Integer. If `consensus = TRUE`, threshold for a
#' majority-vote consensus. If `NULL` (default), the frequency-difference
#' consensus is used. See [delim_consensus] for details.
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
#' @param hap_tbl Output from [haplotype_tbl()] or [collapse_others()]
#' (optional). If given, the tip label of each haplotype lists every epithet
#' (`species`) of the sequences collapsed into it, with the number of
#' sequences of each (also when it is 1), for example
#' `Geophagus_sveni (2), Geophagus_proximus (2)` or `Geophagus_neambi (1)`.
#' The epithet of the tip in its label (column 2 of `tbl_labs`) is replaced by
#' this list, which is appended if the label does not contain the epithet.
#' `tbl_labs` must then hold every sequence, not only the tips.
#'
#' @details
#' `delim_autoplot()` is a wrapper for tree plotting with associated data implemented
#' using `ggtree`, `ggplot2`, and `patchwork`. If `consensus = TRUE`,
#' a consensus bar will be plotted next to the species delimitation plot,
#' summarizing partitions across samples. If no consensus is reached, an "X" will be plotted instead.
#' An "X" also marks every sample without a group (`NA`) in a column of `delim`, with or
#' without `consensus`: for example, the samples left without a consensus in a column added
#' from [delim_consensus()].
#'
#' Trees are often built from unique haplotypes ([haplotype_tbl()]), so a tip
#' can stand for sequences that carry different names. Give `hap_tbl` and
#' `species` to show all of them in the tip labels.
#'
#' @return
#' A `patchwork` object.
#'
#' @author
#' Pedro S. Bittencourt, Rupert A. Collins.
#'
#' @examples
#' # view partitions using an ultrametric tree
#' p <- delim_autoplot(geophagus_delims, geophagus_beast)
#' p
#'
#' # view partitions using a phylogram
#' p1 <- delim_autoplot(geophagus_delims, geophagus_raxml)
#'
#' # show every epithet of the sequences collapsed into each haplotype
#' labs <- geophagus_info |>
#'   dplyr::mutate(labs = paste(gbAccession, "|", scientificName)) |>
#'   dplyr::select(gbAccession, labs, scientificName)
#' p2 <- delim_autoplot(geophagus_delims, geophagus_beast,
#'   tbl_labs = labs, species = "scientificName",
#'   hap_tbl = haplotype_tbl(geophagus, verbose = FALSE), hexpand = 0.5
#' )
#'
#' @export
delim_autoplot <- function(delim, tr, consensus = TRUE, n_match = NULL,
                           delim_order = NULL, tbl_labs = NULL, col_vec = NULL,
                           hexpand = 0.1, widths = c(0.5, 0.2),
                           species = NULL, hap_tbl = NULL) {
  
  # check if `patchwork` is installed
  rlang::check_installed("patchwork", reason = "to run `delim_autoplot` properly.")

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

  if (consensus == TRUE) {
    # reorder and turn into long format
    delim_long <- delim |>
      dplyr::arrange(match(labels, ggtree::get_taxa_name(pp))) |>
      delimtools::delim_consensus(n_match = n_match) |>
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
        axis.text.x = ggplot2::element_text(color = "black", size = 10),
        axis.ticks.x = ggplot2::element_blank(),
        axis.ticks.y = ggplot2::element_blank(),
        panel.background = ggplot2::element_blank(),
        panel.grid.major = ggplot2::element_blank(),
        panel.grid.minor = ggplot2::element_blank()
      )

    pp2 <- pp +
      ggplot2::coord_cartesian(xlim = ggfun::xrange(pp), ylim = ggfun::yrange(delim_tile), expand = FALSE) +
      ggtree::geom_treescale(color = "grey50", linesize = 1, fontsize = 3, y = ggfun::yrange(delim_tile)[1])
  } else {
    delim_long <- delim |>
      dplyr::arrange(match(labels, ggtree::get_taxa_name(pp))) |>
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
        axis.text.x = ggplot2::element_text(color = "black", size = 10),
        axis.ticks.x = ggplot2::element_blank(),
        axis.ticks.y = ggplot2::element_blank(),
        panel.background = ggplot2::element_blank(),
        panel.grid.major = ggplot2::element_blank(),
        panel.grid.minor = ggplot2::element_blank()
      )

    pp2 <- pp +
      ggplot2::coord_cartesian(xlim = ggfun::xrange(pp), ylim = ggfun::yrange(delim_tile), expand = FALSE) +
      ggtree::geom_treescale(color = "grey50", linesize = 1, fontsize = 3, y = ggfun::yrange(delim_tile)[1])
  }

  x <- patchwork::wrap_plots(pp2, delim_tile, widths = widths)

  return(x)
}

# Tip labels listing every taxonomic epithet of the sequences collapsed into
# each haplotype. `tbl_labs` holds one row per sequence (column 1) with its
# epithet in column `species_col` and the label to plot in column 2;
# `hap_tbl` is the output of haplotype_tbl() or collapse_others(). Returns
# `labs`, the rows of `tbl_labs` for the tips in `tips` with column 2
# relabelled, and `set`, the sorted epithets of each tip joined by ", ".
.delim_hap_labels <- function(tbl_labs, species_col, hap_tbl, tips) {
  if (!is.data.frame(hap_tbl) || !all(c("labels", "collapsed") %in% names(hap_tbl))) {
    cli::cli_abort(c("{.arg hap_tbl} must be the output of {.fn haplotype_tbl} or {.fn collapse_others}.",
      "i" = "It needs the columns {.field labels} and {.field collapsed}."
    ))
  }
  key <- as.character(tbl_labs[[1]])
  sp <- as.character(tbl_labs[[species_col]])
  hap <- as.character(hap_tbl$labels)
  members <- lapply(seq_along(hap), function(i) {
    x <- hap_tbl$collapsed[i]
    c(hap[i], if (!is.na(x) && nzchar(x)) trimws(strsplit(x, ",", fixed = TRUE)[[1]]))
  })
  names(members) <- hap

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
