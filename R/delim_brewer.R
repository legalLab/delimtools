#' Customize Delimitation Colors
#'
#' @description
#' `delim_brewer()` returns a set of colors created by interpolating or using
#' color palettes from [RColorBrewer][RColorBrewer::brewer.pal], 
#' [viridisLite][viridisLite::viridis.map] or [randomcoloR][randomcoloR::distinctColorPalette].
#'
#' @param delim Output from [join_delim].
#' @param package Package which contains color palettes. Available options are
#' "RColorBrewer", "viridisLite" or "randomcoloR".
#' @param palette A palette name. [brewer.pal][RColorBrewer::brewer.pal] for RColorBrewer
#' or [viridis][viridisLite::viridis.map] for viridisLite options.
#' @param seed Integer. Number to initialize random number generator.
#'
#' @details
#' `delim_brewer()` interpolates over a color palette and returns a vector of random colors
#' whose length is equal to the sum of unique species delimitation partitions in `delim`.
#' For reproducibility, make sure to provide a `seed`. If not provided, [Sys.time][base::Sys.time]
#' will be used as seed instead. The same `seed` gives the same colors in every R session.
#' With `package = "randomcoloR"`, the colors are computed by the method of
#' [distinctColorPalette][randomcoloR::distinctColorPalette], but not by that function, whose
#' colors differ between sessions whatever the seed; the package need not be installed. One should also try different seeds to get best color combinations for plotting.
#'
#' @return
#' A `character` vector of hexadecimal color codes.
#'
#' @author
#' Rupert A. Collins, Pedro S. Bittencourt
#'
#' @examples
#'
#' # create a vector of colors
#' cols <- delim_brewer(geophagus_delims, package = "randomcoloR")
#'
#' @export
delim_brewer <- function(delim, package = NULL, palette = NULL, seed = NULL) {
  nclust <- delim |>
    tidyr::pivot_longer(cols = -labels, names_to = "method", values_to = "clusters") |>
    dplyr::summarise(n = dplyr::n_distinct(.data$clusters, na.rm = TRUE)) |>
    dplyr::pull(1)
  
  if (is.null(package)) {
    package <- "RColorBrewer"
    
    cli::cli_warn(c("{cli::col_yellow({cli::symbol$warning})} Argument {.arg package} not found. Using {.pkg RColorBrewer} package.",
                    "i" = "Available packages are {.pkg RColorBrewer}, {.pkg viridisLite} and {.pkg randomcoloR}"
    ))
  }
  
  # check if package is installed (the "randomcoloR" palette is computed here)
  if (package != "randomcoloR") {
    rlang::check_installed(package, reason = "to generate colors")
  }
  
  if (package == "randomcoloR" && !is.null(palette)) {
    cli::cli_warn("{cli::col_yellow({cli::symbol$warning})} Argument {.arg palette} not required for {.pkg randomcoloR}")
  }

  if (is.null(palette) && package != "randomcoloR") {
    palette <- "Set1"

    cli::cli_warn(c("{cli::col_yellow({cli::symbol$warning})} Argument {.arg palette} not found. Using {.pkg RColorBrewer} {.strong Set1} palette.",
      "i" = "Check {.pkg RColorBrewer} and {.pkg viridisLite} packages for more palette options."
    ))
  }

  if (is.null(seed)) {
    seed <- Sys.time()

    cli::cli_warn(c("{cli::col_yellow({cli::symbol$warning})} Argument {.arg seed} not found. Using {.fn Sys.time} as seed.",
      "i" = "For reproducibility, you may want to set a custom {.arg seed} instead. {.arg seed} is printed below:",
      "{seed}"
    ))
  }
  
  if (package == "RColorBrewer") {
    mpal <- RColorBrewer::brewer.pal.info[palette, ]$maxcolors

    if (nclust <= mpal) {
      # the palette's own colours (brewer.pal() gives at least 3)
      cpal <- RColorBrewer::brewer.pal(max(nclust, 3L), palette)[seq_len(nclust)]
    } else {
      # more groups than colours: interpolate
      get_palette <- grDevices::colorRampPalette(RColorBrewer::brewer.pal(mpal, palette))
      cpal <- get_palette(nclust)
    }
  } else if (package == "viridisLite") {
    
    # check if scales is installed
    rlang::check_installed("scales", reason = "to use `viridisLite` palette colors")
    
    cpal <- scales::pal_viridis(option = palette)(nclust)

    if (length(unique(cpal)) < nclust) {
      get_palette <- grDevices::colorRampPalette(scales::pal_viridis(option = palette)(nclust))

      cpal <- get_palette(nclust)
    }
  } else if (package == "randomcoloR") {
    cpal <- withr::with_seed(seed = seed, code = .distinct_palette(nclust))
  }

  cols <- withr::with_seed(seed = seed, code = sample(cpal))

  return(cols)
}

# k distinct colours, by the method of randomcoloR::distinctColorPalette()
# (Ron Ammar, CC0): the centres of k clusters of random colours in the Lab
# space. That package draws the random colours when it is loaded, so no seed
# can repeat them in another session; here they are drawn at each call.
.distinct_palette <- function(k) {
  n <- max(2000L, 10L * k)
  # random in linear RGB, as in randomcoloR, then with the gamma of sRGB
  rgb <- matrix(stats::runif(3L * n), ncol = 3L)
  rgb <- ifelse(rgb <= 0.0031308, 12.92 * rgb, 1.055 * rgb^(1 / 2.4) - 0.055)
  lab <- grDevices::convertColor(rgb, from = "sRGB", to = "Lab")
  centers <- stats::kmeans(lab, k, iter.max = 100L)$centers
  grDevices::rgb(grDevices::convertColor(centers, from = "Lab", to = "sRGB"))
}
