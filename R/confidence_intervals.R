#' Confidence Intervals for Species Delimitations Methods
#'
#' @description
#' These functions compute confidence intervals for various species delimitation
#' methods, including GMYC, bGMYC, Local Minima, and mPTP.
#'
#' @details
#' Both `gmyc_ci` and `bgmyc_ci` can take a very long time to proccess, depending on how many
#' posterior trees are provided. As an alternative, these analyses can be sped up significantly
#' by running in parallel using [plan][future::plan].
#'
#' `locmin_ci()` first checks that every two sequences of `dna` overlap,
#' as [abgd()] does, and stops with a report of the groups of sequences
#' that do not. A bootstrap alignment (see [boot_dna()]) in which two
#' sequences that overlap by few sites lose every column in common, or in
#' which a pair has no distance, is discarded and drawn again, so the
#' interval always uses `reps` bootstrap alignments; a warning says how many
#' were discarded. Its distances are those of [dist.dna][ape::dist.dna] with
#' the arguments in `...`, so short overlaps are not checked, and by
#' default (`pairwise.deletion = FALSE`) only the sites without a gap or N
#' in any sequence are used; see [locmin_tbl()].
#'
#' @author
#' Pedro S. Bittencourt, Rupert A. Collins.
#'
#' @return
#' A vector containing the number of species partitions in `tr`, `dna` or `infile` followed by
#' the number of partitions in `posterior`, `reps` or `bootstraps`.
#'
#' @param tr A `phylo` object (\pkg{ape}); the maximum-likelihood (point-estimate) tree.
#' @param interval Optimisation interval for the null model scaling exponent; see [gmyc].
#' @param posterior Trees from posterior. An object of class [multiphylo][ape::multiphylo].
#' @name confidence_intervals
#'
#' @examples
#' \donttest{
#'
#' # gmyc confidence intervals
#'
#' # compute values using multisession mode
#' {
#'   try( future::plan("multisession") )
#'
#'   gmyc_res <- try( gmyc_ci(ape::as.phylo(geophagus_beast), geophagus_posterior) )
#'
#'   # reset future parameters
#'   try( future::plan("sequential") )
#' }
#'
#' # plot distribution
#' try(plot(density(gmyc_res)))
#'
#' # tabulate
#' try( tibble::tibble(
#'   method = "gmyc",
#'   point_estimate = gmyc_res[1],
#'   CI_95 = as.integer(quantile(gmyc_res[-1], probs = c(0.025, 0.975))) |>
#'     stringr::str_flatten(collapse = "-"),
#'   CI_mean = as.integer(mean(gmyc_res[-1])),
#'   CI_median = as.integer(stats::median(gmyc_res[-1]))
#' )
#')
#' }
#'
#' @export
#' @rdname confidence_intervals
gmyc_ci <- function(tr, posterior, method = "single", interval = c(0, 5)) {
  # combine trees and remove names
  trees <- c(tr, posterior) |> unname()

  # get a quiet GMYC function
  gmyc_quietly <- purrr::quietly(delimtools::gmyc)

  # run gmyc over trees and combine results
  gmyc_res <- furrr::future_map(trees,
    ~ {
      gmyc_quietly(.x, method = method, interval = interval) |>
        purrr::pluck("result") |>
        delimtools::gmyc_tbl() |>
        dplyr::pull(2) |>
        vctrs::vec_unique_count()
    },
    .options = furrr::furrr_options(seed = TRUE)
  ) |>
    purrr::list_c()
}

#' @inheritParams bgmyc
#' @param ppcutoff Posterior probability threshold for clustering samples into species partitions.
#' See [bgmyc_tbl()] for details. Default to 0.05.

#' @export
#' @rdname confidence_intervals
bgmyc_ci <- function(tr, posterior, ppcutoff = 0.05, mcmc, burnin,
                     thinning, py1 = 0, py2 = 2, pc1 = 0, pc2 = 2, t1 = 2,
                     t2 = 51, scale = c(20, 10, 5), start = c(1, 0.5, 50)) {
  # combine trees and remove names
  trees <- c(tr, posterior) |> unname()

  # run bGMYC over trees
  bgmyc_res <- furrr::future_map(trees,
    ~ {
      delimtools::bgmyc(.x,
        mcmc = mcmc,
        burnin = burnin,
        thinning = thinning,
        py1 = py1,
        py2 = py2,
        pc1 = pc1,
        pc2 = pc2,
        t1 = t1,
        t2 = t2,
        scale = scale,
        start = start,
        ppcutoff = ppcutoff,
        quiet = TRUE
      ) |>
        delimtools::bgmyc_tbl(ppcutoff = ppcutoff) |>
        dplyr::pull(2) |>
        vctrs::vec_unique_count()
    },
    .options = furrr::furrr_options(seed = TRUE)
  ) |>
    purrr::list_c()
}

#' @inheritParams boot_dna
#' @inheritParams locmin_tbl
#' @param reps Number of bootstrap replicates. Default to 100.
#' @param ... Further arguments to be passed to [dist.dna][ape::dist.dna].

#' @export
#' @rdname confidence_intervals
locmin_ci <- function(dna, block = 1, reps = 100, threshold = 0.01, haps = NULL, ...) {
  dna <- .read_aligned_dna(dna, arg = "dna")
  .check_block(block, ncol(dna))
  span <- .check_overlap(dna, arg = "dna")
  mat <- ape::dist.dna(dna, ...)
  # a pair without a distance in the alignment itself (no shared base, or
  # too divergent for the model) would have none in any bootstrap alignment
  .check_dist_defined(mat, arg = "dna")

  # bootstrap alignments; one in which two sequences no longer overlap, or
  # a pair has no distance, is discarded and drawn again
  dist_fun <- function(x) ape::dist.dna(x, ...)
  discarded <- c(empty = 0L, apart = 0L, undefined = 0L)
  boot_dist <- vector("list", reps)
  for (r in seq_len(reps)) {
    b <- .boot_draw(dna, span, block, dist_fun = dist_fun)
    boot_dist[[r]] <- b$dist
    discarded <- discarded + b$discarded
  }
  .warn_discarded(discarded, kept = reps)

  dist_ls <- append(boot_dist, list(mat), after = 0)

  locmin_quietly <- purrr::quietly(spider::localMinima)

  if (is.null(threshold)) {
    threshold <- locmin_quietly(mat) |>
      purrr::pluck("result", "localMinima", 1)

    cli::cli_warn("{cli::col_yellow({cli::symbol$warning})} Argument {.arg threshold} not provided.
                    Using {.val {threshold}} as cutoff value for clustering.")
  }

  if (threshold == "multiple") {
    threshold_ls <- purrr::map(
      dist_ls,
      ~ {
        locmin_quietly(.x) |>
          purrr::pluck("result", "localMinima", 1)
      }
    ) |>
      purrr::list_c()

    locmin_res <- purrr::map2(
      dist_ls, threshold_ls,
      ~ {
        delimtools::locmin_tbl(.x, .y, haps) |>
          dplyr::pull(2) |>
          vctrs::vec_unique_count()
      }
    ) |>
      purrr::list_c()
  } else {
    locmin_res <- purrr::map(
      dist_ls,
      ~ {
        .x |>
          delimtools::locmin_tbl(threshold, haps) |>
          dplyr::pull(2) |>
          vctrs::vec_unique_count()
      }
    ) |>
      purrr::list_c()
  }
  locmin_res
}

#' @inheritParams mptp_tbl
#' @param bootstraps Bootstrap trees. An object of class [multiphylo][ape::multiphylo].

#' @export
#' @rdname confidence_intervals
mptp_ci <- function(infile, bootstraps, exe = NULL, outfolder = NULL,
                    method = c("multi", "single"), minbrlen = 0.0001,
                    webserver = NULL) {
  method <- match.arg(method)
  tr_ml <- ape::read.tree(file = infile)

  if (!methods::is(bootstraps, "multiPhylo")) {
    cli::cli_warn("{cli::col_yellow({cli::symbol$warning})} Argument {.arg bootstraps}
                    must have class {.cls multiPhylo}. Try reading trees using {.fn ape::read.tree}")
  }

  trees <- c(tr_ml, bootstraps) |> unname()

  names(trees) <- c("atr", paste0("bootstrap_tree_", seq(1, length(bootstraps))))

  if (is.null(outfolder)) {
    # a new folder, so that files from earlier runs are not picked up
    outfolder <- tempfile("mptp_ci_")
    dir.create(outfolder)
  }

  # analyse exactly the trees written here, in order (ML tree first)
  infiles <- as.list(file.path(outfolder, paste0(names(trees), ".nwk")))
  purrr::walk2(trees, infiles, ~ ape::write.tree(.x, file = .y))

  if (is.null(minbrlen)) {
    minbrlen <- delimtools::min_brlen(tr_ml) |> purrr::pluck("dist", 1)
  }

  if (is.numeric(minbrlen)) {
    mptp_res <- purrr::map(
      infiles,
      ~ {
        delimtools::mptp_tbl(
          infile = .x,
          exe = exe,
          outfolder = outfolder,
          method = method,
          minbrlen = minbrlen,
          webserver = webserver
        ) |>
          dplyr::pull(2) |>
          vctrs::vec_unique_count()
      }
    ) |>
      purrr::list_c()
  } else if (minbrlen == "multiple") {
    minbr_ls <- purrr::map(
      trees,
      ~ {
        delimtools::min_brlen(.x, verbose = FALSE)
      } |>
        purrr::pluck("dist", 1)
    )

    mptp_res <- purrr::map2(
      infiles, minbr_ls,
      ~ {
        delimtools::mptp_tbl(
          infile = .x,
          exe = exe,
          outfolder = outfolder,
          method = method,
          minbrlen = .y,
          webserver = webserver
        ) |>
          dplyr::pull(2) |>
          vctrs::vec_unique_count()
      }
    ) |>
      purrr::list_c()
  }
}
