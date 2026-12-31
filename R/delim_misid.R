#' Probability That Sequences Of A Named Species Are Misidentified
#'
#' @description
#' `delim_misid()` finds the sequences of a named species that fall in the
#' lineage of another species (in a delimitation such as a consensus), and
#' gives the probability that they are misidentified samples of that species
#' rather than biological or taxonomic non-monophyly (incomplete lineage
#' sorting, introgression, or a species not distinct in this marker).
#'
#' @param delim A data frame whose first column is `labels` (the haplotypes,
#'   as in `hap_tbl`, or the sequences) and whose other columns are partitions,
#'   such as the output of [join_delim()] or [delim_consensus()].
#' @param dna An object of class [DNAbin][ape::DNAbin] with all the sequences
#'   (aligned), named as in `labels`.
#' @param labels Vector of sequence names.
#' @param sppVector Vector of the species name of each sequence in `labels`.
#' @param partition Column of `delim` holding the lineages. Default: the only
#'   partition column, or `consensus` if there are several.
#' @param trees Optional trees on the haplotypes (a `multiPhylo`, such as
#'   bootstrap or posterior trees, or a single `phylo`), for the placement
#'   support. Without them, the placement term is 0.
#' @param hap_tbl Output from [hap_tbl()] or [collapse_others()] for
#'   `dna`. Computed with [hap_tbl()] if `NULL`.
#' @param event Optional vector, one value per sequence in `labels`, grouping
#'   the sequences that share a source, such as a study or a collection
#'   (`publishedAs` in [geophagus_info]). Each source is scored as one event,
#'   since its sequences are not independent errors. If `NULL`, the sequences
#'   of a species in a lineage form one event.
#' @param prior Prior probability that an event is a misidentification.
#'   Default `0.05`.
#' @param match When two sequences count as the same haplotype in the
#'   haplotype-sharing term. `"compatible"` (default): no difference on the
#'   sites where both have A, C, G or T, so ambiguous bases, gaps and
#'   different lengths do not prevent a match. `"exact"`: the same haplotype
#'   in `hap_tbl`.
#' @param p_share Probability that a haplotype of a separate lineage (not a
#'   misidentified sample) is the same as a host haplotype: the alternative of
#'   the haplotype-sharing term. Default `0.1`.
#' @param min_host Fewest host sequences for the haplotype-sharing term; with
#'   fewer, the host's haplotype frequencies are not estimated and the term is
#'   0. Default `10`.
#' @param exclude Regular expression for names that are not tested (such as
#'   undescribed species, `"sp."`); they can still be hosts.
#' @param clamp Each probability in the terms is kept within
#'   `[clamp, 1 - clamp]`, so each term lies within
#'   \eqn{\pm\log((1 - clamp)/clamp)}{±log((1 - clamp)/clamp)} (4.6 for the
#'   default `0.01`).
#'
#' @details
#' The sequences are collapsed into haplotypes, and each sequence takes the
#' lineage of its haplotype in `partition`. The home lineage of a species is
#' the lineage holding most of its sequences. Two kinds of case are scored:
#'
#' * *displaced*: sequences of a species in a lineage that is not its home
#'   lineage. The host is the species whose home lineage that is.
#' * *shared lineage*: a species whose home lineage is also the home lineage
#'   of a species with more sequences (the host): the species has no lineage
#'   of its own.
#'
#' Each case is split by `event`. The evidence is a log-likelihood ratio of
#' misidentification against biological non-monophyly, the sum of four terms:
#'
#' 1. *Distinct main lineage*: \eqn{\mathrm{logit}\, q(d)}{logit q(d)}, where
#'    \eqn{q(d)}{q(d)} is the probability that a distance \eqn{d}{d} is
#'    between rather than within lineages. It is a logistic regression on
#'    \eqn{\log_{10}(d + 0.001)}{log10(d + 0.001)} of the distances within
#'    the lineages of `partition` against those between each lineage and its
#'    nearest lineage (uncorrected p-distances with pairwise deletion), the
#'    two sets weighted equally, so \eqn{q(d)}{q(d)} rises with \eqn{d}{d}. \eqn{d}{d} is the mean distance between the rest of the
#'    species and the host; for a shared lineage, between the species and the
#'    host inside the lineage. A species whose other sequences form a lineage
#'    distinct from the host points to misidentification.
#' 2. *One-way mixing*: \eqn{\log((1 - a)/a)}{log((1 - a)/a)}, where \eqn{a}{a}
#'    is the share of host sequences in the lineages of the rest of the
#'    species. Mixing in both directions points to a biological cause. 0 for
#'    a shared lineage.
#' 3. *Placement support*: \eqn{\mathrm{logit}\, s}{logit s}, where \eqn{s}{s}
#'    is the share of `trees` in which the nearest tip (by patristic
#'    distance) of the displaced haplotypes is a host haplotype rather than
#'    one of the rest of the species. 0 for a shared lineage or without
#'    `trees`.
#' 4. *Haplotype sharing*: a misidentified sample is a random draw from the
#'    host, so it usually carries a host haplotype already sampled, with the
#'    Good-Turing probability \eqn{p_1 = 1 - f_1/n}{p1 = 1 - f1/n}, where
#'    \eqn{f_1}{f1} is the number of the \eqn{n}{n} host sequences that share
#'    their haplotype with no other host sequence. Of the \eqn{m}{m} distinct
#'    haplotypes of the event, \eqn{k}{k} are host haplotypes; the term is
#'    \eqn{k \log(p_1/p_0) + (m - k) \log((1 - p_1)/(1 - p_0))}{k log(p1/p0) + (m - k) log((1 - p1)/(1 - p0))},
#'    with \eqn{p_0}{p0} = `p_share`. No difference between sequences is
#'    tolerated: allowing one turns the term into a test of membership of the
#'    host's gene pool, which a species sharing that gene pool also passes.
#'
#' The posterior probability of misidentification is
#' \eqn{\pi \mathrm{LR} / (\pi \mathrm{LR} + 1 - \pi)}{prior LR / (prior LR + 1 - prior)}.
#'
#' The probabilities are not calibrated: in clear cases the terms reach their
#' bounds, and they are treated as independent although they are not (a
#' sequence sharing a host haplotype also has full placement support). Read
#' them as a ranking of the cases. With a single marker, a misidentified
#' sample and a recently introgressed individual give the same evidence; only
#' the prior, and metadata such as a locality outside the native range,
#' separate them. The result depends on the delimitation used as lineages.
#'
#' **Overlap.** In an alignment, the 5' and 3' ends of a sequence that
#' hold only `-`, `?` or `N` are missing data (best coded `-`); within the
#' sequence, `-` is a deletion and `?` or `N` an ambiguous base (best coded
#' `N`). Two sequences overlap over the sites between the later start and
#' the earlier end. If any two do not overlap, their distance is undefined,
#' and `delim_misid()` stops, listing the groups of sequences that do not
#' overlap, which groups do not overlap which, and the largest set of
#' sequences that all overlap one another: one group of each such pair must
#' be removed.
#'
#' @return
#' An object of class [tbl_df][tibble::tbl_df], one row per case and event,
#' ordered by decreasing `p_misid`: `type` (`"displaced"` or
#' `"shared lineage"`), `species`, `host`, `lineage`, `event`, `sequences`
#' (the names of the sequences of the case and event, separated by `", "`:
#' for a displaced case, the displaced sequences; for a shared lineage, the
#' sequences of the species in the lineage), `n_out` (their number), `n_core` (other sequences of the species),
#' `n_host`, the mean distances `d_out_host`, `d_out_core` and
#' `d_core_host`, `q_core_host`, `reciprocity` (\eqn{a}{a}), `support`
#' (\eqn{s}{s}), `hap_out` (\eqn{m}{m}), `hap_shared` (\eqn{k}{k}),
#' `p_match` (\eqn{p_1}{p1}), the four terms `term_distinct`,
#' `term_oneway`, `term_support` and `term_sharing`, `log_lr` and
#' `p_misid`.
#'
#' @references
#' Good, I. J. (1953). The population frequencies of species and the
#' estimation of population parameters. Biometrika, 40, 237-264.
#'
#' Funk, D. J. & Omland, K. E. (2003). Species-level paraphyly and polyphyly:
#' frequency, causes, and consequences, with insights from animal
#' mitochondrial DNA. Annual Review of Ecology, Evolution, and Systematics,
#' 34, 397-423.
#'
#' @author
#' Tomas Hrbek.
#'
#' @examples
#' \donttest{
#' # lineages: the frequency-difference consensus of the molecular methods
#' cons <- delim_consensus(geophagus_delims[, names(geophagus_delims) != "morph"])
#'
#' mis <- delim_misid(cons, geophagus,
#'   labels = geophagus_info$gbAccession,
#'   sppVector = geophagus_info$scientificName,
#'   trees = geophagus_raxml_bootstrap,
#'   event = geophagus_info$publishedAs
#' )
#' mis[, c("type", "species", "host", "sequences", "log_lr", "p_misid")]
#' }
#'
#' @export
delim_misid <- function(delim, dna, labels, sppVector, partition = NULL, trees = NULL,
                        hap_tbl = NULL, event = NULL, prior = 0.05,
                        match = c("compatible", "exact"), p_share = 0.1,
                        min_host = 10, exclude = "sp\\.", clamp = 0.01) {
  match <- match.arg(match)

  # ---- checks
  if (!is.data.frame(delim) || !"labels" %in% names(delim) || ncol(delim) < 2L) {
    cli::cli_abort("{.arg delim} must be a data frame with a {.field labels} column and at least one partition column.")
  }
  parts <- setdiff(names(delim), "labels")
  if (is.null(partition)) {
    partition <- if (length(parts) == 1L) parts else if ("consensus" %in% parts) "consensus" else
      cli::cli_abort(c("{.arg delim} has several partitions; choose one with {.arg partition}.",
                       "i" = "Columns: {.val {parts}}."))
  }
  if (!is.character(partition) || length(partition) != 1L || !partition %in% parts) {
    cli::cli_abort("{.arg partition} must name one partition column of {.arg delim}: {.val {parts}}.")
  }
  if (!inherits(dna, "DNAbin")) {
    cli::cli_abort("{.arg dna} must be an object of class {.cls DNAbin}, not {.cls {class(dna)}}.")
  }
  .check_overlap(.read_aligned_dna(dna, arg = "dna"), arg = "dna")
  if (missing(labels) || missing(sppVector) || length(labels) != length(sppVector)) {
    cli::cli_abort("{.arg labels} and {.arg sppVector} must be given, with the same length.")
  }
  if (!is.null(event) && length(event) != length(labels)) {
    cli::cli_abort("{.arg event} must have one value per element of {.arg labels}.")
  }
  if (inherits(trees, "phylo")) trees <- list(trees)
  if (!is.null(trees) && !all(vapply(trees, inherits, logical(1), "phylo"))) {
    cli::cli_abort("{.arg trees} must be a {.cls multiPhylo}, a {.cls phylo} or a list of them.")
  }
  for (nm in c("prior", "p_share", "clamp")) {
    x <- get(nm)
    if (!is.numeric(x) || length(x) != 1L || is.na(x) || x <= 0 || x >= 1) {
      cli::cli_abort("{.arg {nm}} must be a single number between 0 and 1.")
    }
  }

  # ---- sequences, haplotypes and lineages
  if (is.null(dna_names <- names(dna)) && is.matrix(dna)) dna_names <- rownames(dna)
  acc <- as.character(dna_names)
  labels <- as.character(labels)
  sp <- as.character(sppVector)[match(acc, labels)]
  ev <- if (is.null(event)) rep(NA_character_, length(acc)) else as.character(event)[match(acc, labels)]
  ev_key <- ifelse(is.na(ev), "", ev)

  if (is.null(hap_tbl)) hap_tbl <- hap_tbl(dna)
  hap_long <- .hap_long(hap_tbl)
  hap <- hap_long$labels[match(acc, hap_long$sequence)]
  hap[is.na(hap)] <- acc[is.na(hap)]
  dl <- as.character(delim$labels)
  lin <- as.character(delim[[partition]])[match(hap, dl)]
  by_seq <- is.na(lin)
  lin[by_seq] <- as.character(delim[[partition]])[match(acc[by_seq], dl)]
  ok <- !is.na(lin) & !is.na(sp)
  if (sum(!is.na(lin)) == 0L) {
    cli::cli_abort("No sequence of {.arg dna} has a lineage in {.arg delim}: check that {.field labels} holds the haplotypes or sequences of {.arg dna}.")
  }

  d <- as.matrix(ape::dist.dna(dna, model = "raw", pairwise.deletion = TRUE))
  same_hap <- if (match == "compatible") {
    as.matrix(ape::dist.dna(dna, model = "N", pairwise.deletion = TRUE)) == 0
  } else {
    h <- outer(hap, hap, "==")
    h & !is.na(h)
  }

  # ---- within- vs between-lineage distances: q(d) = P(between | d)
  L <- split(which(ok), lin[ok])
  if (length(L) < 2L) {
    cli::cli_abort("{.arg partition} has fewer than two lineages with named sequences.")
  }
  intra <- unlist(lapply(L, function(i) if (length(i) > 1L) d[i, i][upper.tri(d[i, i])]))
  lin_mean <- matrix(Inf, length(L), length(L))
  for (a in seq_along(L)) for (b in seq_along(L)) if (a != b) lin_mean[a, b] <- mean(d[L[[a]], L[[b]]])
  inter <- unlist(lapply(seq_along(L), function(a) as.vector(d[L[[a]], L[[which.min(lin_mean[a, ])]]])))
  if (length(intra) < 2L || length(inter) < 2L) {
    cli::cli_abort("Too few sequences to estimate the within- and between-lineage distances.")
  }
  # logistic regression of between (1) vs within (0) on log distance, the two
  # classes weighted equally: q(d) rises monotonically with d (a ratio of
  # smoothed densities is not monotone beyond the observed distances)
  tr <- function(x) log10(x + 1e-3)
  y <- rep(c(0, 1), c(length(intra), length(inter)))
  lx <- tr(c(intra, inter))
  w <- ifelse(y == 1, 1 / length(inter), 1 / length(intra))
  fit <- suppressWarnings(stats::glm.fit(cbind(1, lx), y, weights = w, family = stats::quasibinomial()))
  beta <- fit$coefficients
  if (!all(is.finite(beta)) || beta[2] <= 0) {
    cli::cli_warn("The probability of a between-lineage distance does not increase with distance in {.arg delim}; the distinct-lineage term is unreliable.")
  }
  q <- function(x) {
    min(max(stats::plogis(beta[1] + beta[2] * tr(x)), clamp), 1 - clamp)
  }
  logit <- function(p) log(p / (1 - p))
  cap <- logit(1 - clamp)

  # ---- placement support on the trees
  coph <- if (is.null(trees)) NULL else lapply(trees, ape::cophenetic.phylo)
  tips_of <- function(idx) unique(hap[idx])
  support <- function(o, host, core) {
    if (is.null(coph) || !length(core)) return(NA_real_)
    ht <- tips_of(host)
    ct <- setdiff(tips_of(core), ht)
    hits <- vapply(coph, function(cm) {
      ot <- intersect(tips_of(o), rownames(cm))
      h2 <- intersect(ht, rownames(cm))
      c2 <- intersect(ct, rownames(cm))
      if (!length(ot) || !length(h2) || !length(c2)) return(NA_real_)
      mean(vapply(ot, function(t) {
        if (t %in% h2) return(TRUE)
        min(cm[t, setdiff(h2, t)]) < min(cm[t, setdiff(c2, t)])
      }, logical(1)))
    }, numeric(1))
    hits <- hits[!is.na(hits)]
    if (!length(hits)) return(NA_real_)
    (sum(hits) + 0.5) / (length(hits) + 1)
  }

  # ---- haplotype sharing (Good-Turing)
  sharing <- function(o, host) {
    oh <- unique(hap[o])
    hit <- apply(same_hap[o, host, drop = FALSE], 1, any)
    k <- sum(vapply(oh, function(x) any(hit[hap[o] == x]), logical(1)))
    if (length(host) < min_host) return(list(m = length(oh), k = k, p1 = NA_real_, term = 0))
    nh <- same_hap[host, host, drop = FALSE]
    diag(nh) <- FALSE
    p1 <- min(max(1 - sum(!apply(nh, 1, any)) / length(host), clamp), 1 - clamp)
    term <- k * log(p1 / p_share) + (length(oh) - k) * log((1 - p1) / (1 - p_share))
    list(m = length(oh), k = k, p1 = p1, term = min(max(term, -cap), cap))
  }

  # ---- cases
  home <- tapply(lin[ok], sp[ok], function(x) names(which.max(table(x))))
  out <- list()
  for (h in names(L)) {
    idx <- L[[h]]
    tab <- sort(table(sp[idx]), decreasing = TRUE)
    if (length(tab) < 2L) next
    for (l in names(tab)) {
      if (grepl(exclude, l)) next
      others <- setdiff(names(tab), l)
      at_home <- others[home[others] == h]
      shared <- home[[l]] == h
      if (shared && !(length(at_home) && tab[[at_home[1]]] > tab[[l]])) next
      m <- if (length(at_home)) at_home[1] else others[1]
      host <- idx[sp[idx] == m]
      core <- if (shared) integer(0) else which(ok & sp == l & lin != h)
      for (e in unique(ev_key[idx[sp[idx] == l]])) {
        o <- idx[sp[idx] == l & ev_key[idx] == e]
        if (shared) {
          d_ch <- mean(d[idx[sp[idx] == l], host])
          a <- NA_real_
          s <- NA_real_
          g_term <- logit(q(d_ch))
          a_term <- 0
        } else {
          core_all <- which(ok & lin %in% unique(lin[core]))
          a <- if (length(core)) mean(sp[core_all] == m) else NA_real_
          d_ch <- if (length(core)) mean(d[core, host]) else NA_real_
          s <- support(o, host, core)
          g_term <- if (length(core)) logit(q(d_ch)) else 0
          a_term <- if (length(core)) log((1 - a + clamp) / (a + clamp)) else 0
        }
        s_term <- if (is.na(s)) 0 else logit(min(max(s, clamp), 1 - clamp))
        hs <- sharing(o, host)
        llr <- g_term + a_term + s_term + hs$term
        d_out_host <- mean(d[o, host])
        d_out_core <- if (length(core)) mean(d[o, core]) else NA_real_
        q_ch <- if (!is.na(d_ch)) q(d_ch) else NA_real_
        n_out <- length(o)
        n_core <- length(core)
        n_host <- length(host)
        out[[length(out) + 1L]] <- tibble::tibble(
          type = if (shared) "shared lineage" else "displaced",
          species = l, host = m, lineage = h,
          event = if (nzchar(e)) e else NA_character_,
          sequences = paste(acc[o], collapse = ", "),
          n_out = n_out, n_core = n_core, n_host = n_host,
          d_out_host = d_out_host, d_out_core = d_out_core, d_core_host = d_ch,
          q_core_host = q_ch, reciprocity = a, support = s,
          hap_out = hs$m, hap_shared = hs$k, p_match = hs$p1,
          term_distinct = g_term, term_oneway = a_term, term_support = s_term,
          term_sharing = hs$term, log_lr = llr,
          p_misid = prior * exp(llr) / (prior * exp(llr) + 1 - prior)
        )
      }
    }
  }

  if (!length(out)) {
    cli::cli_inform(c("i" = "No named species shares a lineage of {.field {partition}} with another species."))
    return(tibble::tibble(
      type = character(), species = character(), host = character(), lineage = character(),
      event = character(), sequences = character(), n_out = integer(), n_core = integer(), n_host = integer(),
      d_out_host = numeric(), d_out_core = numeric(), d_core_host = numeric(),
      q_core_host = numeric(), reciprocity = numeric(), support = numeric(),
      hap_out = integer(), hap_shared = integer(), p_match = numeric(),
      term_distinct = numeric(), term_oneway = numeric(), term_support = numeric(),
      term_sharing = numeric(), log_lr = numeric(), p_misid = numeric()
    ))
  }
  res <- dplyr::bind_rows(out)
  res[order(-res$p_misid), ]
}
