#' Consensus of Species Delimitations
#'
#' @description
#' `delim_consensus()` summarises several species delimitations of the same
#' samples (the output of [delim_join()]) as one partition. By default it
#' keeps the groups found more often than any group that conflicts with
#' them (a frequency-difference consensus); other methods select groups in
#' other ways, as consensus trees do with clades, or take a majority vote
#' per sample.
#'
#' @param delim Output from [delim_join()]: a first column `labels` and one
#'   column per delimitation.
#' @param n_match An integer. Threshold for `method = "majority"`. If not
#'   specified, returns a warning and the threshold will be defined as
#'   `ceiling(ncol(delim[, -1])/2)`, or 2 if there are only two delimitations. Giving `n_match` without `method`
#'   selects `method = "majority"` (the behaviour before 0.4.3.9014); the
#'   other methods ignore it, with a warning.
#' @param method The consensus:
#'   \describe{
#'     \item{`"frequency"`}{(default) groups found in more delimitations
#'       than any group that conflicts with them (frequency-difference
#'       consensus).}
#'     \item{`"majority"`}{majority vote per sample (below); the default
#'       before 0.4.3.9014, and still used when `n_match` is given without
#'       `method`.}
#'     \item{`"loose"`}{groups that conflict with no delimitation (loose,
#'       or semi-strict, consensus; Bremer's combinable components).}
#'     \item{`"greedy"`}{groups added from the most to the least frequent
#'       while they do not conflict with those already accepted (greedy, or
#'       extended majority-rule, consensus).}
#'     \item{`"adams"`}{samples are together if and only if every
#'       delimitation puts them together: the finest partition that all the
#'       delimitations coarsen (what the Adams consensus reduces to for
#'       partitions).}
#'   }
#' @param level For `"loose"`, `"frequency"` and `"greedy"`: how nested
#'   groups are resolved into one partition. `"support"` (default) keeps,
#'   within each group, either the group or the smaller groups that make it
#'   up, whichever is found in more delimitations per sample (ties go to the
#'   smaller groups); `"fine"` always keeps the smaller groups and
#'   `"coarse"` always the larger group.
#'
#' @details
#' **Groups and conflict.** Each delimitation is a partition of the samples
#' into groups. Two groups *conflict* when they share samples but neither
#' contains the other: the delimitations disagree about where the boundary
#' lies. Nested groups do not conflict (one delimitation splits what another
#' lumps), nor do disjoint ones. A group conflicts with a delimitation when
#' it conflicts with one of its groups, i.e. when it is neither within one
#' of its groups nor a union of its groups.
#'
#' **Majority vote** (`"majority"`). `delim_consensus()` iterates
#' row-by-row, counting the number of matching species partition names
#' across all species delimitation methods in [delim_join] output. If the
#' sum of identical partition names is greater or equal `n_match`, the
#' consensus column will be filled with its partition name. Otherwise,
#' consensus column will be filled with [NA][base::NA]. As [delim_join()]
#' gives identical groups the same name, this keeps the groups found in at
#' least `n_match` delimitations (a majority-rule consensus of groups); any
#' disagreement among the others leaves their samples without a consensus.
#'
#' **Non-conflicting groups** (`"loose"`, `"frequency"`, `"greedy"`).
#' Every distinct group of every delimitation is a candidate, with its
#' support (the number of delimitations having exactly that group).
#' `"loose"` keeps the candidates that conflict with no delimitation; one
#' dissenting delimitation is enough to exclude a group. `"frequency"`
#' keeps a candidate when its support is greater than that of every
#' candidate conflicting with it, so a well-supported group survives a
#' minority that disagrees; it keeps every group kept by `"loose"`.
#' `"greedy"` accepts candidates by decreasing support (ties in the order
#' of the columns of `delim`, then of first appearance) when they conflict
#' with no group already accepted, and so keeps the most groups. In all
#' three the groups kept never conflict with each other: they are disjoint
#' or nested, like the clades of a tree. `level` then chooses, wherever
#' groups are nested, between the larger group and the smaller ones (which
#' must then cover it, so that no sample loses its group). Every group of
#' the result is a group of at least one delimitation, and keeps its name
#' (that of the first column having it). Names that are not unique across
#' the delimitations (when `delim` does not come from [delim_join()], which
#' gives identical groups the same name and different groups different
#' names) are replaced by `consensus_1`, `consensus_2`, ...
#' Samples in no group kept get `NA` (no consensus); a message gives their
#' number.
#'
#' **Adams** (`"adams"`). Two samples are in the same group if and only if
#' all delimitations put them together, so every sample gets a group, but
#' groups may be new (intersections of groups of different delimitations);
#' those are named `adams_1`, `adams_2`, ... For partitions, the Adams
#' consensus (Adams 1972, 1986), whose root is the product of the input
#' trees' root partitions, gives exactly this partition.
#'
#' The groups are compared as sets of samples, so the methods other than
#' `"majority"` do not depend on the group names. A partition column with
#' samples without a group (`NA`), such as the morphological species of
#' [morph_tbl()] with haplotypes of ambiguous name, is left out of these
#' consensus methods, with a message. In `"majority"`, an `NA` counts as a
#' vote for no group.
#'
#' @return
#' an object of class [tbl_df][tibble::tbl_df]: `delim` with a column
#' `consensus`. For `"loose"`, `"frequency"` and `"greedy"` it has the
#' attribute `"clusters"`, a tibble of the candidate groups: `cluster`
#' (name), `n` (samples), `support`, `methods` (the delimitations having
#' it), `conflicts` (the delimitations it conflicts with), `kept` (kept by
#' the method), `selected` (in the consensus partition) and `labels`.
#'
#' @references
#' Adams E. N. 1972. Consensus techniques and the comparison of taxonomic
#' trees. \emph{Systematic Zoology} 21: 390-397.
#'
#' Adams E. N. 1986. N-trees as nestings: complexity, similarity, and
#' consensus. \emph{Journal of Classification} 3: 299-317.
#'
#' Bremer K. 1990. Combinable component consensus. \emph{Cladistics} 6:
#' 369-372.
#'
#' Bryant D. 2003. A classification of consensus methods for
#' phylogenetics. In: Janowitz M. et al. (eds.) \emph{Bioconsensus}. DIMACS
#' Series in Discrete Mathematics and Theoretical Computer Science 61:
#' 163-184.
#'
#' Jansson J., Shen C., Sung W.-K. 2016. Improved algorithms for
#' constructing consensus trees. \emph{Journal of the ACM} 63: 28.
#'
#' @author
#' Pedro S. Bittencourt, Tomas Hrbek
#'
#' @seealso [delim_join()], [diagnostic_chars()], [delim_compare()].
#'
#' @examples
#'
#' # groups found more often than any conflicting group (the default);
#' # geophagus_delims includes the morphological species ("morph") as one
#' # of the delimitations
#' freq <- delim_consensus(geophagus_delims)
#' freq
#' table(is.na(freq$consensus))
#' attr(freq, "clusters")
#'
#' # groups that no delimitation contradicts
#' loose <- delim_consensus(geophagus_delims, method = "loose")
#' table(is.na(loose$consensus))
#'
#' # majority vote: groups found in at least 5 of the 8 delimitations
#' majority <- delim_consensus(geophagus_delims, n_match = 5)
#' table(is.na(majority$consensus))
#'
#' @export
delim_consensus <- function(delim, n_match = NULL,
                            method = c("frequency", "majority", "loose", "greedy", "adams"),
                            level = c("support", "fine", "coarse")) {
  if (missing(method) && !is.null(n_match)) method <- "majority"
  method <- match.arg(method)
  level <- match.arg(level)
  if (method != "majority") {
    if (!is.null(n_match))
      cli::cli_warn("{.arg n_match} is only used by {.code method = \"majority\"}; it is ignored.")
    return(.delim_consensus_sets(delim, method, level))
  }

  if(is.null(n_match)){

    n_match <- max(2, ceiling(ncol(delim[, -1])/2))

    cli::cli_warn("{cli::col_yellow({cli::symbol$warning})} {.arg n_match} was not found. Using {.arg n_match= {.val {n_match}}}  instead.")

  }

  if(n_match <= 1 || n_match >= ncol(delim[,-1])+1){

    cli::cli_abort(c("{.arg n_match} must be a value between {.val {as.numeric(2)}} and {.val {ncol(delim[, -1])}}.",
                     "i" = "You've supplied an input file with {.val {ncol(delim)}} column{?s}."))

  }

  if (n_match >= 1 & n_match <= ncol(delim[, -1])) {

    cons_delim <- delim |>
      dplyr::rowwise() |>
      dplyr::mutate(consensus= list(vctrs::vec_count(dplyr::c_across(2:ncol(delim))))) |>
      tidyr::unnest("consensus") |>
      dplyr::ungroup() |>
      dplyr::group_by(.data$labels) |>
      dplyr::mutate( consensus = dplyr::case_when(
          sum(.data$count == max(.data$count)) > 1 ~ NA_character_,
          max(.data$count) < {{ n_match }} ~ NA_character_,
          .default = .data$key[which.max(.data$count)]
        )
      ) |>
      dplyr::ungroup() |>
      dplyr::distinct(labels, .keep_all = TRUE) |>
      dplyr::select(-.data$key, -.data$count)
  }

  return(cons_delim)
}


#' Consensus methods that compare groups as sets of samples
#' @keywords internal
#' @noRd
.delim_consensus_sets <- function(delim, method, level) {
  .check_delim_table(delim, min_parts = 1L)
  parts <- names(delim)[-1]
  if ("consensus" %in% parts)
    cli::cli_abort("{.arg delim} already has a {.field consensus} column.", call = rlang::caller_env())
  # partitions with samples without a group (NA, such as haplotypes with an
  # ambiguous name in morph_tbl()) do not vote
  has_na <- vapply(delim[parts], anyNA, logical(1))
  if (all(has_na))
    cli::cli_abort(c("Every partition column of {.arg delim} has samples without a group ({.code NA}).",
                     "i" = "The {.val {method}} consensus needs at least one complete partition."),
                   call = rlang::caller_env())
  if (any(has_na))
    cli::cli_inform(c("i" = "{.field {parts[has_na]}} {cli::qty(sum(has_na))}{?has/have} samples without a group ({.code NA}) and {?is/are} left out of the {.val {method}} consensus."))
  out <- delim
  delim <- delim[c("labels", parts[!has_na])]
  parts <- parts[!has_na]
  n <- nrow(delim)

  if (method == "adams") {
    key <- do.call(paste, c(lapply(delim[parts], as.character), sep = "\r"))
    grp <- match(key, unique(key))
    nm <- .delim_cluster_names(delim, parts, split(seq_len(n), grp), "adams_")
    out$consensus <- nm[grp]
    return(out)
  }

  cl <- .delim_clusters(delim, parts)
  kept <- switch(method,
    loose = lengths(cl$conflicts) == 0L,
    frequency = cl$support > cl$max_conflict,
    greedy = .delim_greedy(cl, n)
  )
  sel <- .delim_select_level(cl, kept, level, n)
  name <- .delim_cluster_names(delim, parts, cl$members, NULL, cl$first)
  consensus <- rep(NA_character_, n)
  for (i in which(sel)) consensus[cl$members[[i]]] <- name[i]
  out$consensus <- consensus

  n_na <- sum(is.na(consensus))
  if (n_na)
    cli::cli_inform(c("!" = "{n_na} sample{?s} {?is/are} in no group kept by the {.val {method}} consensus, so {cli::qty(n_na)}{?it has/they have} no consensus ({.code NA})."))

  attr(out, "clusters") <- tibble::tibble(
    cluster = name, n = lengths(cl$members), support = cl$support,
    methods = lapply(cl$methods, function(j) parts[j]),
    conflicts = lapply(cl$conflicts, function(j) parts[j]),
    kept = kept, selected = sel,
    labels = lapply(cl$members, function(i) as.character(delim$labels)[i])
  )
  out
}

#' All distinct groups of the delimitations, with support and conflicts
#' @return list(members (integer vectors of rows), support, methods (column
#'   indices having the group), conflicts (column indices conflicting with
#'   it), max_conflict (largest support of a conflicting group), first
#'   (column and group giving its name))
#' @keywords internal
#' @noRd
.delim_clusters <- function(delim, parts) {
  n <- nrow(delim)
  k <- length(parts)
  ids <- lapply(delim[parts], function(x) { x <- as.character(x); match(x, unique(x)) })
  sizes <- lapply(ids, tabulate)

  members <- list(); keys <- character(0); methods <- list(); first <- list()
  block_cluster <- vector("list", k)   # cluster index of each block of each column
  for (j in seq_len(k)) {
    blocks <- split(seq_len(n), ids[[j]])
    bc <- integer(length(blocks))
    for (b in seq_along(blocks)) {
      key <- paste(blocks[[b]], collapse = ",")
      m <- match(key, keys)
      if (is.na(m)) {
        members[[length(members) + 1L]] <- blocks[[b]]
        keys <- c(keys, key)
        methods[[length(methods) + 1L]] <- j
        first[[length(first) + 1L]] <- c(j, blocks[[b]][1])
        m <- length(members)
      } else {
        methods[[m]] <- c(methods[[m]], j)
      }
      bc[b] <- m
    }
    block_cluster[[j]] <- bc
  }
  support <- lengths(methods)

  # conflicts of each group with each delimitation: the group spans
  # several blocks of the column, some of them only partly
  nc <- length(members)
  conflicts <- vector("list", nc)
  max_conflict <- numeric(nc)
  for (i in seq_len(nc)) {
    C <- members[[i]]
    conf <- integer(0)
    mx <- 0
    for (j in seq_len(k)) {
      u <- unique(ids[[j]][C])
      if (length(u) == 1L) next                       # within one block
      partial <- u[tabulate(ids[[j]][C], length(sizes[[j]]))[u] < sizes[[j]][u]]
      if (!length(partial)) next                      # a union of blocks
      conf <- c(conf, j)
      mx <- max(mx, support[block_cluster[[j]][partial]])
    }
    conflicts[[i]] <- conf
    max_conflict[i] <- mx
  }
  list(members = members, support = support, methods = methods, conflicts = conflicts,
       max_conflict = max_conflict, first = first)
}

#' Greedy consensus: accept groups by decreasing support if they conflict
#' with none already accepted
#' @keywords internal
#' @noRd
.delim_greedy <- function(cl, n) {
  nc <- length(cl$members)
  size <- lengths(cl$members)
  ord <- order(-cl$support, seq_len(nc))
  kept <- logical(nc)
  acc_of <- vector("list", n)   # accepted groups containing each sample
  for (i in ord) {
    C <- cl$members[[i]]
    a <- unlist(acc_of[C], use.names = FALSE)
    ok <- TRUE
    if (length(a)) {
      inter <- tabulate(a, nc)
      u <- which(inter > 0L)
      ok <- all(inter[u] == size[u] | inter[u] == length(C))
    }
    if (ok) {
      kept[i] <- TRUE
      for (x in C) acc_of[[x]] <- c(acc_of[[x]], i)
    }
  }
  kept
}

#' Resolve nested groups into a partition
#'
#' The kept groups are disjoint or nested. For each, its children are the
#' largest kept groups strictly inside it; the children replace the group
#' only if they cover it (no sample loses its group).
#' @keywords internal
#' @noRd
.delim_select_level <- function(cl, kept, level, n) {
  idx <- which(kept)
  size <- lengths(cl$members)
  idx <- idx[order(size[idx], idx)]           # smallest first
  parent <- rep(NA_integer_, length(cl$members))
  owner <- rep(NA_integer_, n)                # largest kept group seen so far
  for (i in idx) {
    C <- cl$members[[i]]
    ch <- unique(owner[C])
    ch <- ch[!is.na(ch)]
    parent[ch] <- i
    owner[C] <- i
  }
  children <- split(seq_along(parent), factor(parent, levels = seq_along(parent)))
  sel <- logical(length(cl$members))
  score <- cl$support * size
  best <- numeric(length(cl$members))
  use_children <- logical(length(cl$members))
  for (i in idx) {                            # children before parents
    ch <- children[[i]]
    covered <- length(ch) && sum(size[ch]) == size[i]
    best[i] <- score[i]
    if (covered) {
      s <- sum(best[ch])
      use_children[i] <- switch(level, fine = TRUE, coarse = FALSE, support = s >= score[i])
      if (use_children[i]) best[i] <- s
    }
  }
  mark <- function(i) {
    if (use_children[i]) for (c in children[[i]]) mark(c) else sel[i] <<- TRUE
  }
  for (i in idx[is.na(parent[idx])]) mark(i)
  sel
}

#' Names of groups: that of the group in the column where it first appears;
#' new groups (or duplicated names) get a prefix and a number
#' @keywords internal
#' @noRd
.delim_cluster_names <- function(delim, parts, members, prefix, first = NULL) {
  nm <- character(length(members))
  if (is.null(first)) {
    # match each group to an identical group of some column
    for (i in seq_along(members)) {
      C <- members[[i]]
      for (p in parts) {
        g <- as.character(delim[[p]])
        if (length(unique(g[C])) == 1L && sum(g == g[C[1]]) == length(C)) {
          nm[i] <- g[C[1]]
          break
        }
      }
    }
  } else {
    for (i in seq_along(members))
      nm[i] <- as.character(delim[[parts[first[[i]][1]]]])[first[[i]][2]]
  }
  if (is.null(prefix)) prefix <- "consensus_"
  new <- !nzchar(nm) | duplicated(nm) | nm %in% nm[duplicated(nm)]
  nm[new] <- paste0(prefix, seq_len(sum(new)))
  nm
}
