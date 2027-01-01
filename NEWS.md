# delimtools (development version 0.4.3.9063)

## Documentation

* The help page of every function lists its authors, in the same format. 15
  functions had none, and the authors of 11 others were corrected.
* `?locmin_tbl` and `?mptp_tbl` named the authors of the original software as
  those of the functions. They now name the authors of the functions, and cite
  the software.
* `?locmin_tbl` credits Samuel Brown, who originally wrote `localMinima()` and
  `tclust()` for the package `spider`, and Tomas Hrbek for the present version of
  `tclust()`.
* The vignette shows `gmyc_support()` and `bgmyc_support()`, with the two kinds
  of support, and mentions `ptp_support()`.

# delimtools (development version 0.4.3.9062)

## New features

* `bgmyc_support()` gives the support of every inner node of the tree in a
  `bgmyc()` result: the posterior probability that the node is a speciation,
  that is, the proportion of the MCMC samples in which it is older than the
  threshold.
* `gmyc_support()` gives the support of every inner node of the tree in a
  `gmyc()` result: the sum of the Akaike weights of the thresholds that make
  the node a speciation. The null model of one species is included. It is not a
  probability.
* Both return the columns of `mptp_support()`: `node_label`, `support` and
  `node`, the number of the node in the tree as in `ape`, `treeio` and
  `ggtree`. As GMYC has one threshold for the whole tree, `support` depends
  only on the age of the node.
* Both also return `species_support`, the support of the node as the common
  ancestor of a species. In `gmyc_support()` this is the original GMYC support
  of Fujisawa and Barraclough (2013), the one of `gmyc.support()` of the package
  `splits`. In `bgmyc_support()` it is the equivalent posterior probability.
* `species_support` of `gmyc_support()` is calculated with all the thresholds of
  the tree, and not only with those of the 95% confidence set, as in `splits`.
  The AIC of each threshold has 4 parameters, and that of the null model 2; the
  Akaike weights sum to 1 over all of them; and the support of a node is the sum
  of the weights of the thresholds in which it is the common ancestor of a
  species. `splits` keeps the best thresholds while their weights sum to 0.95 or
  less, so that its set has less than 95% of the weight, and rescales them to
  sum to 1. The values can therefore differ: by up to 0.05 for
  `geophagus_beast`. With all the thresholds in both, they are the same.

## Changes

* `gmyc()` and `bgmyc()` keep the node labels of `treedata` objects whose
  labels `treeio` keeps in their data, as the columns `support` or `bootstrap`,
  in the tree of the result. The delimitations are the same as before.

# delimtools (development version 0.4.3.9061)

## New features

* `ptp_support()`, the same function as `mptp_support()`, for the results of
  `ptp_mcmc()`. Both accept either result.

## Changes

* `mptp_support()` has a new last column, `node`: the number of the node in the
  tree given to `mptp_mcmc()` or `ptp_mcmc()`, as in `ape` and `ggtree`, so
  that the support can be drawn on the tree. The names `Inner_1`, `Inner_2`,
  ... of nodes without a label are not node numbers. `node` is `NA` for the
  nodes that are not in the tree given because mPTP rooted it elsewhere (an
  unrooted tree, or with `outgroup`). The support values are the same as
  before.
* The column `node_label` of `mptp_support()` has the labels of `treedata`
  objects whose labels `treeio` keeps in their data, as the columns `support`
  or `bootstrap`. They were named `Inner_1`, `Inner_2`, ..., while the same
  tree read with `ape` gave its labels.

## Documentation

* `?mptp_support` explains what the support is and is not, how it is
  calculated and how to draw it on a `treedata` or a `phylo` tree, with
  examples, authors and
  references.

# delimtools (development version 0.4.3.9060)

## Changes

* `summary()` has methods for the results of `abgd()`, `tcs()`, `kot()`,
  `resl()` and `delineate()`, which show the same text as printing them.
* The results of `abgd()`, `bgmyc()`, `mptp()`, `ptp()`, `mptp_mcmc()` and
  `ptp_mcmc()` print as a short text instead of their whole content. That of
  `abgd()` gives the number of groups at each prior and marks the best
  partition.
* The printed result of `gmyc()` gives the number of species, as in
  `gmyc_tbl()`, with its clusters and single tips. It gave only the number of
  clusters.
* The result of `bgmyc()` has a new element, `ppcutoff`.

## Bug fixes

* `summary()` of a `bgmyc()` result stopped with an error when `ppcutoff` had
  been given as a variable, as in `bgmyc(tree, ppcutoff = x)`.

# delimtools (development version 0.4.3.9059)

## Documentation

* Each `*_ci()` function has its own help page: `?ptp_ci`, `?bgmyc_ci`,
  `?abgd_ci`, `?asap_ci`, `?tcs_ci`, `?kot_ci` and `?resl_ci` are new, and the
  shared page `?distance_ci` is removed.
* The help of `abgd_ci()`, `asap_ci()`, `tcs_ci()`, `kot_ci()` and `resl_ci()`
  gives their own default of `delimname`; it said `"locmin"` for all.
* `?boot_dna` is no longer marked as internal, so it appears in the reference
  manual.

# delimtools (development version 0.4.3.9058)

## Breaking changes

* `spec.list()` is no longer exported, and is now the internal helper
  `.spec_list()`. Use `gmyc_tbl()`, which gives the same groups as a table.
* The argument `second.peak` of `summary()` for `gmyc()` results is renamed
  `second_peak`. The old name is ignored, and gives the summary of the best
  threshold.

## Changes

* `gmyc_tbl()` has a new last argument, `second_peak = FALSE`. With `TRUE` it
  gives the groups at the second peak of the likelihood, as
  `spec.list(x, second.peak = TRUE)` did. The default results are the same as
  before.

## Bug fixes

* `summary()` of a `gmyc()` result with `second_peak = TRUE` stopped with an
  unclear error ("attempt to select less than one element") when the
  likelihood has only one peak, as in the `geophagus` data. It now says that
  there is no second peak, and so does `gmyc_tbl()`.

# delimtools (development version 0.4.3.9057)

## Changes

* `delim_autoplot()` and `delim_autoplot2()` no longer count the
  morphological delimitation in the consensus: the column made by
  `morph_tbl()`, and any column named `morph`, is drawn but left out of the
  calculation, with a message. With the new argument `consensus_morph = TRUE`
  it is counted, as before. `n_match` refers to the columns counted. On
  `geophagus_delims` only the `"majority"` consensus changes: 9 haplotypes
  have none without the vote of `morph`. `delim_consensus()` still counts
  every column it is given.
* The tables of `morph_tbl()` have an attribute `morph` with the name of the
  column, which `join_delim()` passes on, so that the plots know the column
  also when `delimname` is changed.

# delimtools (development version 0.4.3.9056)

## Changes

* `morph_tbl()` has no argument `collapse` any more (added in 0.4.3.9022): it
  collapses the sequences into haplotypes if `dna` or `hap_tbl` is given, and
  does not otherwise. Calls with `collapse` stop with an error; leave it out.
* `morph_tbl()` no longer needs `dna` or `hap_tbl`. Without them it stopped
  with an error; now it gives a table with one row per label, each with the
  group of its own name. A warning says that
  haplotypes shared by several species are not recognised, so that
  `delim_autoplot()` and `delim_autoplot2()` may not show the species
  correctly: run it with `dna` or `hap_tbl` if the table is to be plotted.
  The results with `dna` or `hap_tbl` are the same as before.

# delimtools (development version 0.4.3.9055)

## Changes

* `delim_autoplot()` and `delim_autoplot2()` write the names of the
  delimitations slanted (60 degrees) above their columns, so that they do not
  overlap, and widen the right margin for long names. The data plotted are
  the same.
* `delim_brewer()` with `package = "randomcoloR"` gives the same colours for
  the same `seed` in every R session. They differed between sessions, because
  `randomcoloR` draws its random colours when it is loaded. The colours are
  now computed in `delim_brewer()`, by the same method, and the package need
  not be installed. The colours of a given `seed` are not those of earlier
  versions.

## Documentation

* The vignette and the README use the new example data, and their tip labels
  list all the species of each haplotype, with the number of sequences of
  each. The README gives the correct license (AGPL-3).

# delimtools (development version 0.4.3.9054)

## Documentation

* The examples of `gmyc()`, `bgmyc()`, `mptp()`, `ptp()`, `mptp_mcmc()`,
  `ptp_mcmc()`, `mptp_tbl()`, `ptp_tbl()`, `gmyc_ci()`, `bgmyc_ci()`,
  `mptp_ci()`, `ptp_ci()` and `delim_misid()` use the new names of the
  example files and datasets (see 0.4.3.9053).

# delimtools (development version 0.4.3.9053)

## Breaking changes

* Two example datasets have new names: `geophagus_posterior` is now
  `geophagus_beast_posterior`, and `geophagus_bootstraps` is now
  `geophagus_raxml_bootstrap`. The old names no longer work.
* The example files in `inst/extdata` have new names:
  `geophagus_haps_beast.nex`, `geophagus_haps_beast_posterior.nex`,
  `geophagus_haps_raxml.nwk` and `geophagus_haps_raxml_bootstrap.nwk` replace
  `geophagus_beast.nex`, `geophagus_posterior.nex`, `geophagus_raxml.nwk` and
  `geophagus_bootstraps.nwk`, and `geophagus_metadata.csv` replaces
  `geophagus_info.csv`.

## Changes

* The example trees are new, estimated from the 136 haplotypes that
  `hap_tbl()` finds in `geophagus` (the old ones had 137 tips).
  `geophagus_raxml` is rooted at its midpoint, `geophagus_beast_posterior`
  has 180 trees (100 before), and the 100 trees of
  `geophagus_raxml_bootstrap` are unrooted (they were rooted), so give
  `outgroup` to `mptp_ci()` and `ptp_ci()` with them.
* `geophagus_delims` is made again from the new trees: `gmyc` has 18 groups
  (21 before), `bgmyc` 16 (18), `ptp` 20 (17) and `mptp` 14 (11). The other
  methods have the same number of groups. In `morph`, the four haplotypes
  shared by two species have no group (`NA`).
* The metadata file had commas that broke its columns. `geophagus_info` is
  made again from the corrected file: `catalogNumber` changes in 306 rows and
  `country` in 37.
* New files in `inst/extdata`: the alignment of the haplotypes
  (`geophagus_haps_ali.fasta`) and the BEAST2 input made from it
  (`geophagus_haps_ali.xml`).

# delimtools (development version 0.4.3.9052)

## Documentation

* The help page of `mptp_mcmc()` said that the support of a node is the
  probability that it is a coalescent root. It is the probability that it is
  a speciation node, that is, that its two descendant lineages are different
  species. The values are the same.

# delimtools (development version 0.4.3.9051)

## Internal

* The help pages of the internal functions `.bgmyc_point()`,
  `.bgmyc_prep()`, `.bgmyc_probmat()`, `.bgmyc_resolve_t2()` and
  `.bgmyc_spec_probmat()` are removed. These functions are not exported, and
  no other internal function had a help page.

## Documentation

* The vignette covers all the functions added since 0.4.3. New in it are the
  overlap check, `best_partition()`, the default threshold of
  `locmin_tbl()`, the likelihood ratio test and `outgroup` of the
  tree-based methods, an example of `mptp_mcmc()` and `mptp_support()`, and
  one of `locmin_ci()`.

# delimtools (development version 0.4.3.9050)

## Changes

* `gmyc()`, `bgmyc()`, `gmyc_ci()` and `bgmyc_ci()` took the node labels of
  a tree, such as support values, for the numbers of its nodes. For such
  trees `bgmyc()` and `bgmyc_ci()` could give wrong groups without a message
  (4 instead of 19 for `geophagus_beast` with its posterior probabilities as
  node labels), and `gmyc()` and `gmyc_ci()` stopped with an unclear error.
  Node labels no longer have an effect. Trees without them are not affected,
  nor those read with `treeio::read.beast()`, which keeps the annotations
  apart.

## Documentation

* The help pages of the `*_ci()` functions that take trees say that they
  accept a `treedataList`, which `treeio::read.beast()` gives for a file with
  several trees.

# delimtools (development version 0.4.3.9049)

## Internal

* The internal helpers used by more than one function are now all in
  `R/shared_internal.R`, in two sections: those of the confidence interval
  functions (`*_ci()`), and all others. 49 functions move there from 13
  files, among them `.read_aligned_dna()` from `R/asap.R` and the shared
  code of the `*_ci()` functions from `R/delim_ci.R`, which keeps the help
  page `?distance_ci` and the `print()` method of class `delim_ci`. Their
  code and the results are the same.

## Documentation

* The vignette has a new section on the confidence intervals and group
  support of the delimitations (`*_ci()` functions, `n_trees`), and mentions
  `ptp_mcmc()`. It no longer lists `locmin_ci()` among the functions that
  use trees.

# delimtools (development version 0.4.3.9048)

## Changes

* `gmyc_ci()` and `bgmyc_ci()` can analyse a sample of the posterior trees:
  if there are more than `n_trees` (new argument), they take that number of
  them, regularly spaced along the posterior, with a message. With `n_trees =
  100`, it is every 10th of 1000 trees. The replicates keep the number of
  their tree (`post_10`, `post_20`, ...). By default (`Inf`) all the trees
  are analysed, as before.
* `mptp_ci()` and `ptp_ci()` also have `n_trees`: if there are more bootstrap
  trees, they take the first `n_trees`, with a message, as bootstrap trees
  are independent of each other. By default (`Inf`) all the trees are
  analysed, as before.

# delimtools (development version 0.4.3.9047)

## Changes

* `gmyc_ci()` and `bgmyc_ci()` are rewritten to give what `mptp_ci()` gives,
  here from a posterior sample of ultrametric trees. They delimit each tree
  with `gmyc()` or `bgmyc()`, and return an object of class `delim_ci` with
  the consensus, the numbers of groups and their interval, and the support
  of each group and sample, instead of only the numbers of groups, which are
  now the attribute `counts`. The figure can be saved as PDF and SVG with
  `plot_file`. The trees can be R objects or a NEXUS or Newick file. With
  the optional `tree`, the point estimate, its delimitation is included and
  the support is that of its groups; without it, that of the groups of the
  consensus.
* The arguments of `gmyc_ci()` and `bgmyc_ci()` change (breaking):
  `posterior` comes first, and `tr` is now `tree` and optional. Calls with
  the trees in the old order stop with a message. New arguments, as in
  `mptp_ci()`: `haps`, `consensus`, `level`, `n_match`, `conf_level`,
  `plot`, `delimname` and `plot_file`.
* `gmyc_ci()` counts a tree whose likelihood ratio test is not significant
  at `pvalue` (new argument, 0.05 by default) as one group, and a message
  gives the number of such posterior trees. On `geophagus_posterior` they
  are 11 of the 100 trees, and the 95% interval is 1-44 groups. `pvalue = 1`
  keeps the groups of every tree, as before, and the interval is 2-44.
* `bgmyc_ci()` has the settings of the MCMC as arguments, with the defaults
  of `bgmyc()`; before, `mcmc`, `burnin` and `thinning` had to be given.
  `t2` was 51 by default and now depends on the tree, as in `bgmyc()`, which
  can change the results.
* `gmyc_ci()` and `bgmyc_ci()` no longer need `furrr` and `future`. With
  both installed and a `future::plan()` chosen, they still analyse the trees
  in parallel.
* `mptp_ci()` and `ptp_ci()` also read trees from NEXUS files, and the
  messages for trees without branch lengths or with other tips than `tree`
  are reworded. Their results are the same.

## Documentation

* `gmyc_ci()` and `bgmyc_ci()` have a new help page, `?gmyc_ci`, which
  replaces `?confidence_intervals`.

# delimtools (development version 0.4.3.9046)

## Changes

* New function `ptp_mcmc()`: `mptp_mcmc()` with the single-rate PTP model
  (`method = "single"`) as default, as `ptp()` is of `mptp()`.
* `mptp()`, `ptp()`, `mptp_mcmc()` and `ptp_mcmc()` put all the tips in one
  group when the likelihood ratio test is not significant, with a message.
  Before, `n_species` was 1 but `assignments` had the groups of the rejected
  delimitation, which `mptp_tbl()` and `ptp_tbl()` passed on.
* `mptp()`, `ptp()`, `mptp_mcmc()` and `ptp_mcmc()` root the tree on
  `outgroup` also when it is already rooted; before, `outgroup` was ignored
  for such trees without a message. This changes the results of rooted trees
  given with an `outgroup`, and in the MCMC functions also the support
  values. `outgroup` can now be several tips, which must form a clade.
* `mptp_mcmc()` gave more groups in `assignments` than in `n_species` for some
  trees, as nodes within a species kept their state from the MCMC. The groups
  are now those of the ML delimitation, the same as in `mptp()`. `n_species`
  and the support values were not affected.

# delimtools (development version 0.4.3.9045)

## Changes

* `mptp_ci()` is rewritten to give what `locmin_ci()` and the other
  distance-based functions give, here from bootstrap phylograms. It takes a
  Newick file with all the trees (or a `multiPhylo` object or list of
  trees), delimits each with `mptp()`, and returns an object of class
  `delim_ci` with the consensus, the numbers of groups and their interval,
  and the support of each group and sample. The figure can be saved as PDF
  and SVG with `plot_file`. With the optional `tree`, the maximum likelihood
  phylogram, its delimitation is included and the support is that of its
  groups; without it, that of the groups of the consensus. It has its own
  help page.
* New function `ptp_ci()`: `mptp_ci()` with the single-rate PTP model
  (`method = "single"`) as default.
* The arguments of `mptp_ci()` change (breaking): `bootstraps` comes first
  and `infile` is now `tree`; `minbrlen` is now `minbr`, as in `mptp()`; and
  `exe`, `outfolder` and `webserver` are removed, as the mPTP executable is
  no longer needed. The old names stop with a message that says what to use.
  `method` is still the model, `"multi"` or `"single"`; the consensus method
  is given in `consensus`. The numbers of groups, returned before, are now
  the attribute `counts`.
* `mptp_ci()` and `ptp_ci()` warn when the trees are not all rooted in the
  same place, which changes the groups and widens the interval. `outgroup`,
  one or more tips, roots all of them in the same way, also those already
  rooted. On `geophagus_bootstraps`, 73 of the 100 trees are not rooted as
  `geophagus_raxml`; with the same root, the 95% interval of PTP goes from
  14-113 to 6-49 groups.
* A tree whose likelihood ratio test is not significant counts as one group
  in `mptp_ci()` and `ptp_ci()`, and a message gives the number of such
  bootstrap trees.
* The internal code shared by `locmin_ci()`, `abgd_ci()`, `asap_ci()`,
  `tcs_ci()`, `kot_ci()` and `resl_ci()` is split in two, so that `mptp_ci()`
  and `ptp_ci()` use the same consensus, support, printed summary and figure.
  The results of the six functions are the same. With `threshold =
  "multiple"`, the range of thresholds is printed as "0.0028 to 0.0187"
  instead of "0.0028-0.0187"; an invalid `method` gives a clearer message;
  and the alignment is read before `method` and `level` are checked.

## Documentation

* The help page of `gmyc_ci()` and `bgmyc_ci()` described `method` as that of
  mPTP; it now describes that of `gmyc()`.

# delimtools (development version 0.4.3.9044)

## Changes

* New functions `abgd_ci()`, `asap_ci()`, `tcs_ci()`, `kot_ci()` and
  `resl_ci()` do for `abgd()`, `asap()`, `tcs()`, `kot()` and `resl()` what
  `locmin_ci()` does for Local Minima: they delimit the alignment and `reps`
  bootstrap alignments, and return the delimitation of the alignment and the
  bootstrap consensus, with the numbers of groups, their interval and the
  support of each group and sample. Further arguments go to the method. They
  need an alignment, and share the help page `?distance_ci`.
* As in `locmin_ci()`, the threshold of the alignment is used for every
  bootstrap alignment. With `threshold = NULL` (default), `abgd_ci()` keeps
  the prior, and `asap_ci()` the distance, of the best partition of the
  alignment; `threshold = "multiple"` chooses the best partition again for
  each bootstrap alignment, which gives much wider intervals. `kot_ci()` uses
  a ratio of 4 and `resl_ci()` a distance of 0.022 by default. The connection
  limit of `tcs_ci()` depends only on the length of the alignment and `prob`.
* `locmin_ci()` and the five new functions run on the same internal code, so
  their overlap checks, redrawing of discarded bootstrap alignments,
  consensus, support, printed summary and figure are the same. They return an
  object of the new class `delim_ci`, a tibble with its own `print()` method.
* `plot_file`, an argument of these six functions, saves the figure both as
  PDF and as SVG: `plot_file = "results/tcs"` writes `results/tcs.pdf` and
  `results/tcs.svg`. The SVG needs `svglite`, now in Suggests; without it,
  only the PDF is written, with a warning.
* `locmin_ci()` returns a tibble instead of a vector of counts: `labels`,
  the Local Minima delimitation of the alignment, and the consensus of the
  bootstrap delimitations by `delim_consensus()`: its `"frequency"` method
  by default, or another given in `method` (with `level`, or `n_match` for
  `"majority"`, by default more than half of the replicates). It can be
  drawn with `delim_autoplot()`. Printing it gives a summary, and its
  attributes hold the number of groups of each delimitation (`counts`, the
  vector returned before), their mean, median, standard deviation, range and
  interval (`count_summary`), and the support of each group
  (`group_support`) and sample (`sample_support`): the proportion of
  bootstrap delimitations with exactly the same group, and its mean Jaccard
  similarity to the most similar bootstrap group (Hennig 2007). With `plot =
  TRUE` (default) it draws the numbers of groups and the support of the
  groups. New arguments: `method`, `level`, `n_match`, `conf_level`, `plot`
  and `delimname`. It has its own help page.
* `locmin_ci()` still needs an alignment, as the bootstrap resamples its
  columns. For unaligned sequences, the error now says so and points to
  `locmin_tbl()` with the distances of `kmer_dist()`.
* `locmin_ci()` uses `threshold = NULL` by default (it was 0.01): the first
  local minimum of the distances of the original alignment, reported in a
  message, is the threshold for the alignment and for every bootstrap
  alignment. On `geophagus` (raw distances) it is 0.0068, which gives 21
  groups; 0.01 gives 17. `threshold = 0.01` gives the earlier behaviour.
* `locmin_ci()` computes its distances with `pairwise.deletion = TRUE`
  unless told otherwise, so its results differ from before when this
  argument was not given. With the same distances and seed, the numbers of
  groups are the same.

# delimtools (development version 0.4.3.9043)

## Changes

* `locmin_tbl()` uses `threshold = NULL` by default (it was 0.01): the first
  local minimum of the distances (`spider::localMinima()`), reported in a
  message, as in `locmin_ci()`. Calls that do not give `threshold` can
  therefore give other groups than before: on `geophagus` (raw distances)
  21, at 0.0068, instead of 17. `threshold = 0.01` gives the earlier
  behaviour. A `threshold` that is not one non-negative number stops with a
  clear message.
* `spider` moves from Suggests to Imports, as `locmin_tbl()` and
  `locmin_ci()` use `spider::localMinima()` by default.
* `locmin_tbl()` forms its groups with the package's own single linkage
  instead of `spider::tclust()`. The groups and their order are the same,
  and it is much faster: 100 bootstrap delimitations of `geophagus` take
  about 7 s instead of 38 s.

# delimtools (development version 0.4.3.9042)

## Changes

* `boot_dna()` takes an aligned `DNAbin` matrix, a list of sequences of the
  same length, or the path to an aligned FASTA file, as the distance-based
  delimitation methods do, and the alignment must pass their overlap check.
  A bootstrap alignment in which two sequences no longer share a column, or
  a sequence keeps none, would give undefined distances: it is discarded and
  the columns are drawn again until one can be kept. A warning says how many
  were discarded, and the result has their number as the attribute
  `discarded`. After 10 discarded draws in a row, a warning says the dataset
  is fragile and names the pair of sequences with the shortest overlap, and
  `boot_dna()` stops. With `block = 1`, a bootstrap alignment that needs no
  new draw is the same as before for the same seed.
* `locmin_ci()` does the same for each of its `reps` bootstrap alignments,
  so the interval always uses `reps` of them, and one warning gives the
  number discarded. It also discards and draws again a bootstrap alignment
  whose distances include `NA` or `NaN`, and stops if the distances of the
  alignment itself do. It also accepts a FASTA path, and returns its result
  visibly. On `geophagus` its results are unchanged.
* `block` is checked: it must be a whole number between 1 and the number of
  columns.

## Bug fixes

* `boot_dna()` and `locmin_ci()` failed on a `DNAbin` matrix ("object 'mat'
  not found"); only a list of sequences worked.
* With `block > 1`, when the length of the alignment was not a multiple of
  `block`, the blocks were wrong: with 690 columns and `block = 7`, the last
  one ran backwards from column 687 to column 7 (681 columns), and the
  bootstrap alignment had 693 columns, with a warning. Blocks are now runs of
  `block` columns (the last one shorter), drawn until the bootstrap alignment
  has as many columns as the original; results with `block > 1` differ from
  before.

# delimtools (development version 0.4.3.9041)

## Documentation

* The help pages of `locmin_tbl()` and `locmin_ci()`, and the Local Minima
  section of the vignette, explain which distances can give a wrong
  threshold. Pairs without a distance (`NA` or `NaN`, such as sequences
  that do not overlap) stop `locmin_tbl()` and `spider::localMinima()`, but
  finite distances that mislead are not detected: those of sequences that
  overlap by only a few sites (from `ape::dist.dna()` or `kmer_dist()`),
  those of `ape::dist.dna()` with its default `pairwise.deletion = FALSE`,
  which uses only the sites without a gap or N in any sequence (345 of the
  690 of `geophagus`, moving the first local minimum from 0.0068 to
  0.0098), and undefined distances replaced by a number. The vignette also
  explains the overlap check of `kmer_dist()`.

# delimtools (development version 0.4.3.9040)

## Changes

* `kmer_dist()` runs the overlap check of the delimitation methods before
  computing any distance, on unaligned sequences (placed by their k-mers)
  and on alignments (by their columns), and stops with the same report.
  Before, it gave sequences that do not overlap a large k-mer distance,
  which looked valid to the functions that use the distances, such as
  `locmin_tbl()`. On `geophagus` (the alignment, the unaligned sequences,
  and both FASTA files) its distances are unchanged.

# delimtools (development version 0.4.3.9039)

## Changes

* `abgd()`, `asap()`, `tcs()`, `kot()` and `resl()` check that unaligned
  sequences overlap too. Unaligned sequences, which have no common sites,
  are first placed against each other: the most common offset of the k-mers
  (k = 8) that two sequences share counts when at least 4 k-mers agree on
  it, and a maximum spanning tree of these pairs, from the longest sequence,
  gives each sequence its position. A sequence that cannot be placed this
  way is aligned against the longest sequence. The analysis stops, with a
  report, if a sequence cannot be placed, is in the opposite orientation to
  the others (reverse complement), or does not overlap another, and `tcs()`
  warns about pairs that overlap by fewer than `min_overlap` sites, as for
  an alignment. Before, sequences that do not overlap got a large k-mer
  distance (about 0.45 for fragments of COI that share no site), without a
  warning. On `geophagus` without gaps, every sequence is placed by the
  k-mers at the column of the alignment, and the results of the five methods
  are unchanged.

# delimtools (development version 0.4.3.9038)

## Changes

* `abgd()`, `asap()`, `tcs()`, `kot()` and `resl()`, given an alignment
  (also with `kmer = TRUE`), and `locmin_ci()` and `delim_misid()` check
  that every two sequences overlap. A pair that does not overlap (one
  sequence ends before the other begins) has no distance, so the analysis
  stops with a report: the sequences with the same non-overlapping partners
  form a group, and the report gives each group's sequences and sites,
  which groups do not overlap which, and the largest set of sequences that
  all overlap one another. One group of each pair must be removed. Before,
  `abgd()`, `tcs()`, `kot()` and `resl()` stopped at the first such pair
  with the distance engine's message, `asap()` listed every pair, and
  `delim_misid()` went on with `NaN` distances. Unaligned sequences are not
  checked.

* `locmin_tbl()` stops if `distobj` has pairs without a distance (`NA` or
  `NaN`), with the groups of sequences without a distance between them;
  before, `spider` failed with "'x' contains missing values".

* In an alignment, the 5' and 3' ends of a sequence that hold only `-`, `?`
  or `N` are missing data; within the sequence, `-` is a deletion and `?`
  or `N` an ambiguous base. A message says when `?` or `N` code the missing
  ends (best coded `-`) or `?` an ambiguous base (best coded `N`), and a
  sequence without any base stops the analysis.

* `tcs()` gains `min_overlap` (default `100`): pairs of aligned sequences
  that overlap by fewer sites give a warning, since TCS counts differences
  and a short overlap can join sequences of different networks.

* `tcs(gaps = "fifth")` and `diagnostic_chars(gaps = "state")` take as
  missing the whole unsequenced ends (runs of `-`, `?` and `N`), not only
  their leading and trailing runs of `-`. Results on `geophagus` are
  unchanged.

## Bug fixes

* `abgd()` stopped on an alignment with `?` ("Your data contains at least
  one other symbol than ATGC-+NMRWSYKVHDBNZ"); `?` is now read as `N`, with
  the same result as `N`.

# delimtools (development version 0.4.3.9037)

## Documentation

* The help pages of `ptp()`, `mptp()` and `mptp_mcmc()` cite PTP (Zhang et
  al. 2013) and mPTP (Kapli et al. 2017), and that of `ptp_tbl()` cites PTP;
  they had no references. The reference of `mptp_tbl()` is corrected
  (Kapli P., 2017) and has its DOI.

# delimtools (development version 0.4.3.9036)

## Documentation

* The aligned sequences in `inst/extdata` are now `geophagus_ali.fasta`,
  and `geophagus.fasta` holds the same sequences unaligned (without gaps).
  The examples that read the alignment (`abgd()`, `best_partition()`,
  `abgd_tbl()`, `asap_tbl()`, `tcs()`, `tcs_tbl()`, `kot()`, `kot_tbl()`,
  `resl()`, `resl_tbl()`, `diagnostic_chars()` and `parsimnet_tbl()`) read
  `geophagus_ali.fasta`.

* The examples of the distance-based methods `abgd()`, `asap()`, `tcs()`,
  `kot()` and `resl()` follow one pattern: the method on the aligned FASTA
  file (`geophagus_ali.fasta`), on the same alignment as a `DNAbin` object,
  and on the unaligned sequences (`geophagus.fasta`) as a `DNAbin` object,
  with its `*_tbl()` table; they note that the unaligned FASTA file is also
  accepted and that `kmer = TRUE` uses `kmer_dist()` on an alignment. The
  examples of `abgd()`, `asap()` and `best_partition()` used placeholder
  files. These examples are in `\dontrun{}`, so `R CMD check` does not run
  them: on the unaligned sequences, computing the k-mer distances takes 5 to
  13 s per method.

# delimtools (development version 0.4.3.9035)

## Changes

* `mptp()`, `ptp()` and `mptp_mcmc()` accept a `treedata` object (for
  example from `treeio::read.newick()`), which they convert with
  `ape::as.phylo()`, as `gmyc()` and `bgmyc()` already did; before, they
  stopped with an error. The help pages of the five functions say so.

## Documentation

* The examples of the tree-based methods `gmyc()`, `bgmyc()`, `mptp()`,
  `ptp()` and `mptp_mcmc()` follow one pattern: the bundled tree read with
  `treeio` (`read.beast()` or `read.newick()`, as a `treedata` object) and
  with `ape` (`read.nexus()` or `read.tree()`, as a `phylo` object), and,
  for the three mPTP functions, the Newick file itself, with the `*_tbl()`
  table. `gmyc()` had no examples, and those of `bgmyc()`, `mptp()`, `ptp()`
  and `mptp_mcmc()` used placeholder files. These examples are in
  `\dontrun{}`, like those of the distance-based methods (0.4.3.9036).

* The vignette reads the alignment, the unaligned sequences and the trees
  from `inst/extdata` (`ape::read.FASTA()`, `treeio::read.beast()`,
  `treeio::read.newick()`), noting that the trees can also be read with
  `ape`; the objects read are identical to the bundled datasets. The
  `treedata` trees are given directly to `gmyc()`, `bgmyc()`, `mptp()` and
  `ptp()`. It has new examples of `collapse_haps_tbl()`, of `kmer_dist()`
  and the unaligned input of the distance methods (section "Unaligned
  sequences"), of `unite_haps()`, and of a consensus method in
  `delim_autoplot2()`.

# delimtools (development version 0.4.3.9034)

## Changes

* `delim_join()` is renamed `join_delim()`, and `delim_compare()` is renamed
  `compare_delim()`, with the same arguments and output. `delim_join()` is
  kept as an alias, soon to be deprecated; `delim_compare()`, never released,
  has no alias. The source files and help pages are now `R/join_delim.R`,
  `R/compare_delim.R`, `?join_delim` and `?compare_delim`; the help pages, the
  error messages and the vignette use the new names.

# delimtools (development version 0.4.3.9033)

## Changes

* `delim_autoplot()` and `delim_autoplot2()`: `consensus` now also takes the
  name of a method of `delim_consensus()` (`"frequency"`, `"majority"`,
  `"loose"`, `"greedy"` or `"adams"`), and the new argument `level` is passed
  to it with `n_match`. `consensus = TRUE` (the default) is still the
  frequency-difference consensus, or the majority vote if `n_match` is given,
  and `consensus = FALSE` draws none, so existing calls give the same plots.
  Consensus groups found in no delimitation (as the `"adams"` consensus can
  give) are drawn in grey by `delim_autoplot()`. The code drawing the plots
  with and without a consensus is now shared. The vignette and the README
  name the method.

## Bug fixes

* `delim_autoplot2()` computed the consensus with the column of species
  names (`species`) counted as one more delimitation, so it accepted
  `n_match` one above the number of delimitations. The consensus now uses the
  delimitations only; on the geophagus data the plots are unchanged for every
  valid `n_match`.

# delimtools (development version 0.4.3.9032)

## New features

* New `collapse_haps_tbl()`: collapses an alignment into haplotypes and
  returns their table. On its own it gives the output of `hap_tbl()`;
  given the sequence metadata (`data`), the column of sequence names
  (`labels`) and the columns to summarise (`cols`), it also adds the
  columns of `collapse_others()`, in one step.

## Changes

* `hap_collapse()` is renamed `collapse_haps()`, and `hap_unite()` is
  renamed `unite_haps()`, with the same arguments and output, in line with
  `collapse_haps_aligned()` and `collapse_haps_tbl()`. The old names are
  kept as aliases, soon to be deprecated. The source files and help pages
  are now `R/collapse_haps.R`, `R/unite_haps.R`, `?collapse_haps` and
  `?unite_haps`; the help pages and the vignette use the new names.

## Documentation

* New help page `?collapse_haps_tbl`.

# delimtools (development version 0.4.3.9031)

## New features

* `abgd()`, `asap()`, `kot()`, `tcs()` and `resl()` accept unaligned
  sequences. Given a FASTA file or a `DNAbin` list whose sequences differ
  in length, they no longer stop with an error: they say that the
  sequences are not aligned and compute the distances with `kmer_dist()`.
  The new argument `kmer = TRUE` uses `kmer_dist()` on an aligned input as
  well, and `kmer_args` passes `k`, `threshold`, `band` and `scores` to
  it. With the default `kmer = FALSE`, aligned input gives the same
  results as before. Sequences of equal length are taken as aligned, so
  unaligned amplicons trimmed to one length need `kmer = TRUE`.
  * `abgd()` gives the k-mer distance matrix to the ABGD engine as a
    Phylip file. With `"simple"`, aligned pairs keep ABGD's
    (differences + 1) / (sites + 1). `k80_method = "ml"` is not available
    with k-mer distances. Pairs up to 2 x `prior_max` apart are aligned.
  * `asap()` takes the models `"simple"` (or `"raw"`), `"JC69"`, `"K80"`
    and `"TN93"`; `len_seq` defaults to the length of the longest
    sequence.
  * `kot()` takes identical ungapped sequences as one haplotype and the
    length of the longest sequence as L.
  * `tcs()` uses the exact numbers of differences of the aligned pairs
    (with the internal gap sites for `gaps = "fifth"`); every pair within
    the connection limit is aligned. `seqlength` defaults to the length
    of the longest sequence.
  * `resl()` aligns pairs up to 4 x `threshold` apart and takes the
    coverage of each sequence as its number of A, C, G and T.
  * ABGD and ASAP give a pair without a finite distance (too divergent for
    the model, or with no site to compare) the largest distance, with a
    message.
  * The results have a new element, `kmer`, saying whether k-mer
    distances were used.
* Tested on `geophagus`: with the gaps removed, all five give the same
  partitions as with the alignment (ABGD at every prior); with
  `kmer = TRUE` on the alignment, `tcs()` gives the same numbers of
  differences for all 10,943 pairs within the connection limit.

## Documentation

* The help pages of `abgd()`, `asap()`, `kot()`, `tcs()` and `resl()`
  describe unaligned input, `kmer` and `kmer_args`.
* The vignette subtitle gives the version as 0.4.3.9031.

# delimtools (development version 0.4.3.9030)

## New features

* New `kmer_dist()`: pairwise distances of unaligned DNA sequences, such as
  the amplicon sequence variants of an environmental DNA study, without a
  multiple alignment. It takes an unaligned `DNAbin` list, an aligned
  `DNAbin` matrix (whose gaps are removed), a FASTA file or a named
  character vector, and returns a `dist` object.
  * k-mer step: every pair is compared by its shared k-mers (`k = 8` by
    default, suited to 100 to 300 bp). The most common offset of the
    shared k-mers places the two sequences against each other; the
    containment C of the k-mers within their overlap gives the distance
    p = 1 - C^(1/k). Partial sequences and sequences starting elsewhere in
    the gene are compared over their overlap.
  * Alignment step: pairs with a k-mer distance of at most `threshold`
    (default 0.08) are aligned by an exact banded global alignment with
    affine gaps (Gotoh) and free end gaps, centred on the k-mer offset
    (`band`, default 16; `scores`, default match 2, mismatch -5, gap
    opening -12, gap extension -2). Their distance counts the sites where
    both sequences have A, C, G or T; ambiguity codes are not counted.
    Distant pairs keep the k-mer distance.
  * `model`: `"raw"` (uncorrected p-distance), `"JC69"`, `"K80"`
    (Kimura's 1980 closed form, with the two logarithms taken separately,
    so a pair too divergent for the model gets `NaN` rather than a finite
    value) or `"TN93"` (with the base frequencies of the two sequences,
    as in `abgd()`). Aligned pairs use their own transitions and
    transversions; for K80 and TN93, the k-mer distance of the other pairs
    is split in the proportions of substitutions pooled over the aligned
    pairs (attribute `kmer_classes`).
  * `indels = "count"` counts each gap site of the pairwise alignment as a
    difference (with `"raw"` and `"JC69"` only); the default `"ignore"`
    leaves them out, like pairwise deletion.
  * `details = TRUE` also returns a table of every pair: how its distance
    was obtained (`"alignment"` or `"kmer"`), the containment and, for the
    aligned pairs, the differences, transitions, compared sites and gaps.
  * The k-mer and alignment code is in C++ (`src/kmer_dist_r.cpp`). For
    about 350 sequences (61,000 pairs), the k-mer step takes 0.1 to 0.2 s
    and aligning every pair 1 s at 100 bp and 3.5 s at 240 bp.
* Tested on 100, 170 and 240 bp windows of the `geophagus` alignment: the
  k-mer distances of pairs at most 5% apart were at most 0.077, so the
  default `threshold` aligns all of them, and the aligned distances match
  those of `ape::dist.dna()` and of the ABGD engine (TN93 differs slightly
  from `ape`, which uses the base frequencies of the whole alignment). With
  simulated 1 to 3 bp indels, 98.5% of the pairs up to 5% apart got the
  distance of the simulated alignment; the others had two nearby indels,
  which the pairwise alignment replaces by mismatches when that scores
  higher.

## Documentation

* New help page `?kmer_dist`, describing both steps, the models, how to
  choose `k` and `threshold`, and the cost.

# delimtools (development version 0.4.3.9029)

## Changes

* `hap_collapse_aligned()` (new in 0.4.3.9026) is renamed
  `collapse_haps_aligned()`, with the same arguments and output; the old
  name is not kept. The source and help page are now
  `R/collapse_haps_aligned.R` and `?collapse_haps_aligned`, and `hap_tbl()`
  and the help pages use the new name. The entries of 0.4.3.9026 and
  0.4.3.9027 below keep the old name.

## Documentation

* The vignette uses `collapse_haps_aligned()`.
* The vignette subtitle gives the version as 0.4.3.9029.

# delimtools (development version 0.4.3.9028)

## Changes

* `haplotype_tbl()` is renamed `hap_tbl()`, matching the `hap_tbl` argument
  of `morph_tbl()`, `delim_misid()`, `delim_autoplot()`,
  `delim_autoplot2()`, `collapse_others()`, `hap_unite()` and
  `get_delim_cols()`, which takes its output. `hap_tbl()` has the same
  arguments and output, without the deprecated `clean` and
  `collapseSubstrings`. `haplotype_tbl()` is kept as an alias, soon to be
  deprecated, and still accepts the two deprecated arguments with a warning.
  The source and help page are now `R/hap_tbl.R` and `?hap_tbl`.
* `morph_tbl()` (with `dna`) and `delim_misid()` (without `hap_tbl`) call
  `hap_tbl()`; the results are unchanged.

## Documentation

* The help pages and examples refer to `hap_tbl()` instead of
  `haplotype_tbl()`.
* The vignette uses `hap_tbl()` and mentions its former name.

# delimtools (development version 0.4.3.9027)

## Breaking changes

* `haplotype_tbl()` now collapses the aligned sequences with
  `hap_collapse_aligned()` instead of `clean_dna()` and `hap_collapse()`,
  and gains its arguments (`terminal_gaps`, `overlap`, `min_overlap`,
  `ties`, `drop_ambiguous`). `clean` and `collapseSubstrings` are
  deprecated and ignored, with a warning. `dna` must be aligned.
  * Ambiguity codes are used instead of deleted, so a sequence differing
    from another only by an `N` or an ambiguity code joins it. In
    `geophagus`, GU701785.1 joins MH780911.1: 136 haplotypes instead of 137.
    The bundled trees were built on the 137 haplotypes, so GU701785.1 is a
    tip that is now a collapsed sequence.
  * A sequence that fits several haplotypes joins the largest one, where
    it used to join the first in order. The haplotype names are the same,
    but some counts move between haplotypes (in `geophagus`, MZ504488.1 goes
    from 16 to 30 sequences).
  * The output gains the column `n_ambiguous`, and `n_seqs` is an integer.
  * Downstream: `morph_tbl()` with `dna`, and `delim_misid()` without
    `hap_tbl`, use the new haplotypes. In the vignette, the same four
    haplotypes of `morph_tbl()` have more than one name, the comparisons
    are on 136 haplotypes instead of 137, and the `delim_misid()` results do
    not change.

## Documentation

* The vignette describes the new `haplotype_tbl()` and how its haplotypes
  differ from those of `hap_collapse()`.
* New vignette paragraphs on `hap_collapse_aligned()`: the IUPAC rules, why
  it gives 136 haplotypes against the 137 of `hap_collapse()`, the
  ambiguous haplotypes, ties and `overlap = "partial"` (127 haplotypes).
  They note that the bundled trees were built on the 137 haplotypes of
  `hap_collapse()`, so GU701785.1 is a tip in them.
* The example of a tip label listing several names is updated
  (`Geophagus_proximus (3), Geophagus_sveni (2)` for MH780911.1).
* The vignette subtitle gives the version as 0.4.3.9027.

# delimtools (development version 0.4.3.9026)

## New features

* New function `hap_collapse_aligned()`: collapses the sequences of an
  aligned `DNAbin` into haplotypes and returns an aligned `DNAbin` of the
  haplotypes, without cleaning or realigning. Sequences are compared site by
  site with the IUPAC codes: two sequences are compatible when every site
  shares at least one base (`N` matches any base, `?` and missing ends match
  anything, a gap matches only a gap), so ambiguity codes are kept and used
  instead of being deleted as in `hap_collapse()`. Identical sequences that
  are aligned differently stay apart. Each haplotype keeps the intersection
  of the bases of its sequences, so an ambiguity resolved by another
  sequence is resolved in the haplotype.
  * `terminal_gaps = "missing"` (default) treats leading and trailing gaps
    as missing data, so shorter sequences can join longer ones; `"gap"`
    treats them as gaps.
  * `overlap = "nested"` (default) follows the rule of `hap_collapse()`: a
    sequence joins a haplotype only if its data lie within the span of the
    haplotype. `overlap = "partial"` also joins sequences that overlap
    without one containing the other, when they share data at no fewer than
    `min_overlap` (default 0.8) of the alignment sites; it only adds merges
    to the nested rule. In `geophagus`, `hap_collapse()` gives 137
    haplotypes, `"nested"` 136 (GU701785.1, with its `N`, joins MH780911.1)
    and `"partial"` 127 (nine overlapping pairs sharing 82-95% of sites).
  * A sequence compatible with more than one haplotype joins the largest
    (`ties = "largest"`, default) or starts its own (`"separate"`); the
    number of compatible haplotypes of each sequence is reported.
  * Haplotypes that keep ambiguity codes after collapsing are reported
    (column `n_ambiguous`) and removed with `drop_ambiguous = TRUE` (default
    `FALSE`).
  * The haplotypes are sorted by size, internal missing sites are written as
    `?` and missing ends as `-`. The attributes `haplotypes` (`labels`,
    `n_seqs`, `collapsed`, `n_ambiguous`, as in `haplotype_tbl()`) and
    `assignments` (the haplotype of each sequence) describe the collapsing.

# delimtools (development version 0.4.3.9025)

## New features

* `delim_compare()` gains information-theoretic indices, computed from the
  entropies (in bits) of the two partitions and of their cross-tabulation:
  * `"vi"`: the variation of information (Meila 2007), the information
    lost and gained in going from one partition to the other. A distance
    (it obeys the triangle inequality), from 0 for identical partitions to
    at most log2 of the number of samples.
  * `"nvi"`: the variation of information divided by the joint entropy,
    a distance between 0 and 1, as in Piikun (Sukumaran & Meila 2024).
  * `"ami"`: the adjusted mutual information (Vinh et al. 2010), corrected
    for chance with the expected mutual information under random
    assignment: 1 for identical partitions, about 0 for unrelated ones (a
    mean of -0.002 over 200 random pairs).
  * `"cond_entropy"`: the two conditional entropies, in the columns
    `h_1_given_2` and `h_2_given_1`, whose sum is the variation of
    information. They show the direction of a disagreement, which no other
    index does: `h_1_given_2` is 0 when the second partition only splits
    groups of the first. In `geophagus_delims`, ptp only splits groups of
    asap (`h_1_given_2` = 0, `h_2_given_1` = 0.10), and mptp is almost a
    pure lumping of gmyc (1.24 against 0.04 bits).

  They are included in the default `index` (all), so the output of
  `delim_compare()` has five more columns; the existing columns are
  unchanged.
* `delim_summary()` gains the column `entropy`: the entropy of each
  partition in bits, which grows with the number of groups and the evenness
  of their sizes and, unlike Rtax, does not depend on the other partitions.

## Documentation

* The vignette describes the new indices of `delim_compare()` and
  `delim_summary()`.
* New vignette section "Misidentified sequences" on `delim_misid()`: the
  two kinds of case, the four terms and the scoring of each study as one
  event, applied to the frequency-difference consensus with the bootstrap
  trees (`geophagus_bootstraps`). It lists the displaced sequences per
  study (*G. proximus* in *G. sveni*, and *G. surinamensis* in
  *G. altifrons* in two studies, with probabilities near 1) and the four
  terms of each case, explains why *G. neambi* comes out near 0, and
  states the limitations.
* The vignette subtitle gives the version as 0.4.3.9025.

# delimtools (development version 0.4.3.9024)

## New features

* New function `delim_misid()`: the probability that the sequences of a
  named species found in the lineage of another species are misidentified
  samples of that species, rather than biological or taxonomic
  non-monophyly (incomplete lineage sorting, introgression, or a species
  not distinct in the marker). It takes a delimitation or consensus as the
  lineages (`delim`, `partition`), the aligned sequences (`dna`), their
  names (`labels`, `sppVector`), and optionally bootstrap or posterior
  trees on the haplotypes (`trees`) and the source of each sequence
  (`event`, such as the study). The sequences are collapsed into
  haplotypes with `haplotype_tbl()` (or `hap_tbl`).
  * Two kinds of case: *displaced* (sequences of a species in a lineage
    that is not its home lineage, the one holding most of its sequences)
    and *shared lineage* (a species without a lineage of its own, sharing
    the home lineage of a larger species). Each case is split by `event`,
    since the sequences of one source are not independent errors.
  * The evidence is a log-likelihood ratio, the sum of four terms, each
    bounded by `clamp`: a *distinct main lineage* (is the rest of the
    species a separate lineage from the host? from a logistic regression of
    between- against within-lineage distances, which rises with distance),
    *one-way mixing* (does the host also mix into the species?), *placement
    support* (share of `trees` placing the sequences with the host) and
    *haplotype sharing* (a misidentified sample usually carries a host
    haplotype already sampled, with the Good-Turing probability of the
    host's haplotypes, against `p_share` for a separate lineage). Two
    sequences count as the same haplotype when they do not differ at any
    site where both have A, C, G or T (`match = "compatible"`, default) or
    when `haplotype_tbl()` collapses them (`match = "exact"`); no
    difference is tolerated. The posterior uses `prior`.
  * The result is a tibble with one row per case and event, listing its
    sequences (`sequences`: for a displaced case, the displaced sequences),
    the host, the distances, each term, `log_lr` and `p_misid`.
  * On `geophagus`, with the consensus of `geophagus_delims` and one event
    per study, the *G. proximus* sequences of the Upper Paraná (in
    *G. sveni*) and the *G. surinamensis* sequences of two studies (in
    *G. altifrons*) get `p_misid` near 1, and *G. neambi* (sharing its
    lineage with *G. altifrons*) and *G. megasema* (with *Geophagus* sp.1)
    near 0.
  * The probabilities are not calibrated (in clear cases the terms reach
    their bounds, and they are not independent): read them as a ranking.
    A misidentified sample and a recently introgressed individual give the
    same evidence in a single marker, and the result depends on the
    delimitation used as lineages.

# delimtools (development version 0.4.3.9023)

## Bug fixes

* `morph_tbl()` reads the names of all the sequences of each haplotype
  directly. Through `collapse_others()`, it missed the names of a
  haplotype when its first collapsed sequence was not in `labels`, and
  gave no group to a haplotype whose own sequence was not in `labels`. With
  a subset of 250 of the `geophagus` sequences, MZ504488.1
  (*G. altifrons*, *G. surinamensis*) was taken as unambiguous, and
  MH780911.1 and MZ504358.1 had no group although the sequences collapsed
  into them were named. Results with every sequence named are unchanged.
* `collapse_others()` works with numeric metadata columns (such as
  coordinates), whose values are now pasted as text like the others; it
  failed in `if_else()` whenever a haplotype had collapsed sequences.

## Internal

* The `collapsed` column of `haplotype_tbl()` is parsed by one internal
  helper, which gives one row per sequence with its haplotype and status
  (haplotype or collapsed). `collapse_others()`, `hap_unite()`,
  `get_delim_cols()`, `morph_tbl()` and the haplotype tip labels of
  `delim_autoplot()` and `delim_autoplot2()` use it; each of them used to
  split the column on its own. The outputs of `collapse_others()`,
  `hap_unite()`, `get_delim_cols()` and the tip labels are unchanged
  (checked on `geophagus`, with all and with a subset of the metadata).
  `collapse_others()` keeps its earlier behaviour of returning only the
  haplotype's own value when its first collapsed sequence has none.

# delimtools (development version 0.4.3.9022)

## New features

* `morph_tbl()` collapses the sequences into haplotypes by default and
  flags the haplotypes whose name is ambiguous. Delimitations are usually
  run on the haplotypes, and the sequences collapsed into one haplotype may
  carry different names. New arguments:
  * `collapse` (default `TRUE`): collapse the sequences with
    `haplotype_tbl()` and gather the names of each haplotype with
    `collapse_others()`. The table then has one row per haplotype, with the
    group of its name; a haplotype with more than one name gets no group
    (`NA`), and a message lists these haplotypes with their names.
    `delim_autoplot()` and `delim_autoplot2()` draw them as an "X" in the
    morphological column. Groups are numbered as before, by the sorted
    names of all sequences. With `collapse = FALSE`, the table has one row
    per sequence, as in earlier versions.
  * `dna`: the sequences to collapse, or `hap_tbl`: the output of
    `haplotype_tbl()` (or `collapse_others()`) when the haplotypes are
    already computed. One of them is needed with `collapse = TRUE`; without
    them `morph_tbl()` stops, pointing to `collapse = FALSE`. Calls of the
    form `morph_tbl(labels, sppVector)` therefore need `dna`, `hap_tbl` or
    `collapse = FALSE`.

  In `geophagus`, 4 of the 137 haplotypes (42 sequences) are ambiguous:
  MH780911.1 (*G. proximus*, *G. sveni*), MZ504488.1 (*G. altifrons*,
  *G. surinamensis*), and MZ504540.1 and MZ504516.1 (*G. altifrons*,
  *G. neambi*).

# delimtools (development version 0.4.3.9021)

## Changes

* `delim_join()` with a list keeps samples that are present in a table
  with no group (`NA`), with `NA` in that column and a message, instead of
  dropping them from every partition. Only samples absent from a table are
  dropped (and logged in `removed`), as before. Results without such `NA`
  values are unchanged (checked on 50 random tables). A data frame is
  handled as before: rows with missing values are dropped.
* `delim_consensus()` with `method = "frequency"`, `"loose"`, `"greedy"`
  or `"adams"` leaves out the partition columns that have samples without
  a group (`NA`), with a message, instead of stopping; it stops only if
  every column has one. A table with the morphological species of
  `morph_tbl()` can therefore be plotted with
  `delim_autoplot(consensus = TRUE)`. In `"majority"`, an `NA` counts as a
  vote for no group, as before.
* As a consequence, a joined table can now hold `NA` values. `delim_compare()`
  and `delim_summary()` already drop the samples without a group in some
  partition (as in LIMES), so with such a morphological column their
  indices are computed on fewer samples (133 of the 137 haplotypes in
  `geophagus`).q

# delimtools (development version 0.4.3.9020)

## New features

* `delim_autoplot()` and `delim_autoplot2()` can show every taxonomic
  epithet of the sequences collapsed into each haplotype. Trees are often
  built from unique haplotypes (`haplotype_tbl()`), so one tip can stand for
  sequences that carry different names, and those names were hidden. Give
  the new argument `hap_tbl` (the output of `haplotype_tbl()` or
  `collapse_others()`) together with `species` (the column of `tbl_labs`
  holding the epithets), and the tip label lists each epithet of the
  haplotype with its number of sequences, also when it is 1: for example
  `MH780911.1 | Geophagus_sveni (2), Geophagus_proximus (2)`. The tip's own
  epithet in its label (column 2 of `tbl_labs`) is replaced by this list,
  which is appended if the label does not contain the epithet. `tbl_labs`
  must then hold every sequence, not only the tips; sequences of `hap_tbl`
  missing from it are left out with a warning.
  * `delim_autoplot()` gains the arguments `species` and `hap_tbl`, added
    at the end of its signature, so existing calls are unaffected.
  * `delim_autoplot2()` gains `hap_tbl`; with it, the lines joining the
    samples of a species are broken where the set of epithets of a
    haplotype changes, so a haplotype with mixed names is drawn as its own
    segment.
  * Without `hap_tbl`, both functions plot as before.

# delimtools (development version 0.4.3.9019)

## Bug fixes

* `delim_autoplot()` and `delim_autoplot2()` mark with an "X" every sample
  without a group (`NA`) in a column of `delim`, with `consensus = FALSE`
  as well. The X was drawn only with `consensus = TRUE`; with
  `consensus = FALSE` an `NA` cell was left blank in `delim_autoplot()` and
  drawn as an invisible point in `delim_autoplot2()`. Samples that
  `delim_consensus()` could not place, in a consensus column added to
  `delim`, are therefore now shown as an X.

# delimtools (development version 0.4.3.9018)

## Bug fixes

* `delim_join()` no longer recovers the method names by deleting every digit
  from the group labels. Columns whose names contain digits (`m1`, `m2`,
  `ptp2`, ...) used to be merged into one, with list-columns and garbled
  values, and character group labels (such as `"sp1"`) gave columns named
  `abgdsp`, `asapsp`, ..., so a joined table could not be joined again.
  Columns now keep their names. Species are still numbered as before, and
  the results are otherwise identical (checked on 50 random tables); the
  `labels` column no longer carries a stray names attribute.
* `delim_tbl()` works with its default `delimname = NULL`, which failed in
  `rlang::sym()` before the intended warning: the column is now named
  `"delim"`, with a warning. The help page gave the default as `NA`.
* `abgd_tbl()` and `asap_tbl()`: when `model` is not given, the programs
  are run with model 1 (Jukes-Cantor), as before, but the signature
  default is now `1` (it said `3`, which was never used) and the warning
  says Jukes-Cantor instead of "p-distance".
* `abgd_tbl()`, `asap_tbl()` and `mptp_tbl()` give their own "Please provide
  a valid path to the ... executable file" error when there is no object,
  results file or `exe`, instead of R's "argument is of length zero".
  `mptp_tbl()` also stops when `webserver` names a file that doesn't exist,
  instead of looking for an executable.
* `mptp_tbl()` uses its default `method` (`"multi"`) when none is given
  instead of stopping, and accepts the two-value default passed on by
  `mptp_ci()`, which failed in `&&` on R >= 4.3. Its remaining "Error:"
  prefixes are gone.
* `mptp_ci()` analyses exactly the trees it writes (the ML tree first, then
  the bootstrap trees). It used to analyse every file of `outfolder` whose
  name matched `.nwk`, including earlier runs' trees and mPTP's own
  `*.nwk.mptp.*` output files. Without `outfolder`, it now writes into a new
  temporary folder. `gtools` is no longer used.
* `gmyc()` uses its arguments: `interval` sets the range searched for the
  null model's scaling exponent (as in `splits::gmyc()`; the engine always
  searched `c(0, 5)`, the default), `quiet = FALSE` reports the clusters and
  log-likelihood at each threshold, and a `method` other than `"single"` is
  an error instead of being ignored. The help page no longer refers to a
  pure-R fallback, which does not exist. Results with the defaults are
  unchanged.
* `haplotype_tbl(clean = FALSE)` works; it always failed with "object
  'dat_all_ali' not found". Sequences are now compared as bases rather than
  as the hexadecimal codes of their bytes, and as fixed strings rather than
  regular expressions. Results with `clean = TRUE` are unchanged on
  `geophagus`.
* `delim_consensus(method = "majority")` with exactly two delimitations
  rejected its own default `n_match` (1); the default is now 2 there.
* `delim_brewer()` with `package = "RColorBrewer"` uses the palette's own
  colours when it has enough of them, as the code intended, and
  interpolates only when there are more groups than colours. The branch for
  the first case was overwritten by the second, so colours were always
  interpolated; with few groups the colours now differ from before.

# delimtools (development version 0.4.3.9017)

## Bug fixes

* The PDF manual builds again. The help pages of `kot()`, `kot_tbl()` and
  `delineate()` used the Unicode characters θ, σ and ≥, which LaTeX could
  not render, so `R CMD check` failed with an error at "checking PDF version
  of manual". They are now written as `\eqn{}` maths, which the HTML and
  text help still show as θ, σ and ≥.
* `delineate()`'s calls to its C++ engine now name each registered routine
  and its arguments directly, which removes the "Registration problem" note
  of `R CMD check` (checking foreign function calls). Results are unchanged.

# delimtools (development version 0.4.3.9016)

## Bug fixes

* `delim_autoplot2()` now breaks the line joining the samples of a species
  wherever the name in `species` changes, with `consensus = FALSE` as well
  as with `consensus = TRUE`. Previously it did so only with
  `consensus = TRUE`, and `species` had no effect otherwise. A delimited
  species that lumps several named species is drawn as several segments.
* `delim_autoplot2()` gives its own error when `tbl_labs` or `species` is
  missing, instead of R's "argument is missing, with no default". It also
  checks that `tbl_labs` is a data frame with at least two columns and that
  `species` selects exactly one of its columns.

## Minor improvements

* `delim_autoplot2()`'s `species` can be given as a quoted name, a bare name
  or a column position.
* `delim_autoplot2()`'s documentation now describes the plot as points
  joined by lines rather than as `geom_tile()` tiles, and explains the line
  breaks.

# delimtools (development version 0.4.3.9015)

## Bug fixes

* `delim_autoplot2()` now draws a species in black only if its samples are
  monophyletic in `tr`, tested with `ape::is.monophyletic()` (for an
  unrooted tree, if they are one side of a split). Previously it drew in
  black any species whose samples were adjacent in the plotted tip order,
  which includes paraphyletic grades. The two example trees now show some
  of the geophagus groups in grey. Single-sample species still count as
  monophyletic, and samples absent from `tr` are ignored in the test.
* `delim_autoplot2()` now ties black to monophyletic and grey to
  non-monophyletic explicitly. Before, a plot in which every species was
  monophyletic would have drawn them all in grey.

# delimtools (development version 0.4.3.9014)

## Breaking changes

* `delim_consensus()` now computes, by default, a frequency-difference
  consensus (`method = "frequency"`, below) instead of a majority vote.
  Calls that give `n_match` without `method` still take the majority vote
  and give the same result as before, so only calls with neither argument
  change: they no longer warn about a missing `n_match`. This includes
  `delim_autoplot()` and `delim_autoplot2()` with their default
  `n_match = NULL`, whose consensus bar now shows the frequency-difference
  consensus.

## New features

* `delim_consensus()` gains `method` and `level`, with four consensus
  methods besides the majority vote (`method = "majority"`). They are
  adapted from consensus trees, with the groups of a delimitation in the
  role of clades. Two groups conflict when they share samples but neither
  contains the other. Groups are compared as sets of samples, so these
  methods do not depend on the names given by `delim_join()`.
  * `"frequency"` (the new default) keeps the groups found in more
    delimitations than any group that conflicts with them
    (frequency-difference consensus).
  * `"loose"` keeps the groups that conflict with no delimitation (loose,
    or semi-strict, consensus; Bremer's combinable components).
  * `"greedy"` adds groups by decreasing support while they conflict with
    none already accepted (greedy, or extended majority-rule, consensus).
  * `"adams"` puts samples together if and only if every delimitation
    does: the common refinement of the delimitations, which is what the
    Adams consensus reduces to for partitions. Groups that are not a group
    of any delimitation are named `adams_1`, `adams_2`, ...
  * The groups kept by `"frequency"`, `"loose"` and `"greedy"` never
    conflict, but may be nested. `level` resolves them into one
    partition: `"support"` (default) keeps a group or the smaller groups
    that make it up, whichever is found in more delimitations per sample;
    `"fine"` always splits and `"coarse"` always lumps. Each consensus
    group is a group of some delimitation and keeps its name.
  * The result carries the attribute `"clusters"`: every candidate group
    with its support, the delimitations it conflicts with, and whether it
    was kept and selected. It explains why a group has no consensus.
  * The aim is fewer samples without a consensus. On `geophagus_delims`
    (8 delimitations, including the morphological species as an example;
    137 haplotypes), the majority vote leaves 94 without a consensus at
    `n_match = 6` and 9 at `n_match = 4`; `"loose"` leaves 6, and
    `"frequency"`, `"greedy"` and `"adams"` none. With 10 delimitations of
    1,500 simulated samples, each moving 10% of the samples at random,
    the numbers are 1,463 (majority, 6 of 10), 1,196 (`"loose"`), 198
    (`"frequency"`) and 24 (`"greedy"`): one dissenting delimitation is
    enough to exclude a group from `"loose"`.
  * Checked against brute-force definitions on 400 random sets of
    delimitations (4,000 checks): the candidate groups and their support,
    the groups kept, their compatibility, the partition, the optimality
    of `level = "support"`, and `"adams"`. 3,000 samples with 10
    delimitations take under half a second.
  * Background, other consensus methods that could be added, and the
    comparisons: `benchmark/consensus_methods_report.md`.

# delimtools (development version 0.4.3.9013)

## Minor improvements

* All errors, warnings and messages of the R functions now use cli
  (`cli_abort()`, `cli_warn()`, `cli_inform()`, `cli_alert_*()`), and
  print and summary methods write through `cli::cat_line()`. This
  converted the remaining base-R `stop()`, `warning()`, `message()`,
  `cat()` and `writeLines()` calls in `abgd()`, `asap()` (and its shared
  FASTA reader), `bgmyc()`, `gmyc()`, `mptp()`, `mptp_support()`,
  `get_dwc()`, `min_brlen()`, `report_delim()`, `mptp_tbl()`,
  `read_spart()`, `write_spart()` and the shared distance helpers.
  Printed results are unchanged, except that trailing spaces are gone.
  * `bgmyc()`: its progress line (with `quiet = FALSE`) is now a message,
    not printed output, so `suppressMessages()` silences it.
  * `mptp_tbl()`: the notes that tip-to-tip distances are below `minbrlen`
    and that mPTP rooted an unrooted tree are now warnings, no longer
    framed by blank lines.
  * Removed "Error:" prefixes from several `cli_abort()` messages
    (`asap_tbl()`, `delim_tbl()`, `morph_tbl()`).
* The output of the C++ engines (ABGD, ASAP, GMYC/bGMYC, mPTP) is now
  reported through cli instead of being printed with `Rprintf()`:
  progress and information lines (distance model, bGMYC progress and
  acceptance rates, mPTP log-likelihoods and number of species) are
  messages, shown as written with `cli::cli_verbatim()`; diagnostics that
  the original tools printed before stopping are warnings
  (`cli::cli_warn()`). `suppressMessages()` and other condition handlers
  now work on them, and nothing goes to standard output.
  * Lines are passed whole from `src/shared_r.h` (`r_printf()`,
    `r_warnf()`) to the internal `.cpp_message()`. An R error while a line
    is shown (e.g. from a calling handler, or a warning turned into an
    error) unwinds through the C++ code safely with `R_UnwindProtect()`.
  * `C_bgmyc_mcmc` is now wrapped like every other entry point: an
    interrupt during sampling becomes an "interrupted" error after the RNG
    state is saved, instead of jumping over C++ code.
  * Dropped the `doneJC` debugging line that ABGD printed after JC69
    distances.
  * Results are unchanged: `abgd()` (simple and JC69), `asap()`, `gmyc()`,
    `bgmyc()` and `mptp()` on `geophagus` are identical to those of
    0.4.3.9012.

## Bug fixes

* `bgmyc()` now accepts a BEAST tree read with `treeio::read.beast()`
  (class `treedata`), as documented. It converted the tree for the engine
  but then read the tip labels from the original object, and failed with
  "$ operator not defined for this S4 class".
* `mptp_tbl()`: the check of tip-to-tip distances against `minbrlen`
  compared the values as formatted strings (so that, e.g., "10" sorted
  before "9"); it now compares numbers.
* `best_partition()` on an `asap` object without partitions now gives its
  intended error instead of "argument is of length zero".

# delimtools (development version 0.4.3.9012)

## Minor improvements and bug fixes

* `unit_tree()` now checks that `tree` is rooted, binary and ultrametric,
  with non-negative branch lengths and unique tip labels, as `delineate()`
  does, instead of leaving it to `delineate()`.
* `read_spart()` (and the `*_tbl()` functions reading SPART files) stops
  with a clear message naming the individual when the
  `Individual_assignment` block lists an individual twice; before, the
  table could not be built and the error was obscure.
* `abgd(k80_method = "ml")` (the likelihood K80 distance) no longer prints
  a `seq:<i>` progress line for every sequence, inherited from the
  original ABGD code.
* `print.diagnostic_chars()`: removed an unused computation.

# delimtools (development version 0.4.3.9011)

## New features

* `delineate()` delimits species with the speciation-completion model of
  DELINEATE (Sukumaran, Holder & Knowles 2021), reimplemented in C++
  (`src/delineate_r.cpp`) from the paper and the published code
  (BSD-3-clause). It takes a rooted, ultrametric tree whose tips are lineages, 
  and the known species of some of them.
  * The model: speciation is completed along the branches at a rate σ.
    Two lineages are the same species if and only if no completion event
    lies on the path between them, so paraphyletic species are allowed.
  * σ is estimated by maximum likelihood from the known species on the
    tree pruned to them, with a confidence interval of 1.96
    log-likelihood units, or it can be given (`sigma`). As in DELINEATE,
    σ = 0 when all known lineages are one species and σ = ∞ when every
    known species has a single lineage.
  * The result lists every partition consistent with the known species,
    with its probability, its probability given the known species, and
    whether it is in the 95% credible set (`prob_set`). For each
    unassigned lineage, it gives the probability of belonging to each
    known species or to a new one.
  * `delineate_tbl()` returns a partition (by rank) as the usual
    `labels` + partition tibble, with integer species numbers so that
    `delim_join()` can combine it with other methods; `names = TRUE`
    gives the known species' names and `new_1`, `new_2`, ... instead.
  * `unit_tree()` prepares single-locus data: it reduces an ultrametric
    gene tree to one tip per group of a delimitation (e.g. GMYC or ASAP
    groups), warning about groups that are not monophyletic. It remembers 
    the samples, so `delineate_tbl()` returns species for every sample.
  * The total probability of the known species (hence σ) and the
    marginal probabilities of the unassigned lineages are computed
    exactly without listing the partitions, in time that grows with the
    numbers of lineages and known species, not exponentially: a tree of
    1,000 lineages with 202 unassigned takes 0.2 s (σ recovered as 1.40
    for a simulated 1.5; 99% of unassigned lineages get their true
    species as the most probable).
  * Listing the partitions, as DELINEATE does, still grows exponentially
    with the number of unassigned lineages. On a 30-lineage tree with 16
    known: 10 unassigned give 180,000 partitions in 0.5 s (74 s with a
    pure-R version of the same algorithm), 12 give 1.8 million (4 s), 13
    give 5.6 million (15 s). `max_memory` (GB, default 2) stops larger
    runs with a warning; `sigma` and the marginals are still returned.
    `max_partitions` (default 10,000) limits the partitions returned; the
    credible set and cumulative probabilities use all of them.
    Partitions tied with the last one of the credible set are included
    in it.
  * Checks:
    * DELINEATE's own test values (probabilities that given sets of
      lineages form one species, σ = 0.02) are reproduced to within 3e-11.
    * All partition probabilities equal those of a brute-force sum over
      every set of branches with completion events, on 200 random trees
      with random known species (6,097 partitions).
    * The σ estimate equals a grid search, and both ends of its
      confidence interval lie 1.96 log-likelihood units below the
      maximum.
    * The C++ engine reproduces the pure-R version on 300 random trees
      (38,121 partitions; probabilities, totals and marginals within
      6e-15) and its σ estimates (within 4e-12).
  * On `geophagus`, with the 21 GMYC groups of `geophagus_delims` as
    lineages and the morphological species known for 15 of them, σ = 22
    (10–43). The most probable partition has 17 species (probability
    0.18, 277 partitions in the 95% set). With only 12 of the 21
    groups known (9 unassigned), the 434,000 partitions take 3 s. With ASAP
    groups as lineages, every known species covers a single lineage, so
    σ = ∞ and every lineage is a species: the method needs known species
    spanning several lineages.

# delimtools (development version 0.4.3.9010)

## Breaking changes

* `resl()`: the refinement step is now aligned with `rdmpage/resl`
  (R. Page, MIT licence, github.com/rdmpage/resl), an open
  reimplementation of RESL tuned against BOLD's BINs. Results change
  (e.g. `geophagus`: 15 clusters instead of 12). The changes are:
  * MCL edges are weighted 1 − p/`threshold` instead of 1 − p.
  * The default `inflation` is 1.2–2.4 instead of 1.0–2.4: at 1.0, MCL
    does not cluster.
  * Pruning keeps the largest entry of each column, MCL stops at a
    change below 1e-6 (at most 100 rounds), and each sequence joins the
    attractor that holds most of its flow.
  * Identical sequences are collapsed into haplotypes before MCL (from
    BOLD's patent US20160103958A1), and the silhouette is weighted by the
    number of sequences per haplotype, skipping haplotypes alone in their
    cluster. `max_unit` therefore counts haplotypes, not sequences: a unit
    keeps its single-linkage OTUs when it has more than `max_unit`
    haplotypes.
  * New argument `min_silhouette` (default 0.15): an MCL split is kept
    only if its mean silhouette reaches it; otherwise the single-linkage
    OTUs are kept.
  * New argument `min_separation` (default 0.01): clusters split by MCL
    whose nearest sequences are closer than 1% are merged back. No two
    BINs in BOLD's published BIN registry are closer than 0.965%, which
    suggests a similar rule in BOLD. `NULL` switches it off.

  As before, and unlike `rdmpage/resl`, OTUs within 4.4% of each other are
  combined into units before MCL, as the paper describes. There is no
  minimum overlap between sequences, so short alignments can be used.
  The `refinement` table gains the columns `n_haplotypes` and `merged`.
* Validation against BOLD's BINs, on seven of the eight benchmark
  datasets of Ratnasingham & Hebert (2013): BOLD public data from
  `rdmpage/resl`, CC BY-SA 4.0, aligned to a full-length reference
  sequence; DS-LEPNA1 (11,144 sequences) was left out for size. The
  score is the pair F1 against BOLD's BINs:

  | | mean F1 | clusters identical to a BOLD BIN |
  |---|---|---|
  | single linkage only | 0.918 | 1,679 |
  | `resl()` of 0.4.3.9007 | fails on 2 of 7 datasets | – |
  | new `resl()`, `min_separation = NULL` | 0.9783 | 1,763 |
  | new `resl()`, `min_separation = 0.01` (default) | 0.9785 | 1,766 |
  | new `resl()`, `min_separation = 0.015` | 0.9736 | 1,766 |

  Per dataset, the scores are close to those reported by `rdmpage/resl`
  (e.g. DS-FISHAUS1 0.996, DS-BEEIRE1 0.972). The silhouette floor of
  0.15 made no difference on these data.

## Bug fixes

* `resl()` of 0.4.3.9007 stopped with "missing value where TRUE/FALSE
  needed" on some data (2 of the 7 BOLD benchmark datasets). Its MCL
  pruning could empty a whole column of the matrix, which then became
  NaN when normalised. Pruning now keeps each column's largest entry and
  empty columns are guarded.

# delimtools (development version 0.4.3.9009)

## Internals

* The code that the newer methods borrow from the ABGD engine now lives
  in shared files, so the ABGD files hold ABGD only. `src/abgd_r.cpp`,
  `src/abgd_io.cpp`, `src/abgd.h` and `R/abgd.R` are again identical to
  0.4.3.9002; `src/abgd_core.cpp` differs only in the name of the header
  it includes.
  * `src/abgd_seqbits.h` (bit-parallel site counting) is now
    `src/shared_seqbits.h`, outside the `abgd` namespace. The
    gap-against-base count used by `tcs(gaps = "fifth")` is a separate
    method, so the counting done for `abgd()` is exactly that of
    0.4.3.9002.
  * The distance call used by `.dna_dist()` (and thus `tcs()`, `kot()`,
    `resl()`) moved from `src/abgd_r.cpp` to `src/dist_r.cpp` and is
    renamed `dist_call`. It still uses the distance models of the ABGD
    engine, unchanged.
  * Results are unchanged: the ABGD/ASAP regression suites (135 and 277
    analyses) give identical results and console output, and the checks
    of `tcs()`, `kot()`, `resl()`, `diagnostic_chars()`, `delim_compare()`,
    `delim_summary()` and the SPART functions all pass as before.

# delimtools (development version 0.4.3.9008)

## New features

* `diagnostic_chars()` finds the diagnostic characters of each group
  (species, cluster) of a delimitation. A diagnostic character is an
  alignment position at which the group's character states never occur
  in any sequence outside the group. The delimitation is given as a
  `labels` + partition data frame: the output of a `*_tbl()` function, of
  `delim_join()` or of `delim_consensus()`. `group` chooses the column
  (default: the only one, or `"consensus"`). The result is a named list
  with one tibble per group, giving `position`, `state`, `other_states`
  (states found outside the group), `fixed` (one state in the group), `n`
  and `n_missing` (members with no data there). It has a `print` method
  summarising the number of characters per group.
  * Gaps are informative by default: a gap is a fifth character state,
    so indels can be diagnostic, which matters for rDNA and other
    non-coding markers. Gaps at the start and end of a sequence
    (unsequenced ends) are always missing data. `gaps = "missing"`
    treats all gaps as missing.
  * IUPAC ambiguity codes stand for any of their bases, conservatively:
    a group state that an outside ambiguity code could represent is not
    diagnostic, and a member's ambiguity code must fit the group's
    states. N and `?` are missing.
  * `polymorphic = FALSE` keeps only positions where the group is fixed
    for one state (CAOS "pure" characters). By default, a position where
    the group has several states, none of which occurs outside it, is
    also diagnostic.
  * Sequences without a group (`NA`, e.g. no consensus in
    `delim_consensus()`) get no diagnostic characters. A message lists
    them, and they are returned in the attribute `"no_consensus"`. By
    default they still count as sequences outside every group, so a
    character shared with an unresolved sequence is not diagnostic;
    `unassigned = "ignore"` leaves them out. Sequences of the alignment
    that are not in the delimitation (e.g. when it lists one sequence per
    haplotype) are left out, with a message.
  * Only single positions are searched. Combinations of positions that
    are jointly diagnostic (as in MolD or DeSignate) are not.
  * Checks: identical to a separate site-by-site reference on a hand-made
    example and on 60 random alignments with ambiguity codes, gaps and
    missing data, under every combination of `gaps` and `polymorphic`.
    On the `geophagus` consensus delimitation (9 groups, 94 sequences
    without consensus), each group has 1 to 18 diagnostic characters; the
    run takes 0.1 s.

# delimtools (development version 0.4.3.9007)

## New features

* `resl()` clusters sequences with a reimplementation of RESL (Refined
  Single Linkage; Ratnasingham & Hebert 2013), the algorithm behind
  BOLD's Barcode Index Numbers (BINs). `resl_tbl()` returns the usual
  `labels` + partition tibble, either of the final clusters or of the
  single-linkage OTUs (`type = "single_linkage"`). The steps are:
  1. uncorrected p-distances over sites where both sequences have A, C,
     G or T;
  2. single linkage at 2.2% (strictly below), as in BOLD;
  3. OTUs within 4.4% of each other combined into units;
  4. each unit of at least 3 sequences with some variation re-clustered
     by Markov clustering (MCL) at inflation values 1.0 to 2.4 in steps
     of 0.2, as in BOLD;
  5. the partition with the highest mean silhouette width kept, among
     the MCL partitions and the unit's single-linkage OTUs.

  BOLD's code is not public and parts of the method are not published, so
  the results approximate BINs but will not reproduce them. The choices
  made where the paper is silent are listed in `?resl`:
  * the MCL graph links sequences closer than the single-linkage
    threshold, weighted by similarity, with self-loops;
  * MCL stops when the matrix no longer changes, after at most 200
    rounds;
  * each sequence joins the attractor it flows to most;
  * the silhouette is computed on the p-distances, with one group scoring
    0.

  `resl()` does not apply BOLD's eligibility filters (at least 500 bp,
  under 1% ambiguous bases, no stop codons) and does not align sequences.
  Units larger than `max_unit` (default 2,000 sequences; haplotypes since
  0.4.3.9010) keep their single-linkage OTUs, with a warning, because the
  cost of MCL grows with the cube of the unit size.
  * Checks: the single-linkage OTUs equal `hclust(method = "single")`;
    the silhouette equals `cluster::silhouette()`; MCL splits two
    cliques joined by one edge, and a chain of two groups 5% apart joined
    through intermediate sequences, which single linkage lumps into one
    OTU.
  * On `geophagus` (354 sequences, 3.4 s), single linkage gives 9 OTUs.
    MCL splits the largest unit (336 sequences, 7 OTUs) into 10
    clusters, raising its silhouette from 0.70 to 0.72, for 12 clusters
    in all. 3,000 sequences take about 5 s.

# delimtools (development version 0.4.3.9006)

## New features

* `delim_compare()` gains the Ctax index (taxonomic index of
  congruence; Miralles & Vences 2013), computed as LIMES does (Ducasse et
  al. 2020; code at github.com/iTaxoTools/LIMES, v2.0.1). A partition
  into k groups proposes k − 1 species boundaries. Ctax is the number of
  boundaries shared by two partitions (those of the finest partition
  coarser than both, i.e. groups linked through shared samples) divided
  by the number proposed by either (those of their common refinement, the
  non-empty intersections of their groups). It is `NA` when both
  partitions are a single group. `"ctax"` is now part of the default
  `index`. A new argument `common = TRUE` removes samples without a group
  in every partition before comparing, as LIMES does; by default samples
  are still skipped pair by pair.
* `delim_summary()` gives one row per partition: the number of samples
  used, the number of groups, and the two per-partition indices of LIMES:
  * Rtax (relative taxonomic resolving power): the partition's k − 1
    boundaries divided by the number of boundaries proposed by any
    partition in the table (the number of groups of their common
    refinement, minus one). It therefore depends on the other partitions
    compared.
  * mCtax: the mean Ctax of the partition with every other one, skipping
    undefined values.

  As in LIMES, samples without a group in every partition are removed
  first, with a message.
* Validation: on the LIMES example SPART files (Mantella files 4, 5 and
  6 combined: 10 partitions, 62 samples; mtDNA files 1 and 2 combined: 12
  partitions, 160 samples), the numbers of groups, Rtax and mCtax of
  every partition and the Ctax and match ratio of all 111 pairs equal
  the values of the LIMES code. They also agree on small examples with
  singletons, crossing partitions, single-group partitions and samples
  missing from a partition. The reference values come from a
  reimplementation of the LIMES functions, not from running LIMES.

# delimtools (development version 0.4.3.9005)

## New features

* `kot()` delimits species with the K/θ method of Birky (2013) ("4×
  rule"), following KoT (Spöri et al. 2021). Distances are raw
  p-distances over sites where both sequences have A, C, G or T. The tree
  is a neighbour-joining tree of the unique haplotypes, rooted at its
  midpoint, or a binary tree given by the user. From the tips to the
  root, the two sides of each node are compared through their closest
  pair of groups. Within a group θ = π/(1 − 4π/3), with a group of one
  sequence counted as n = 2 and π = 0 replaced by 2/(L·n(n − 1)).
  Between groups, K is the Jukes–Cantor distance of the mean p. When
  K / max(θ) ≥ `threshold` (default 4, probability ≥ 0.95), the groups
  are separate species; otherwise they are merged. A `transitive` option
  reproduces KoT's transitivity. All tested nodes, with K, both θ and the
  ratio, are returned in `comparisons`. `kot_tbl()` returns the usual
  tibble. The `geophagus` example (354 sequences, 246 haplotypes) gives
  28 species in 0.15 s, identical to a separate per-individual
  reference implementation using `ape::dist.dna()` distances.
  * KoT itself compares the first group listed on each side of a node,
    not the closest one. KoT's documentation and Birky (2013) describe
    the closest one, so `kot()` uses that. Results can therefore differ
    from KoT when a side already holds several species. Bootstrap
    support of clades (Birky's 70% criterion) is not used.

# delimtools (development version 0.4.3.9004)

## New features

* `tcs()` delimits species as statistical parsimony networks (TCS;
  Templeton et al. 1992, Clement et al. 2000). Sequences differing at no
  more sites than the 95% connection limit are joined, and each group of
  sequences joined directly or through others is one network. Only the
  partition is computed: intermediate haplotypes and loops are not
  reconstructed, as they do not change it. The connection limit comes
  from the probability of parsimony of Templeton et al. (1992), with the
  integrals taken on a log scale; it can also be given directly
  (`conlimit`). Gaps are treated as missing data, or as a fifth state
  (`gaps = "fifth"`, with the gaps of unsequenced ends still missing).
  IUPAC codes count as a difference only when they share no base with
  the other sequence. `tcs_tbl()` turns the result into the usual
  `labels` + partition tibble. Errors and warnings use `cli`; `tcs()`
  warns when `prob` is given together with `conlimit` (it is then
  ignored), and `tcs_tbl()` warns about labels in `haps` that are not in
  the result. 354 `geophagus` sequences take 0.08 s and
  3,000 sequences 3 s.
  * Compared with `haplotypes::parsimnet()`: with gaps as missing, the
    numbers of differences and the networks are identical on
    `geophagus`. Its probabilities of parsimony are inaccurate (it
    integrates over [0, 1] and misses the narrow peak of the
    likelihood), so its connection limit differs for some alignment
    lengths, e.g. 8 instead of 7 for 345 sites and from 1,000 sites on.
    Its fifth-state mode counts unsequenced ends as differences. It also
    fails to build the networks of the gapped `geophagus` alignment.
* `parsimnet_tbl()`, which turns `haplotypes::parsimnet()` results into
  the same tibble, is now documented and exported (`haplotypes` is
  suggested, not required). Its error message for a non-`DNAbin` input
  no longer fails itself, and it also accepts `DNAbin` matrices.

## Internals

* `.dna_dist(counts = TRUE)` also returns `gap_base`, the number of sites
  where one sequence has a gap and the other a base, and with
  `acgt = TRUE` `acgt_sites` / `acgt_diff`, the counts of a raw p-distance
  with pairwise deletion of everything but A, C, G and T. All are counted
  in the bit-parallel engine.

# delimtools (development version 0.4.3.9003)

## New features

* `read_spart()` and `write_spart()` read and write species partitions in
  the matricial (text) SPART format (Miralles et al. 2022), used by
  iTaxoTools, LIMES, ABGD and ASAP. `read_spart()` returns the tibble
  used by `delim_join()`, one column per spartition, named after the
  spartition labels. `write_spart()` takes any such table (for example
  the output of `delim_join()` or a `*_tbl()` function). Groups are
  renumbered 1, 2, ... in each spartition, because SPART requires integer
  subsets, and `NA` is written as `?`. A write/read round trip keeps
  every partition of `geophagus_delims` and the labels. SPART-XML and
  scores are not supported yet.
* `delim_compare()` computes agreement indices between every pair of
  partitions in a table: match ratio (Ahrens et al. 2016), Rand index,
  adjusted Rand index (Hubert & Arabie 1985) and the Jaccard index on
  pairs of samples placed together. Group names do not need to be
  consistent across columns, and samples missing from either partition
  are skipped pair by pair. The match ratio equals `match_ratio()`
  without its rounding to two decimals. All indices come from one
  cross-tabulation, so the cost is linear in the number of samples. The
  Ctax, mCtax and Rtax indices of LIMES are not implemented: their
  published definitions count "speciation events" without saying how
  these are derived from a partition.

## Internals

* New internal building blocks for upcoming delimitation methods:
  * `.dna_dist()`: pairwise distances of an alignment from the C++ ABGD
    engine (any `abgd()` model), optionally with the raw counts
    (differences and compared sites). Its distances are identical to
    `abgd()$dist_matrix` for every model.
  * `.components()`: connected components of a graph given as an edge
    list, by union-find in C++ (`src/graph_r.cpp`), and
    `.single_linkage()`, groups of a distance matrix linked at a
    threshold. These give the same partitions as
    `cutree(hclust(method = "single"))`.
  * `.as_delim_tbl()`: the standard `labels` + partition tibble of the
    `*_tbl()` functions.

# delimtools (development version 0.4.3.9002)

## Breaking changes

* `abgd(model = "K80")` gains a `k80_method` argument, and its default
  changes how K80 distances are computed:
  * `"formula"` (the new default) uses Kimura's (1980) closed form,
    d = −½ ln(1 − 2P − Q) − ¼ ln(1 − 2Q), where P and Q are the
    proportions of transitions and transversions. The
    transition/transversion ratio is estimated from each pair, as in
    `ape::dist.dna(model = "K80")` and MEGA, so `ts_tv` is not used; a
    warning says so when `ts_tv` is given. K80 is now computed like the
    other models: count, then apply a formula. On gap-free, unambiguous
    sequences the distances equal `ape::dist.dna(model = "K80")` to
    within 7e-17. A pair for which the formula is undefined
    (2P + Q ≥ 1 or Q ≥ ½) gives an R error naming the two sequences,
    as for TN93. The console prints "Kimura distance (closed form)".
  * `"ml"` keeps the original ABGD method (`-d 0`): the
    maximum-likelihood distance with the ratio fixed at `ts_tv`, found by
    a stepwise search. Use it to reproduce the original program or
    earlier delimtools results; its results are unchanged.

  Both methods count the same sites: transitions and transversions over
  the sites where neither sequence has a gap. On the 354-sequence
  `geophagus` example the closed-form distances differ from the `"ml"`
  ones by a median of 1.1% and at most 4.1%, and the partitions are the
  same. In the package test suites, the change alters the partitions of 3
  of the 10 K80 analyses and 1 of the 9 random K80 analyses (mostly the
  number of groups at the largest priors). Where both methods found more
  than one group, `best_partition()` gave the same number of groups.

## Performance

* `abgd(model = "K80", k80_method = "ml")`: the stepwise likelihood
  search depends only on three counts per pair (compared sites,
  transversions, transitions), so each distinct combination is now
  searched once and the result reused for every pair with the same
  counts. The search itself is unchanged, so results are bit-identical:
  the package test suites (412 analyses, with K80 forced to `"ml"`) give
  identical results and console output. The `geophagus` example has
  8,780 distinct combinations among 62,481 pairs, and the search time
  falls about 5.5 times. Whole `abgd()` runs on 3,000 sequences now take
  4.4 s with `"ml"` (13.6 s in 0.4.3.9001) and 3.8 s with `"formula"`,
  close to the 3.4 s of JC69.

# delimtools (development version 0.4.3.9001)

## Bug fixes

These fix the bugs listed under "Known issues" in 0.4.3.9000. They are
bugs of the original programs, so results now differ from the original
programs in the cases described.

* `abgd(model = "TN93")` now computes Tamura-Nei (1993) distances. The
  original never counted the compared sites and never reset its transition
  counters between pairs, so every distance was `NaN`. The rewritten code
  compares only the sites where both sequences have an unambiguous base
  (A, C, G or T), and uses the base frequencies of the two sequences over
  those sites. A term whose base-frequency product is zero adds 0, its
  limit. A pair too divergent for the model now gives an R error naming
  the two sequences. On gap-free sequence pairs the distances equal
  `ape::dist.dna(model = "TN93")` to within 3e-17. The run on the
  354-sequence `geophagus` example drops from over 6 minutes to under 1
  second, because the slowness came from the `NaN` distances. The console
  now also prints "Tamura-Nei distance", as for the other models.
* `abgd()`: groups in the recursive partitions are now numbered 1 to
  `n_groups` without gaps. When it split a group, the original gave the
  new groups an id one higher than the slot that stored them. The
  groupings themselves are unchanged: only the numbers differ.
* `asap()`: the slope of a partition now uses the largest pairwise
  distance as its upper bound when no larger distance lies outside the
  slope window. The original read one element past the end of its list of
  distances instead, which in practice gave 0. The 0.4.3.9000 note
  understated how often this happens: it affects the slope of one
  partition (the one at the largest threshold) in 14 of the 36 ASAP
  analyses in the test suite, usually without changing the best
  partition. In one analysis with `score_weight = 0.2` the best partition
  changed from 9 groups to 1. All other columns are unchanged.
* `mptp()` / `mptp_mcmc()`: trees with duplicate tip labels are now
  rejected with "mPTP error: Duplicate taxon (<label>)", whether or not an
  outgroup is given. The original's check never worked. The R functions
  already rejected duplicates in `phylo` objects and in Newick files that
  `ape` can read, so this only affects direct calls to the engine and
  files `ape` cannot parse.
* Fixed a memory-handling bug introduced in 0.4.3.9000 (not present in
  the C engines): the helper that builds the result lists left one extra
  entry on R's protect stack. Every call to `abgd()`, `asap()`, `bgmyc()`,
  `mptp()` and `mptp_mcmc()` printed "Warning: stack imbalance in ..."
  and leaked that entry. Results were not affected.

## Performance

* ABGD distances (all four models: `"simple"`, `"JC69"`, `"K80"` and
  `"TN93"`) are now counted 64 sites at a time. Each sequence is encoded
  once into bit-planes, one per symbol class: the four bases (also set for
  IUPAC codes that include them), the four unambiguous bases, `-`, `+`,
  `N` and `Z`. The per-site rules of each model, including the IUPAC
  comparison and the K80 transition rule, then become bitwise operations
  and popcounts per 64-bit word. The code is in `src/abgd_seqbits.h`.
  Results are bit-identical, because the counts are the same integers:
  * a standalone test compared every count with the previous per-site
    code on every ordered pair of the 18 input symbols (alone and either
    side of the 64-site word boundaries) and on 20,000 random sequence
    pairs, with no mismatches, under AddressSanitizer/UBSan and with the
    portable popcount fallback forced;
  * the package test suites (418 analyses, including Phylip/MEGA input)
    give identical results and console output.
* Counting time for 1.1 million pairs of 690-site sequences falls from
  19.6 s to 0.5 s for all four models together. Whole `abgd()` runs on
  3,000 sequences now take 3.4–5 s instead of 25–28 s for `"simple"`,
  `"JC69"` and `"TN93"`, and 13.6 s instead of 30 s for `"K80"`. K80
  stays slower because each distance is still found by a stepwise
  likelihood search, which is unchanged.
* The ABGD engine now stops with "sequences are not aligned" when the
  FASTA sequences differ in length. Before, the distance loops read past
  the end of shorter sequences and returned meaningless values. `abgd()`
  always passes an aligned matrix, so only direct engine calls were
  affected.

# delimtools (development version 0.4.3.9000)

## Internals

* The ABGD, ASAP, GMYC/bGMYC and mPTP engines were rewritten in C++. Each
  engine is now self-contained and all sources live directly in `src/`
  (`abgd_*`, `asap_*`, `gmyc_*`, `mptp_*`); the only shared code is
  `shared_dna.h` (IUPAC nucleotide comparison used by ABGD and ASAP) and
  `shared_r.h` (R/C++ glue). ABGD no longer depends on ASAP's
  `r_compat.h`, and `src/Makevars` with its per-directory build rules is
  gone.
* mPTP's flex/bison Newick scanners and parsers were replaced by a
  hand-written C++ lexer/parser that follows the same tokenisation rules.
* Results are unchanged: `abgd()`, `asap()`, `gmyc()`, `bgmyc()`, `mptp()`
  and `mptp_mcmc()` give bit-identical output and console messages to the
  previous C engines for the same inputs and seeds, verified on more than
  400 analyses (real and randomised data, all models and options, error
  paths). Quirks of the original programs that affect results were kept
  on purpose (see "Known issues" below).
* Errors raised inside the engines are now C++ exceptions converted to R
  errors after cleanup, instead of `longjmp`s out of C code (which leaked
  memory).

## Known issues (kept from the original programs)

These bugs exist in the original C code. They were reproduced exactly,
because fixing them would change results.

* `abgd(model = "TN93")`: a counter in the original TN93 distance code is
  never incremented, so every pairwise distance is `NaN` and the resulting
  partitions are meaningless. TN93 is also very slow (over 6 minutes for
  the 354-sequence `geophagus` example). Use `"K80"`, `"JC69"` or
  `"simple"` instead.
* `abgd()`: the recursive partitions can have gaps in their group numbers,
  because of how the original relabels groups when it splits one.
* `mptp()` / `mptp_mcmc()`: the original's check for duplicate tip labels
  never works (its hash-table comparison is wrong), so duplicated labels
  are accepted silently. When the outgroup names a duplicated label, the
  first matching tip is used.
* `asap()`: the slope calculation reads one element past the end of the
  sorted list of pairwise distances. The new code supplies a value of 0
  for that element, which matched the original in every test. A dataset
  whose smallest pairwise distance is exactly 0 could, in theory, rank a
  partition differently from the original.

## Behaviour differences from the C engines

Output differs only for inputs on which the original crashed, hung, read
uninitialised memory or refused to run:

* ABGD on a Phylip distance-matrix file: the original crashed R
  (`free(): double free`). It is now read correctly. `abgd()` always
  passes FASTA to the engine, so only direct calls with a matrix file were
  affected.
* ABGD on a MEGA distance-matrix file: the original left the last diagonal
  cell uninitialised (its value changed between runs). It is now 0; all
  other values are unchanged.
* ABGD with `prior_steps = 1` and truncated or overlong lines in
  Phylip/MEGA files no longer crash or overflow fixed-size buffers; they
  give a result or an R error.
* GMYC and bGMYC no longer stop with "tree too large" for trees with 4096
  tips or more. Tip labels are still truncated to 255 characters, as
  before.

# delimtools 0.4.3

## CRAN submission

## Bug fixes and CRAN compliance

* `src/abgd/abgdCore.c`, `src/abgd/main_abgd.c`: the `-Wformat-overflow` and
  `-Wstringop-overflow` warning names in the shared
  `#pragma GCC diagnostic ignored` block are GCC-only — Clang (including
  Apple clang, used by the macOS CI runner) doesn't recognize them and
  emits `-Wunknown-warning-option` for each, which `R CMD check --as-cran`
  then reports as a "significant warning" during installation, failing
  `R-CMD-check.yaml` on macOS. Those two are now only ignored under real
  GCC (`defined(__GNUC__) && !defined(__clang__)`); the rest of the block,
  which both compilers recognize, is unchanged.

# delimtools 0.4.2

## Bug fixes and CRAN compliance

* `abgd_tbl()`: fixed a crash (`object 'delim' not found`) when parsing
  ABGD's native (non-SPART) `webserver` results format — a
  `delim <- ... |> mutate(... nrow(delim) ...)` pipe referenced `delim`
  before it existed. Now uses `dplyr::row_number()`.

* `asap_tbl()`: the cleanup of ASAP's incidental working-directory output
  files (`*.res.cvs`, `*_distmat.txt`) called `tools::file_path_as_absolute()`
  before checking whether those files existed, which errors on a
  nonexistent path instead of letting the subsequent `file.exists()` guard
  handle it; it now builds the candidate paths without requiring them to
  exist first.
  
  * Removed a stray semicolon after the closing brace of the `Increase()`
  comparison function in `src/abgd/main_abgd.c`, which triggered a
  `-Wpedantic` warning ("ISO C does not allow extra ';' outside of a
  function").

* Fixed integer-overflow warnings (`-Woverflow`) in `src/mptp/hash.c`
  on platforms where `unsigned long` is 32 bits (e.g. 64-bit Windows).
  `hash_fnv()` now performs the FNV-1a computation with fixed-width
  `uint64_t` constants (`UINT64_C()`), so the offset basis and prime are
  no longer silently truncated.

* `hash_fnv()` now processes input bytes as `unsigned char`, avoiding
  sign extension for non-ASCII characters (e.g. accented sequence labels).
  Hash values for such labels differ from previous versions; this only
  affects the internal hash table and has no effect on results.

## Internal

* The modifications above were made to bundled third-party code (ABGD and
  mPTP). The original copyright and licence notices are preserved.

# delimtools 0.4.1

## New functions

* `ptp()` and `ptp_tbl()` added as aliases of `mptp()` / `mptp_tbl()`, with
  `method` defaulting to `"single"` (single-rate PTP) instead of `mptp()`'s
  own default of `"multi"` (multi-rate mPTP).

## Improvements

* `abgd_tbl()` and `asap_tbl()` now auto-detect and parse the SPART
  matricial text format, in addition to each tool's own native
  webserver/CLI output, wherever they read a results file (the `webserver`
  argument, and the file the CLI run itself produces). Detection and parsing
  are handled by new internal `.is_spart_file()` / `.read_spart()`
  (`R/spart.R`), following the grammar of
  <https://github.com/iTaxoTools/SpartParser>. A SPART file with more than
  one spartition yields one column per spartition, named `{delimname}_1`,
  `{delimname}_2`, etc.

* `gmyc()` and `bgmyc()` now accept a `treeio`-style `"treedata"` object
  (e.g. from `treeio::read.beast()`) directly, converting it to `phylo`
  internally before use.

* `mptp()` / `mptp_mcmc()` gained input validation consistent with
  `gmyc()`/`bgmyc()`: class, duplicate tip labels, a minimum of 3 taxa, and
  polytomy detection. A polytomous tree previously failed with the
  misleading `"mPTP: tree is neither rooted nor unrooted Newick."`; it now
  reports the actual problem and points to `ape::multi2di()`.

* `mptp()` / `mptp_mcmc()` now emit a `message()` when an unrooted input
  tree is rooted automatically (on the tip with the single longest terminal
  branch — not midpoint rooting) and no `outgroup` was supplied, matching a
  notice the older `mptp_tbl()` CLI path already gave.

## Bug fixes

* `abgd()`: fixed a segfault on any alignment containing a pair of
  sequences that share no non-gap site (reachable with the default
  `model = "simple"`) — the embedded C code's `fprintf()` / `fclose()`
  calls operated on a `NULL` file handle left over from the original CGI
  tool; replaced with a clear R-level `error()` naming the offending pair.

* `abgd()`: removed a `system("mv ...")` call in the embedded C code, left
  over from the original CGI tool and never reachable from R, but the kind
  of call CRAN reviewers flag by hand regardless of reachability.

* `asap()`: fixed sequence pairs with no overlapping site being silently
  reported as distance `0` (i.e. identical) for every distance model other
  than `"simple"` — `ape::dist.dna()` correctly returns `NaN` for these,
  which was then unconditionally coerced to `0`. Now raises a clear error
  naming the offending pairs, for every model.

* Internal `asap_exit_properly()` was a no-op under the R wrapper for all
  of ASAP's "should never happen" internal assertions (memory-allocation
  failures, invalid internal state), silently letting execution continue
  on bad state instead of stopping; it now always halts via R's `error()`.

* `mptp()` / `mptp_mcmc()`: fixed a NULL-pointer crash in the embedded mPTP
  C engine — the `stdout`/`stderr` macros were only lazily initialized as
  a side effect of one unrelated internal function, so any `fprintf()` to
  either stream that ran first (which happened on essentially every
  default run) segfaulted. Both macros now resolve through a function that
  always returns a valid stream.

* `get_dwc()` / `as_dwc()`: fixed three compounding bugs — the Darwin Core
  distribution files have no header row (the first term was silently
  dropped by `readr::read_csv()`), `type = "all"` requested a nonexistent
  `all_dwc_vertical.csv` (the real file is `dwc_vertical.csv`), and the
  `type` argument was mistakenly reused as a column-name selector instead
  of the actual term column.

* `get_dwc()`, `as_dwc()`, `dwc_terms()`: their examples read a live
  GitHub-hosted data source and previously failed CRAN's automated checks
  outright when that resource's format changed upstream. These examples
  are now wrapped in `\dontrun{}`, since they inherently depend on a
  remote resource outside our control.

* `DESCRIPTION`: added `Additional_repositories` pointing at the
  Bioconductor release repository. `ggtree` (Imports) and `treeio` (now
  declared in Suggests; it was already used, unguarded, in the vignette)
  are Bioconductor packages, and without this field they could be reported
  as unavailable on some CRAN check flavors.

* `.Rbuildignore`: `installs/` (renamed from `install/` some time ago) was
  never added under its new name, so it — along with untracked
  `benchmark/` and `issues/` directories — leaked into the built package
  as non-standard top-level content.

## Internal changes

* `.github/workflows/pkgdown.yaml`: the "Update home page" step was
  pointed at a different package's files (`vignettes/VCFArrow.md`, a
  `P_vaillantii.jpeg` image) left over from the template it was copied
  from; it now builds the home page from this package's own vignette
  (`vignettes/delimtools.Rmd`), knitted so its live code actually runs,
  with figures routed through `man/figures/` so pkgdown can serve them.
  The build step force-cleans `docs/` past a one-time pkgdown ownership
  check, and stages/restores `installs/install.md` around it.

* `vignettes/delimtools.Rmd` promoted from a pkgdown-only article
  (previously `vignettes/articles/`) to a real, `R CMD check`-built
  vignette.

* `install.Rmd` moved out of `docs/` (pkgdown's own build destination,
  which it fully owns and cleans on every build) into `installs/`, as
  `installs/install.Rmd`, alongside a rendered `installs/install.md`.

# delimtools 0.3.5

## Breaking changes

* Removed all remaining direct calls to `bGMYC::`/`splits::` from
  `bgmyc_tbl()`, `gmyc_tbl()`, and `delim_join()` — these now call
  delimtools' own native engines unconditionally.

## Bug fixes

* Fixed an alignment-verification bug: `ape::read.FASTA()` returns a
  list-form `DNAbin` (one vector per sequence) rather than a matrix, but
  `abgd()`/`asap()`'s shared input check tested `is.matrix()` directly,
  wrongly rejecting validly-aligned list-form input. Now coerces via
  `as.matrix()` and only rejects on genuine length mismatches.

* Fixed several `R CMD check` ERRORs/WARNINGs/NOTEs ahead of CRAN
  submission: stale `check_identifiers.Rd` regenerated; undocumented `tr`/
  `interval` arguments in `confidence_intervals()` documented explicitly
  instead of via a broken `@inheritParams splits::gmyc`; examples that
  called `bGMYC::`/`splits::` directly (an unstated-dependency WARNING,
  and neither package is on CRAN) reworked to use delimtools' own
  `gmyc()`/`bgmyc()`, including a hand-built legacy `singlebgmyc` example
  for `bgmyc_tbl()` that no longer needs `bGMYC` installed; stale Rd
  cross-references `[gmyc][splits::gmyc]` / `[spec.list][splits::spec.list]`
  repointed to delimtools' own functions.

* `R-CMD-check.yaml` (macOS): installs XQuartz, needed by `ggtree`'s
  `ggiraph`/`gdtools` dependency chain at package-load time.

* `R-CMD-check.yaml`: `ubuntu-latest (devel)` leg marked
  `continue-on-error` — its recurring `bit64`/install-stage failures are
  upstream RSPM/P3M binary-vs-R-devel-ABI mismatches, not a delimtools bug.

* `test-coverage.yaml`: fixed `fail_ci_if_error` logic, which previously
  hard-failed on every push regardless of whether a `CODECOV_TOKEN` secret
  was actually configured.

## Internal changes

* Compiled `.o` files no longer end up in the built source tarball
  (an executable `cleanup` script, run automatically by R, removes them).

* `LICENSE` added to `.Rbuildignore`.

* `.Rd` files regenerated for all functions touched by the `bGMYC`/
  `splits` removal; README refreshed for v0.3.x.

# delimtools 0.3.4

## Breaking changes

* Removed the `bGMYC` package dependency: species delimitation and the
  legacy `singlebgmyc`-object path in `bgmyc_tbl()` now run on delimtools'
  own native engine; the option to analyze legacy `bGMYC` output is
  retained.

## Internal changes

* `build-binaries.yaml`: added an XQuartz install step for macOS.

* README updated for v0.3.x.

# delimtools 0.3.3

## Breaking changes

* `abgd()`'s first argument renamed from `file` to `x`. Both `abgd()` and
  `asap()` now take only a path to an aligned FASTA file or an aligned
  `DNAbin` object — distance matrices are no longer accepted directly;
  distances are always computed internally from the sequences (fixes #28).

## Internal changes

* Added shared internal input validator `.read_aligned_dna()` (`R/asap.R`),
  used by both `abgd()` and `asap()`.

# delimtools 0.3.2

## Internal changes

* `src/Makevars`: subdirectory build rules reordered (most specific first,
  catch-all last) to prevent a silent-bug risk.

* `confidence_intervals()`: `splits::gmyc()` call replaced with
  `delimtools::gmyc()`.

* `match_ratio()`: namespace-qualified function calls.

* Old/unused dependencies removed from `DESCRIPTION`; `Imports`/`Suggests`
  updated.

* `build-binaries.yaml` added, to build platform binaries and generate
  GitHub releases.

# delimtools 0.3.0.9014

## Breaking changes

* `delim_join()` now returns the delimitations in order of input. #118d137
* `delim_consensus()` now returns NA when there are ties between two first consensus outputs. #ddc3e74
* `match_ratio()` now returns a dataframe sorted by match_ratio values by default. #8eeac15
* `delim_consensus` now inputs NA values when there are ties.

## Internal

* updated .Rd files for `abgd`, `abgd_tbl()`, `asap()`, `asap_tbl()`

# delimtools 0.3.0.9013

## Breaking changes

* `mptp_assignments()` removed. Use `mptp_tbl()` directly — it accepts an
  `"mptp_ml"` / `"mptp_mcmc"` object and returns the same information as a
  properly named tibble.

# delimtools 0.3.0.9012

## Breaking changes

* `asap()`: French parameter names renamed to English equivalents —
  `seuil_pvalue` → `pvalue_threshold`, `pond_pente` → `slope_weight`,
  `pond_score` → `score_weight`.

# delimtools 0.3.0.9011

## Breaking changes

* `run_bgmyc()` renamed to `bgmyc()`.
* `run_mptp_ml()` renamed to `mptp()`.
* `run_mptp_mcmc()` renamed to `mptp_mcmc()`.

## Internal

* All Portuguese text in `asap.R` (comments, roxygen documentation, and
  user-facing messages) translated to English.

# delimtools 0.3.0.9010

## Performance

* `run_bgmyc()` is now ~3.8× faster (136-tip tree, 11 000 steps: 3.94 s → 1.03 s).
  The `C_bgmyc_mcmc` Gibbs loop now caches `log(n_spe[i])` and
  `log(jc[c] * (jc[c] - 1))` per threshold and replaces `pow(x, p)` with
  `exp(p * log_x)` for the two-pass log-likelihood.  The cache is rebuilt only
  when a threshold (`t`) proposal is accepted (~11 % of steps); the remaining
  `py` / `pc` updates reuse the cached values without any `pow()` call.

# delimtools 0.3.0.9009

## Breaking changes

* `"bgmyc_fit"` objects (returned by `run_bgmyc()`) now store `$assignments`
  as a data frame with columns `labels` and `bgmyc` — the same shape as
  `"mptp_ml"` / `"mptp_mcmc"` objects — instead of a raw integer matrix.
  The raw per-sample cluster indices have been replaced by `$probmat`, the
  posterior co-occurrence probability matrix (`n_tips × n_tips`).

* `run_bgmyc()` gains a `ppcutoff` argument (default `0.05`) that controls
  the threshold used to compute the point-estimate `$assignments`.

* `bgmyc_tbl()` for `"bgmyc_fit"` objects now reads `$probmat` directly,
  enabling recomputation of the partition at any cutoff without re-running the
  MCMC.

# delimtools 0.3.0.9008

## New functions

* `run_bgmyc()` — runs a Bayesian implementation of the General Mixed
  Yule-Coalescent (bGMYC) species delimitation model via the embedded C GMYC
  engine. Accepts an ultrametric `ape` `phylo` object. MCMC likelihood
  evaluations are performed in C (`C_gmyc_loglik`) and cluster assignments are
  extracted in C (`C_gmyc_clusters`), eliminating the dependency on the
  external `bGMYC` package. Supports configurable MCMC steps, burn-in,
  thinning, prior bounds, and proposal scales. Returns a classed `"bgmyc_fit"`
  list with MCMC samples, per-tip cluster assignments, and acceptance rates.
  Implements a `summary` S3 method.

## Improvements

* `bgmyc_tbl()` now accepts a `"bgmyc_fit"` object (returned by `run_bgmyc()`)
  as its first argument, requiring no external package. The co-occurrence
  probability matrix is built from the precomputed `$assignments` matrix and a
  point-estimate partition is derived via union-find at the given `ppcutoff`.
  The legacy `"singlebgmyc"` path (requires `bGMYC`) is unchanged.

# delimtools 0.3.0.9007

## Breaking changes

* `print.mptp_ml` and `print.mptp_mcmc` have been replaced by `summary.mptp_ml`
  and `summary.mptp_mcmc`. Use `summary(result)` to display the formatted
  overview; bare evaluation of an `mptp_ml` / `mptp_mcmc` object now falls
  through to the default list printer.

# delimtools 0.3.0.9006

## Bug fixes

* `run_mptp_mcmc()` now returns meaningful labels in `support$node_label`.
  Previously the column was always empty because most Newick files do not
  label inner nodes, causing `node->label` to be `NULL` in the C parser.
  Inner nodes without a Newick label now receive a sequential postorder label
  (`"Inner_1"`, `"Inner_2"`, …); nodes that do carry a label in the file
  (e.g. bootstrap values) are unaffected.

# delimtools 0.3.0.9005

## Breaking changes

* `$assignments` inside `"mptp_ml"` / `"mptp_mcmc"` objects now uses column
  names `labels` and `mptp` (multi-rate) or `ptp` (single-rate), matching the
  `mptp_tbl()` output format. The previous names `taxon` and `species` are gone.

## Internal changes

* `mptp_species()` has been removed. The function was a thin wrapper around
  `$assignments` and is no longer necessary now that column names are
  standardised.

# delimtools 0.3.0.9004

## Improvements

* `mptp_tbl()` now accepts an `"mptp_ml"` or `"mptp_mcmc"` object (returned by
  `run_mptp_ml()` / `run_mptp_mcmc()`) as its first argument, bypassing the CLI
  path entirely. The assignments are extracted and returned as the standard tibble
  with columns `labels` and the species integer index. All other arguments are
  ignored when an object is supplied.

## Internal changes

* The `$species` named list has been removed from `"mptp_ml"` and `"mptp_mcmc"`
  objects. It was redundant with `$assignments` and duplicated data in memory.
  `mptp_species()` now computes the list on demand from `$assignments`.

# delimtools 0.3.0.9003

## Bug fixes

* `run_mptp_ml()` and `run_mptp_mcmc()` now correctly report singleton species
  (taxa that form a one-taxon coalescent group). Previously, any tip that was
  itself a coalescent root (i.e. a direct child of a speciation node in the
  backtrack tree) was silently assigned `species = 0` and excluded from the
  result, causing the returned cluster count to be lower than the equivalent
  `mptp_tbl()` run. Fixed in `build_assignments_ml()` by checking
  `node->event == EVENT_COALESCENT && !in_coal` at the tip branch before
  inheriting the parent's species index.

* `run_mptp_ml()` and `run_mptp_mcmc()` now return `n_species = 1` when the
  likelihood ratio test fails (null model preferred). Previously `dp_get_stats()`
  always returned the DP-table species count regardless of the LRT outcome,
  producing a mismatch with the assignments (which correctly placed all taxa in
  one group because no backtrack was performed).

# delimtools 0.3.0.9002

## Improvements

* `abgd_tbl()` now accepts an `"abgd"` object (returned by `abgd()`) as its
  first argument, bypassing the CLI path entirely. `best_partition()` is called
  internally and the result is returned as the standard tibble. A `type`
  argument (`"recursive"` / `"initial"`, default `"recursive"`) selects which
  ABGD pass to use. `haps` filtering is respected.

* `asap_tbl()` now accepts an `"asap"` object (returned by `asap()`) as its
  first argument, bypassing the CLI path entirely. `best_partition()` is called
  internally and the result is returned as the standard tibble. A `rank`
  argument (default `NULL`, i.e. rank 1) selects which ranked partition to
  return. `haps` filtering is respected.

# delimtools 0.3.0.9001

## Breaking changes

* License changed from GPL-3 to AGPL-3, required by the embedded mPTP C engine
  (AGPL-3, Flouri, Lutteropp & Kapli). Tomas Flouri, Sarah Lutteropp, and
  Paschalia Kapli added as contributors in `DESCRIPTION`.

## New functions

* `run_mptp_ml()` — runs the multi-rate Poisson Tree Processes (mPTP) species
  delimitation algorithm (ML mode) via the embedded C engine. Accepts a Newick
  file path or an `ape` `phylo` object; supports rooted and unrooted trees, single
  and multi coalescent rate models, and optional outgroup rooting/cropping.
  Returns a classed `"mptp_ml"` list with species assignments, log-likelihoods,
  LRT result, and edge counts. Implements a `print` S3 method.

* `run_mptp_mcmc()` — runs the mPTP MCMC engine to compute posterior support for
  each inner node as a coalescent root. Accepts the same inputs as
  `run_mptp_ml()`; supports multiple independent runs, configurable steps,
  burn-in, and sampling frequency. Returns a classed `c("mptp_mcmc", "mptp_ml")`
  list with all ML fields plus per-node support values and MCMC metadata.
  Implements a `print` S3 method.

* `mptp_assignments()` — extracts the taxon-to-species assignment data frame from
  an `"mptp_ml"` or `"mptp_mcmc"` result.

* `mptp_species()` — extracts the species-to-taxon named list from an `"mptp_ml"`
  or `"mptp_mcmc"` result.

* `mptp_support()` — extracts the per-node posterior support data frame from an
  `"mptp_mcmc"` result.

## Internal changes

* Embedded mPTP C engine (v1.2.3, 2023-09-19 snapshot) under `src/mptp/`.
  Includes DP, MCMC, likelihood, tree-parsing (rooted and unrooted Newick via
  Flex/Bison), and utility modules. No external library dependencies beyond
  `-lm`.

* `src/Makevars` refactored to per-directory pattern rules. `abgd/%.o` and
  `asap/%.o` receive `-include asap/r_compat.h`; `mptp/%.o` receives
  `-DHAVE_CONFIG_H -DR_PACKAGE -DYY_FATAL_ERROR(...)`. This replaces the
  previous global `-include asap/r_compat.h` in `PKG_CPPFLAGS`, which would
  cause null-pointer crashes when applied to mptp's `fprintf(stdout/stderr, ...)`
  calls before `r_compat_null_stream` is initialised.

* `src/delimtools_init.c` updated with `rmptp_ml` (9 args) and `rmptp_mcmc`
  (17 args) call-method entries.

# delimtools 0.3.0.9000

## Breaking changes

* License changed from MIT to GPL-3, required by the embedded GMYC C engine (GPL-3).

## New functions

* `abgd()` — runs the Automatic Barcode Gap Discovery algorithm entirely within R
  via the embedded C engine (`abgdCore.c`). Accepts a FASTA file path or a
  `DNAbin` object. Supports K80, JC69, TN93, and simple (p-distance) models.
  Returns a classed `"abgd"` list with `initial` and `recursive` partition
  data frames.

* `asap()` — runs the Assemble Species by Automatic Partitions algorithm via the
  embedded C engine (`asap_core.c`). Accepts a `DNAbin` object, a `dist` matrix,
  or a numeric distance matrix. Returns a classed `"asap"` list with partitions
  ranked by ASAP score, the best partition, and the distance matrix used.
  Implements `print` and `summary` S3 methods.

* `gmyc()` — runs the General Mixed Yule Coalescent model via the embedded C
  log-likelihood engine (`gmyc_core.c`) driven by R's `optim()`. Accepts an
  ultrametric `phylo` tree. Returns a splits-compatible `"gmyc"` object.
  Implements `print` and `summary` S3 methods.

* `spec.list()` — S3 generic that extracts species lists from delimitation
  results. `spec.list.gmyc()` method is compatible with the `splits` package
  output.

* `best_partition()` — S3 generic for selecting the best partition from a
  delimitation result. `best_partition.abgd()` applies the plateau criterion
  (Puillandre et al. 2012); `best_partition.asap()` returns the partition at a
  given rank (default: rank 1).

## Internal changes

* Embedded C engines for ABGD, ASAP, and GMYC under `src/abgd/`, `src/asap/`,
  and `src/gmyc/` respectively. No external binary dependencies.

* `src/asap/r_compat.h` and `src/asap/r_compat.c` redirect ASAP's `printf`,
  `exit`, `rand`, `stderr`, and `stdout` to R-safe equivalents; applied globally
  via `-include asap/r_compat.h` in `PKG_CPPFLAGS`.

* ASAP RNG functions (`unirandom`, `exponentialdev`, `poissondev`) now defined
  in `src/asap/asap_wrapper.c` using R's `unif_rand()` for reproducibility with
  `set.seed()`.

* `src/delimtools_init.c` consolidates `R_registerRoutines` for all three engines
  into a single `R_init_delimtools()`.

* Fixed a pre-existing syntax error (missing comma) in the `delim_tbl()` example.

# delimtools 0.2.2

* Fixed an issue caused by an update in `dplyr::if_else` conditions;

* Added `try` in examples to avoid any CRAN checking errors;

# delimtools 0.2.1

* `Get started` vignette added;

* Fixed `hap_unite` unnesting NA values (#15);

* `get_delim_cols` now returns a data frame in the same order of the phylogenetic tree plot (#16);

* Fixed `abgd_tbl` not returning a subset of the original file when using `haps` and `webserver` options (#17);

* Fixed `asap_tbl` not returning a subset of the original file when using `haps` and `webserver` options (#18);

* Fixed `get_delim_cols` incompatibility with ggplot2 v.4.0.0 (#20)

# delimtools 0.2.0

* Initial CRAN submission.

# delimtools 0.1.0

* Initial release.
