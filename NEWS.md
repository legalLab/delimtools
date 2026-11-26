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
