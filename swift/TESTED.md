# What was tested

Last run: 2026-12-23 (the versions below are those of the runs of 2026-12-19; the engine is 2.3.0 now), on one machine: Ubuntu 26.04 under WSL2, x86-64. **Nothing here was run on an Apple platform**: no macOS, iOS, Xcode.

| | Version |
|---|---|
| Engine | bartMachine 2.2.0, from the working tree of that day |
| Swift | 6.1.3 (`swift-6.1.3-RELEASE`, x86_64-pc-linux-gnu); the package says tools version 5.9 and compiles in the Swift 5 language mode |
| Tests | XCTest of that toolchain |

## Many ordinal models, 2026-12-23

`scripts/dev/run test-lang swift` (a copy of the tree of branch `ordinal-parity`, Swift 6.1.3): **ok**, 73 tests, and the program of
`skills/bartmachine/references/recipes_swift.md` ran to its end. New: `Tests/BartMachineTests/OrdinalTests.swift` compares cross-validation, the grid and the three searches, the covariate test,
partial dependence, importance, interactions and both variable selections of an ordinal response with `bindings/reference/ordinal` (what R gives): without additions, with a linear covariate
and random intercepts, and with the cloglog link; every number with `==`. Also refusals.

## Run, and passed

**The checks of fitted models (2026-12-30).** `scripts/dev/run test-lang swift` on branch `diagnostics-typed`: **ok**, 102 tests, 0 failures, and the program of
`skills/bartmachine/references/recipes_swift.md` ran to its end. New: `ModelChecksTests.swift` compares the seven checks with `bindings/reference/diagnostics` (what R gives), every number
with `==`, and R's texts and refusals: calibration and log predictive density of 19 models at the folds and at new data, posterior predictive checks with R's statistics and with the user's own
functions, survival, causal, error-region and extrapolation checks. Also loaded models (new data work, the rest is refused), calls stopped by the progress function and by the stop flag, one thread against two, and that
the figures are drawn (a calibration figure was also looked at). The package sorts the labels of unordered classes, so these tests call the levels `Low`, `Mid` and `high`, which sort in the
order of R's factor. The guide's blocks ran, and its outputs are what they printed. The vignette was not run.

**The trees drawn to files (2026-12-23).** `RunOptions.printTreeIllustrations`, `scripts/dev/run test-lang swift` (all tests passed): `PlotsTests` checks the names of the files in the working directory and that the header of each has the width and height of R's file (`bindings/reference/illustrations`), R's message with verbose, that
the model has the same bytes with it on and off and that nothing is written by default, a heteroskedastic, an ordinal and a cross-validated model, and the refusals (three or more classes, models built
on the fits, arrays of models). The places and labels of the nodes are compared with R's in `cpp_tests/test_illustrations.py`, once for all languages.

**Models of the logarithm of the response (2026-12-23).** `scripts/dev/run test-lang swift` on branch `log-response`: **70 tests, 0 failures**. New in `ExtendedTests`: the files (kind 36),
numbers and texts of `of_log` and `of_log_mixed` of `bindings/reference/extended` with `==`, `of_log_cv.txt` (`kFoldCv` and `bartMachineExtendedCV`), and what is refused.

**R's names (2026-12-23).** After the functions and arguments took R's names, against the engine and the C interface of the working tree of that day
(branch `lang-parity`), `scripts/dev/run test-lang swift`: `swift test`, with the engine compiled by the package (one thread): **69 tests, 0 failures**.
New: `pdPlot` with its figure, `bartPredictForTestData` of a regression, two classes and three (errors equal to those of R's summary of the training rows),
`plotConvergenceDiagnostics` with its argument `plots`, also of a loaded model, `bartMachineGetSdPosterior` against `sd_draws`, the plot of
`checkAssumptionHomoskedasticity` with the residuals that were tested, in-sample and out-of-fold. The 16 blocks of
`skills/bartmachine/references/recipes_swift.md` ran. The code of the guide typechecks, but the guide and the vignette were not run again, and docc was not run.
The paragraphs below name the functions as they were called on their days.

**The parity round, second part (2026-12-22).** Against the engine and the C interface of the working tree of that day (branch `lang-parity`),
`scripts/dev/test_lang.sh swift`: `swift test`, with the engine compiled by the package (one thread): all tests passed. New since the first part: `ExtendedTests`, every number of `bindings/reference/extended`
with `==` and its files byte for byte (linear part, random intercepts, censored, interval, ordinal with both links, heteroskedastic, causal forests with
estimated and given scores), and `ChecksTests`, `bindings/reference/checks`: the three checks of the assumptions (1 and 3 threads, in-sample and out-of-fold
residuals), the numbers of `summary()`, `glance`, `tidy`, `augment` of a causal model, and the messages of the extended models; with `==`, but the
statistics and p-values of R's own `shapiro.test()` and `t.test()` (1e-9). The recipes of `skills/bartmachine/references/recipes_swift.md` ran. The guide and the
vignette were not run again.

**The parity round (2026-12-22).** With the engine and the C interface of the working tree of that day (branch `lang-parity`),
`scripts/dev/run test-lang swift`: `swift test`, with the engine compiled by the package (one thread): **55 tests, 0 failures**. New, `StudiesTests`: every number of
`bindings/reference/studies` with `==` (`scaled_weights` to 1e-10) and every text of its `messages.txt`: `k_fold_cv()`, `bartMachineCV()` with a grid and
the three searches, `var_selection_by_permute_cv()`, the counts and shares of trees, the split probabilities and concentrations, the multiclass
cross-validation and convergence diagnostics; verbose on and off; refusals; stopping a `fitCv` through the progress function. The 14 blocks of
`skills/bartmachine/references/recipes_swift.md` ran. The guide's 23 blocks ran with the
machine's library (one more: `fitCv`), and its outputs are what they printed. `docc convert --warnings-as-errors` found no problem in what is new; it named
two stale links to `permutationTest`, a parameter without documentation (all three corrected, docc not run again since) and a link in the summary of the
vignette, which is left. The vignette was not run again.

**The wiring round (2026-12-22).** With an engine vendored from HEAD (a170e8b) and built with CMake: `swift test`: **50 tests, 0 failures**. New,
`NodesTests` and `ConvergenceTests`: the reference models of `bindings/reference/{regression,classification}` fitted as R fits them (with
`keep_leaf_y_avg`) give every number of `nodes/<kind>.txt` with `==` (OLS residuals, the model matrix, projection weights at the first 9 rows, the
same-leaf counts and samples 1 and 2, which agree with the leaves, the node tables of samples 1 and 40, the loaded model's, and for regression
`cov_importance_test(stop_alpha = 0.2)` with 1 and 3 threads); `nodes/linearity.txt` (the linearity test, whose null draws are sign flips, that stops
after 7 draws, 1 and 4 threads); and `convergence_{fit,rows,uneven,loaded}` values and printed text, line for line. The wrapper and multiclass summaries are compared with
`summary_*_{fit,loaded}.txt`. The guide's 22 blocks ran (one more: the convergence diagnostics) and `--check` passed. The vignette was not changed: it
is generated from `bindings/vignette/vignette.src.md` now; its blocks for R's 891, 972 and 1086 are left for that source.

**The API round (2026-12-19).** After the renames to R's 2.1.0 names (conf_level, num_draws_per_row, num_replicates, tree_counts, holdout_share,
prob_rule) and with an engine built from the tree of that day (the C struct field `conf_level`): `swift test`: **47 tests, 0 failures**; `docc convert
--warnings-as-errors` of the catalog with the module's symbol graph: no warnings (two stale links fixed); the reference tests among them; the guide's
21 blocks ran and `--check` passed; the vignette's `--check` passed with `BARTMACHINE_THREADS=4` (46 blocks compared with R's, every number equal).

**The version round (2026-12-19).** The package is now version 2.3.0, the engine's major.minor (`scripts/sync_version.py --check` agrees). With an
engine built from the tree of that day, `swift test` passed again (**47 tests, 0 failures**); the guide's 21 blocks ran and `--check` passed; the vignette's
`--check` passed with `BARTMACHINE_THREADS=4` (46 blocks compared with R's, every number equal, the 4 summaries R's text).

**The summary round (2026-12-19).** With an engine built from the tree of that day (`bart_summary`, `bart_num_rows`; a fit keeps its in-sample fit),
`swift test` passed: **47 tests, 0 failures**. `ReferenceTests.testTheSummaryIsRs` fits both reference models with 1 thread and compares the whole
text of `summary()` with `bindings/reference/*/summary_fit.txt` (R's `print()` of the same fit), for classification with the labels "1" and "0" and
also `summary_fit_prob_rule_0.7.txt` at probability 0.7; then `model.bart` loaded, against `summary_loaded.txt`; the build time (`built in [0-9.]+
(secs|mins)`) masked on both sides. Both with the labels given and with the defaults; `numRows` checked (the rows, 0 when loaded); the one-line form
unchanged. The guide's 21 blocks ran again and `--check` passed.

- **With the machine's library** (`libbart.so` built with g++ 15.2.0, CMake and OpenMP from the working tree of 2026-12-18 after the model-file
  merge, the multiclass models and the change of the defaults, with the regenerated reference files; `swift test -Xlinker -L<its directory>`
  with `LD_LIBRARY_PATH` set to it): **39 tests, 0 failures**. The build has no warnings.
  - `WrapperTests` (5 test functions): the five models of `bindings/reference/wrappers` fitted with 1 and with 4 threads, with a progress
    function: the bytes of `<kind>.bart`, the results of fitting; each file loaded with `Bart.load(contentsOf:)` and every number of
    `<kind>_predictions.txt` compared with `==` (`inf` read as infinity), with 1 and 4 threads; summary, columns, features, roles; refusals (a
    function of another kind, a missing column, a missing value without `useMissingData`, bad options, event codes as R checks them, a file of
    another kind, a cut file, a progress function that stops a fit); every option of `WrapperOptions` changes the model (also added weights and
    interaction groups that name the added `treatment` column); the hurdle model's draws with a seed the same with 1 and 4 threads; the
    version-1 files: `serialized(version: 1)` gives `model_v1.bart`, which loads and predicts the reference's numbers.
  - `MulticlassTests` (4): the three models of `bindings/reference/multiclass` fitted with 1 and 4 threads (the bytes, and the results of
    fitting and `MulticlassModel.errors` equal to the file), loaded (probabilities, their draws and credible intervals equal to the file with 1
    and 4 threads, labels, class order, reference class, covariances of the probit), `Bart.fit` of three classes giving the probit_independent
    file, refusals.
- **With the engine compiled by the package** (its sources copied to `Sources/CBartEngine`; clang of the Swift toolchain, debug build, no
  OpenMP): run before the models built on the fits were added, **28 tests, 0 failures**; not run again since.
  - `ReferenceTests` (2 test functions, 8 comparisons): both reference models of `bindings/reference` fitted with 1 and with 4 threads;
    predictions, credible and prediction intervals, the posterior draws of the first row, sigma^2 and the split counts compared with `==`; the
    model's bytes equal to `model.bart`; `model.bart` loaded and compared the same way.
  - `BartModelTests` (22): every option changes the model, interaction constraints, cross-validation, the permutation test, variable
    selection, partial dependence against predictions computed by hand, columns matched by name, missing and unseen levels, class labels,
    levels sorted by bytes, wrong arguments, damaged files, progress functions (also one that calls the engine), a `StopFlag` raised from
    another thread, **cancelling the task of `fitAsync`**, a model used by eight tasks at once, and that models are freed (about 5 GB of them,
    with the process staying under 3 GB).
  - `PlotsTests` (5): every plot as PNG (signature and size), pixels and JSON; the record of the sampler; tree shapes; the Shapiro-Wilk test
    against the value of R's `shapiro.test()`.
- `python3 Scripts/run_guide.py --check` (with the machine's library, after the change of the defaults): the 21 code blocks of the guide ran, and the outputs in the guide are
  what they printed.
- `docc convert` was not run again after the models built on the fits were added. Earlier: `docc convert Sources/BartMachine/BartMachine.docc --additional-symbol-graph-dir <symbol graph of the module> --warnings-as-errors`: no
  warnings; every symbol link of the catalog and of the comments resolves. The HTML site was not made: docc could not copy its template in the
  sandbox of this machine, so it ran with an empty one.
- `swift package dump-package`: valid, which the Swift Package Index requires.

## The vignette

**The summary round (2026-12-19, the latest).** R's summaries in the vignette (R's blocks 599, 1562, 2544 and 2609) are now printed by
`summary(classLabels:probRule:)` instead of the vignette's own regression and classification helpers of `Report`, which were deleted. The four models
whose summary is shown leave the number of chains at 0 (one per thread, four), as R's default, run with 4 threads (`BARTMACHINE_THREADS=4`; with
others the summaries name other cores and chains), so that the line "built in ... on 4 cores, 50 trees, ..." is R's (with chains set, R and the engine
add "4 chains,"); every result is bit-identical to that with four chains set. `run_vignette.py` now compares a block that prints a summary with R's
text exactly, from its first line, besides the numbers, and masks the build time in every comparison and in `--check`. Regenerated, then `--check`
passed: **46 blocks compared with R's, every number equal, the 4 summaries equal to R's text**. The vignette build now rebuilds the DocC archive
(`.build/documentation/BartMachine.doccarchive`: the symbol graph of the module by `swift build -emit-symbol-graph`, then `docc convert` of the
catalog) after writing the article, except on CI; run here (with `DOCC_HTML_DIR` set to a copy of docc's template, which docc cannot copy in this
sandbox), it made the archive, whose vignette page has the new summaries.

**The final round for v2.3.0 (2026-12-18).** Against the final `bindings/vignette/r_outputs.txt` (97 blocks, from the finished
`.Rnw`, lines 505-3621), with the engine of the current tree. The markers of R's blocks were moved to the new line numbers; the saved-model
example is compared now (R's 2319, the four predictions of the reloaded model, and 2396, the size of the model file and that the loaded model
predicts the same); the prose quotes the new numbers (the classification section's 50 trees, 33.0% and 11.9%, the hurdle model's 0.741 and 0.183).
`python3 Scripts/run_vignette.py` regenerated it and `--check` then passed: all 66 code blocks ran, the outputs are the
program's, and **46 blocks are compared with R's, every number equal** (none left). R's blocks not compared, and why: setup and plots without
numbers; `rmse_by_num_trees` with R's 5,000 trees (a figure only), `linearity_test`, `var_selection_by_permute_cv` and the sparse prior's
`split_probs` (not in the package); the variable importance counted by trees (R counts the model's own trees, which the C interface does not
give); the sampler additions of 2.3.0 (linear part and random intercepts, censored, ordinal, heteroskedastic, Bayesian causal forests, and the
causal wrapper's `method = "bcf"`), which the package does not wrap yet; R's `bart_machine_export`; the multiclass examples on `iris`, which is
not among the vignette's data; the interoperability demo (block 3373: R saves a model and predicts four rows of `x_new.csv`; not mirrored); and
the sections on the R packages bartMan and bartXViz.

**Earlier rounds.** **The round of the 2.3.0 defaults (2026-12-18).** The DocC article `Vignette.md` was run again by `python3 Scripts/run_vignette.py` with the engine of the tree of that time
(the 2.3.0 defaults, multiclass, the models built on the fits), against `bindings/vignette/r_outputs.txt` of R with the same defaults (177
blocks). Added: the section "Models Built on the Fits" (causal effects, the estimates as a table, survival on `lung` with curves, median, RMST to
365 and the hazard ratio, competing risks, recurrent events, the hurdle model, and prior weights, constraints naming the added columns and missing
values), one sentence for each of R's sampler additions that the package lacks, and one for R's multiclass example (`iris` is not among the
vignette's data). Changed with R's vignette: the informed-prior fits fix the weights (`sparse` off), the classification grid is `k = 2` with 50 and
200 trees, the example of `prob_rule_class = 0.7` is a default model; the markers of R's blocks follow the new line numbers of the `.Rnw`; the prose
quotes the new numbers.

- **Ran:** all 64 code blocks; `--check` then ran them again: the outputs in the vignette are the program's.
- **Equal to R:** 43 blocks are marked with a block of R's vignette (33 before, and 11 in the new section, less the saved-model example, whose
  model R now builds on the data of its section on Bayesian causal forests, which is left out). Every number they print is R's, to R's printed
  digits, **when `r_outputs.txt` is read without its 88 empty repeated headers** (lines 706 to 794 of the file, `##### line N (0.1 s)` with nothing
  after them, which in the shared comparison replace 23 of the blocks before them by empty ones): checked with a copy of the comparison that keeps
  the first block of each line. The runner's own comparison therefore exits with an error for those 23 blocks ("is not among R's numbers ...", with
  an empty list) until the file is regenerated without them.
- `docs/theory.md`: its text after the script's header is `bindings/vignette/theory.md` byte for byte (the `--check` compares it).

**Earlier runs.** The DocC article `Vignette.md` is the counterpart of R's vignette, run by `python3 Scripts/run_vignette.py` on 2026-12-18 with the engine built from the working tree at 02:16 that day
(`libbart.so` through `BARTMACHINE_LIBRARY`; later changes of `bindings/cpp/bart.cpp` by other sessions are not in it), on one thread (the shared
compute slot gave one):

- **Ran:** all 53 code blocks, in 6 minutes 19 seconds (debug build of the program, the machine's optimized engine) on one thread; the figures in the catalog's `Resources/` are theirs.
- **Equal to R:** `--compare` compared the 33 blocks marked with a line of R's vignette with the complete `bindings/vignette/r_outputs.txt`
  (76 blocks): every number they print is R's, to R's printed digits. Compared by eye, not by the script (they print names, not numbers): the
  three variable selections (R's lines 1627, 1636, 1642), the nine new predictors with missing data, the class labels `Yes No`, and the equal
  predictions with 4 and 1 threads.
- **Not R's numbers, and the text says why:** the RMSE by number of trees (R's vignette goes to 5,000 trees with 200 replicates, about an hour on
  ten cores; here R's defaults: up to 200 trees, 4 replicates; a figure only), and the inclusion proportions counted by trees (R's first model is
  the model itself, whose counts by trees the C interface does not give; the other four models are R's).
- **Left out, as the package lacks them:** `linearity_test` (no linear model), the diagnostics of `bart_machine_convergence_diagnostics` beyond
  those of sigma^2, `var_selection_by_permute_cv`, `bartMachineArr`, the posterior split probabilities of the sparse prior, R's estimate of
  sigma^2 by least squares and its t-test of zero-mean residuals.
- **No stored outputs:** every block runs at every build; none takes more than about two minutes on one thread (the four permutation tests of
  the automobile model about one minute each).
- `--check` was not run; the outputs were written by the run above. `docc convert` of the catalog with `--warnings-as-errors` (and the symbol graph of an earlier build): no warnings, and the article's 21 images resolve. `docs/theory.md` is the copy of `bindings/vignette/theory.md` that the script writes.
- **Added for the vignette:** `Grid.concat`, `Matrix(rows:)` and the public initializers of `VariableImportance` and `Interactions` (R's default grid has pairs of nu and q that no product of values gives, and the models of such points are shared, so they must be in one grid; and results of new models combined with those of the model itself, as R does). Their tests: `swift test --filter 'testConcatenatedGrids|testCrossValidation'` with the machine's library: 2 passed. The whole test suite ran again later (above).

## Not run

- **Apple platforms.** `BartImage.cgImage` is inside `#if canImport(CoreGraphics)` and was never compiled. The engine was never compiled by
  Apple's clang, nor for iOS. The `platforms` in `Package.swift` (macOS 12, iOS 15) are what the code should need, not what was tried.
- **Windows.**
- **A release build of the engine by the package** (`swift build -c release`): only the debug build, which is slow (the tests took 189 seconds
  against 27 with the optimized library).
- **Swift 5.9 to 6.0**: only 6.1.3. The **Swift 6 language mode** (strict concurrency checking as errors) was not tried either.
- The SHA-256 of the reference files is not compared in Swift (Foundation on Linux has no SHA-256 without another package); the bytes of the
  model are compared with `model.bart` itself, which is stronger.
- The package used as a dependency from a git URL, and the Swift Package Index: the package has no repository of its own yet.
- "Using a model after it is closed" has no test because it cannot happen: a model is freed when its last reference goes away.
- The tests used one thread except where they compare 1 and 4 threads, because the machine was shared.
