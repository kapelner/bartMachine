# What was tested

Last run: 2026-12-19, on one machine: Ubuntu 26.04 under WSL2, x86-64. Nothing here was run on macOS, Windows or ARM.

| | Version |
|---|---|
| Engine | bartMachine 2.2.0, built from the working tree of that day with g++ 15.2.0 and CMake (`python3 bindings/vendor.py --check`), with OpenMP |
| Java | OpenJDK 25.0.5 (Ubuntu), compiled with `--release 22` |
| Build | Apache Maven 3.9.12, JUnit Jupiter 5.14.5 |

## Run, and passed

**Every kind of model in the background (2026-12-31).** Only the background tests (`BackgroundTest,BackgroundKindsTest`), from a copy of the package on branch `background-models-java-csharp`: 14 tests, 0 failures (JDK 25, two threads). The whole
suite was not run. New: `BackgroundKindsTest.java`. Models of three classes (four methods), survival, competing risks, recurrent events, hurdle, counts, causal effects and Bayesian causal forests have the bytes and
`fit_results()` of the fit that waits, with one and two chains, and stopped ones those of a shorter run; the three messages of a stop that is too early; the progress of several forests; the convergence so far;
cross-validations of every kind, also stopped; builds that nothing refers to, freed by the garbage collector while they run.

**The checks of fitted models (2026-12-30).** `scripts/dev/run test-lang java` on branch `diagnostics-typed`: **ok**, 187 tests, 0 failures, and the program of
`skills/bartmachine/references/recipes_java.md` ran to its end. New: `ModelChecksTest.java` compares the seven checks with `bindings/reference/diagnostics` (what R gives), every number
with `==`, and R's texts and refusals: calibration and log predictive density of 19 models at the folds and at new data, posterior predictive checks with R's statistics and with the user's own
functions, survival, causal, error-region and extrapolation checks. Also loaded models (new data work, the rest is refused), calls stopped by the progress function and by an interrupted thread, one thread against two, and that
the figures are drawn (a calibration figure was also looked at). The package sorts the labels of unordered classes, so these tests call the levels `Low`, `Mid` and `high`, which sort in the
order of R's factor. The tests also passed with the classes in reverse alphabetical order (`-Dsurefire.runOrder=reversealphabetical`). The guide's blocks ran, and its outputs are what they printed. The vignette was not run.

**Many ordinal models (2026-12-24).** `scripts/dev/run test-lang java` (a copy of the tree of branch `integration-230`, JDK 25, Maven 3.9.12): **ok**, 152 tests, 0 failures, and the program of `skills/bartmachine/references/recipes_java.md` ran to its end. `OrdinalTest.java` compares cross-validation, the grid and the
three searches, the covariate test, partial dependence, importance, interactions and both variable selections of an ordinal response with `bindings/reference/ordinal` (what R gives): without
additions, with a linear covariate and random intercepts, and with the cloglog link; every number with `==`. Also refusals. The same run covers the trees drawn to files of a model of log(y) and of the
models that the cross-validations of an ordinal response and of log(y) build: once each, with the sizes of R's files (`small_log` of `bindings/reference/illustrations`).

**The trees drawn to files (2026-12-23).** `RunOptions.withPrintTreeIllustrations`, `scripts/dev/run test-lang java` (all tests passed): `PlotsTest` checks the names of the files in the working directory and that each decodes to the width and height of R's file (`bindings/reference/illustrations`), R's message with verbose, that
the model has the same bytes with it on and off and that nothing is written by default, a heteroskedastic, an ordinal and a cross-validated model, and the refusals (three or more classes, models built
on the fits, arrays of models). The places and labels of the nodes are compared with R's in `cpp_tests/test_illustrations.py`, once for all languages.

**The names round (2026-12-23).** After the functions and arguments took R's names, against the engine and the C interface of the working tree of that day
(branch `lang-parity`), `scripts/dev/run test-lang java`: `mvn test` with OpenJDK 25: all tests passed. New, in `ChecksTest` and beside the tests they extend: `bartPredictForTestData`
(the errors of `summary()` in `bindings/reference/checks` to 1e-9, those of the multiclass reference), `bartMachineGetSdPosterior` (every draw of `heteroskedastic.txt`
with `==`), `pdPlot` and `plotConvergenceDiagnostics` with their figures, the homoskedasticity plot (it shows the residuals that were tested, in-sample and out-of-fold), and that no
function has its earlier name. The 16 blocks of `skills/bartmachine/references/recipes_java.md` ran. The guide's blocks ran, and its outputs are what they printed. The vignette was not
run: it is generated from `bindings/vignette`, which still has the earlier names.

**The parity round, second part (2026-12-22).** Against the engine and the C interface of the working tree of that day (branch `lang-parity`),
`scripts/dev/test_lang.sh java`: `mvn test` with OpenJDK 25: all tests passed. New since the first part: `ExtendedTest`, every number of `bindings/reference/extended`
with `==` and its files byte for byte (linear part, random intercepts, censored, interval, ordinal with both links, heteroskedastic, causal forests with
estimated and given scores), and `ChecksTest`, `bindings/reference/checks`: the three checks of the assumptions (1 and 3 threads, in-sample and out-of-fold
residuals), the numbers of `summary()`, `glance`, `tidy`, `augment` of a causal model, and the messages of the extended models; with `==`, but the
statistics and p-values of R's own `shapiro.test()` and `t.test()` (1e-9). The recipes of `skills/bartmachine/references/recipes_java.md` ran. The guide and the
vignette were not run again.

**The parity round (2026-12-22).** With the engine and the C interface of the working tree of that day (branch `lang-parity`),
`scripts/dev/run test-lang java`: `mvn test` with OpenJDK 25: **92 tests, 0 failures**. New, `StudiesTest`: every number of
`bindings/reference/studies` with `==` (`scaled_weights` to 1e-10) and every text of its `messages.txt`: `k_fold_cv()`, `bartMachineCV()` with a grid and
the three searches, `var_selection_by_permute_cv()`, the counts and shares of trees, the split probabilities and concentrations, the multiclass
cross-validation and convergence diagnostics; verbose on and off; refusals; stopping a `fitCv` through the progress function. The 14 blocks of
`skills/bartmachine/references/recipes_java.md` ran. The guide's 23 blocks ran (one more: `fitCv`), and its outputs are what they printed; `mvn verify -DskipTests` made the jars,
the Javadoc with `doclint` and warnings as errors. The vignette was not run again.

**The wiring round (2026-12-22).** With an engine vendored from HEAD (a170e8b) and built with CMake: `mvn clean verify`: **85 tests, 0 failures**.
New, `NodesTest` and `ConvergenceTest`: the reference models of `bindings/reference/{regression,classification}` fitted as R fits them (with
`keep_leaf_y_avg`) give every number of `nodes/<kind>.txt` with `==` (OLS residuals, the model matrix, projection weights at the first 9 rows, the
same-leaf counts and samples 1 and 2, which agree with the leaves, the node tables of samples 1 and 40, the loaded model's, and for regression
`cov_importance_test(stop_alpha = 0.2)` with 1 and 3 threads); `nodes/linearity.txt` (the linearity test, now the engine's `bart_linearity_test`
with sign flips of the residuals, that stops after 7 draws, 1 and 4 threads); and `convergence_{fit,rows,uneven,loaded}` values and printed text, line for line. The wrapper and multiclass summaries are compared with
`summary_*_{fit,loaded}.txt`. The guide's 22 blocks ran (one more: the convergence diagnostics) and `--check` passed. The vignette was not changed: it
is generated from `bindings/vignette/vignette.src.md` now; its blocks for R's 891, 972 and 1086 are left for that source.

**The API round (2026-12-19).** After the renames to R's 2.1.0 names (conf_level, num_draws_per_row, num_replicates, tree_counts, holdout_share,
prob_rule) and with an engine built from the tree of that day (the C struct field `conf_level`): `mvn clean verify`: **80 tests, 0 failures**; the
reference tests among them; the guide's 21 blocks ran and `--check` passed; the vignette's `--check` passed with `BARTMACHINE_THREADS=4` (46 blocks
compared with R's, every number equal).

**The version round (2026-12-19).** The package is now version 2.3.0, the engine's major.minor (`scripts/sync_version.py --check` agrees). With an
engine built from the tree of that day, `mvn clean verify` passed again (**80 tests, 0 failures**), making `bartmachine-2.3.0.jar` and its sources and
Javadoc jars; the guide's 21 blocks ran and `--check` passed; the vignette's `--check` passed with `BARTMACHINE_THREADS=4` (46 blocks compared with
R's, every number equal, the 4 summaries R's text).

**The summary round (2026-12-19).** With an engine built from the tree of that day (`bart_summary`, `bart_num_rows`; a fit keeps its in-sample fit),
`mvn clean verify` passed: **80 tests, 0 failures**. `ReferenceTest.theSummaryIsRs` fits both reference models with 1 thread and compares the whole
text of `summary()` with `bindings/reference/*/summary_fit.txt` (R's `print()` of the same fit), for classification with the labels "1" and "0" and
also `summary_fit_prob_rule_0.7.txt` at probability 0.7; then `model.bart` loaded, against `summary_loaded.txt`; the build time (`built in [0-9.]+
(secs|mins)`) masked on both sides. Both with the labels given and with the defaults; `numRows()` checked (the rows, 0 when loaded); the one-line form
unchanged. The guide's 21 blocks ran again and `--check` passed.

- `mvn clean verify` with the native library inside the package (`native/linux-x86_64/libbart.so`, built from the working tree of 2026-12-18
  after the model-file merge and the addition of the multiclass models, with the defaults of 2.3.0 (sparse prior, `sample_k` for classification) and the regenerated reference files, with `python3 bindings/vendor.py`
  and CMake, found through the class path, not through `BARTMACHINE_LIBRARY`): **68 tests, 0 failures,
  0 skipped**; the jar, the sources jar and the Javadoc jar were built, Javadoc with
  `doclint` on everything and warnings as errors.
  - `ReferenceTest` (8): both reference models of `bindings/reference` fitted with 1 and with 4 threads; predictions, credible and prediction
    intervals, the posterior draws of the first row, sigma^2 and the split counts compared with `==`; the model's bytes equal to `model.bart`
    (version 2) and to its SHA-256 in `SHA256SUMS`, and `toBytes(1)` / `save(file, 1)` equal to `model_v1.bart`; `model.bart` and
    `model_v1.bart` (through `Bart.bartMachineLoad`) loaded and compared the same way.
  - `MulticlassTest` (11): the three multiclass models of `bindings/reference/multiclass` (sequential with the class order lo, mid, hi;
    probit_independent; probit with the reference class lo) fitted with 1 and 4 threads: the bytes of the files, and the results of fitting
    (`p_hat_train`, `counts`, `misclassified`, `brier`, `log_loss`) equal to the file; the errors of `p_hat_train` computed again give the
    same; each file loaded with `Bart.bartMachineLoad`: the probabilities, their draws and the credible intervals equal to the file with 1 and 4 threads,
    labels, class order, reference class, covariances of the probit; `Bart.bartMachineClasses` of three classes gives the probit_independent file (the default
    method); refusals.
  - `WrapperTest` (19): the five models of `bindings/reference/wrappers` (causal, survival, competing risks, recurrent, hurdle) fitted with
    `data.csv` and `options.txt` with 1 and with 4 threads, with a progress function: the bytes of `<kind>.bart`; each file loaded with
    `Bart.bartMachineLoad` and every number of `<kind>_predictions.txt` compared with `==` (`inf` parsed), with 1 and 4 threads; the summary, the results
    of fitting, columns, features, roles; refusals (a function of another kind, a missing column, a missing value without `useMissingData`, a
    bad number of grid points, coverage and number of trees, event codes as R checks them, a file of another kind, a cut file, use after
    `close()`); a progress function that stops a fit; every option of `WrapperOptions` changes the model (also added weights and interaction
    groups that name the added `treatment` column); the hurdle model's predictive draws with a seed the same with 1 and 4 threads.
  - `BartModelTest` (22): every option reaches the engine (each is read back and changes the model), interaction constraints, cross-validation,
    the permutation test, variable selection, partial dependence against predictions computed by hand, columns matched by name, missing and
    unseen levels, class labels, levels sorted by bytes, wrong arguments, damaged files, progress functions (also one that throws, and one that
    calls the engine), thread interruption and `Future.cancel`, a virtual thread, use after `close()`, closing while four threads predict, and
    that the garbage collector frees models (about 5 GB of them, with the process staying under 3 GB).
  - `PlotsTest` (7): every plot as PNG (read back with `ImageIO` and compared pixel by pixel with `toBufferedImage()`), pixels and JSON; the
    record of the sampler; tree shapes; the Shapiro-Wilk test against the value of R's `shapiro.test()`.
- The jar on the class path and on the module path (`--add-modules io.github.kapelner.bartmachine`): a fit and a prediction, with the library
  unpacked from the jar. Without `--enable-native-access` Java 25 printed its warning and went on.
- `python3 docs/run_guide.py --check`: the 21 code blocks of `docs/guide.md` ran, and the outputs in the guide are what they printed.

## The vignette

**The summary round (2026-12-19, the latest).** R's summaries in the vignette (R's blocks 599, 1562, 2544 and 2609) are now printed by
`summary(labels, probRuleClass)` instead of the vignette's own regression and classification helpers of `Report`, which were deleted. The four models whose
summary is shown leave the number of chains at 0 (one per thread, four), as R's default, run with 4 threads (`BARTMACHINE_THREADS=4`; with others the
summaries name other cores and chains), so that the line "built in ... on 4 cores, 50 trees, ..." is R's (with chains set, R and the engine add "4
chains,"); every result is bit-identical to that with four chains set. `run_vignette.py` now compares a block that prints a summary with R's text
exactly, from its first line, besides the numbers, and masks the build time in every comparison and in `--check`. Regenerated, then `--check` passed:
**46 blocks compared with R's, every number equal, the 4 summaries equal to R's text**. The vignette build has a docs-site step (`rebuild_docs_site`),
which does nothing here: no docs site is made from the vignette (the Javadoc comes from the sources).

**The final round for v2.3.0 (2026-12-18).** Against the final `bindings/vignette/r_outputs.txt` (97 blocks, from the finished
`.Rnw`, lines 505-3621), with the engine of the current tree. The markers of R's blocks were moved to the new line numbers; the saved-model
example is compared now (R's 2319, the four predictions of the reloaded model, and 2396, the size of the model file and that the loaded model
predicts the same); the prose quotes the new numbers (the classification section's 50 trees, 33.0% and 11.9%, the hurdle model's 0.741 and 0.183).
`python3 docs/run_vignette.py` regenerated it and `--check` then passed: all 66 code blocks ran, the outputs are the
program's, and **46 blocks are compared with R's, every number equal** (none left). R's blocks not compared, and why: setup and plots without
numbers; `rmse_by_num_trees` with R's 5,000 trees (a figure only), `linearity_test`, `var_selection_by_permute_cv` and the sparse prior's
`split_probs` (not in the package); the variable importance counted by trees (R counts the model's own trees, which the C interface does not
give); the sampler additions of 2.3.0 (linear part and random intercepts, censored, ordinal, heteroskedastic, Bayesian causal forests, and the
causal wrapper's `method = "bcf"`), which the package does not wrap yet; R's `bart_machine_export`; the multiclass examples on `iris`, which is
not among the vignette's data; the interoperability demo (block 3373: R saves a model and predicts four rows of `x_new.csv`; not mirrored); and
the sections on the R packages bartMan and bartXViz.

**Earlier rounds.** **The round of the 2.3.0 defaults (2026-12-18).** docs/vignette.md was run again by `python3 docs/run_vignette.py` with the engine of the tree of that time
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

**Earlier runs.** [docs/vignette.md](docs/vignette.md) is the counterpart of R's vignette. It was first run by `python3 docs/run_vignette.py` on 2026-12-18 with the
engine built from the working tree at 02:16 that day, and run again later that day with the engine of the model-file merge (old defaults: not sparse, `sample_k` off) (the library in
`native/`, on 4 threads), after `bindings/vignette/theory.md` was regenerated: the only change was the theory; every output and figure
stayed the same. `python3 docs/run_vignette.py --check` then passed (53 blocks, 33 compared with R).

- **Ran:** all 53 code blocks, in 2 minutes 20 seconds on 4 threads (6 minutes 20 seconds on one thread the first time); the figures in
  `docs/vignette-figures/` are theirs.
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
- `--check` ran everything again after the last change of code (5 minutes 47 seconds, one thread): the outputs in the vignette are what the code prints, and the 33 blocks equal R's.
- **Added for the vignette:** `Grid.concat` and `Matrix.of` (R's default grid has pairs of nu and q that no product of values gives, and the models of such points are shared, so they must be in one grid; and results of new models combined with those of the model itself, as R does). Their tests: `mvn verify` with only `BartModelTest#concatenatedGrids+crossValidation` (`-Dtest`), which also built the Javadoc with doclint: passed. The whole test suite ran again later (above).


## Convergence diagnostics of the extended models (2026-12-23)

On Linux x86-64 (WSL2), by `scripts/dev/run test-lang java`: passed, and the recipes. New: the diagnostics of the nine models of `bindings/reference/extended`,
of five given rows with other thresholds and of three loaded files, every number equal to R's (`convergence.txt`) and the text byte for byte (`convergence_messages.txt`).

## Not run

- **Java 22, 23 and 24**: only JDK 25 was used. The code is compiled for release 22 and uses nothing newer, but no test ran on those versions.
- **macOS and Windows, and ARM**: no native library was built for them, so the extraction of `libbart.dylib` and `bart.dll`, and that a loaded
  DLL stays in the temporary directory on Windows, were not exercised.
- **The profile `release`** (`mvn -Prelease`): signing with GPG and the upload to Maven Central were not run; nothing was published. Its check
  that all five native libraries are present was not run either.
- **The library found on the system's library path** (the third place it is looked for): not exercised. `BARTMACHINE_LIBRARY` and the copy in
  the package were.
- Results with more than about 2^31 elements (the size check only by reading), and data with more than a few thousand rows.
- The tests used one thread except where they compare 1 and 4 threads, because the machine was shared.
