# Changelog

Changes to this repository by release. Changes to the R package itself are also listed in
[`bartMachine/NEWS.md`](bartMachine/NEWS.md), which CRAN and the pkgdown site show.

## 2.3.0 (unreleased)

- The engine's model file is in version 2 of its format: a tree with the splits of the same tree in the sample before, as most
  have, is written as its leaf values only, the daughters of the splits (which follow from the breadth-first order) are not
  written, and integers are varints. No compressor is needed and every double is kept, so a model reads back bit for bit. Files of
  version 1 (the layout of 2.2) are still read, and written on request. Version 3 holds the other kinds of model: causal effects,
  survival, competing risks, recurrent events, hurdle, the three multiclass methods, and models with a linear part, random
  intercepts, ordinal or heteroskedastic responses, censoring, or a Bayesian causal forest. Specification:
  `bartMachine/inst/model_file_format.md`.
- One implementation, `bartMachine/src/bart_model_file.{h,cpp}` (R-free), serves the R package and every binding, so all write the
  same bytes for the same model. The C interface: `bart_save()` / `bart_serialize()` write version 2,
  `bart_save_version()` / `bart_serialize_version()` version 1 on request, and `bart_wrapper_serialize()` /
  `bart_multiclass_serialize()` version 3. The trees no longer keep the leaves' average
  responses (`leaf_y_avg`) unless the fit asks for them (`keep_leaf_y_avg`); the model file never holds them.
- `bindings/reference/`: `regression/` and `classification/` hold `model.bart` in version 2 and the same model in version 1
  (`model_v1.bart`); `wrappers/` and `multiclass/` hold the reference models of the other kinds in version 3 (all in `SHA256SUMS`).
  The test of every binding (Python, Ruby, JavaScript, MATLAB/Octave, Java, C#, PHP, Swift, Julia, Erlang, Rust, Go, Stata) checks
  that saving its own fit gives the bytes of `model.bart`, that loading `model.bart` gives every number of the reference, and that
  `model_v1.bart` loads and predicts the same.
- `cpp_tests/test_model_file.cpp` tests the format; `cpp_tests/fuzz/model_file.cpp`: a file of version 1 is written in version 2,
  which must read back to the same bytes.
- `scripts/install_all_language_packages.sh [--rebuild] [LANGUAGE...]` installs the package of each language for the user and
  checks it against the reference predictions; `--rebuild` compiles everything from scratch, and the time each language took to
  compile and to install is printed.
- R package: see `bartMachine/NEWS.md` (`bart_machine_save()`, `bart_machine_load()`, smaller models, `keep_leaf_y_avg`, print and
  summary of loaded models).

## 2.0.0 (unreleased)

- The Java engine (`bartMachine/java`), its JAR build (`build.xml`), the GPU code and the Java documentation are removed;
  commit 5173f8a is the last one that has them. The engine is now C++, in `bartMachine/src`.
- `calibration/java_vs_cpp/` holds the comparison of the two engines, `calibration/stationarity/` an exact test of the
  sampler's stationary distribution for every option that changes its steps.
- R package: see `bartMachine/NEWS.md`.

## 1.4.5 (unreleased)

The package version is now 1.4.5, since 1.4.4 is on CRAN; the CRAN-incoming check fails when the repository's
version equals the released one.

R package (details in `bartMachine/NEWS.md`):

- `bartMachineCV()` gains `loss_function` (`"Brier"`, the new default, `"Log"` or `"misclassification"`, the
  previous behavior) for choosing classification hyperparameters; `k_fold_cv()` also returns the Brier score and
  log loss.
- Fix: `bartMachineCV()` with a one-point grid no longer fails.
- Speed: the splittable-predictor list is cached across rejected proposals and built without a data scan for
  untied predictors (about 1.5-1.9x faster at p = 1000, bit-identical). Classification uses Cody's normal cdf, a
  rejection sampler for the latent variables and the existing running sum of trees; classification draws for a
  fixed seed differ from 1.4.4, regression draws do not. Found by profiling the calibration study's speed gaps
  against dbarts (ROADMAP.md, 1.4.5 Speed).
- Speed: prediction, credible intervals, prediction intervals and the posterior on the same data share one cached
  evaluation of the posterior in Java (about 2.2-2.7x faster for the three calls; bit-identical). The cached matrix
  (at most 10^7 entries, one per model) is keyed weakly on the data array and held softly, so the JVM can free it
  when the heap runs low; R's cache of the prepared data is keyed on a per-model id instead of the model object, so it
  no longer keeps the last model alive. Tests: `tests/testthat/test-prediction-cache.R`.
- Speed: regression `k_fold_cv()` (and so every grid point of `bartMachineCV()`) no longer Gibbs samples the template
  model of all n rows whose data and settings the Java fold builds (`runKFoldCV`) copy: it is built by the new private
  `build_bart_machine_without_gibbs_sampling()`, which runs `build_bart_machine()`'s setup (preprocessing, sigma^2
  estimate, Java settings and training data) but skips `Build`. 1.4-2x faster `k_fold_cv()`, 1.3-2x faster
  `bartMachineCV()` (Friedman n = 500, Boston); bit-identical for a fixed seed. Test: `test-regression-fixes.R`.
- Speed: Metropolis-Hastings tree proposals are applied in place and undone on rejection instead of deep-cloning the
  whole tree, and burn-in trees are sampled in place instead of being cloned from the previous iteration (kept
  iterations are still cloned, since their trees must stay unchanged). About 60% fewer tree clones, 28-42% less
  allocation per fit, about 10% faster fits at n = 100-500 (ROADMAP.md, 1.4.5 Speed, "Every tree is deep-cloned twice per
  iteration"); bit-identical, including the serialized model.
- Direct random draws: the sampler draws its normals (`nextGaussian`) and sigma^2 (inverse gamma via a
  Marsaglia-Tsang gamma) directly from each chain's generator instead of from two tables of 10,000 values drawn in R
  (`setNormSamples` / `setGammaSamples`, now removed). Results for a fixed seed change for every model (still
  reproducible run to run); the SBC study in `calibration/sbc_tables_vs_direct/` found the same calibration and
  speed. This removes the table bugs: the tables were static fields shared by all models in a session and empty in
  a reloaded model (#63), the initial sigma^2 ignored the shape it was given, and seeded models depended on R's
  seed. Prediction intervals draw from a per-model generator seeded from `seed`. Saved models lose the tables
  (about 150 KB), back to about the 1.4.4 size. `num_rand_samps_in_library` is deprecated (ignored, with a warning
  when set) and will be removed in 2.0.0.
- `seed` now also makes the Java permutation and cross-validation builds reproducible, and its documentation says
  that results are reproducible for any number of cores (not only one) and that R's seed is not set. Prediction
  intervals with `use_xoshiro = TRUE` now use Xoshiro256++.
- Fix: the fold models of `k_fold_cv()` for regression (used by `bartMachineCV()`) drew sigma^2 from the full
  model's chi-squared table (df = nu + n) instead of df = nu + n_fold, so their sigma^2 was far too small. With the
  direct draws they use the right df.
- Fix: the fold models of `k_fold_cv()` for regression (used by `bartMachineCV()`) set their sigma^2 prior from
  var(y) of the fold, ignoring `s_sq_y` / `sig_sq_est`, while the returned model uses the MSE of an OLS fit by
  default; so CV tuned a different model from the one returned. k_fold_cv now computes each fold's estimate in R with
  the same code as `build_bart_machine()` (new private `estimate_sample_var_y()`, `fold_sample_var_y_estimates()`)
  and passes it to `runKFoldCV(folds, k, foldSampleVarY)` (bit-identical to a `build_bart_machine()` fit on the fold's
  rows). On Friedman sim (n = 300), Boston and concrete, default CV RMSE fell 0.5-3% and
  `bartMachineCV()` picked different nu/q on all three (Boston: nu = 10, q = 0.75 -> nu = 3, q = 0.99), with 0.4-1.2%
  lower holdout RMSE for the new choices.
- Fix: a `sig_sq_est` given to `build_bart_machine()` was stored but never sent to Java (the prior used var(y)); it is
  now used, and kept by `bart_machine_duplicate()` (new model field `sig_sq_est_given`).
- Fix: the Java permutation builds of `var_selection_by_permute()` / `cov_importance_test()` (regression) used a
  var(y) prior; with `s_sq_y = "mse"` they now use the OLS MSE of their permuted data (Householder QR in Java,
  matching R's `lm` including aliased columns and the missing-data options), and the builds on the model's own data
  use its estimate. `runVarImportancePermutations` / `runCovariateImportancePermutations` take two new arguments.
  Results change only with the default `s_sq_y = "mse"`. Tests: `tests/testthat/test-regression-fixes.R`.
- Fix: `get_sigsqs(after_burn_in = TRUE)`, the avg sigsq of `summary()` / `print()` and the sigma^2 plot of
  `plot_convergence_diagnostics()` used the last `num_iterations_after_burn_in` entries of `getGibbsSamplesSigsqs`
  (the first chain's final, unkept draw included; misaligned with the kept trees when the draws do not divide evenly by
  the chains); they now use the draws of the kept trees via `get_sigsqs_by_chain()`. `calc_prediction_intervals()`
  paired kept sample g with entry g of that record (the first chain's start and burn-in) in
  `getPredictionIntervalsForPrediction`; it now uses the new `getGibbsSamplesSigsqsAfterBurnIn()`, so prediction
  intervals change (about 4-6% narrower on a Friedman example with 250 burn-in and 1000 kept draws).
  `get_sigsqs(after_burn_in = FALSE)` is unchanged and documented. Tests: `tests/testthat/test-sigsqs-kept-draws.R`.
- Fix: models saved with `serialize = TRUE` failed to load after any release that changed the Java classes, which
  had no fixed `serialVersionUID`. Every serialized class now has one, set to the value Java computed for it in
  1.4.4, so 1.4.4 models load; a test loads a small model saved by 1.4.4
  (`tests/testthat/fixtures/bartMachine_1.4.4_serialized.rds`).
- Models saved by 1.3.4-1.4.3 load through a lenient loader (`LenientDeserializer`, `check_serialization()`): class
  IDs are rewritten to today's, only reviewed new fields may keep their defaults, 1.4/1.4.1 classification models are
  refused (the error now leads with that reason), and the converted model must reproduce its saved training fit. The
  session cache of converted models (keyed by SHA-256 of the saved bytes) is LRU-bounded: at most 10 models and
  512 MB of saved bytes, always keeping the most recent. New exported `bart_machine_upgrade()` re-caches the Java
  object in the current format (`.jcache`), so a re-saved model loads without the lenient path; the conversion
  message points to it. Fixtures saved by 1.3.6, 1.4.3 (regression and classification) and 1.4.1 (classification,
  refused) with `tests/testthat/fixtures/make_bartMachine_legacy_serialized.R`; tests in `test-serialization-compat.R`
  (including a re-save loaded in a fresh R process). `predict()`'s help now describes the posterior cache;
  `clear_prediction_cache()` stays internal (results never depend on the caches and their memory is freed with the
  model or under memory pressure).
- `bartMachine()`, `build_bart_machine()` and `bartMachineCV()` gain `num_chains`, which separates the number of MCMC
  chains from the number of cores. With a `seed` and `num_chains`, results are identical for any number of cores.
  When `num_chains` is set, the posterior means are also summed in chunks per chain rather than per core. The
  default (`NULL`, one chain per core) is bit-identical to before.
- `bartMachine()`, `build_bart_machine()` and `bartMachineCV()` gain `dispersed_starts`: when `TRUE`, each MCMC
  chain starts from trees drawn from the tree prior (with leaf values drawn from their prior) instead of from stumps,
  so chains start in different places. Each chain draws its starting trees from its own seeded generator, so results
  stay reproducible and, with `num_chains`, identical for any number of cores. The default (`FALSE`) is bit-identical
  to before.
- New `bart_machine_convergence_diagnostics()`: rank-normalised split R-hat and bulk / tail ESS (Vehtari et al.
  2021) across chains for sigma^2, the number of leaves per iteration and f(x) at a sample of training rows, with
  R-hat > 1.01 flagged; a one-line R-hat (sigma^2, or the number of leaves for classification) in `summary()` and
  R-hat / ESS in the subtitle of the sigma^2 convergence plot. Base R, checked against the posterior package in
  `tests/testthat/test-convergence-diagnostics.R` (posterior is now in Suggests, for the tests only). No engine
  change (ROADMAP.md, 1.4.5, "Between-chain convergence diagnostics").
- docs: `bartMachine()` gains a "Number of chains for large training sets" section and README paragraph recommending
  `num_chains` over longer single chains at large n (Tan et al. 2024, arXiv:2406.19958); added Tan et al. to
  `bartMachine()` references and `plot_convergence_diagnostics` to its see-also.
- tests: `test-downstream-interface.R` guards the model fields, functions and Java tree-node members that bartMan and
  bartXViz read.

- **The sampler's tree moves are corrected, so results change for a fixed seed.** The Metropolis-Hastings ratios of
  grow, prune and change in `bartMachine_g_mh.java` now count only the leaves that can be split. They also include the
  P(PRUNE) / P(GROW) factor, and the tree prior gives an unsplittable leaf the factor 1. On an enumerable one-tree
  problem, the total variation distance to the posterior fell from 0.18 to 0.004, and an exact simulation-based
  calibration is now uniform. The vignette appendix is updated, and `test-mh-tree-proposals.R` fails on the old code.
  Details are in `calibration/sbc_leafcount/`.
- New `num_cuts`: split values drawn from a grid of evenly spaced cuts, as in dbarts and BayesTree. It is optional
  because it helps only with heavy-tailed predictors.
- New `thin` for MCMC thinning. `bart_machine_convergence_diagnostics()` also reports per-chain Geweke z-scores.
- New `bart_machine_export()` and `inst/export_format.md`. A base-R reference predictor in
  `inst/export/reference_predictor.R` reproduces `predict()` exactly from the export.
- `bartMachineCV()`:
  - new `alpha_cvs`;
  - the default classification `k` grid is now `c(0.5, 1, 2)`, since `k_cvs = NULL` picks the grid per task. The
    old grid nearly always chose `k = 2`; the new one lowered the held-out Brier score by up to 16%.
- Fixes in what cross-validation and the permutation tests build. These change results when the setting is used:
  - regression fold models now keep `interaction_constraints`, `num_chains` and `use_xoshiro`;
  - the permutation-test models keep `interaction_constraints`;
  - classification `var_selection_by_permute()` builds its null models with the model's own settings, through
    `bart_machine_duplicate()`.
- Fix: `get_var_counts_over_chain(type = "trees")` counted at most 2 per predictor, because `Tools.binary_add_arrays`
  reset the running total at every tree.
- The Java engine no longer ends the R session. The two `System.exit(0)` calls now throw exceptions, which reach R as
  errors. The σ² prior's λ now comes from the engine's own accurate chi-squared quantile: commons-math's underflowed
  for ν ≤ 0.1. Tests are in `test-java-errors.R`, including a scan that fails if `System.exit(` comes back.
- Smaller fixes:
  - `linearity_test()` with factors;
  - `bartMachineArr()`'s class name and its `R = 1` case;
  - `var_selection_by_permute_cv()` with missingness dummies;
  - the QQ line of `check_bart_error_assumptions()`;
  - the interval column names;
  - `interaction_constraints` with `mem_cache_for_speed = FALSE`.
- Deprecations ahead of 2.0.0:
  - `replace_missing_data_with_x_j_bar` and `impute_missingness_with_rf_impute` warn once per session;
  - `use_xoshiro = TRUE` and `bartMachine.use_gpu` warn that 2.0.0 ignores them. The settings are listed in
    `SETTINGS_IGNORED_FROM_2_0_0`, and internal builds run silently inside `as_internal_build()`.
- `DESCRIPTION` requires R >= 4.1.0, as ggplot2 and randomForest do.
- Documentation:
  - the vignette is updated to 1.4.5, with every example rerun;
  - new help sections on the length of the burn-in;
  - citations corrected in the R, Rd and Java files;
  - `NEWS.md` for 1.4.5 is slimmed down to one short entry per change.

References and finished work: the new `REFERENCES.md` lists every reference used in the documentation with a DOI.
The new `FINISHED.md` holds the roadmap items that are done; ticked items move there, so `ROADMAP.md` holds only
open work.

Calibration additions:

- `bench-missing` gains:
  - four datasets with real missing values: airquality, pbc, imports85 and Pima.tr2;
  - four with simulated missingness that depends on the missing value itself or on y (Boston, concrete, ozone).
- The calibration workflows install randomForest explicitly.
- `.github/workflows/defaults-study.yml` is new.
- Exact SBC, longer-chain SBC and the accuracy investigations are in `calibration/`. The `investigate_*/`,
  `sbc_chains/` and `sbc_exact/` folders are git-ignored.

Roadmap (`ROADMAP.md`): grouped by planned release (1.4.5 to 2.0.0), with the 200-tree calibration results, the
speed investigations against dbarts and their outcomes, and a new 1.7.0 item for storing the kept trees as flat
arrays.

Calibration study (`calibration/`, `.github/workflows/calibration-study.yml`):

- Every BART package, bartMachine included, now fits 200 trees, the default of the other packages (bartMachine's
  own default stays 50). The per-fit timeout is 1200 s, the job timeout 360 minutes, and `sim-highdim` runs as
  two shards (regression and classification) to stay under GitHub's 6-hour job limit.
- New `-cv` shards fit bartMachineCV (bartMachine tuned by cross-validation on the training data) on the same
  replicates and folds as the other packages; the report compares it with every package.
- `bench-missing` is now like for like: every method, bartMachine included, gets the same mean-imputed data, and
  bartMachine's own missing-data handling is reported separately against its imputed fit.
- Simulated classification labels get their own seed, so they no longer depend on which fits ran before them.
- OpenML-CTR23's Moneyball task, which never ran because `foreign::read.arff` rejects the ARFF `INTEGER` type,
  is now read.
- Each run opens or updates a pull request with the report in `calibration/REPORT.md`.

`ROADMAP.md` lists the datasets where bartMachine was slower or less accurate in the last study, as todos.

## 1.4.4 (2026-12-15)

First CRAN release since 1.4.2. It also includes 1.4.3, which was released on GitHub and R-universe only:
modernized package metadata with the MIT license declared consistently, README badges and installation
instructions, a pkgdown site deployed through GitHub Pages, and third-party Java dependency notices reconciled
with the JARs in bartMachineJARs.

### Performance
- Faster, leaner model fitting with bit-identical results for a fixed seed on one core, verified against 1.4.3 across
  regression, classification, missing data, heavy ties, both `mem_cache_for_speed` settings and 1-4 cores. Roughly
  1.5-2x faster regression fits, 85-90% less allocation, and n = 5000, p = 200 now fits in a 4 GB heap (it ran out of
  memory before). Three changes, in `bartMachine/java/`:
  - In-sample posterior means accumulated during sampling (`bartMachine_e_gibbs_base`, `bartMachineRegressionMultThread`,
    `R/bart_package_builders.R`), and `bartMachineClassification.SampleZs` summing stored tree predictions.
  - Allocation removed from the Gibbs inner loop (`bartMachineTreeNode`, `bartMachine_a_base`, `Tools`,
    `bartMachine_i_prior_cov_spec`).
  - Split candidates from per-column ranks (new `SplitValueRanks`), replacing per-node `TDoubleHashSetAndArray` caches; that class (adapted from GNU Trove) is removed.
- A second round, also bit-identical (fixed seed, 1 and 4 cores, regression, classification, missing data, ties,
  both cache settings, interaction constraints, covariate priors), after profiling against dbarts:
  - Node response sums computed once and shared through a box between a tree and its proposal clone; leaf means
    computed once in `calcLeafPosteriorMean`; one-pass node partitioning into per-chain scratch buffers, with index
    arrays materialised only for accepted proposals (`bartMachineTreeNode`, `bartMachine_g_mh`,
    `bartMachine_f_gibbs_internal`, `bartMachine_a_base`). About 15-28% faster fits, 40-65% less allocation.
  - Per-tree O(n) passes merged in `bartMachine_e_gibbs_base.SampleTree` / `updateYHatsWithPrediction`, and
    split-value tabulations cached per node and attribute while the node's rows are unchanged (a bounded
    direct-mapped cache of counts only, at most 192 bytes per node). 9-25% faster on 4 cores at p = 10 and on
    n = 1000, p = 200; little change on 1 core at p = 10.
  - Java-to-R matrices returned flat in column-major order (`...ColumnMajor` methods in
    `bartMachineRegressionMultThread`, R helper `bart_java_matrix()`), avoiding rJava's per-row boxing.
  - The unconditional `gc()` in `build_bart_machine()` runs only when the Java heap is at least
    `getOption("bartMachine.gc_java_heap_fraction", 0.5)` full (`free_unused_java_objects_if_heap_filling()`). Tested
    with 300 builds, 60 k-fold CVs and 25 `bartMachineCV` calls in a loop under a 512 MB heap: removing the `gc()`
    outright runs out of memory there, the conditional version completes.

### Bug fixes
- `calc_prediction_intervals()` returned intervals that were too narrow and shifted up by about one posterior
  standard deviation on models deserialized into a fresh R session, because the Java normal-sample lookup table was
  empty there ([#63](https://github.com/kapelner/bartMachine/issues/63)). `StatToolbox.sample_from_norm_dist` now
  draws from the thread's random generator when the table is empty.
- `print_tree_illustrations = TRUE` killed the Gibbs sampler threads with an AWT error when no display was
  reachable, which surfaced in R as an unrelated `jobjRef` NULL error. `TreeIllustration` now forces headless AWT
  unless `java.awt.headless` is set.
- `var_selection_by_permute_cv()` failed with `object 'n' not found` when `folds_vec` was supplied (`n` was only
  defined when folds were generated internally); it also failed on classification models because classification
  predictions have no `L2_err`. The fold loss is now the out-of-fold misclassification count for classification.
  (`R/bart_package_variable_selection.R`)
- `var_selection_by_permute()` died with a missing-value error in `bisectK()` when a predictor had zero permutation
  variance, such as a constant column. Zero-variance columns are now excluded from the global SE cutoff.
  (`R/bart_package_variable_selection.R`)
- `node_prediction_training_data_indices(new_data = <data.frame>)` failed because a data frame was handed to
  `.jarray()`, and `get_projection_weights(new_data = ...)` mishandled factor predictors via `as.matrix()`. Both now
  use the same preprocessing as `predict()`. (`R/bart_node_related_methods.R`)
- Training data was sent to Java row by row through `as.character`, keeping 15 significant digits, so Java trained
  on rounded values while prediction used exact ones (about 94% of training values changed; hundreds of training
  rows landed in a different leaf at prediction). It is now one exact `double[]` transfer (`Classifier.setTrainingData`,
  replacing `addTrainingDataRow` / `finalizeTrainingData`), which also lets the in-sample posterior mean come straight
  from the trees' stored predictions (the `InSampleRecordDiscrepancies` workaround is removed). Inf predictors are
  now kept as Inf in training, matching prediction.
- Exceptions in chain threads were lost: `BuildOnAllThreads` used `execute()`, and rJava's `.jcall(..., "V", ...)`
  does not check for pending Java exceptions. A new `ParallelTasks.invokeAll` (cancels the other tasks, rethrows the
  first failure with its chain number) replaces it in building, prediction, cross-validation and the permutation
  tests, and the new R helper `bart_java_call()` (`R/bart_java_errors.R`) reports Java failures clearly, with a memory
  hint for `OutOfMemoryError`.
- `bartMachineRegressionMultThread.EvaluateViaSampMed` returned `sample_average` instead of `sample_median` of
  the posterior draws, and `Classifier.dumpDataToFile` carried on with a null writer (NullPointerException) when the
  CSV could not be opened. Neither is called from R; both are covered by `test-coverage-java.R`.

### Removed
- Dead code in `bartMachine_h_eval`: `EvaluateViaSampAvg`, `EvaluateViaSampMed`, the single-record
  `getGibbsSamplesForPrediction` and `getPostPredictiveIntervalForPrediction` / `get95PctPostPredictiveIntervalForPrediction`.
  They only served the single-chain models (`bartMachineRegression`, `bartMachineClassification`), whose trees are
  dropped once `bartMachineRegressionMultThread` pools them, so nothing could call them; no R function used them.
  `Evaluate(double[], int)` stays because `Classifier` declares it abstract, and still throws a
  NullPointerException on a built chain; `test-coverage-java.R` pins that.

### Testing
- `tests/testthat.R` now runs the testthat suite when `NOT_CRAN=true`; CRAN checks still skip it. Test JVM options
  can be adjusted with `BART_TEST_JAVA_XMX` and `BART_TEST_JAVA_OPTS`.
- Regression test for #63 (save, reload in a fresh R session, check prediction-interval width and centring).
- R test coverage raised from about 72% to about 98% (`covr`) with `test-coverage-*.R` and the shared
  `helper-coverage-models.R`, covering verbose output, argument validation, classification branches, plot options,
  prediction helpers, summaries and start-up messages; `test-regression-fixes.R` pins the four bug fixes above.
- `test-coverage-java.R` tests the Java engine directly through rJava: `Tools` and `StatToolbox` against base R, `Evaluate`
  and the in-sample losses against the R-side fit, the column-major training-data round trip and its validation, the
  two Java bug fixes above, and the single-chain NullPointerException. JaCoCo line coverage of `Tools`, `StatToolbox`,
  `Classifier` and `bartMachineClassificationMultThread` is above 90% (the rest of the latter is GPU-only code).
- Tier-1 calibration tests (`test-calibration.R`): accuracy, interval coverage and classification calibration on
  simulated Friedman #1 data, with deliberately loose bounds.
- The tree-illustration test writes its PNGs to a temporary directory instead of `tests/testthat/`.
- `test-java-errors.R` forces a chain failure (through the debug-only `bartMachine.debug.failChain` system property)
  and checks that R reports it clearly, including the out-of-memory hint and nested cross-validation failures.
- The grid test that checks credible intervals lie inside prediction intervals uses 1000 prediction draws per point
  instead of 20, which made it fail at random.

### Continuous integration
- `R-CMD-check.yaml`: `--as-cran` on macOS release, Windows release and devel, Ubuntu devel, release and oldrel-1;
  a weekly R-devel leg with development versions of the main Imports; a no-Suggests check; a CRAN incoming check;
  and R-hub's no-long-double (`nold`) check weekly.
- `test-coverage.yaml`: R coverage with covr and Java coverage with JaCoCo, uploaded to Codecov as separate flags.
- `jar-freshness.yaml`: fails when `bartMachine/java/` changes without rebuilding `bart_java.jar`.
- `calibration-study.yml` with `calibration/`: a monthly (and manual) calibration study covering point accuracy
  against `lm`, `randomForest` and `ranger`, coverage of credible and prediction intervals, an approximate
  simulation-based-calibration check with f drawn from the BART tree prior, classification calibration, and
  cross-validation on the repository's benchmark datasets. It also compares bartMachine's accuracy, interval coverage
  and speed with the other CRAN packages that fit the same BART model (BART, dbarts, BayesTree, stochtree and
  flexBART; reported only, never gated). It goes red only when
  prediction-interval coverage is significantly below 95%, and never blocks merges.

### bartMachineJARs 1.2.4
- Removed the unused GNU Trove JAR and its LGPL-2.1 license text; the remaining bundled JARs (commons-math,
  fastutil) are Apache-2.0.

### Repository
- README badges for R-CMD-check, R and Java Codecov, the calibration study, platforms, last commit and the JSS DOI.
- `.gitignore` entries for editor and tool files at the repository root.
