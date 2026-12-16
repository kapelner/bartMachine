# bartMachine 1.4.5

* Documentation: `?bartMachine` has a new section, "Number of chains for large training sets", and the README a
  paragraph, recommending several chains (`num_chains`) with fewer draws each over one long chain when n is large,
  following Tan, Ronen, Saarinen and Yu (2024, arXiv:2406.19958): the sampler needs more iterations as n grows, and
  splitting a fixed budget of draws among chains lowered the RMSE and improved coverage, more so at larger n. No
  default changes.
* Faster model building with many predictors: the list of predictors a node can split on is now kept when a
  proposed tree change is rejected (it was recomputed from the data at every proposal), and it is built without a
  hash set or a data scan for predictors with no tied values. On a dataset with 1000 predictors, fitting is about
  1.5-1.9x faster. Results are bit-identical to 1.4.4 for a fixed seed.
* Faster classification:
    - The normal cdf now uses Cody's (1969) algorithm, as R's `pnorm` does, instead of an incomplete-gamma
      evaluation of the error function; it agrees with `pnorm` to about 1e-14 relative error and is about 10x
      faster. Probabilities stay clamped to [1e-14, 1 - 1e-14].
    - The latent variables of the probit model are drawn by rejection (normal draws on the easy side, Robert's
      exponential sampler in the tail), as dbarts does, instead of by inverting the cdf.
    - The latent-variable step reads the sum of trees from the running sum the sampler already keeps, so the
      second running sum is only accumulated on the kept iterations.
  Classification draws for a fixed seed therefore differ from 1.4.4 (they are still identical from run to run and
  follow the same posterior); regression draws are unchanged.
* Faster prediction: `predict()`, `calc_credible_intervals()`, `calc_prediction_intervals()` and
  `bart_machine_get_posterior()` on the same data now share one evaluation of the posterior (up to 10^7 entries, e.g.
  10,000 rows x 1000 draws; not when the GPU path is used) instead of each re-evaluating every tree of every kept
  sample. Calling `predict()` and both interval functions is about 2.2-2.7x faster. Results are bit-identical.
  "The same data" means equal values (an unchanged data frame or an identical copy); data changed in any way are
  evaluated again. A model keeps at most one cached posterior, replaced when it predicts on other data, and Java
  frees it whenever it needs the memory. The package's cache of prepared data no longer holds a reference to the
  last model used, so a removed model is freed without waiting for a prediction with another model.
* Faster `k_fold_cv()` for regression, and so `bartMachineCV()` / `build_bart_machine_cv()`, whose every grid point
  runs `k_fold_cv()`: it no longer runs the Gibbs sampling of a model of all n rows that only handed its data and
  settings to the fold models (which never used its draws). That model is now only set up. `k_fold_cv()` is about
  1.4-2x faster and `bartMachineCV()` about 1.3-2x faster. Results are bit-identical for a fixed seed
  (on one or more cores and chains, with missing data, `cov_prior_vec`, `dispersed_starts`, ...).
* Less memory churn while fitting: a proposed change to a tree (grow, prune or change) is now made on the tree itself
  and undone if it is rejected, instead of on a copy of the whole tree, and during burn-in each tree is updated in
  place instead of being copied from the previous iteration (post burn-in iterations, which are kept, still get
  their own copy). This removes about 60% of the tree copies, so the Java engine allocates 28-42% less memory per
  fit; fitting is about 10% faster on small data (n = 100-500) and a few percent faster on larger data.
  Results are bit-identical for a fixed seed, on one or more cores and chains.
* `bartMachineCV()` and `build_bart_machine_cv()` gain `loss_function`, the out-of-fold loss used to choose the
  hyperparameters for classification: `"Brier"` (the new default), `"Log"` (log loss) or `"misclassification"`
  (the previous behavior). The misclassification rate ignores how good the predicted probabilities are and, rounded
  to three decimals, often ties across the grid; in the 1.4.4 calibration study, tuning by it made the Brier score
  slightly worse than the untuned model. Regression still uses the out-of-fold RMSE. The fitted model records the
  loss in `cv_loss_function`, and `cv_stats` holds that loss for each grid point.
* `k_fold_cv()` also returns `brier_score` and `log_loss` for classification.
* Fix: `bartMachineCV()` failed with "incorrect number of dimensions" when the grid had a single point.
* **Results for a fixed seed change** for every model: the sampler now makes its normal and chi-squared draws
  directly from each chain's own generator (normals by `nextGaussian`; sigma^2 as an inverse gamma whose gamma
  variable is drawn by Marsaglia and Tsang's (2000) method) instead of picking them from two tables of
  `num_rand_samps_in_library` (10,000) values drawn in R before the build. The tables reused every value hundreds of
  times and cut the normal tails off at about +-3.9. In the simulation-based calibration rerun, direct draws gave the
  same calibration as the tables at the same speed, and fits on held-out data agree within MCMC noise. Seeded results
  are still reproducible from run to run (and across numbers of cores when `num_chains` is set); they differ from
  earlier versions because every draw that used a table is now a fresh draw (the other items of this release
  that say "bit-identical" were measured with the tables in place). This also removes the table bugs:
    - The tables were shared by every model in the R session, so building a second model replaced the first model's
      tables, and the first model's later `calc_prediction_intervals()` drew from the second model's normals. They were
      also empty in a model reloaded in a fresh session (#63). Prediction intervals now draw from the model's own
      generator, seeded from `seed`, so they no longer depend on other models built in between.
    - The initial sigma^2 was drawn from the chi-square(n + nu) table whatever shape its prior has; it is now drawn
      from its prior (shape nu / 2). Only the starting value of the chain changes.
    - A seeded model no longer depends on R's seed (the tables came from R's generator).
    - Models saved with `serialize = TRUE` no longer carry the tables (160 KB of Java serialized data, about 150 KB
      in the compressed .rds), so they are about as large as in 1.4.4.
* `num_rand_samps_in_library` (`bartMachine()`, `build_bart_machine()`, and through `...` in `bartMachineCV()`,
  `build_bart_machine_cv()` and `k_fold_cv()`) is deprecated: it is accepted but ignored, with a warning when it is set,
  and will be removed in 2.0.0.
* `seed` now also makes `var_selection_by_permute()`, `cov_importance_test()` and `k_fold_cv()` (regression)
  reproducible: their builds run on a thread pool and were seeded randomly; each build now gets a seed derived from
  the model's `seed`. Builds with a `seed` are reproducible for any number of cores (the documentation said only
  for one core; each chain already seeded its own generator), though results differ between numbers of cores. The
  documentation of `seed` now also says that it does not set R's seed, which only the few steps done in R use (e.g.
  `rfImpute` and the folds of `bartMachineCV()`). Prediction intervals with `use_xoshiro = TRUE` now draw from
  Xoshiro256++ as requested (they drew from the Mersenne Twister of R's thread).
* Fix: in `k_fold_cv()` for regression (and so `bartMachineCV()` and `build_bart_machine_cv()`), the fold models drew
  sigma^2 from the full model's table of chi-squared draws, which has nu + n degrees of freedom for the full n,
  instead of nu + n_fold for the fold's training records. Their sigma^2 posterior was therefore far too small (in one
  test with two folds, about a sixth of that of a model built on the same records), which let the trees overfit.
  With the direct draws above, fold models draw sigma^2 with the right degrees of freedom. Classification was not
  affected (its folds are built by `build_bart_machine()`).
* Fix: in `k_fold_cv()` for regression (and so `bartMachineCV()` and `build_bart_machine_cv()`), every fold model set
  its prior on the error variance from the sample variance of its responses, whatever `s_sq_y` and `sig_sq_est`, while
  the model `bartMachineCV()` returns (like any `build_bart_machine()` model) uses by default the MSE of an OLS fit
  (`s_sq_y = "mse"`), a much tighter prior when the covariates explain much of y. Cross-validation therefore evaluated
  a different model from the one it chose settings for. Each fold model's prior is now computed from the fold's
  training rows exactly as `build_bart_machine()` computes it for a model of those rows (same `s_sq_y`, OLS on the
  same model matrix, same missing-data handling via `impute_missingness_with_x_j_bar_for_lm`; `"var"` if p >= n for
  the fold). Out-of-fold predictions and the settings `bartMachineCV()` chooses can change (on the Friedman simulation, Boston housing and concrete data the default 5-fold CV RMSE fell by
  0.5-3%, and `bartMachineCV()` chose different nu/q (and, for Friedman, num_trees) on all three; the newly chosen
  settings had a 0.4-1.2% lower RMSE on random 80/20 holdouts).
  Classification has no sigma^2 and is not affected.
* Fix: a `sig_sq_est` passed to `build_bart_machine()` / `bartMachine()` was stored in the model but not used: the
  prior was set from the sample variance of y instead. It is now used (it is on the scale of y, like the
  `sig_sq_est` of a built model), also by every fold model of `k_fold_cv()` and by duplicates the package builds
  internally. Models built without `sig_sq_est` are unchanged.
* Fix: for regression, the builds on permuted data of `var_selection_by_permute()` and `cov_importance_test()` (run in
  Java) set their prior on the error variance from the sample variance of y, while the model being tested (and the R
  implementations these replaced, which refit with `build_bart_machine()`) use the MSE of an OLS fit by default. With
  `s_sq_y = "mse"` (the default), each build on permuted data now estimates the MSE of an OLS fit to its own permuted
  data (computed in Java; agrees with R's `lm` to about 1e-15), and the builds on the model's own data in
  `var_selection_by_permute()` use the model's estimate. The null distributions of `cov_importance_test()` for a
  subset of covariates were built with a wider prior than the observed model, which made its p-values too small.
  Results of these tests for a fixed seed change with the default `s_sq_y`; with `s_sq_y = "var"` or a given
  `sig_sq_est` they are bit-identical.
* Fix: the sigma^2 draws after burn-in now line up with the kept trees. `get_sigsqs(after_burn_in = TRUE)` and the
  "avg sigsq estimate after burn-in" of `summary()` / `print()` took the last `num_iterations_after_burn_in` entries
  (`summary()` one more) of the whole record of draws, which ends with the first chain's final draw (its trees are not
  kept) and, with several chains, does not line up with the kept trees when `num_iterations_after_burn_in` is not a
  multiple of `num_chains`. They now use the draw of the same Gibbs iteration as each kept sample's trees, pooled in
  chain order like the trees (the order of `bart_machine_get_posterior()`'s columns). `calc_prediction_intervals()` had
  the same mistake in Java, worse: it paired kept sample g with entry g of the whole record, i.e. with the first chain's
  starting value and burn-in draws and none of the other chains' draws; it now draws each sample's noise from that
  sample's own sigma^2. On a Friedman example (n = 200, 30 trees, 250 burn-in, 1000 kept draws) the mean of
  `get_sigsqs()` and the avg sigsq change by about 0.01-0.03% and the 95% prediction intervals become about 4% (one
  chain) to 6% (three chains) narrower; the change is larger with short burn-in or slowly converging chains, whose early
  sigma^2 draws are far from the posterior. `get_sigsqs(after_burn_in = FALSE)` (used by bartMan) is unchanged; its help
  page now says what it holds: the first chain's starting value, burn-in, kept draws and final draw, then the kept draws
  of every other chain (their burn-in is not included). The average and 95% band of the sigma^2 plot of
  `plot_convergence_diagnostics()` use the kept draws too. New Java method `getGibbsSamplesSigsqsAfterBurnIn()`.
* Fix: models saved with `serialize = TRUE` no longer stop loading after an upgrade. The Java classes had no fixed
  `serialVersionUID`, so Java derived one from the shape of each class and any release that changed a class (this
  one included) could not read models saved by earlier releases; the load failed with a misleading "was not
  serialized" error. The UIDs are now fixed to the values the classes had in 1.4.4, so models saved by 1.4.4 load and
  give the same predictions.
* Models saved with `serialize = TRUE` by bartMachine 1.3.4 to 1.4.3 load again: when a model's Java classes have
  other `serialVersionUID`s, its saved fields are read leniently and the model is converted for the session, with a
  message. A converted model is used only if it reproduces the fit of the training data saved with it (it then gives
  the predictions of the saved model). Classification models built by 1.4 or 1.4.1, which those releases fit
  incorrectly, are refused with an error that says so. Converted models are kept for the session, at most the 10
  most recently used (and at most 512 MB of saved bytes), so they are not converted at every call.
* New `bart_machine_upgrade()`: converts a model saved by an older release once and returns it with its Java object
  saved in the current format, so that saved again (`saveRDS()`) it loads directly from then on. It also makes a
  model built with `serialize = FALSE` saveable. The message shown when a model is converted points to it.
* `bartMachine()`, `build_bart_machine()` and `bartMachineCV()` gain `num_chains`, the number of MCMC chains, which
  no longer has to equal the number of cores. The `num_chains` chains run on the cores set by
  `set_bart_machine_num_cores()`, at most one per core at a time. Each chain has its own burn-in and draws
  `num_iterations_after_burn_in / num_chains` (rounded up) samples, and chain c is seeded with `seed + c - 1`, so with
  a `seed` and `num_chains` a fit is identical for any number of cores. That covers posterior draws, sigma^2 draws,
  predictions, credible and prediction intervals, and classification probabilities. The default, `NULL`, keeps one
  chain per core and is bit-identical to before. The model stores `num_chains`, and the per-chain diagnostics
  (`plot_convergence_diagnostics()`) show one line per chain. When `num_chains` is set, `print()` and `summary()`
  report it, and models duplicated internally (e.g. by `var_selection_by_permute()`) keep it.
* `bartMachine()`, `build_bart_machine()` and `bartMachineCV()` gain `dispersed_starts`. When `TRUE`, each MCMC chain
  starts from trees drawn from the tree prior instead of from stumps with leaves at zero, so the chains start in
  different places. A node at depth d splits with probability `alpha * (1 + d)^-beta` if the grow step could split it
  (at least two observations and a predictor with two or more distinct values among them). The split variable
  (following `cov_prior_vec` and `interaction_constraints`), the split value and the direction of missing data are
  drawn as in the grow step, and each leaf value is drawn from its prior N(0, sigma_mu^2). Each chain draws its
  starting trees from its own generator after seeding it, so with a `seed` the fit is reproducible and, with
  `num_chains`, identical for any number of cores. The default, `FALSE`, is bit-identical to before. The model stores
  `dispersed_starts`, `print()` and `summary()` report it when it is on, and models duplicated internally keep it.
* New `bart_machine_convergence_diagnostics()` compares the MCMC chains: it reports the rank-normalised split R-hat
  and the bulk and tail effective sample sizes of Vehtari et al. (2021, *Bayesian Analysis*) for sigma^2
  (regression), the number of leaves of the sum of trees per iteration, and the posterior draws of f(x) at a sample
  of training rows (50 evenly spaced rows by default; on the latent probit scale for classification), and flags
  R-hat above 1.01 (`rhat_threshold`). It is implemented in base R and agrees with `posterior::rhat()`,
  `posterior::ess_bulk()` and `posterior::ess_tail()` to rounding error; no new dependency. With one chain, only
  the two halves of the chain are compared. `summary()` and `print()` show the R-hat of sigma^2 (the number of
  leaves for classification), which is cheap, with a note above 1.01, and the sigma^2 plot of
  `plot_convergence_diagnostics()` shows its R-hat and ESS in the subtitle (its chain boundaries are also placed
  correctly when `num_iterations_after_burn_in` is not a multiple of the number of chains). By default every chain
  starts from the same state, so chains that agree may share the same bias: R-hat is a stronger check for models
  built with `dispersed_starts = TRUE`. BART chains mix slowly, so R-hat is often above 1.01 at the default chain
  lengths (dbarts gives similar values). None of the other BART packages on CRAN (BART, dbarts, BayesTree,
  stochtree, flexBART) computes R-hat or ESS; BART has only the within-chain Geweke test (`gewekediag()`). Their
  draws can still be passed to `coda` or `posterior` by hand: dbarts returns them split by chain (chains x draws
  with `combinechains = FALSE`); stochtree and flexBART return the chains stacked one after another in a single
  matrix, which the user must cut into `num_chains` / `n.chains` equal blocks; BART's `mc.wbart()` pools its chains
  without labels, so with BART (and BayesTree, which runs one chain) each chain must be a separate fit.
* `bart_machine_convergence_diagnostics()` also reports the Geweke (1992) z-score of each chain for the same
  quantities: the mean of the first 10% of a chain's draws against the mean of its last 50% (`geweke_frac1`,
  `geweke_frac2`), standardised by spectral densities at zero from AR fits. Unlike R-hat it looks within one chain,
  so it also works with one chain. The diagnostics gain columns `geweke_z_max` (the largest |z| over the chains) and
  `geweke_flag` (above `geweke_z_threshold`, 1.96 by default; with many chains and quantities some flags occur by
  chance), the result has the per-chain matrix `geweke_z`, and `print()` shows it. Base R, agrees with
  `coda::geweke.diag()`; R-hat and ESS are unchanged.
* Fix `var_selection_by_permute()` (and `var_selection_by_permute_cv()`) for classification: the models fit to the
  permuted responses ignored the model's `alpha`, `beta`, `k`, `q`, `nu`, `cov_prior_vec`, `mh_prob_steps`,
  `num_chains` and `dispersed_starts` and used the defaults, while the models fit to the real responses used the
  model's settings, so the null distribution came from a different model. Both now use the model's settings.
  Regression was not affected.
* Citations in the help pages are corrected: Bleich et al. (2014, *The Annals of Applied Statistics*) instead of the
  2013 preprint, Kapelner & Bleich (2015) for the missing-data method, "Regression Trees" in Chipman, George &
  McCulloch (2010), DOIs added, and the `automobile` data source points to the current UCI page.

# bartMachine 1.4.4
* 1.4.3 was released on GitHub and R-universe only, so this is the first CRAN release since 1.4.2 and also
  includes its changes:
    - Modernize package metadata and declare the MIT license consistently.
    - Add R-universe, CRAN, GitHub Actions, and license badges and current installation instructions.
    - Add a pkgdown site deployed through GitHub Pages Actions.
    - Reconcile third-party Java dependency notices with the JARs distributed by bartMachineJARs.
* Faster fitting with much less memory, with results unchanged: for a fixed seed on one core every posterior quantity
  is bit-identical to 1.4.3, apart from the in-sample fit, which changes because training data now reach Java exactly
  (see below). In our measurements (approximate; timed on a loaded machine) a regression fit is about
  1.5-2x faster and allocates about 85-90% less memory, and wide data no longer runs out of memory (n = 5000, p = 200 now
  fits in a 4 GB heap, with a peak of about 0.3 GB instead of about 5.5 GB). Specifically:
    - The in-sample fit (`y_hat_train`, `p_hat_train`) is accumulated during sampling instead of re-predicting the
      training data for every posterior sample afterwards, and classification's latent-variable step reuses the
      trees' stored predictions instead of re-evaluating every tree.
    - The Gibbs sampler no longer allocates a copy of the responses at every tree node in every iteration, partitions
      nodes without temporary lists, reuses its residual buffer, and avoids a Vector API scatter that is not
      hardware-accelerated on AVX2 machines.
    - Candidate split values are found from per-column ranks computed once per chain instead of per-node hash sets,
      and the remaining split caches are released when the build finishes.
    - Each tree node's response sum is computed once and shared between the current tree and the proposed tree, so a
      rejected proposal reuses it; each leaf's mean is computed once instead of twice; and splitting a node is one pass
      into reusable buffers, so rejected proposals allocate nothing (about 15-28% faster fits, 40-65% less memory
      allocated).
    - The per-tree passes over the data in the Gibbs sampler are merged, and split-value tabulations are cached per
      node while the node's data are unchanged (up to about 20-25% faster fits, mostly on several cores).
    - Posterior draws, credible and prediction intervals, projection weights and variable-inclusion counts are passed
      from Java to R as flat arrays instead of row by row (`bart_machine_get_posterior()` about 30% faster).
    - Building a model no longer always runs R's garbage collector first (about 0.1-0.15 seconds per fit). It runs it
      only when the Java heap is at least half full, which still frees the Java memory of models that are no longer used,
      for example when models are built in a loop. The new option `bartMachine.gc_java_heap_fraction` (default 0.5) sets
      that threshold; `options(bartMachine.gc_java_heap_fraction = 0)` restores collecting before every build.
* Fix `calc_prediction_intervals()` on a model saved with `serialize = TRUE` and loaded into a fresh R session
  (#63). The normal draws came from a lookup table that is only filled while a model is built, so before any model
  was built in that session every draw was 1: the intervals collapsed to the width of the credible intervals and
  shifted up by about one posterior standard deviation. The Java sampler now draws directly when the table is empty.
* Fix `print_tree_illustrations = TRUE` failing with `invalid class "jobjRef" object ... got class "NULL"` when no
  display is reachable (e.g. `DISPLAY` set under WSL or SSH, or unset on servers). The tree images are drawn
  off-screen, so AWT now runs headless unless `java.awt.headless` is set explicitly.
* Fix four bugs found while raising test coverage:
    - `var_selection_by_permute_cv()` failed with `object 'n' not found` whenever `folds_vec` was supplied.
    - `var_selection_by_permute_cv()` failed on classification models. The cross-validation loss is now the number of
      out-of-fold misclassifications (squared error is still used for regression).
    - `var_selection_by_permute()` failed with a missing-value error when a predictor had zero permutation variance
      (e.g. a constant column). Such columns no longer enter the global SE cutoff, and a constant column is never selected.
    - `node_prediction_training_data_indices()` failed when `new_data` was a data frame, and
      `get_projection_weights()` mishandled factor predictors in `new_data`. Both now preprocess `new_data` the same
      way `predict()` does.
* Training data is now sent to the Java engine as exact numbers in one transfer, instead of row by row as 15-digit
  text. Models therefore train on exactly the data you supply, and the in-sample fit (`y_hat_train`, residuals,
  training RMSE / pseudo-R^2, and `predict()` on the training rows) now matches the trees the model was trained
  with: before, hundreds of training rows could be evaluated in a different leaf than the one they were trained in.
  For a given seed, in-sample results therefore change compared with 1.4.3, while predictions on new data change
  only negligibly (on the order of 1e-13). Predictor values that differ only beyond 15 significant digits are no
  longer merged, infinite predictor values are kept as infinite during training (they were treated as missing,
  unlike at prediction), and fitting is faster with many predictors (about 2 seconds saved at n = 5000, p = 200).
* If one of the parallel Gibbs chains (or a parallel prediction, cross-validation or permutation task) fails inside
  Java, for example by running out of memory, bartMachine now stops with a clear error naming the failing chain and
  the original Java error, with a hint on raising `-Xmx` when memory ran out, and stops the other chains right away.
  Before, the failure was printed to the Java console and lost, and R later failed with a misleading
  `invalid class "jobjRef" object ... got class "NULL"` or NullPointerException error. Results of successful runs
  are unchanged.
* Two fixes in the Java engine's public methods, which bartMachine's R functions do not call (they matter only to
  code that calls the Java object directly through rJava): `EvaluateViaSampMed()` returned the posterior mean
  instead of the posterior median, and the debugging method `dumpDataToFile()` crashed with a
  NullPointerException when it could not create its output file instead of returning.
* Remove dead code from the Java engine: `bartMachine_h_eval` no longer has `EvaluateViaSampAvg()`, `EvaluateViaSampMed()`,
  the single-record `getGibbsSamplesForPrediction()` and the two posterior-predictive-interval methods. They belonged to the
  single-chain models, which cannot predict once built (the multithreaded models pool the chains' trees and predict on
  their own), so nothing could reach them. The pooled models' own `EvaluateViaSampAvg()` and `EvaluateViaSampMed()` and
  all R functions are unchanged.
* The testthat suite now runs under `R CMD check` when `NOT_CRAN=true` (previously `tests/testthat.R` ran no tests);
  CRAN checks still skip it. `BART_TEST_JAVA_XMX` sets the test JVM heap and `BART_TEST_JAVA_OPTS` adds JVM flags.
* New tests: a regression test for #63 that reloads a serialized model in a fresh R session, and fast statistical
  calibration tests (RMSE against the truth, prediction- and credible-interval coverage, Brier score, log loss and
  expected calibration error) on simulated data.
* Many more tests (R test coverage rose from about 72% to about 98%): verbose output, argument validation, classification
  branches, every plot option, prediction helpers, summaries and the start-up messages, plus regression tests for the
  four fixes above.
* Direct tests of the Java engine (`test-coverage-java.R`): array and statistics helpers against base R, evaluation and
  in-sample loss against the R-side fit, the training-data round trip, error cases, and the fact that a built single
  chain cannot evaluate.

# bartMachine 1.4.2
* GPU Acceleration via TornadoVM (Quadro T2000, PTX backend — benchmark results at N_TEST=50K, 12 CPU cores):
    - Posterior mean prediction: 15x regression, 20x classification speedup vs 12-core CPU.
    - Credible intervals: 4x–5x speedup.
    - Posterior samples: 2.2x–2.4x speedup (PCIe bandwidth-bound at large N×G output matrices).
    - Geometric mean GPU speedup across all accelerated functions: 5.62x.
    - Fixed TornadoVM GPU kernel compilation under rJava: bart_java.jar now acts as a Java agent
      (-javaagent:) so the JVM adds it to the system classpath before any classes load.
      Updated BartJarAgent to also support loading dependencies (fastutil, trove, etc.)
      to the system classpath via agent arguments, preventing NoClassDefFoundError.
    - KernelContext API (CUDA-style explicit thread IDs) used for all GPU kernels.
    - Full support for both Regression and Classification models on the GPU.
    - GPU-accelerated Posterior Mean predictions and full Posterior Sampling.
    - Massive speedups for Partial Dependence (PD) plots (10x - 50x) by parallelizing grid evaluations directly on hardware.
    - Accelerated Credible Intervals: Added a GPU-native quantile selection kernel to compute uncertainty bounds without CPU-side sorting or large data transfers.
    - Large batch predictions (n > 10,000) are typically 5x - 20x faster than the multi-threaded CPU implementation.
    - Reflection-based Bridge: Decoupled TornadoVM dependencies so the package compiles on all systems; transparently falls back to CPU if no GPU/TornadoVM is found.
    - Safety: Strict memory guards prevent GPU out-of-memory errors on massive prediction requests.
* R -> Java Migrations (for speedup):
    - Parallel K-Fold Cross-Validation: Refactored to call a high-performance Java backend using virtual threads.
    - Variable/Covariate Importance: Permutation-based importance tests now execute in parallel at the Java level.

# bartMachine 1.4.1.1
* fix probability predictions for classification

# bartMachine 1.4.1
* fix onAttach to pass CRAN checks

# bartMachine 1.4
* major speedups throughout Java code using new features in JDK 21 (the java version now required)
* major speedups throughout R code by moving heavy lifting to Java or otherwise using smarter vector operations
* Xoshiro256++ random number generation support in Java (for even greater speed and robust randomness)
* Seed-setting for multiple cores now produces deterministic output
* Speed and accuracy benchmarks against packages BART and dbarts (stochtree is a different architecture which does not explore the full posterior so it is not included)

# bartMachine 1.3.6
* major speedups due to the fastutil implementation (removed dependency on the legacy trove package)

# bartMachine 1.3.5
* exported functions use ggplot2 for graphics instead of legacy base R graphics
* arguments for all functions are now checked using checkmate
* cleaned up verbosity when verbose = FALSE
* cleaned out deprecated functions
* test suite
* benchmarks
* roxygen documentation
* examples in documentation
* cleaned up the vignette compilation
* various clerical changes to have modern cran checks pass

# bartMachine 1.3.4.2
* bartMachineCV with verbose = FALSE now behaves as expected

# bartMachine 1.3.4.1
* Fixed bug for interaction_investigator due to previous release
* We now comply with CRAN policy to not change the user's graphical parameters

# bartMachine 1.3.4
* If you are now doing binary classification for a 0/1 vector, we handle the labeling automatically (message produced)
* For interaction_investigator, there is now a useful long data.frame returned (interaction_counts_avg_and_sd_long) that tabulates the mean and sd of interactions for the variable pair in order of approximate importance

# bartMachine 1.3.3.1
* Fixed bug in bartMachine

# bartMachine 1.3.3
* Gave up on fastutil --- too many reported bugs. The code is reverted to using trove. I have no idea why. If anyone could help that would be great. So we lost the 2x speedup.
* Fixed a scoping problem for the alias of bartMachine which calls build_bart_machine

# bartMachine 1.3.2
* folds_vec param now works for the bartMachineCV and var_selection_by_permute_cv functions as suggested by Paul Rathouz of UT Austin

# bartMachine 1.3.1
* Fixed prediction in classification due to an error in it.unimi.dsi.fastutil.ints.IntArrayList. I've traced the error down to two calls in the bartMachineTreeNode file that are clearly marked. We lost a tiny speedup there.
* Fixed concurrency error by synchronizing the MersenneTwister call. Hope this doesn't impact performance too much.
* Reenabled printing of tree illustrations for those who are crazy enough to use it. Good luck.

# bartMachine 1.3
* fastutil is now used instead of trove for supposedly a 2x speedup of many operations (see https://fastutil.di.unimi.it/) the downside being Java 8 is now required
* Mersenne Twister for randomness which is faster than Java's Random implementation

# bartMachine 1.2.7
* interaction constraints

# bartMachine 1.2.6
* raw node information extraction feature
* posterior mean / variance is now recorded and provided in the raw node information
* much more information is now returned in the pd_plot function for custom plotting, etc

# bartMachine 1.2.5.2
* interaction_investigator was fixed thanks to @bernicecu
* During building, when seed was set and num_cores > 1, a warning is fired saying that you won't get deterministic output (thanks to Dr. Michael H Schwartz).

# bartMachine 1.2.5.1
* Downgraded Java to v7 for Solaris-x86 platform compatibility (a CRAN requirement).
* bartMachineJARs Java version was set to 5 (I checked all its JARs to make sure). No need to release an update there.
* During building, when seed was set, set.seed in R is no longer called (a call to set.seed is unexpected for the user and should only be done by the user consciously).

# bartMachine 1.2.5
* Major speedups to all places where data is passed from Java -> R
* A function that provides the observations in each node for all post-burn-in nodes.
* Sample weight function to see how a prediction is being weighted by the original training data i.e. the approximate projection matrix H where yhatvec \approx H yvec. This function is not currently working properly without a kludge.
* Dependence on package "car" removed.

# bartMachine 1.2.4
* Prints message during classification indicating clearly the level of y = 1 to prevent user confusion
* As pertains to the above, added a verbose FLAG to predict that lets user know which level is y = 1 to prevent user confusion
* Compatibility with the data.table package
* Function "calc_prediction_intervals" returns all prediction samples
* Fixed Java version error (by making it a warning)

# bartMachine 1.2.3
* Fixed bug in label reversals

# bartMachine 1.2.2
* Created test of linearity convenience method
* Created bartMachine model array convenience constructor and predicts method
* Fixed inconsistent label bug: Y = 1 is now coded for the first element in levels(y). Thanks to Lars Kotthoff for pointing this out.
* Added warning message upon startup if less than 1GB RAM is allowed for bartMachine's java implementation
* Added benchmark datasets and fixed replication code for JSS paper
* Updated vignette and citation to reflect published paper in JSS

# bartMachine 1.2.1
* Error message for pathological case with missing data
* Fix for datasets with missing data in some operating systems
* Fix for error checking function (normality test)
* Fix pd_plot function for missing data
* Fix error for sigsq estimate when there are variables consisting entirely of missing data
* More verbose messages for debugging intialization of bartMachine objects
* Ability to pass in an estimate of sigsq. This is important since this step may take a lot of time for datasets with a large number of features
* When creating partial dependence plots, there is now an option for proportion of data to use. The lower the proportion, the lower the resolution but the speedier the plot will generate.
* When creating partial dependence plots, there is now less duplication in the calculations which results in faster plotting.
* Decomped dependencies (the JARs) to package bartMachine JARs thanks to Kurt Hornik.

# bartMachine 1.2.0
* A major memory leak was fixed. bartMachine objects are also generated about 5% faster. Variable importance
  metrics are a tad slower as a result. Thanks to Matt Olson for pointing this out.

# bartMachine 1.1.2
* there is now a seed argument which sets the seed in both R and Java (especially useful for debugging). Only works
  when bartMachine is built with one core
* sigsq convergence plot now easier to read
* plot_y_vs_y_hat plot now easier to read and print in black & white
* pd_plot now has interval shaded for reading ease
* cov_prior_vec bug fixed

# bartMachine 1.1.1
* bartMachine now serializes models for transport in an image file (use serialize = TRUE option)
* bartMachine models are now cleaned up by R's garbage collection (destroy_bart_machine function is removed)
* rmse_by_num_trees no longer throws warnings
* k_fold_cv now has random splits and the y-hats and p-hats are returned
* jpackage is now used for initializing Java and thus "options(java.parameters = '...')" is used instead of set_bart_machine_memory which has been removed
* vignette and documentation are now revamped
* setting verbose flag set to FALSE eliminates Java output as well

# bartMachine 1.0.4
* fixed bug in confusion table creation in the pathological case when only one class is observed and predicted
* fixed small bug off-by-one bug in get_sigsqs function (thanks to Jeff Moser)
* Added Java source files to R package build. Declared authors of JARs which this library depends upon.

# bartMachine 1.0.3
* fixed bug in variable selection via cv where it used to crash if one variable was selected
* bartMachineCV now returns stats for each cross-validation run of hyperparameter sets

# bartMachine 1.0.2
* worked around a rJava 0.9.5 issue that surfaces when setting RAM on some new MACs
* Upon initialization of the JVM there is now a message indicating how much maximum memory is available and a warning is thrown if the user attempts to reinitialize the RAM amount.
* Default JVM memory is now 1.1GB which is the maximum which initializes on 32-bit Windows machines
* Automobile data manual update
* Removed unnecessary verbosity during model construction
* Added a convenience alias method for setting memory
* Added a convenience alias method for building bart machines and building cross-validated bart machines
* Bugs fixed in k_fold_cv function
* Bug fixed in handling of missing data in the absence of missing data
* Prediction intervals now technically correct
* During covariance importance test, covariates are all permuted as a block unit to preserve collinearity structure
* Automatic cov_importance_prior construction by downweighting factors by their number of levels
* Added benchmark datasets
* Bugs fixed during specification of Xy dataframe instead of X, y separately
* Bugs fixed when using bartMachineCV on a numeric x
* Various improvements to printed messages during runtime

# bartMachine 1.0.1
* Updated vignette to load from R
* Better verbose messages in R

# bartMachine 1.0
* Initial Release
