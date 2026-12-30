# What was run

## The checks of fitted models, 2026-12-30

On GitHub (run 52673896434, commit 464a5661, all features): **passed** on Linux, Windows and macOS, on Linux 254 passed, 0 failed. New: `bartmachine/tests/model_checks.rs` compares every number, text and
printed table of `bindings/reference/diagnostics` (what R gives; not those of soft splits, which the crate does not have) with `==`, for each of the seven functions and kind of model; a test fails if a
value of the reference was not compared. The reference sorts the classes as low, mid, high and the crate by their names, so the tests call `high` `nigh` and replace it in the printed text. Also: functions of the user as
statistics, models from files with new data, R's refusals, a progress function that stops and a `Stop`, one thread against two, and the figures (valid, not looked at).

The program of `skills/bartmachine/references/recipes_rust.md` ran to its end (cargo 1.93.1, Linux), and the tests of the checks also passed with `BARTMACHINE_LIBRARY` naming a shared library of the engine.
`scripts/dev/run test-lang rust` did not run to its end here.

## Many ordinal models, 2026-12-24

`scripts/dev/run test-lang rust` (a copy of the tree of branch `integration-230`, cargo 1.93.1, all features): **ok**, 118 passed, 0 failed, and the program of `skills/bartmachine/references/recipes_rust.md` ran to its end. `rust/bartmachine/tests/ordinal.rs` compares cross-validation, the grid and the
three searches, the covariate test, partial dependence, importance, interactions and both variable selections of an ordinal response with `bindings/reference/ordinal` (what R gives): without
additions, with a linear covariate and random intercepts, and with the cloglog link; every number with `==`. Also refusals. The same run covers the trees drawn to files of a model of log(y) and of the
models that the cross-validations of an ordinal response and of log(y) build: once each, with the sizes of R's files (`small_log` of `bindings/reference/illustrations`).

## The trees drawn to files, 2026-12-23

**The trees drawn to files** (`Options::print_tree_illustrations`, 2026-12-23), `scripts/dev/run test-lang rust` (all tests passed): `tests/illustrations.rs` checks the names of the files in the working directory and that the header of each has the width and height of R's file (`bindings/reference/illustrations`), that
the model has the same bytes with it on and off and that nothing is written by default, a heteroskedastic, an ordinal and a cross-validated model, and the refusals (three or more classes, models built
on the fits, arrays of models). The places and labels of the nodes are compared with R's in `cpp_tests/test_illustrations.py`, once for all languages.

## Models of the logarithm of the response, 2026-12-23

`scripts/dev/run test-lang rust` (a copy of the tree of branch `log-response`, cargo 1.93.1, `--all-features`): **ok**, and the recipes ran. New in `tests/extended.rs`:
the files (kind 36), numbers and texts of `of_log` and `of_log_mixed` of `bindings/reference/extended` with `==`, `of_log_cv.txt` (cross-validation and the
cross-validated fit), and what is refused; `bart_fit_extended_cv()` and the new members in the layout test.

## R's names, 2026-12-23

`scripts/dev/run test-lang rust` (a copy of the tree of branch `lang-parity`, cargo 1.93.1, g++ 15 with OpenMP, `--all-features`): **ok**, 70 tests and 40 documentation tests, and the program of
`skills/bartmachine/references/recipes_rust.md` ran to its end. The tests of the sections below ran with it, under the new names. New:

- predictions for test data with their errors: a regression and both classes, of one class only, an unknown class, the errors of R's summary to 1e-12 (which are of the
  sampler's own sums), and the three multiclass methods with `==`;
- the draws of the noise's standard deviation (`sd_draws` of `bindings/reference/extended/heteroskedastic.txt`, `==`) and the refusal for the other models;
- the plots of convergence, all and by name, of a regression, a classification and a loaded model; partial dependence with and without the figure;
- the plot of the homoskedasticity check is that of the residuals tested, in sample and out of fold, against the fitted values and the response.

`RUSTDOCFLAGS="-D warnings" cargo doc --all-features --no-deps -p bartmachine`: clean.

Not run: the long test of the vignette (it compiles, and its blocks are those of the page), `cargo fmt` and `cargo clippy` (not on this machine, and not in the workflow).

## Models with additions to the sampler, causal forests, the checks of the noise and R's summary as numbers, 2026-12-22

`scripts/dev/test_lang.sh rust` (a copy of the tree of branch `lang-parity`, cargo 1.93.1, g++ 15 with OpenMP, `--all-features`): **ok**, and the program of
`skills/bartmachine/references/recipes_rust.md` ran to its end, on 2026-12-23. New tests:

- `bartmachine/tests/extended.rs`: every number of `bindings/reference/extended` with `==`, its files byte for byte and its texts: a linear part, random intercepts, censored,
  interval and ordinal responses (both links), heteroskedastic noise, causal forests with estimated and given scores; refusals; stopping.
- `bartmachine/tests/checks.rs`: `bindings/reference/checks`: the three checks of the assumptions (1 and 3 threads, in-sample and out-of-fold residuals), the numbers of
  `summary()`, `glance`, `tidy`, `augment` of a causal model, and what a verbose fit of the extended models prints; with `==`, but the statistics and
  p-values of R's own `shapiro.test()` and `t.test()` (1e-9); the texts include those of an interval response, the cloglog link and
  the options with a message, and nothing is printed without verbose. Also the normality check of a regression with additions to the sampler (its residuals to 1e-12), the plots of
  the normality and homoskedasticity checks (on, off, of out-of-fold residuals, against the response),
  `tidy` of a causal forest that leaves flagged units out, and the importance, the partial dependence and the permutation test (1 and 2 threads) of the three
  multiclass methods with their plots, of a fitted and of a loaded model.

Not run again: the vignette.

## Messages, cross-validation as in R, the searches, and what else came with them, 2026-12-22

`scripts/dev/run test-lang rust` (a copy of the tree, cargo 1.93.1, g++ 15 with OpenMP, `--all-features`): **ok**, the documentation tests and the layout
test of `bartmachine-sys` included, and then the program of `skills/bartmachine/references/recipes_rust.md`, which ran to its end.

- `bartmachine/tests/studies.rs` compares every line of `bindings/reference/studies` with `==` (the scaled weights to 1e-10, the texts exactly): the
  errors of `k_fold_cv`, `bart_machine_cv` on a grid and by the three searches, `bart_machine_multiclass_cv`, `var_selection_by_permute_cv` (with 2 threads for the
  classification, as its result depends on the number of threads, in R too), the counts and shares by trees, the split probabilities and
  concentrations, the convergence of the three multiclass methods; what `verbose` prints and warns (by running the test program again and reading its
  output), and that nothing is printed without it; refusals; stopping by the progress function.
- `tests/vignette.rs` compiled and its long test was not run (it is ignored by default). Of the models built on the fits, only the warning of a causal model.

## Convergence diagnostics, the linearity test, early stops, the nodes and the model matrix, 2026-12-22

Same machine and versions (rustc and Cargo 1.93.1, g++ 15.2.0 with OpenMP), against the engine of this tree at commit a170e8b (branch v2.3.0),
copied again by `python3 bindings/vendor.py rust/bartmachine-sys/engine`, as `bart.h` grew. In a compute slot of two threads (`-j 2`, `--release`,
`--offline`):

| Command | Result |
|---|---|
| `cargo test --release --all-features --no-fail-fast` | 44 tests passed (functions 14, multiclass 3, nodes 5, plots 1, reduce 4, reference 8, wrappers 6, vignette's quick test 1, layout 2; the long vignette test ignored as usual) and 31 documentation tests (the guide's 15 blocks among them) |

New tests, `bartmachine/tests/nodes.rs` (5), every number compared with `==` (NaN with NaN):

- convergence diagnostics against `bindings/reference/{regression,classification}`: `Model::bart_machine_convergence_diagnostics` of the reference fits with
  R's defaults gives every result of `convergence_fit_values.txt` and `text(10)` (and `Display`) the text of `convergence_fit.txt`; regression also
  the rows 5, 1, 60, 22, 37 with other thresholds and `max_rows_shown = 1` (`convergence_rows*`) and the fit of 3 chains, `thin = 2`,
  `dispersed_starts` at 7 rows (`convergence_uneven*`); `model.bart` loaded with `num_rows = 0` (`convergence_loaded*`); refusals (a row beyond the
  data, f(x) without the training data, `geweke_frac1 = 0.6`, `rhat_threshold = 0.99`).
- the nodes against `bindings/reference/nodes/{regression,classification}.txt`, the reference fits with `keep_leaf_y_avg`: `ols_residuals`,
  `dummify_data` (names and numbers; with the model's options its first column is x1), `get_projection_weights` at the first 9 rows and those rows among
  the training rows' weights, `node_prediction_training_data_indices` summed over the training rows (`same_leaf_counts`) and for samples 1 and 2, `leaves` against `node_prediction_training_data_indices`
  everywhere, `extract_raw_node_data` of samples 1 and 40 (all 13 columns) and without the training data (no records, no posterior variance, the same leaf
  values), a model from bytes (records and leaf values, no `y_avg`, the same projection weights), refusals; regression also
  `cov_importance_test(x2, 19, 0.2)` with 1 and 3 threads (`permutation.*`, no stop), whose fits begin those without a stop.
- `permutation_stop_after` (NaN, 0, 0.05 of 99, refusing 1.5); `linearity_test` of `end_time` of `wrappers/data.csv` with `stop_alpha = 0.2` against
  `nodes/linearity.txt` (residuals, fit, the 7 fits done, p-value) with 1 and 4 threads. The test now calls the engine's `bart_linearity_test`
  (sign flips of the residuals, not permutations), and the reference was regenerated with it.
- The guide has three new blocks: the convergence diagnostics, the early stop and the linearity test, and the nodes (records, weights, model matrix).

Not run this time: `cargo test` without features, the vignette's long test, `cargo publish --dry-run`.

## The models built on the fits, multiclass classification and the model file of 2.3.0, 2026-12-18

Ubuntu 26.04 (WSL 2), x86-64, rustc and Cargo 1.93.1, g++ 15.2.0 with OpenMP; the engine of this tree (branch v2.3.0, which still reports 2.2.0)
with the defaults of 2.3.0 (`sparse` on, `sample_k` for classification only), copied by `python3 bindings/vendor.py rust/bartmachine-sys/engine`
after the references were regenerated with those defaults. Each command ran in a compute slot of one thread (`-j 1`), with `--offline`:

| Command | Result |
|---|---|
| `cargo test --all-features --no-fail-fast` | 31 tests passed (functions 14, plots 1, reference 4, wrappers 6, multiclass 3, layout 2, vignette's quick test 1; the long vignette test ignored as usual) and 23 documentation tests (the guide's 12 blocks among them) |
| `cargo doc --all-features --no-deps` | built, no warnings |

New and changed tests:

- `bartmachine/tests/reference.rs` (4): fitted with 1 and 4 threads, both reference models compared with `==` and saved to the bytes of
  `model.bart` (version 2), and `to_bytes_version(1)` equal to `model_v1.bart`; loaded, `model.bart` and `model_v1.bart` compared in the same way,
  saving to version 2 and back to version 1. `options.txt` is read as it is (now with `sparse` and `sample_k`).
- `bartmachine/tests/wrappers.rs` (6), against `bindings/reference/wrappers`: each of the five kinds fitted gives the bytes of `<kind>.bart` (also
  through `save`); each file loaded through `bartmachine::bart_machine_load` gives every number of `<kind>_predictions.txt` with `==` (Rust's parser reads `inf`)
  and saves to the same bytes; causal, competing risks and recurrent with 4 threads give the same bytes and numbers; columns, features, roles,
  summary and fit results; plain files through the same `load`; refusals (another kind's function, a missing value without `use_missing_data`, a
  bad coverage, `num_trees = 0`, survival with codes 2, competing risks without them, wrong lengths, a treatment that is not 0/1, added weights
  without `cov_prior_vec`, the wrong columns, an event that is not in the model); stopping a fit by its progress function; options that reach the
  engine (`log_transform`, `added_weights` with an interaction group naming `"time"`, `num_time_points`, no propensity, the chi-squared rule,
  predictive draws with a seed).
- `bartmachine/tests/multiclass.rs` (3), against `bindings/reference/multiclass`: each method fitted with 1 and 4 threads gives the bytes of
  `<method>.bart` and the `fit.*` numbers of `<method>_predictions.txt` (and `errors` of the in-sample probabilities the same Brier score);
  `bart_machine_classes` of three labels gives the default method's file; each file loaded gives `probabilities.mean`, `probabilities.draws` and
  `calc_credible_intervals` exactly, its labels, class order, reference class and covariances (probit); refusals (also `covariances` of a sequential model) and stopping.
- `bartmachine-sys/tests/layout.rs`: the new functions in `layout.c` with their C types, `bart_wrapper_options` and `bart_multiclass_options`
  (size and every offset) and the `BART_KIND_*`, `BART_PROPENSITY_*` and `BART_MULTICLASS_*` constants compared with the header.
- The guide's older blocks now assert the numbers of the 2.3.0 defaults (and its text says what they show: R-hat stays above 1.05 also with the
  longer run; with 39 permutations neither selection rule takes a feature).

Not run this time: `cargo test` without features, the vignette's long test, `cargo publish --dry-run`.

## Earlier: the first draft (then numbered 0.1.0), with the engine of 2.2.0

On 2026-12-18, on one machine: Ubuntu 26.04 (WSL 2) on x86-64, rustc and Cargo 1.93.1, g++ 15.2.0 with OpenMP, the engine of bartMachine 2.2.0
(`python3 bindings/vendor.py rust/bartmachine-sys/engine`). Dependencies as Cargo resolved them: cc 1.x, and for the features ndarray 0.17 and
image 0.25.

| Command | Result |
|---|---|
| `cargo test --all-features` | 19 tests and 18 documentation tests passed, none ignored |
| `cargo test` (features `openmp` only) | 18 tests (without the one of `ndarray`) and 18 documentation tests passed |
| `cargo doc --all-features --no-deps` | built |
| `cargo publish --dry-run -p bartmachine-sys --allow-dirty` | packed 518 files (979 KiB compressed) and compiled the packed crate; nothing was uploaded |
| `cargo package --list -p bartmachine` | lists the sources, the guide, the example |

The tests:

- `bartmachine/tests/reference.rs` (2): both reference models of `bindings/reference` fitted with 1 and with 4 threads; predictions, credible and
  prediction intervals, the posterior draws of row 1, sigma^2 and split counts compared with `==`; the saved bytes equal to `model.bart`;
  `model.bart` loaded, compared in the same way and saved to the same bytes.
- `bartmachine/tests/functions.rs` (14, one of them for `ndarray`): every function, every option (each changes the saved model), classes, files and
  bytes, new data in another order, missing values and unseen levels (a missing level predicts the same whatever levels the new data list),
  cross-validation, permutation test, variable selection, wrong arguments, the progress function (stopping, and a panic that crosses the engine),
  a `Stop` raised by another thread, a model shared by 4 threads that each read their own errors.
- `bartmachine/tests/plots.rs` (1): each of the 13 figures (21 drawings) as JSON, pixels, PNG and, with the feature, `image::RgbaImage`; the record of the
  sampler (kept draw j of a chain is row `num_burn_in + j` of the record), tree shapes, replicate models, RMSE by number of trees, selection cutoffs,
  Shapiro-Wilk.
- `bartmachine-sys/tests/layout.rs` (2): the hand-written declarations against `bart.h`: a C file (`layout.c`) with the type of every function is
  compiled with `-Werror`, the sizes and offsets of `bart_options` and `bart_grid` that C prints are compared with Rust's, and every `BART_API`
  function of the header must be declared.
- Documentation tests (18): the examples of the API and every block of the guide (`docs/guide.md`), whose numbers are assertions. One is a
  `compile_fail` test: a model cannot be used after it is dropped.

Using a model after it is closed: not possible in Rust; the `compile_fail` test stands for it.

## Argument names of R's 2.1.0 scheme, 2026-12-19

`cargo test --all-features --no-fail-fast`: 39 tests passed (layout 2: `bartmachine-sys` now also declares the shared layer's new
`bart_convergence_*`, `bart_leaves`, `bart_model_matrix`, `bart_multiclass_summary`, `bart_node_table`, `bart_ols_residuals`, `bart_permutation_*`,
`bart_projection_weights`, `bart_same_leaf`, `bart_wrapper_summary_text`), 1 ignored, 28 documentation tests. The vignette with 4 threads: passed, 0 mismatches.

## Version 2.3.0, 2026-12-19

The version is the engine's major.minor (R/DESCRIPTION, written by `scripts/sync_version.py`). `cargo test --all-features --no-fail-fast`: 39 tests passed, 1 ignored (the long vignette), 28 documentation tests passed. `cargo test --release --test vignette -- --ignored` with 4 threads: passed (140 s), 0 mismatches with R.

## R's summary through `bart_summary`, 2026-12-19

`cargo test --all-features --no-fail-fast`: 39 tests passed (reference 8, with `regression_summary` and `classification_summary`), 1 ignored
(the long vignette test), and 28 documentation tests (with `Model::summary`'s). The summary tests fit the reference models (1 thread) and compare
`summary()` (classification also `summary_with(Some(["0", "1"]), 0.7)`) and the summary of `model.bart` loaded with R's `summary_*.txt`, whole,
build time masked: equal. `cargo test --release --test vignette -- --ignored` with 4 threads: passed (121 s); 44 blocks with R's numbers (48 of R),
0 mismatches. The vignette prints R's summaries with the package's call (R's blocks 599, 1562, 2544 and 2609; the hand-built summary text and the hand-built
confusion matrix of those blocks are gone); those four models leave the chains unset and run on four threads, which is the same model as four chains
and makes the summary say "on 4 cores, 50 trees" as R's. The vignette's check masks `built in [0-9.]+ (secs|mins)` on both sides.

## The vignette against R's final outputs of v2.3.0, 2026-12-18

`cargo test --release --test vignette -- --ignored`: passed (300 s): its 64 blocks ran, their outputs are the page's (regenerated with
`docs/vignette_tool.py outputs`, the test with `test`), and every number printed by the 44 blocks with R's numbers (48 blocks of R) equals R's (0
mismatches). Figures copied with `docs/vignette_tool.py figures` (two changed: `cov_test_age`, `pd_glu`). Against the final `bindings/vignette/r_outputs.txt` of v2.3.0 (97 blocks of R, lines 505-3621). The markers were remapped to the new lines by
matching the code (the two blocks that are both `bart_machine`, and the two `curves$median_survival`, in order). New comparisons: the save demo
(R's 2396: the file is 1.29143 MB, as R's, and the loaded model predicts the same), the prediction of the loaded model (2319), which R's vignette
now makes on the same data, and R's new "Interoperability with Other Languages" (3373), mirrored: the first four rows written with 15 significant
digits as `write.csv` writes them, read back and predicted, giving R's four numbers. The averaging block uses `replicates` and gives R's 1.187795.
Prose brought in line with the outputs: the coverages (97.33% and 97.05%), the Shapiro-Wilk test of the cross-validated model (p = 0.049: it just
rejects), the classification grid (50 trees win), the "Yes" error with the threshold 0.7 (12%), the test of `glu` (p about 0.01: significant), the
probability of a zero of the hurdle model (0.74 to 0.18), the RMSE of the single model (1.218). R's own prose still says p = 0.059 for `glu`
(R's output is 0.00990099). In a compute slot of one thread.

Not compared (49 of R's 97 blocks): blocks that print no numbers (setup, fits that print only progress, figures: 505, 548, 580, 851, 911, 1175,
1196, 1283, 1505, 1549, 1616, 1773, 1784, 1897, 2309, 2720, 3548, 3621); blocks that print only names or labels (1665, 1672, 1678, 2342, 2480, 2676);
the linearity test, which needs a least-squares fit (891); `rmse_by_num_trees` over 200 splits (690, about an hour; the function is there, the page does not run it); the cross-validated choice of a
selection rule (1725) and the posterior split probabilities (1845), which the package does not return; the additions to the sampler, not wrapped yet
(2043, 2060, 2083, 2115, 2125, 2165, 2180, 2203, 2216, 2245, 2260, 2978); the iris example of multiclass classification, left out with a sentence
(2789, 2803, 2852, 2865, 2878); bartMan and bartXViz, packages of R (3462, 3485, 3510, 3522).

## The vignette with the 2.3.0 defaults and section 6, 2026-12-18

`cargo test --release --test vignette -- --ignored`: passed (534 s): its 62 blocks ran, their outputs are the page's, and every number printed by
the 41 blocks with R's numbers equals R's (0 mismatches), section 6's 11 blocks among them. the vignette's section 6 ("Models built on the fits": causal effects with the tidy table, survival on `lung` downloaded and checked by SHA-256
with curves, median, RMST to 365 and the hazard ratio of sex 2 to 1, competing risks, recurrent events, hurdle, and the example of prior weights,
missing values and interaction constraints naming the added columns) was added, a sentence each for the left-out additions to the sampler and the
iris example of multiclass classification, and the markers of R's blocks were remapped to the new lines of the `.Rnw` by matching the code (the two
blocks that are both `bart_machine` in order). Against `bindings/vignette/r_outputs.txt` of the tree with the 2.3.0 defaults (89 blocks of R with
code; the file's bare duplicate headers, a bug of R's runner, are skipped by the check, which takes the header followed by code and outputs). In a
compute slot of one thread.

Changed to follow R's vignette: the informed-prior models turn the sparse prior off (`sparse = FALSE` in R); the classification grid tries only
k = 2 with 50 and 200 trees (R does so when k is drawn); the confusion matrix with the threshold 0.7 is of a model with the default settings, and the
test of `age` uses the cross-validated settings, as R's code does; numbers are printed as R formats them (a vector with common decimals, matrix
columns with common decimals). Not compared: R's block 2263, which predicts with a model that R's vignette builds on the data of its example of
Bayesian causal forests (drawn in R, not in `data/`); the text says so. The prose numbers outside section 6 were not updated, as R's outputs will be
regenerated once more.
Figures redrawn and compressed by
`docs/vignette_tool.py figures`.

## The vignette (`docs/vignette.md`, test `bartmachine/tests/vignette.rs`), 2026-12-18

Same versions, against the engine of this tree as `bindings/vendor.py` copied it that day (other sessions were changing the engine's sources
meanwhile). Run through the compute slot:

| Command | Result |
|---|---|
| `cargo test --release --test vignette -- --ignored` | passed (about 5 minutes): the 50 blocks of the page, word for word in the test, ran; their output is the page's; every number printed by the 31 blocks that print numbers equals the next number of the same blocks of R's vignette (`bindings/vignette/r_outputs.txt`; 35 blocks of R) |
| `cargo test --release --all-features --doc` | 19 passed (with `Grid::from_points`) |
| `cargo test --release --all-features` | the 2 tests of `reference.rs` failed: the saved bytes differ from `bindings/reference/*/model.bart`, which other sessions' changes of the engine's model file (`bart_model_file.cpp`) did not regenerate; their predictions, intervals, draws, sigma^2 and split counts still equal the files. The other tests passed |
| `cargo doc --all-features --no-deps` | built (with the module `vignette`, which points to the page) |

Numbers of R not reproduced: only those of functions the crate leaves out (the prior's OLS estimate of sigma^2, the t-test of the residuals,
`linearity_test`, the diagnostics beyond sigma^2, `var_selection_by_permute_cv`, the sparse prior's weights); the page says so at each. No block is
stored instead of run; `rmse_by_num_trees` with 5,000 trees (43 minutes in R) is shown and not run. Threads: two of the runs had
`OMP_NUM_THREADS=4` inside a compute slot meant for one thread, by mistake; the numbers do not depend on it. The figures are compressed by
`docs/vignette_tool.py figures` after the run (the engine writes PNG files without compression); that step is not part of the test. Not run: the
download of `Pima.te` with `curl` (the file was already there; its SHA-256 check through `sha256sum` ran).

# Convergence diagnostics of the extended models (2026-12-23)

On Linux x86-64 (WSL2), by `scripts/dev/run test-lang rust`: passed, and the recipes. New: the diagnostics of the nine models of `bindings/reference/extended`,
of five given rows with other thresholds and of three loaded files, every number equal to R's (`convergence.txt`) and the text byte for byte (`convergence_messages.txt`).

# What was not run

- Any other platform: macOS (the path with Homebrew's libomp in `build.rs`, and without OpenMP), Windows and MSVC (`/openmp`, `/bigobj`), other
  architectures, clang.
- An older Rust: `rust-version = "1.77"` is declared from the features used (C string literals are not used; `offset_of!` is, in a test) and was not
  checked with 1.77.
- `BARTMACHINE_LIBRARY` (linking a library instead of compiling): only the tests of the checks of fitted models ran so, on Linux. The layout test skips itself
  in that mode if there is no `engine/`.
- `cargo publish` itself, docs.rs, `cargo clippy` and `rustfmt` (neither is installed here; the code was formatted by hand to 160 columns).
- The pictures were checked to be valid and not empty, not looked at.
- Ctrl+C: Rust programs end on Ctrl+C unless they handle the signal; `Stop::request` is meant for such a handler and was tested from a thread, not
  from a signal handler.
