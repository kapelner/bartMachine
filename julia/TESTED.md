# What was run

## The checks of fitted models, 2026-12-30

`scripts/dev/run test-lang julia` (branch `diagnostics-numeric`, Julia 1.13.5): **ok**, all tests passed, and the recipes ran. `julia/test/model_checks.jl` has 1416 of the tests: every number, text and
refusal of `bindings/reference/diagnostics` for the seven functions and each kind of model (`==`, NaN equal to NaN), one thread against two, statistics of the user's own, models from files, stopped calls,
and that every key of the reference was compared. Afterwards one helper of that file got another name, and the file alone ran again and passed.

The ten figures were drawn with Plots.jl 1.41.11 and GR (not part of the tests, which only look at the recipe) and compared by eye with the pictures of `png_bytes`. That found, and corrected, small texts that Plots
did not read, open marks that GR did not show, and vertical labels that ran into each other. The entries of a legend stand in the order of the layers, not of R's. Other backends of Plots were not tried.

## The model types of MLJ, 2026-12-24

`scripts/dev/run test-lang julia` (Julia 1.13.5, MLJModelInterface 1.12.2, MLJBase 1.16.0): **ok**, all tests passed, and the recipes ran.
After the merge of the GPU functions and the summary's new R-hat it passed again, with 206 tests in `julia/test/mlj.jl` (200 before): MLJTestInterface 0.2.9's generic tests of both types (regression,
two and three classes; tables of columns and of rows), and that predictions, probabilities, intervals and saved machines are those of the package's functions for the
same seed (`==`; the mean and the quantiles of the mixtures of Distributions.jl up to rounding). The 200 also passed on Julia 1.10.10 with MLJModelInterface 1.10.0 and
MLJBase 1.5.0, the oldest MLJModelInterface that `[compat]` allows (that file only, with `Pkg.develop` of the stand-in). MLJModelRegistryTools 0.1.6 found both types and accepted their traits.
The manual was built (`docs/make.jl`), with MLJ 0.24, so the examples of its page MLJ ran. After that merge all of the manual ran but four blocks of the vignette, which compare
the text of `summary()` with R's outputs from before the new R-hat (`bindings/vignette/r_outputs.txt`).

The time of `using BartMachine` in a new process (`julia --startup-file=no -e`), 7 runs on a machine with other work: 40 to 59 ms before (median 47), 625 to 1030 ms with
MLJModelInterface (median 764). `@time_imports` gives 339 ms to Julia's own REPL library, which an interactive session has loaded already, 44 ms to Dates and 10 ms to
MLJModelInterface itself. The minimum Julia version stays 1.10 (MLJModelInterface takes 1.6).

## Many ordinal models, 2026-12-24

`scripts/dev/run test-lang julia` (a copy of the tree of branch `integration-230`, Julia 1.13.5, g++ 15 with OpenMP): **ok**, all tests passed, and the program of `skills/bartmachine/references/recipes_julia.md` ran to its end. `julia/test/ordinal.jl` compares cross-validation, the grid and the
three searches, the covariate test, partial dependence, importance, interactions and both variable selections of an ordinal response with `bindings/reference/ordinal` (what R gives): without
additions, with a linear covariate and random intercepts, and with the cloglog link; every number with `==`. Also refusals. The same run covers the trees drawn to files of a model of log(y) and of the
models that the cross-validations of an ordinal response and of log(y) build: once each, with the sizes of R's files (`small_log` of `bindings/reference/illustrations`).

## The trees drawn to files, 2026-12-23

**The trees drawn to files** (`print_tree_illustrations`, 2026-12-23), `scripts/dev/run test-lang julia` (all tests passed): `checks.jl` checks the names of the files in the working directory and that each decodes to the width and height of R's file (`bindings/reference/illustrations`), R's message with verbose, that
the model has the same bytes with it on and off and that nothing is written by default, a heteroskedastic, an ordinal and a cross-validated model, and the refusals (three or more classes, models built
on the fits). The places and labels of the nodes are compared with R's in `cpp_tests/test_illustrations.py`, once for all languages.

## R's names for the functions and their arguments, 2026-12-23

Julia 1.13.5, against `libbart.so` compiled with g++ 15.2.0 and OpenMP by `dev/build.jl` from the engine of this tree (branch lang-parity, commit 34c6529), on Linux (WSL 2). Sections below
this one use the names of their time.

| Command | Result |
|---|---|
| `scripts/dev/run test-lang julia` (`Pkg.test` with two threads, then the recipes of `skills/bartmachine/references/recipes_julia.md`) | every test set passed; the 17 blocks of the recipes ran |
| `makedocs` (`checkdocs = :exports`, `warnonly = false`) of the whole manual, with `vignette.md` | built; every example ran, and every number that the vignette compares with R's equals it. Warnings: two pages are over Documenter's size limit |

New tests: `bart_predict_for_test_data` (its errors are those of `regression_errors` and `classification_errors`), `bart_machine_get_sd_posterior` against `bindings/reference/extended`, `pd_plot`
with and without its figure (three classes against `bindings/reference/checks/multiclass.txt`), the four figures of `plot_convergence_diagnostics`, that the homoskedasticity plot shows the residuals that
were tested, `predict` of each model built on the fits with a keyword of another kind, `propensity` as `false` and as scores, and that the old names are gone.

Not run: other platforms and versions of Julia.

## Messages, cross-validation, the searches, tree counts, split probabilities and multiclass diagnostics, 2026-12-22

Julia 1.13.5, against `libbart.so` compiled with g++ 15.2.0 and OpenMP by `dev/build.jl` from `bindings/vendor.py`'s copy of the engine of this tree
(branch lang-parity, on commit 207b577 with uncommitted changes in `bindings/`), on Linux (WSL 2):

| Command | Result |
|---|---|
| `scripts/dev/run test-lang julia` (`Pkg.test` with two threads, then the recipes of `skills/bartmachine/references/recipes_julia.md`) | every test set passed; the 14 blocks of the recipes ran |
| `makedocs` (`checkdocs = :exports`, `warnonly = false`) on a copy of the manual without `vignette.md` | built; the guide's examples ran; one warning (`reference.html` is 107 KiB). Afterwards one example of the guide was split in two so that the page shows what `verbose` prints; the manual was not built again |

New tests, `test/studies.jl`, against `bindings/reference/studies` (what R gives), every number compared with `==` (`NaN` with `NaN`; the scaled weights to 1e-10) and every text exactly. The last
test set checks that no line and no text of the reference was left out:

- `cross_validate` (R's errors, folds, `best`; 1 and 3 threads; without `num_chains`), `fit_cv` with a grid, with more settings and shorter chains, and with
  the three searches and their trials, the prediction of the chosen model, folds given, refusals, a progress function that stops it or throws;
  `select_variables_cv`.
- What `fit` and `fit_cv` print, for regression, two classes and more, and that they print nothing without `verbose`; the warnings about new data in every
  function that predicts, also of the models built on the fits, and about too few permutations.
- `split_counts` and `inclusion_proportions` by trees, `split_probabilities`, `split_concentrations`, `projection_weights` with `regression_kludge`,
  `convergence_diagnostics` of the three kinds of multiclass model, refusals of loaded models.

Not run: the vignette, whose page still computes the errors and the choice of the best setting itself; other platforms and versions of Julia.

## Convergence diagnostics, the linearity test, early stops, the nodes and the model matrix, 2026-12-22

Julia 1.13.5, against `libbart.so` compiled with g++ 15.2.0 and OpenMP (CMake, Release) from `bindings/vendor.py`'s copy of the engine of this tree at
commit a170e8b (branch v2.3.0) in `dev/engine`, copied again as `bart.h` grew, and given with `BARTMACHINE_LIBRARY`. In a compute slot:

| Command | Result |
|---|---|
| `julia --project=julia -e 'using Pkg; Pkg.test(; julia_args = ["-t2"])'` | 1117 checks in 32 test sets passed |
| `OMP_NUM_THREADS=4 julia --project=julia/docs julia/docs/run_vignette.jl 1100` | the vignette's 23 blocks up to R's line 1100 ran, each number checked against `bindings/vignette/r_outputs.txt` (the new blocks of lines 891, 972 and 1086 among them) |
| `makedocs` (`checkdocs = :exports`, `warnonly = false`) on a scratch copy of `docs/src` without `vignette.md` | built; every example of the guide ran (the new sections included); the only warnings were about the inventory version of the scratch copy |

New tests, `test/nodes.jl`, every number compared with `==` (`NaN` with `NaN`), against `bindings/reference`:

- "convergence diagnostics" (regression 103 checks, classification 55): `convergence_diagnostics` of both reference fits with R's defaults gives
  every result of `convergence_fit_values.txt` and its `text` that of `convergence_fit.txt` (also the REPL's `show`); regression also the rows 5, 1,
  60, 22, 37 with other thresholds and `max_rows_shown = 1`, and the fit of 3 chains, `thin = 2`, `dispersed_starts` at 7 rows; `model.bart` read
  with `num_rows = 0`; refusals (a row beyond the data, f(x) without the training data, `geweke_frac1 = 0.6`, `rhat_threshold = 0.99`).
- "nodes and model matrix" (29 and 24) against `nodes/<kind>.txt` (the reference fits with `keep_leaf_y_avg`): `ols_residuals`, `model_matrix`
  (names and numbers; with the model's options its first column is x1), `projection_weights` at the first 9 rows and those rows among the
  training rows' weights, `same_leaf` (an array 9 × 100 × 10 × 60) summed over the training rows and for samples 1 and 2, `leaves` against
  `same_leaf` everywhere, `node_table` of samples 1 and 40 (all 13 columns) and without the training data, a model from bytes (records, leaf values,
  no `y_avg`, the same weights), refusals; regression also `permutation_test` of x2 with `stop_alpha = 0.2` and 1 and 3 threads.
- "stop after" (`permutation_stop_after` of `nothing`, NaN, 0, 0.05 of 99, refusing 1.5) and "linearity test" (`linearity_test` of `end_time` of
  `wrappers/data.csv` with `stop_alpha = 0.2` against `nodes/linearity.txt`: residuals, fit, the 7 fits done, p-value, with 1 and 4 threads). The
  test now calls the engine's `bart_linearity_test` (sign flips of the residuals, not permutations), and the reference was regenerated with it.
- `permutation_test` now calls the engine's `bart_permutation_test_ex` (without a stop it gives what `bart_permutation_test` gives); its earlier
  tests pass unchanged.
- The guide has the convergence diagnostics, the early stop, the linearity test and a section on the nodes; the reference lists the new functions.
- The vignette mirrors three blocks of R's with the API (R's lines 891, 972 and 1086 of `r_outputs.txt`): `linearity_test` in place of its own
  least squares, the printed text of `convergence_diagnostics` of the Friedman model, and the first two rows of the diagnostics of the thinned one.

## The models built on the fits, multiclass classification and the model file of 2.3.0, 2026-12-18

Julia 1.13.5, against `libbart.so` compiled with g++ 15.2.0 and OpenMP from `bindings/vendor.py`'s copy of the engine of this tree (branch
v2.3.0, which still reports 2.2.0; the defaults of 2.3.0: `sparse` on, `sample_k` for classification only), after the references were regenerated
with those defaults, given with `BARTMACHINE_LIBRARY`. In a compute slot:

| Command | Result |
|---|---|
| `julia --project=julia -e 'using Pkg; Pkg.test(; julia_args = ["-t2"])'` | 812 checks in 19 test sets passed |
| `julia --project=julia/docs julia/docs/make.jl` | stopped at the page Vignette: 28 of its blocks check their numbers against R's vignette (`bindings/vignette/r_outputs.txt`), which was made with the 2.2 defaults and is regenerated later; the guide's, plots' and reference's blocks ran without an error |
| the same `makedocs` on a scratch copy of `docs/src` without `vignette.md` | built; every example of the guide ran (the new sections included) and `checkdocs = :exports` passed; the only warnings were about the inventory version of the scratch copy |

New and changed tests:

- the reference models: as before, fitted and loaded, now also `model_v1.bart` read and compared, written again as version 2, and
  `bytes(model; version = 1)` of the fit equal to `model_v1.bart` (in "models built on the fits"); `options.txt` is read as it is (now with
  `sparse` and `sample_k`).
- "models built on the fits" (225 checks, `test/wrappers.jl`) against `bindings/reference/wrappers`: each of the five kinds fitted gives the bytes
  of `<kind>.bart` (also through `write`); causal, competing risks and recurrent with 4 threads give the same bytes and numbers; each file read with
  `load_model` gives every number of `<kind>_predictions.txt` with `==` (`parse(Float64, "inf")`) and the same bytes; roles, columns, features,
  summary, fit results, `show`, a closed model; refusals (another kind's function, a missing value without `use_missing_data`, a bad coverage,
  `num_trees = 0`, an unknown option, survival with code 2, competing risks without it, wrong lengths, a treatment that is not 0/1, added weights
  without `cov_prior_vec`, an unknown propensity, the wrong columns, an event not in the model); stopping by the progress function; options that
  reach the engine; the size of `bart_wrapper_options` against the library's.
- "multiclass classification" (96 checks, `test/multiclass.jl`) against `bindings/reference/multiclass`: each method fitted with 1 and 4 threads
  gives the bytes of `<method>.bart` and the `fit.*` numbers (and `classification_errors` the same Brier score); `fit(BartModel, X, y)` of three
  classes gives the default method's file; each file loaded gives `probabilities.mean`, `probabilities.draws` and `credible_intervals` exactly,
  labels, class order, reference class, covariances (probit); refusals (also `covariances` of a sequential model), stopping, the size of
  `bart_multiclass_options`.
- The guide's text was brought in line with the outputs of the 2.3.0 defaults (R-hat stays above 1.05 also with the longer run; with 39 permutations
  no selection rule takes a feature).
- "classes": a response of three classes now makes a multiclass model (with `target` it is still refused); "every option reaches the engine" sets
  `sparse` to the opposite of the default.


On 2026-12-18, on one machine: Ubuntu 26.04 (WSL 2) on x86-64, Julia 1.13.5, Tables 1.14.0, StatsAPI 1.8.0, RecipesBase 1.x, Documenter 1.x, against
`libbart.so` of the engine of bartMachine 2.2.0, compiled here with g++ 15.2.0 and OpenMP from `bindings/vendor.py`'s copy and given with
`BARTMACHINE_LIBRARY` (the stand-in `dev/bartmachine_jll` was the dependency, through `[sources]`).

| Command | Result |
|---|---|
| `julia --project=julia -e 'using Pkg; Pkg.test(; julia_args = ["-t2"])'` | 488 checks in 17 test sets passed |
| `julia --project=julia/docs julia/docs/make.jl` | the manual built without a warning (`warnonly = false`): the doctest of `fit` and all examples of the guide and of the page on plots ran |

The test sets (`test/runtests.jl`):

- the two reference models of `bindings/reference` (46 and 53 checks): fitted with 1 and with 4 threads; predictions, credible and prediction intervals,
  the posterior draws of row 1, sigma^2 and split counts compared with `==`; `bytes(model)` equal to `model.bart`; the file read, compared in the
  same way and written to the same bytes;
- the size of `bart_options` against the library's own; every function; every option (each changes the saved model); classes (strings, symbols,
  `Bool`); files and bytes; new data (other order, a table of rows, a matrix and a view of one); missing values and unseen levels (a missing level
  predicts the same whatever levels the new data list); cross-validation, permutation test, variable selection; wrong arguments;
- progress functions that print, yield and use the engine, that stop, and that throw; a `StopFlag` raised by another task and, with 2 threads, from
  another thread; 4 tasks on 2 threads that share a model and read their own errors; every function on a closed model; models freed by the garbage
  collector;
- plots (220 checks): each of the 13 figures (20 drawings) as a description, pixels, PNG and `show(io, MIME"image/png", _)`, and through the recipe
  (`RecipesBase.apply_recipe`: a series per layer, in its panel); the record of the sampler (kept draw j of a chain is row `num_burn_in + j`), tree
  shapes, replicate models, RMSE by number of trees, cutoffs, Shapiro-Wilk; the JSON reader;
- Ctrl+C: a second Julia process sends itself SIGINT during a long fit; the fit ends with an `InterruptException` and the engine works afterwards.

## Argument names of R's 2.1.0 scheme, 2026-12-19

`Pkg.test()`: 856 checks in 26 test sets passed. The manual with 4 threads: built, every `r_check` passed.

## Version 2.3.0, 2026-12-19

The version is the engine's major.minor (R/DESCRIPTION, written by `scripts/sync_version.py`). `Pkg.test()`: 856 checks in 26 test sets passed. `julia --project=docs docs/make.jl` with 4 threads: built, every `r_check` passed.

## R's summary through `bart_summary`, 2026-12-19

`Pkg.test()`: 856 checks in 26 test sets passed, "reference summary" (regression, classification) among them: `summary_text` of the fitted
reference models (1 thread; classification also `classes = ("0", "1"), prob_rule = 0.7`) and of `model.bart` read, and the REPL's display
(`show` with `MIME"text/plain"`), equal to R's `summary_*.txt`, build time masked; `num_rows` 60 and 0; `show(io, model)` a line. The doctest of
`fit` prints the line with `print`. `julia --project=docs docs/make.jl` with 4 threads: built (`warnonly = false`); the 47 `r_check` blocks (49 of
R) passed. The vignette prints R's summaries with the package's call (R's blocks 599, 1562, 2544 and 2609; the hand-built summary text and the hand-built
confusion matrix of those blocks are gone); those four models leave the chains unset and run on four threads, which is the same model as four chains
and makes the summary say "on 4 cores, 50 trees" as R's. The vignette's check masks `built in [0-9.]+ (secs|mins)` on both sides.

## The vignette against R's final outputs of v2.3.0, 2026-12-18

`julia --project=docs docs/make.jl`: built with `warnonly = false` (one warning: the page's HTML is above Documenter's 100 KiB notice): its 76
`@example` blocks ran, and the hidden `r_check` of the 47 blocks with R's numbers (49 blocks of R, the linearity test among them) found every
printed number among R's, in order (0 mismatches). Against the final `bindings/vignette/r_outputs.txt` of v2.3.0 (97 blocks of R, lines 505-3621). The markers were remapped to the new lines by
matching the code (the two blocks that are both `bart_machine`, and the two `curves$median_survival`, in order). New comparisons: the save demo
(R's 2396: the file is 1.29143 MB, as R's, and the loaded model predicts the same), the prediction of the loaded model (2319), which R's vignette
now makes on the same data, and R's new "Interoperability with Other Languages" (3373), mirrored: the first four rows written with 15 significant
digits as `write.csv` writes them, read back and predicted, giving R's four numbers. The averaging block uses `replicates` and gives R's 1.187795.
Prose brought in line with the outputs: the coverages (97.33% and 97.05%), the Shapiro-Wilk test of the cross-validated model (p = 0.049: it just
rejects), the classification grid (50 trees win), the "Yes" error with the threshold 0.7 (12%), the test of `glu` (p about 0.01: significant), the
probability of a zero of the hurdle model (0.74 to 0.18), the RMSE of the single model (1.218). R's own prose still says p = 0.059 for `glu`
(R's output is 0.00990099). In a compute slot of one thread.

Not compared (48 of R's 97 blocks): blocks that print no numbers (setup, fits that print only progress, figures: 505, 548, 580, 851, 911, 1175,
1196, 1283, 1505, 1549, 1616, 1773, 1784, 1897, 2309, 2720, 3548, 3621); blocks that print only names or labels (1665, 1672, 1678, 2342, 2480, 2676);
`rmse_by_num_trees` over 200 splits (690, about an hour; the function is there, the page does not run it); the cross-validated choice of a
selection rule (1725) and the posterior split probabilities (1845), which the package does not return; the additions to the sampler, not wrapped yet
(2043, 2060, 2083, 2115, 2125, 2165, 2180, 2203, 2216, 2245, 2260, 2978); the iris example of multiclass classification, left out with a sentence
(2789, 2803, 2852, 2865, 2878); bartMan and bartXViz, packages of R (3462, 3485, 3510, 3522).

## The vignette with the 2.3.0 defaults and section 6, 2026-12-18

`julia --project=docs docs/make.jl` (with the vignette): built with `warnonly = false`, one warning (the page's HTML is 145 KiB); every block ran and
the hidden `r_check` of the 43 blocks with R's numbers found each printed number among R's in order (0 mismatches), section 6's 11 blocks among them.
the vignette's section 6 ("Models built on the fits": causal effects with the tidy table, survival on `lung` downloaded and checked by SHA-256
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
Figures redrawn.

## The vignette (`docs/src/vignette.md`, the page Vignette), 2026-12-18

Same versions, against `libbart.so` compiled that day from `bindings/vendor.py`'s copy of the engine of this tree (other sessions were changing the
engine's sources meanwhile). Run through the compute slot:

| Command | Result |
|---|---|
| `julia --project=docs docs/make.jl` | built with `warnonly = false` (one warning: the page's HTML is 125 KiB, above Documenter's 100 KiB notice): every `@example` block of the vignette ran, and the hidden `r_check` of the 34 blocks that print numbers found each of them, as text, among the numbers of the same blocks of R's vignette (`bindings/vignette/r_outputs.txt`), in order |
| `julia --project=docs docs/run_vignette.jl` (the same blocks without Documenter) | all ran, every check passed (about 2.5 minutes with 4 threads) |
| the test set "many models" of `test/runtests.jl` (with the grid given as a list of points) | 19 passed |
| `Pkg.test()` | stopped at the first test set: `bytes(model)` of the reference models differs from `bindings/reference/*/model.bart`, which other sessions' changes of the engine's model file (`bart_model_file.cpp`) did not regenerate; the other checks of those models passed. The other test sets were not run in this way, except "many models" above |

Beyond the other languages, Julia reproduces R's estimate of sigma^2 "beforehand" (0.014 and 0.016, a least-squares fit with `LinearAlgebra`) and
`linearity_test` (p = 0.00990099). Not reproduced, as the package lacks them: the t-test of the residuals, the diagnostics beyond sigma^2,
`var_selection_by_permute_cv`, the sparse prior's weights. No block is stored instead of run; `rmse_by_num_trees` with 5,000 trees (43 minutes in R) is
shown and not run. The figures are the package's PNG pictures (shown by Documenter), not drawn with Plots.jl, which is not installed. Not checked:
how KaTeX renders the theory's `\tag` inside `aligned` (in the browser); the download of `Pima.te` with `Downloads` (the file was already there; its
SHA-256 check ran). Threads: some runs had `OMP_NUM_THREADS=4` inside a compute slot meant for one thread, by mistake.

# Convergence diagnostics of the extended models (2026-12-23)

On Linux x86-64 (WSL2), by `scripts/dev/run test-lang julia`: all test sets passed, and the recipes. New: the diagnostics of the nine models of `bindings/reference/extended`,
of five given rows with other thresholds and of three loaded files, every number equal to R's (`convergence.txt`) and the text byte for byte (`convergence_messages.txt`).

# What was not run

- **`plot(figure)` with Plots.jl.** The recipe (`ext/BartMachineRecipesBaseExt.jl`) was run through RecipesBase only, which checks that it produces
  series with attributes, not what a backend draws. Colors, sizes, legends and the look next to R's plots are not verified; expect to adjust them.
  Plots.jl was not installed (it is large).
- **`bartmachine_jll`** itself, which does not exist yet. Its recipe, `yggdrasil/build_tarballs.jl`, was built with BinaryBuilder on 2026-12-22 and
  2026-12-23 for four platforms, and the Linux glibc library reproduces the reference predictions (`yggdrasil/README.md`); the package was not run
  with those libraries. Until the JLL is registered, `Pkg.add` of this package cannot work; the stand-in in `dev/` is what was tested.
- `dev/build.jl` (compiling the library for the stand-in) was not run for the results above, whose library was built with the same two commands by hand.
  The workflow `julia-docs.yml` runs it on GitHub (Linux) and passes.
- Julia 1.10, the declared minimum (`[sources]` needs 1.11; with 1.10 the stand-in must be added with `Pkg.develop`), and 1.11, 1.12. Any other
  platform.
- Ctrl+C at the REPL by hand, and Ctrl+C while the call runs in a task that is not the main one: Julia delivers the interrupt to the main task, so
  there a `StopFlag` is the way (tested).
- MLJ: `@load BartRegressor pkg=BartMachine`, which needs the package in MLJ's model registry (`foreign_language_releases/julia.md`); MLJTestIntegration's longer tests;
  and running models in parallel with `acceleration`.
- The first `Pkg.instantiate` (downloads and precompilation) ran outside the compute slot by mistake; all tests ran inside it.
